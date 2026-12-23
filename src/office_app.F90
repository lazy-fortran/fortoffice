module office_app
    !! The `fortoffice` window: a menu bar, a toolbar, the document's pages and
    !! a status bar. Commands come from the document's kind; the menus, the
    !! toolbar and the shortcuts bind them. Supports one window per open document in a single
    !! process (macOS native document-window paradigm) as well as single-window
    !! offscreen tests via app_setup/app_open/app_frame.
    use fortstd, only: status_t, read_file
    use forthost, only: kind_t, command_t, kind_open, kind_register, kind_handles
    use fortui
#ifndef __EMSCRIPTEN__
    use fortui_backends, only: ui_window_open
#endif
    use fortui_files, only: file_name, file_parent, file_absolute
    use fortui_layout, only: layout_available
    use office_docx, only: docx_kind_sheet_status, make_docx_kind, docx_kind_t, docx_kind_rp, docx_kind_styles, docx_kind_show_status, docx_kind_suggestions, &
        docx_kind_headings, docx_kind_go_para, docx_kind_edit, docx_kind_selection, docx_kind_undo_group, &
        docx_kind_caret
    use fortooxml, only: rprops_t, docx_font, docx_t
    use office_blank, only: blank_docx
    use fortui_print, only: print_document, print_result_t, PRINT_OK
    use office_pdf, only: export_pdf
    use iso_fortran_env, only: int8, int64
    use office_prefs, only: recent_add, recent_list, recovery_path, recovery_exists, recovery_drop, recovery_ready, &
        setting_get, setting_set, log_action
    use office_api, only: api_request_t, api_open, api_take, api_answer, api_quiet
    use fortstd_json_build, only: json_escape_string
    use office_tools, only: tool_run, tools_openai, tools_in_window
    use forty_brain, only: brain_t, brain_ask, brain_poll, brain_results, brain_cancel, brain_tools, &
        json_value, brain_images, BRAIN_BUSY, BRAIN_DONE, BRAIN_FAILED, BRAIN_CALLS, BRAIN_IDLE
    use forty_face, only: forty_t, forty_react, forty_frame, forty_set_cheek, forty_say, forty_busy, forty_question, &
        HINT_NONE
    use office_forty, only: office_offer, office_hint_for, OFFICE_PROMPT
    use fortdoc, only: doc_body_paras, doc_para_text
    implicit none
    private
#ifndef __EMSCRIPTEN__
    public :: office_run
#endif

    type, public :: office_window_t
        type(ui_window_t) :: ui
        class(kind_t), allocatable :: doc
        type(file_dialog_t) :: chooser
        character(len=:), allocatable :: message, title, find_text, replace_text
        ! Save as: the dialog is open with the path typed so far; a close
        ! that waits for the answer about unsaved changes; the answer to
        ! close after all
        logical :: saving_as = .false., asking_close = .false., close_now = .false.
        logical :: replacing = .false.
        character(len=:), allocatable :: save_path
        ! a recovery copy of this document from a session that ended before
        ! it was saved; when the copy was last written
        logical :: recover_offer = .false.
        real :: autosaved = -1.0
        ! a recent document to open in a window of its own
        character(len=:), allocatable :: pending_open
        type(print_dialog_t) :: printing
        ! the headings beside the pages: shown or not, which are open, the
        ! one chosen last
        logical :: outline = .false.
        logical, allocatable :: outline_open(:)
        ! the window over the whole screen for a slide show
        logical :: full = .false.
        ! the audience's window of a show in the presenter's view, to move
        ! to the projector and put over its screen with F
        type(ui_window_t) :: stage
        logical :: staged = .false., stage_full = .false.
        integer :: outline_sel = 0
        ! Forty in the corner; what it last saw of the document (words, the
        ! word at the caret misspelled) and when it last looked for hints
        type(forty_t) :: forty
        logical :: forty_ready = .false.
        integer :: forty_words = -1
        logical :: forty_typo = .false.
        double precision :: forty_looked = -1.0d0
        ! the model at work on a question; the undo stack when it began; may
        ! it save and export this document (0 not asked, 1 yes), and did it
        ! want to
        type(brain_t) :: brain
        integer :: forty_mark = 0, may_save = 0
        logical :: wants_save = .false.
        ! the local API for outside agents is on (setting `api`)
        logical :: api = .false.
    end type office_window_t

    type(office_window_t), save :: default_win
    ! the API request waiting for the window that holds its document
    type(api_request_t), save :: held
    logical, save :: holding = .false.
    double precision, save :: held_since = 0.0d0
    ! the documents the windows have open, as JSON, and when each last looked
    character(len=1024), allocatable, save :: open_docs(:)
    double precision, allocatable, save :: open_seen(:)
    logical, save :: kinds_ready = .false.
    real, parameter :: STATUS_H = 26.0
    ! the highest a floating panel over the pages may reach: below the toolbar
    real, parameter :: PAGE_TOP = 64.0
    ! Menus in order, each with the prefix of its commands' ids.
    character(len=8), parameter :: MENUS(8) = [character(len=8) :: "File", "Edit", "View", "Insert", &
        "Format", "Layout", "Table", "Review"]
    character(len=8), parameter :: PREFIXES(8) = [character(len=8) :: "file.", "edit.", "view.", &
        "insert.", "format.", "layout.", "table.", "review."]
    ! The toolbar's commands, "|" between groups.
    character(len=24), parameter :: TOOLS(26) = [character(len=24) :: "file.save", "|", "edit.undo", &
        "edit.redo", "|", "edit.cut", "edit.copy", "edit.paste", "|", "format.bold", "format.italic", &
        "format.underline", "|", "format.align_left", "format.align_center", "format.align_right", &
        "format.justify", "format.bullets", "format.numbering", "format.outdent", "format.indent", "|", &
        "insert.picture", "insert.table", "view.zoom_out", "view.zoom_in"]

    public :: app_setup, app_open, app_frame, app_ask, app_answer, app_text, app_command

contains

    subroutine app_setup()
        tools_in_window = .true.
        if (.not. kinds_ready) then
            ! one kind shows and prints all of them; texts are edited
            call kind_register("docx", make_docx_kind)
            call kind_register("odt", make_docx_kind)
            call kind_register("pptx", make_docx_kind)
            call kind_register("odp", make_docx_kind)
            call kind_register("xlsx", make_docx_kind)
            call kind_register("ods", make_docx_kind)
            ! Office 97-2003 files, opened as their Office Open XML counterparts
            call kind_register("doc", make_docx_kind)
            call kind_register("ppt", make_docx_kind)
            call kind_register("xls", make_docx_kind)
            kinds_ready = .true.
        end if
        if (allocated(default_win%doc)) deallocate (default_win%doc)
        ! a window as new, Forty and the settings read afresh
        default_win = office_window_t()
        default_win%message = ""
        default_win%title = "fortoffice"
    end subroutine app_setup

    subroutine app_open(path)
        character(*), intent(in) :: path
        call window_open_doc(default_win, path)
    end subroutine app_open

    subroutine app_frame()
        call window_frame(default_win)
    end subroutine app_frame

    subroutine app_ask(question)
        !! A question to Forty, as typed into its bubble (tests, scripts).
        character(*), intent(in) :: question
        call start_question(default_win, question)
    end subroutine app_ask

    subroutine app_command(id, st)
        !! A command of the open document, as its menu runs it.
        character(*), intent(in) :: id
        type(status_t), intent(out) :: st
        call run_command(default_win, id, st)
    end subroutine app_command

    function app_text() result(text)
        !! The open document's text, paragraphs on lines (tests, scripts).
        character(len=:), allocatable :: text
        text = ""
        select type (d => default_win%doc)
        type is (docx_kind_t)
            text = read_part(d, "text")
        end select
    end function app_text

    function app_answer(busy) result(text)
        !! What Forty says now, and whether its model is still at work.
        logical, intent(out) :: busy
        character(len=:), allocatable :: text
        busy = default_win%brain%state == BRAIN_BUSY .or. default_win%brain%state == BRAIN_CALLS
        text = ""
        if (allocated(default_win%forty%bubble)) text = default_win%forty%bubble
    end function app_answer

    subroutine window_open_doc(w, path)
        type(office_window_t), intent(inout) :: w
        character(*), intent(in) :: path
        type(status_t) :: st
        if (.not. kind_handles(path)) then
            w%message = "fortoffice opens .docx, .odt, .pptx, .odp, .xlsx and .ods files, and .doc, .ppt and .xls: " // path
            return
        end if
        call kind_open(path, w%doc, st)
        if (.not. st%ok()) then
            w%message = st%message
            if (allocated(w%doc)) deallocate (w%doc)
            return
        end if
        w%message = ""
        w%title = file_name(path) // " - fortoffice"
        call ui_set_title(w%title)
        call recent_add(path)
        w%recover_offer = recovery_exists(path)
        call assistant_init(w)
        call forty_react(w%forty, "open", ui_time())
    end subroutine window_open_doc

    subroutine assistant_init(w)
        !! Forty as the user left it: shown or filed away, how cheeky.
        type(office_window_t), intent(inout) :: w
        if (w%forty_ready) return
        w%forty_ready = .true.
        ! a terminal has no room beside the text for him
        w%forty%shown = setting_forty("shown", trim(merge("no ", "yes", trim(ui_get_backend()) == "tui"))) /= "no"
        w%api = setting_get("api", "on") == "on"
        select case (setting_forty("cheek", "playful"))
        case ("calm"); call forty_set_cheek(w%forty, 0)
        case ("full"); call forty_set_cheek(w%forty, 2)
        case default; call forty_set_cheek(w%forty, 1)
        end select
        w%forty%last_input = ui_time()
    end subroutine assistant_init

    subroutine assistant_corner(w)
        !! Forty above the bottom right of the pages: it learns what changed
        !! (much text gone, a typo at the caret, typing), looks for help the
        !! text calls for every few seconds, and does what the user chose.
        type(office_window_t), intent(inout) :: w
        real, parameter :: ZOOM = 0.6
        character(len=:), allocatable :: action
        character(len=64) :: words(5)
        double precision :: now
        real :: ww, wh
        integer :: n
        type(status_t) :: st
        call assistant_init(w)
        if (.not. w%forty%shown) return
        ! not over a running slide show
        select type (d => w%doc)
        type is (docx_kind_t)
            if (d%showing) return
        end select
        now = ui_time()
        select type (d => w%doc)
        type is (docx_kind_t)
            if (w%forty_words >= 0) then
                if (w%forty_words - d%words >= 30) then
                    call forty_react(w%forty, "delete", now)
                else if (d%words /= w%forty_words) then
                    call forty_react(w%forty, "type", now)
                end if
            end if
            w%forty_words = d%words
            if (w%brain%state == BRAIN_BUSY .or. w%brain%state == BRAIN_CALLS) call think(w, d, now)
            call docx_kind_suggestions(d, words, n)
            if (n > 0 .and. .not. w%forty_typo) call forty_react(w%forty, "spelling", now)
            w%forty_typo = n > 0
            if (now - w%forty_looked > 4.0d0) then
                w%forty_looked = now
                call office_offer(w%forty, hint_in(d), now)
            end if
        end select
        call ui_window_size(ww, wh)
        action = forty_frame(w%forty, now, ww - 240.0 * ZOOM - 12.0, wh - STATUS_H - 190.0 * ZOOM - 4.0, ZOOM, &
            PAGE_TOP)
        select case (action)
        case ("")
            continue
        case ("hide")
            call setting_set("forty.shown", "no")
        case ("cheek:0")
            call setting_set("forty.cheek", "calm")
        case ("cheek:1")
            call setting_set("forty.cheek", "playful")
        case ("cheek:2")
            call setting_set("forty.cheek", "full")
        case ("app:replace")
            w%replacing = .true.
        case ("allow:save")
            w%may_save = 1
            call forty_say(w%forty, "Thanks! Ask me again and I'll save it.", now, 4.0)
        case default
            if (len(action) > 4) then
                if (action(1:4) == "ask:") then
                    call start_question(w, action(5:))
                    return
                end if
            end if
            call run_command(w, action, st)
        end select
    end subroutine assistant_corner

    subroutine api_serve(w)
        !! A request of an outside agent, if one waits: the document's
        !! commands (GET /commands), its text (GET /text), or a tool as Forty
        !! has them (POST /tool?name=..., its arguments as the JSON body),
        !! under the same rules and logged. `path=` in the query must name this
        !! window's document. A thread wakes the window when a client
        !! connects; it reads a request on over frames without waiting for it,
        !! and looks four times a second while one arrives or waits.
        type(office_window_t), intent(inout) :: w
        call serve(w)
        if (holding .or. .not. api_quiet()) call ui_wake_after(0.25)
    end subroutine api_serve

    subroutine serve(w)
        type(office_window_t), intent(inout) :: w
        type(api_request_t) :: req
        type(command_t), allocatable :: cmds(:)
        character(len=:), allocatable :: out, want
        integer :: k
        if (.not. api_open()) return
        ! the documents open in this program's windows, as each window last said
        call note_open(doc_path(w), w)
        ! one request at a time for all windows of this process: it waits
        ! until the window with its document looks
        if (.not. holding) then
            if (.not. api_take(req, ui_time())) return
            held = req
            holding = .true.
            held_since = ui_time()
        end if
        req = held
        if (.not. req%authorised) then
            holding = .false.
            call api_answer(req, 401, '{"error":"the token from the api file is missing"}')
            return
        end if
        if (req%method == "GET" .and. req%path == "/documents") then
            holding = .false.
            call api_answer(req, 200, '{"documents":[' // open_list() // ']}')
            return
        end if
        want = query_value(req%query, "path")
        if (len(want) > 0 .and. want /= doc_path(w) .and. want /= file_absolute(doc_path(w))) then
            if (ui_time() - held_since > 1.5d0) then
                holding = .false.
                call api_answer(req, 409, '{"error":"that document is not open in this program"}')
            end if
            return
        end if
        holding = .false.
        select type (d => w%doc)
        type is (docx_kind_t)
            if (req%method == "GET" .and. req%path == "/commands") then
                cmds = w%doc%commands()
                out = '{"path":' // json_text(file_absolute(doc_path(w))) // ',"commands":['
                do k = 1, size(cmds)
                    if (k > 1) out = out // ","
                    out = out // json_text(trim(cmds(k)%id))
                end do
                call api_answer(req, 200, out // ']}')
            else if (req%method == "GET" .and. req%path == "/text") then
                call api_answer(req, 200, '{"text":' // json_text(read_part(d, "text")) // '}')
            else if (req%method == "POST" .and. req%path == "/tool") then
                out = run_tool(w, d, query_value(req%query, "name"), req%body, "api")
                call note_open(doc_path(w), w)
                call api_answer(req, 200, '{"result":' // json_text(out) // '}')
                call ui_request_frame()
            else
                call api_answer(req, 404, '{"error":"GET /commands, GET /text or POST /tool?name=..."}')
            end if
        class default
            call api_answer(req, 409, '{"error":"no document"}')
        end select
    end subroutine serve

    subroutine note_open(path, w)
        !! A window's document noted as open now, with whether it shows a slide show.
        character(*), intent(in) :: path
        type(office_window_t), intent(in) :: w
        integer :: k, slot
        character(len=:), allocatable :: kind, state
        if (len(path) == 0) return
        if (.not. allocated(open_docs)) allocate (open_docs(0), open_seen(0))
        kind = "document"
        state = ""
        select type (d => w%doc)
        type is (docx_kind_t)
            if (d%slides .or. d%odp) kind = "presentation"
            if (d%book) kind = "workbook"
            if (d%slides .or. d%odp) state = docx_kind_show_status(d)
            if (d%modified) state = trim(state // " Not saved.")
        end select
        slot = 0
        do k = 1, size(open_docs)
            if (index(open_docs(k), '"file":' // json_text(file_absolute(path)) // ',') > 0) slot = k
        end do
        if (slot == 0) then
            open_docs = [character(len=1024) :: open_docs, ""]
            open_seen = [open_seen, 0.0d0]
            slot = size(open_docs)
        end if
        open_docs(slot) = '{"file":' // json_text(file_absolute(path)) // ',"kind":"' // kind // '","state":' // &
            json_text(adjustl(state)) // '}'
        open_seen(slot) = ui_time()
    end subroutine note_open

    function open_list() result(s)
        !! The documents of windows that looked in the last five seconds.
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, size(open_docs)
            if (ui_time() - open_seen(k) > 5.0d0) cycle
            if (len(s) > 0) s = s // ","
            s = s // trim(open_docs(k))
        end do
    end function open_list

    function query_value(query, name) result(v)
        !! The decoded value of `name` in a query string ("" without it).
        character(*), intent(in) :: query, name
        character(len=:), allocatable :: v, raw
        integer :: a, e, k, code, ios
        v = ""
        a = 1
        do while (a <= len(query))
            e = index(query(a:), "&")
            if (e == 0) then
                e = len(query) + 1
            else
                e = a + e - 1
            end if
            if (e - a > len(name)) then
                if (query(a:a + len(name)) == name // "=") then
                    raw = query(a + len(name) + 1:e - 1)
                    k = 1
                    do while (k <= len(raw))
                        if (raw(k:k) == "%" .and. k + 2 <= len(raw)) then
                            read (raw(k + 1:k + 2), '(z2)', iostat=ios) code
                            if (ios == 0) then
                                v = v // achar(code)
                                k = k + 3
                                cycle
                            end if
                        end if
                        if (raw(k:k) == "+") then
                            v = v // " "
                        else
                            v = v // raw(k:k)
                        end if
                        k = k + 1
                    end do
                    return
                end if
            end if
            a = e + 1
        end do
    end function query_value

    function json_text(t) result(s)
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        s = '"' // json_escape_string(t) // '"'
    end function json_text

    subroutine start_question(w, question)
        !! The question to the model set in the settings (by default the
        !! llama.cpp server on this machine), with the document as context.
        type(office_window_t), intent(inout) :: w
        character(*), intent(in) :: question
        type(command_t), allocatable :: cmds(:)
        character(len=64), allocatable :: ids(:)
        character(len=:), allocatable :: key_file, ctx
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        integer :: k
#ifdef __EMSCRIPTEN__
        ! in a browser the page's own server passes the model on
        w%brain%endpoint = setting_forty("endpoint", "v1")
#else
        w%brain%endpoint = setting_forty("endpoint", "http://127.0.0.1:8080/v1")
#endif
        w%brain%model = setting_forty("model", "qwen")
        w%brain%key = ""
        key_file = setting_forty("key_file", "")
        if (len(key_file) > 0) then
            call read_file(key_file, bytes, st)
            if (st%ok()) w%brain%key = trim(adjustl(strip(transfer(bytes, repeat(" ", size(bytes))))))
        end if
        cmds = w%doc%commands()
        allocate (ids(size(cmds)))
        do k = 1, size(cmds)
            ids(k) = cmds(k)%id
        end do
        w%brain%tools = brain_tools(ids, tools_openai())
        select type (d => w%doc)
        type is (docx_kind_t)
            w%forty_mark = d%n_undo
            ctx = read_part(d, "outline") // achar(10) // "Text:" // achar(10) // read_part(d, "text")
            if (len(docx_kind_selection(d)) > 0) ctx = ctx // achar(10) // "Selected: " // docx_kind_selection(d)
        class default
            ctx = ""
        end select
        w%wants_save = .false.
        call log_action("forty", "ask", question)
        call brain_ask(w%brain, OFFICE_PROMPT, question, ctx)
        call forty_busy(w%forty, .true., "", ui_time())
    contains
        pure function strip(t) result(r)
            character(*), intent(in) :: t
            character(len=len(t)) :: r
            integer :: j
            r = t
            do j = 1, len(r)
                if (iachar(r(j:j)) < 32) r(j:j) = " "
            end do
        end function strip
    end subroutine start_question

    subroutine think(w, d, now)
        !! The model's progress: its words into the bubble, the tools it
        !! called run here, and once it is done its edits undone as one step.
        type(office_window_t), intent(inout) :: w
        type(docx_kind_t), intent(inout) :: d
        double precision, intent(in) :: now
        character(len=8000), allocatable :: outs(:)
        character(len=:), allocatable :: pictures
        integer :: k
        pictures = ""
        select case (brain_poll(w%brain))
        case (BRAIN_BUSY)
            call forty_busy(w%forty, .true., w%brain%answer, now)
        case (BRAIN_CALLS)
            allocate (outs(w%brain%n_calls))
            do k = 1, w%brain%n_calls
                outs(k) = run_tool(w, d, w%brain%calls(k)%name, w%brain%calls(k)%args)
                ! rendered pages go to the model as images it looks at
                if (w%brain%calls(k)%name == "office_render") then
                    if (len(pictures) > 0) pictures = pictures // ","
                    pictures = pictures // brain_images(outs(k), .false.)
                    if (pictures(len(pictures):) == ",") pictures = pictures(1:len(pictures) - 1)
                end if
            end do
            call brain_results(w%brain, outs, pictures)
        case (BRAIN_DONE)
            call docx_kind_undo_group(d, w%forty_mark)
            w%brain%state = BRAIN_IDLE
            if (w%wants_save .and. w%may_save == 0) then
                call forty_busy(w%forty, .false., "", now)
                call forty_question(w%forty, trim(w%brain%answer) // " May I save and export this " // &
                    "document when you ask me to?", "allow:save", now)
            else if (len_trim(w%brain%answer) > 0) then
                call forty_busy(w%forty, .false., trim(w%brain%answer), now)
            else
                call forty_busy(w%forty, .false., "Done!", now)
            end if
        case (BRAIN_FAILED)
            call docx_kind_undo_group(d, w%forty_mark)
            w%brain%state = BRAIN_IDLE
            call forty_busy(w%forty, .false., "I can't reach my brain at " // w%brain%endpoint // ": " // &
                w%brain%error, now)
        end select
    end subroutine think

    function run_tool(w, d, name, args, who) result(out)
        !! A tool the model called. Its typing is a tracked change by Forty;
        !! saving and exporting need the user's leave for this document; it
        !! has no tools beyond the document. Every call is logged.
        type(office_window_t), intent(inout) :: w
        type(docx_kind_t), intent(inout) :: d
        character(*), intent(in) :: name, args
        character(*), intent(in), optional :: who
        character(len=:), allocatable :: out, id, t, author
        type(status_t) :: st
        logical :: failed, edited
        integer :: mark
        if (present(who)) then
            call log_action(who, name, args)
        else
            call log_action("forty", name, args)
        end if
        select case (name)
        case ("run_command")
            id = json_value(args, "id")
            if (id == "file.save" .or. id == "file.export_pdf") then
                if (w%may_save /= 1) then
                    w%wants_save = .true.
                    out = "Not done: the user has not allowed saving or exporting yet; they are asked now."
                    return
                end if
            end if
            call run_command(w, id, st)
            out = "done"
            if (.not. st%ok()) out = "failed: " // st%message
        case ("office_read", "office_find", "office_edit", "office_render", "office_export", "office_present")
            ! an agent's edits are tracked under its name unless it asks
            ! otherwise; Forty's always are
            author = "Agent"
            if (.not. present(who)) author = "Forty"
            t = args
            if (.not. present(who) .and. name == "office_edit") t = with_track(args)
            mark = d%n_undo
            call tool_run(d, name, t, author, out, failed, edited)
            if (edited) then
                call docx_kind_undo_group(d, mark)
                call ui_request_frame()
            end if
        case default
            out = "no such tool: " // name
        end select
    end function run_tool

    function with_track(args) result(t)
        !! Edit arguments with track=true: Forty's edits are always tracked.
        character(*), intent(in) :: args
        character(len=:), allocatable :: t
        integer :: k
        t = args
        if (index(args, '"track"') > 0) return
        k = index(args, "{")
        if (k == 0) return
        t = args(1:k) // '"track":true,' // args(k + 1:)
        if (index(t, '{"track":true,}') > 0) t = '{"track":true}'
    end function with_track

    function read_part(d, part) result(out)
        !! The outline (headings by level), the text (paragraphs, at most
        !! 6000 characters) or the selection.
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: part
        character(len=:), allocatable :: out
        character(len=120), allocatable :: labels(:)
        integer, allocatable :: levels(:), paras(:), body(:)
        integer :: n, k
        out = ""
        select case (part)
        case ("outline")
            call docx_kind_headings(d, labels, levels, paras, n)
            out = "Outline:"
            do k = 1, n
                out = out // achar(10) // repeat("  ", max(0, levels(k) - 1)) // trim(labels(k))
            end do
        case ("selection")
            out = docx_kind_selection(d)
            if (len(out) == 0) out = "(nothing selected)"
        case default
            if (.not. allocated(d%doc)) return
            body = doc_body_paras(d%doc)
            do k = 1, size(body)
                out = out // doc_para_text(d%doc, body(k)) // achar(10)
                if (len(out) > 6000) then
                    out = out(1:6000) // "..."
                    exit
                end if
            end do
        end select
    end function read_part

    integer function hint_in(d) result(kind)
        !! The help the paragraphs before the caret call for (the whole text
        !! while it is short).
        type(docx_kind_t), intent(in) :: d
        integer, allocatable :: body(:)
        character(len=400), allocatable :: texts(:)
        logical, allocatable :: labelled(:)
        integer :: k, at, lo, j
        kind = HINT_NONE
        if (.not. allocated(d%doc)) return
        body = doc_body_paras(d%doc)
        if (size(body) == 0) return
        at = size(body)
        do k = 1, size(body)
            if (body(k) == d%focus_para) at = k
        end do
        lo = max(1, at - 6)
        if (d%words < 60) lo = 1
        allocate (texts(at - lo + 1), labelled(at - lo + 1))
        do k = lo, at
            j = k - lo + 1
            texts(j) = doc_para_text(d%doc, body(k))
            labelled(j) = .false.
            if (allocated(d%doc%paras(body(k))%label)) labelled(j) = len(d%doc%paras(body(k))%label) > 0
        end do
        kind = office_hint_for(texts, labelled)
    end function hint_in

    function doc_path(w) result(path)
        type(office_window_t), intent(in) :: w
        character(len=:), allocatable :: path
        path = ""
        if (.not. allocated(w%doc)) return
        select type (d => w%doc)
        type is (docx_kind_t)
            path = d%path
        end select
    end function doc_path

    subroutine autosave(w)
        !! A recovery copy of a document with unsaved changes, once a minute
        !! while it is edited.
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        if (.not. unsaved(w)) return
        if (w%autosaved >= 0.0 .and. ui_time() - w%autosaved < 60.0) return
        if (w%autosaved < 0.0) then
            ! the first change: the minute starts now
            w%autosaved = ui_time()
            return
        end if
        w%autosaved = ui_time()
        if (.not. recovery_ready()) return
        select type (d => w%doc)
        type is (docx_kind_t)
            if (allocated(d%doc)) then
                call d%doc%save(recovery_path(d%path), st)
            end if
        end select
    end subroutine autosave

    subroutine recover_bar(w)
        !! The offer of a recovery copy: open it in place of the saved
        !! document (still to be saved there), or throw it away.
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        character(len=:), allocatable :: path
        path = doc_path(w)
        call row_begin(id="recover")
        call text("Unsaved changes of an earlier session were kept.", tone=UI_TONE_NEGATIVE)
        if (button("recover-open", "Recover them", emphasis=UI_EMPHASIS_PRIMARY)) then
            call w%doc%open(recovery_path(path), st)
            select type (d => w%doc)
            type is (docx_kind_t)
                d%path = path
                d%modified = .true.
            end select
            w%recover_offer = .false.
        end if
        if (button("recover-discard", "Discard")) then
            call recovery_drop(path)
            w%recover_offer = .false.
        end if
        call row_end()
    end subroutine recover_bar

    subroutine find_field(w)
        !! Ctrl+F puts the caret into the search field; Enter selects the next match.
        type(office_window_t), intent(inout) :: w
        logical :: submitted
        if (.not. allocated(w%find_text)) w%find_text = ""
        if (text_input("find", w%find_text, placeholder="Find", submitted=submitted, width=160.0) &
            .or. submitted) then
            select type (d => w%doc)
            type is (docx_kind_t)
                if (d%find(w%find_text)) then
                    w%message = ""
                else if (len(w%find_text) > 0) then
                    w%message = "Not found: " // w%find_text
                end if
            end select
        end if
    end subroutine find_field

    logical function presenting(w) result(on)
        !! A slide show runs in w; the window goes full screen as it starts
        !! and back as it ends, however it ends.
        type(office_window_t), intent(inout) :: w
        on = .false.
        if (allocated(w%doc)) then
            select type (d => w%doc)
            type is (docx_kind_t)
                on = d%showing
            end select
        end if
        if (on .eqv. w%full) return
        call ui_set_fullscreen(on)
        ! the show to the screen's edges, from the next frame on
        call ui_set_window_margin(merge(0.0, -1.0, on))
        w%full = on
    end function presenting

    subroutine window_frame(w, open_new_path, want_new)
        type(office_window_t), intent(inout) :: w
        character(len=:), allocatable, intent(out), optional :: open_new_path
        logical, intent(out), optional :: want_new
        real :: aw, ah
        if (present(want_new)) want_new = .false.
        if (.not. allocated(w%message)) w%message = ""
        call file_dialog_poll(w%chooser)
        if (w%chooser%active) then
            call file_dialog_show(w%chooser)
            return
        end if
        if (w%chooser%status == FILE_ACCEPTED) then
            w%chooser%status = FILE_IDLE
            if (allocated(w%chooser%path)) then
                if (allocated(w%doc) .and. present(open_new_path)) then
                    open_new_path = w%chooser%path
                else
                    call window_open_doc(w, w%chooser%path)
                end if
            end if
        end if
        if (w%asking_close) then
            call close_dialog(w)
            return
        end if
        if (w%saving_as) then
            call save_as_dialog(w)
            return
        end if
        if (w%printing%active) then
            if (print_dialog_show(w%printing)) call print_doc(w)
            return
        end if
        if (allocated(w%doc)) then
            select type (d => w%doc)
            type is (docx_kind_t)
                ! a window never waits for a picture: it shows when decoded
                d%async_pictures = .true.
            end select
        end if
        if (presenting(w)) then
            ! the show alone, over the whole screen; agents still reach it
            call w%doc%view("pages")
            if (w%api) call api_serve(w)
            return
        end if
        call menu_bar(w, want_new)
        if (allocated(w%pending_open) .and. present(open_new_path)) then
            open_new_path = w%pending_open
            deallocate (w%pending_open)
        end if
        call toolbar(w)
        if (len(w%message) > 0) call text(w%message, tone=UI_TONE_NEGATIVE)
        if (allocated(w%doc)) then
            if (w%recover_offer) call recover_bar(w)
            call autosave(w)
        end if
        if (allocated(w%doc)) then
            call layout_available(aw, ah)
            select type (d => w%doc)
            type is (docx_kind_t)
                d%view_height = max(100.0, ah - STATUS_H)
            end select
            if (w%outline) then
                call split_begin("body", first=240.0, gap=8.0)
                call outline_pane(w, max(100.0, ah - STATUS_H))
                call split_next()
                call w%doc%view("pages")
                call split_end()
            else
                call w%doc%view("pages")
            end if
            call status_bar(w)
            call assistant_corner(w)
            if (w%api) call api_serve(w)
        else
            call text("Open a document, presentation or workbook with Open or " // mod_key() // &
                "+O, or drop it here.")
        end if
    end subroutine window_frame

#ifndef __EMSCRIPTEN__
    subroutine office_run(paths, stat)
        !! Run the multi-window desktop application for `paths` (or one empty
        !! window when `paths` is empty). Each document lives in its own window
        !! inside the single application process.
        character(*), intent(in) :: paths(:)
        integer, intent(out) :: stat
        type :: slot_t
            type(office_window_t), allocatable :: w
        end type slot_t
        type(slot_t), allocatable :: wins(:)
        integer :: n, k, i, wait_idx, st
        logical :: any_busy, want_new, ready
        character(len=:), allocatable :: open_new_path

        tools_in_window = .true.
        stat = 0
        call app_setup()
        n = 0
        allocate (wins(max(4, size(paths) + 2)))
        if (size(paths) == 0) then
            call spawn_window(wins, n, "", st)
            if (st /= 0) then
                stat = st
                return
            end if
        else
            do k = 1, size(paths)
                call spawn_window(wins, n, trim(paths(k)), st)
                if (st /= 0) then
                    stat = st
                    exit
                end if
            end do
        end if

        do while (n > 0)
            any_busy = .false.
            ! Open any files handed to the app by macOS Finder / Dock (application:openFiles:).
            call ui_window_use(wins(1)%w%ui)
            do
                open_new_path = ui_pop_open_file()
                if (len(open_new_path) == 0) exit
                any_busy = .true.
                if (n == 1 .and. .not. allocated(wins(1)%w%doc)) then
                    call window_open_doc(wins(1)%w, open_new_path)
                    call ui_request_frame()
                else
                    call spawn_window(wins, n, open_new_path, st)
                end if
            end do
            i = 1
            do while (i <= n)
                if (ui_window_poll(wins(i)%w%ui, wait=.false.)) then
                    any_busy = .true.
                    if (.not. ui_window_should_close(wins(i)%w%ui)) then
                        if (allocated(open_new_path)) deallocate (open_new_path)
                        want_new = .false.
                        call ui_window_use(wins(i)%w%ui)
                        call ui_frame_begin()
                        call window_frame(wins(i)%w, open_new_path, want_new)
                        call ui_present()
                        call stage_frame(wins(i)%w)
                        if (allocated(open_new_path)) then
                            call spawn_window(wins, n, open_new_path, st)
                            deallocate (open_new_path)
                        else if (want_new) then
                            call spawn_window(wins, n, "", st)
                            if (st == 0) call window_new_doc(wins(n)%w)
                        end if
                    end if
                end if
                ! a close with unsaved changes asks first
                if (ui_window_should_close(wins(i)%w%ui) .and. .not. wins(i)%w%close_now) then
                    if (unsaved(wins(i)%w)) then
                        call ui_window_keep_open(wins(i)%w%ui)
                        wins(i)%w%asking_close = .true.
                        call ui_window_use(wins(i)%w%ui)
                        call ui_request_frame()
                    end if
                end if
                if (ui_window_should_close(wins(i)%w%ui) .or. wins(i)%w%close_now) then
                    call ui_window_use(wins(i)%w%ui)
                    call recovery_drop(doc_path(wins(i)%w))
                    call file_dialog_cancel(wins(i)%w%chooser)
                    call ui_window_close(wins(i)%w%ui)
                    deallocate (wins(i)%w)
                    do k = i, n - 1
                        call move_alloc(wins(k + 1)%w, wins(k)%w)
                    end do
                    n = n - 1
                else
                    i = i + 1
                end if
            end do
            if (n > 0 .and. .not. any_busy) then
                wait_idx = 1
                do k = 1, n
                    if (wins(k)%w%chooser%status == FILE_PENDING .or. &
                        wins(k)%w%ui%ctx%backend%wake_in >= 0.0) then
                        wait_idx = k
                        exit
                    end if
                end do
                ready = ui_window_poll(wins(wait_idx)%w%ui, wait=.true.)
            end if
        end do
    contains
        subroutine spawn_window(list, count, path, err)
            type(slot_t), allocatable, intent(inout) :: list(:)
            integer, intent(inout) :: count
            character(*), intent(in) :: path
            integer, intent(out) :: err
            type(slot_t), allocatable :: grown(:)
            integer :: j
            if (count == size(list)) then
                allocate (grown(2 * size(list)))
                do j = 1, count
                    call move_alloc(list(j)%w, grown(j)%w)
                end do
                call move_alloc(grown, list)
            end if
            count = count + 1
            allocate (list(count)%w)
            list(count)%w%message = ""
            list(count)%w%title = "fortoffice"
            call ui_window_open(list(count)%w%ui, "gui", 1100, 900, "fortoffice", stat=err)
            if (err /= 0) then
                deallocate (list(count)%w)
                count = count - 1
                return
            end if
            if (len_trim(path) > 0) call window_open_doc(list(count)%w, trim(path))
        end subroutine spawn_window
    end subroutine office_run
#endif

    recursive subroutine stage_frame(w)
        !! The audience's window of w's show in the presenter's view: opened
        !! with the view, drawn after the presenter's frame, over its screen
        !! with F, and closed when the show ends or when it is closed.
        type(office_window_t), intent(inout) :: w
#ifndef __EMSCRIPTEN__
        type(status_t) :: st
        logical :: show, ready
        integer :: err
        show = .false.
        if (allocated(w%doc)) then
            select type (d => w%doc)
            type is (docx_kind_t)
                show = d%showing .and. d%presenting
            end select
        end if
        if (.not. show) then
            if (w%staged) then
                call ui_window_close(w%stage)
                w%staged = .false.
                w%stage_full = .false.
                call ui_window_use(w%ui)
            end if
            return
        end if
        if (.not. w%staged) then
            call ui_window_open(w%stage, "gui", 1280, 720, "Slide show", stat=err)
            w%staged = err == 0
            call ui_window_use(w%ui)
            if (.not. w%staged) return
        end if
        if (ui_window_should_close(w%stage)) then
            select type (d => w%doc)
            type is (docx_kind_t)
                call d%run("show.end", st)
            end select
            call stage_frame(w)
            return
        end if
        ready = ui_window_poll(w%stage, wait=.false.)
        call ui_window_use(w%stage)
        call ui_frame_begin()
        if (ui_shortcut("f")) then
            w%stage_full = .not. w%stage_full
            call ui_set_fullscreen(w%stage_full)
            call ui_set_window_margin(merge(0.0, -1.0, w%stage_full))
        end if
        call w%doc%view("audience")
        call ui_present()
        call ui_window_use(w%ui)
        ! the presenter's window draws again with the audience's
        call ui_request_frame()
#endif
    end subroutine stage_frame

    logical function unsaved(w)
        type(office_window_t), intent(in) :: w
        unsaved = .false.
        if (.not. allocated(w%doc)) return
        select type (d => w%doc)
        type is (docx_kind_t)
            unsaved = d%modified
        end select
    end function unsaved

    subroutine window_new_doc(w)
        !! A new empty document, saved to a file of the user's choice.
        use fortstd, only: write_file
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        character(len=:), allocatable :: tmp
        character(len=256) :: dir
        integer :: n
        integer, save :: count = 0
        call get_environment_variable("TMPDIR", dir, n)
        if (n == 0) dir = "/tmp"
        count = count + 1
        tmp = trim(dir) // "/fortoffice-new-" // itoa(count) // ".docx"
        call write_file(tmp, blank_docx(), st)
        if (.not. st%ok()) then
            w%message = st%message
            return
        end if
        call window_open_doc(w, tmp)
        select type (d => w%doc)
        type is (docx_kind_t)
            d%path = ""
        end select
        w%title = "Untitled - fortoffice"
        call ui_set_title(w%title)
    end subroutine window_new_doc

    subroutine menu_bar(w, want_new)
        !! The menus, each with the kind's commands of its prefix; File also
        !! New, Open, Save as, the documents opened last and Close, Edit also
        !! Find and Replace. Every item's shortcut works with its menu closed.
        type(office_window_t), intent(inout) :: w
        logical, intent(inout), optional :: want_new
        type(command_t), allocatable :: cmds(:)
        integer :: g, k, n_recent, last
        character(len=1024) :: recent(10)
        type(status_t) :: st
        logical :: doc, any_item
        doc = allocated(w%doc)
        if (doc) then
            cmds = w%doc%commands()
        else
            allocate (cmds(0))
        end if
        call menu_bar_begin("menubar")
        do g = 1, size(MENUS)
            any_item = g == 1 .or. g == 2 .and. doc
            do k = 1, size(cmds)
                if (in_menu(cmds(k)%id, g)) any_item = .true.
            end do
            if (.not. any_item) cycle
            call menu_begin("&" // trim(MENUS(g)))
            if (g == 1) then
                if (menu_item("&New", shortcut="mod+n", icon="document-new")) then
                    if (present(want_new)) want_new = .true.
                end if
                if (menu_item("&Open...", shortcut="mod+o", icon="document-open")) &
                    call file_dialog_open(w%chooser, "Open document", extensions=".docx,.odt,.pptx,.odp,.xlsx,.ods,.doc,.ppt,.xls")
                if (doc) then
                    if (menu_item("Save &as...", shortcut="mod+shift+s")) call start_save_as(w)
                    if (menu_item("&Print...", shortcut="mod+p")) call start_print(w)
                end if
                call menu_separator()
            end if
            if (g == 3 .and. doc) then
                if (menu_item("&Outline", checked=w%outline)) w%outline = .not. w%outline
                call menu_separator()
            end if
            if (g == 2 .and. doc) then
                if (menu_item("&Find", shortcut="mod+f", icon="edit-find")) call ui_focus("find")
                if (menu_item("R&eplace", shortcut="mod+h")) w%replacing = .not. w%replacing
                call menu_separator()
            end if
            last = 0
            do k = 1, size(cmds)
                if (.not. in_menu(cmds(k)%id, g)) cycle
                if (group_of(cmds(k)%id) /= last .and. last > 0) call menu_separator()
                last = group_of(cmds(k)%id)
                if (menu_item(trim(cmds(k)%label), shortcut=trim(cmds(k)%shortcut), &
                    icon=menu_icon(cmds(k)%id), checked=cmds(k)%checked, enabled=cmds(k)%enabled)) &
                    call run_command(w, trim(cmds(k)%id), st)
            end do
            if (g == 1) then
                call recent_list(recent, n_recent)
                if (n_recent > 0) call menu_separator()
                do k = 1, min(n_recent, 8)
                    if (menu_item("&" // itoa(k) // " " // file_name(trim(recent(k))))) then
                        if (doc .and. present(want_new)) then
                            ! another window, as Open does with a document open
                            w%pending_open = trim(recent(k))
                        else
                            call window_open_doc(w, trim(recent(k)))
                        end if
                    end if
                end do
                call menu_separator()
                if (menu_item("&Close", shortcut="mod+w")) call ui_request_quit()
            end if
            call menu_end()
        end do
        call menu_begin("&Help")
        if (menu_item("Show &Forty", checked=w%forty%shown)) then
            w%forty%shown = .not. w%forty%shown
            call setting_set("forty.shown", trim(merge("yes", "no ", w%forty%shown)))
            if (w%forty%shown) call forty_react(w%forty, "open", ui_time())
        end if
        call menu_end()
        call menu_bar_end()
    end subroutine menu_bar

    subroutine outline_pane(w, height)
        !! The document's headings as a tree; choosing one moves the caret there.
        type(office_window_t), intent(inout) :: w
        real, intent(in) :: height
        character(len=120), allocatable :: labels(:)
        integer, allocatable :: levels(:), paras(:)
        logical, allocatable :: kept(:)
        integer :: n
        select type (d => w%doc)
        type is (docx_kind_t)
            call docx_kind_headings(d, labels, levels, paras, n)
            if (.not. allocated(w%outline_open)) allocate (w%outline_open(0))
            if (size(w%outline_open) /= n) then
                ! a heading added or removed: all open again
                allocate (kept(n))
                kept = .true.
                call move_alloc(kept, w%outline_open)
            end if
            if (n == 0) then
                call text("No headings", style=UI_CAPTION)
                return
            end if
            if (w%outline_sel > n) w%outline_sel = 0
            if (tree_view("outline", labels(1:n), levels(1:n), w%outline_open, w%outline_sel, &
                height=height)) then
                if (w%outline_sel > 0) call docx_kind_go_para(d, paras(w%outline_sel))
            end if
        end select
    end subroutine outline_pane

    subroutine start_print(w)
        !! The print dialog for the window's document, A4 first.
        type(office_window_t), intent(inout) :: w
        character(len=:), allocatable :: name
        name = "Untitled"
        select type (d => w%doc)
        type is (docx_kind_t)
            if (len(d%path) > 0) name = file_name(d%path)
            call print_dialog_open(w%printing, name, pages=size(d%lay%pages))
        end select
        if (len(w%printing%message) > 0) w%message = w%printing%message
    end subroutine start_print

    subroutine print_doc(w)
        !! The document as PDF to the printer chosen, one job, which the print
        !! server lays on the paper chosen.
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        type(print_result_t) :: res
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: tmp
        character(len=1024) :: dir
        integer :: n, u, ios
        integer(int64) :: stamp
        call get_environment_variable("TMPDIR", dir, n)
        if (n == 0) dir = "/tmp"
        call system_clock(stamp)
        write (dir, '(a,a,i0,a)') trim(dir), "/fortoffice-print-", stamp, ".pdf"
        tmp = trim(dir)
        select type (d => w%doc)
        type is (docx_kind_t)
            call export_pdf(d%doc, d%lay, tmp, st)
        class default
            return
        end select
        if (.not. st%ok()) then
            w%message = "Printing failed: " // st%message
            return
        end if
        call read_file(tmp, bytes, st)
        open (newunit=u, file=tmp, status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
        if (.not. st%ok()) then
            w%message = "Printing failed: " // st%message
            return
        end if
        call print_document(w%printing%job, bytes, "application/pdf", res)
        if (res%status == PRINT_OK) then
            w%message = "Sent to " // w%printing%job%printer
            call forty_react(w%forty, "print", ui_time())
        else
            w%message = "Printing failed: " // res%message
        end if
    end subroutine print_doc

    integer function group_of(id) result(group)
        !! The group of a command within its menu; menus put a line between groups.
        character(*), intent(in) :: id
        group = 1
        select case (trim(id))
        case ("edit.cut", "edit.copy", "edit.paste")
            group = 2
        case ("edit.select_all", "format.align_left", "format.align_center", "format.align_right", &
            "format.justify", "go.first_page", "go.previous_page", "go.next_page", "go.last_page", &
            "review.accept", "review.reject", "review.accept_all", "review.reject_all", "file.export_pdf")
            group = 3
        case ("format.indent", "format.outdent", "view.markup", "review.spelling")
            group = 4
        case ("format.grow", "format.shrink", "format.strike", "format.font", "format.size", "format.color", &
            "format.highlight")
            group = 5
        case ("format.bullets", "format.numbering")
            group = 6
        end select
        if (index(id, "format.style.") == 1) group = 2
    end function group_of

    logical function in_menu(id, g)
        !! Whether command `id` belongs in menu `g` (View also takes go.*).
        character(*), intent(in) :: id
        integer, intent(in) :: g
        in_menu = index(id, trim(PREFIXES(g))) == 1 .or. g == 3 .and. index(id, "go.") == 1
    end function in_menu

    subroutine toolbar(w)
        !! Icons for the commands used most, the paragraph style and Find;
        !! every command's shortcut works whether or not it has a button.
        type(office_window_t), intent(inout) :: w
        type(command_t), allocatable :: cmds(:)
        type(status_t) :: st
        integer :: k, t, style
        logical :: used, picked
        character(len=12), parameter :: STYLES4(4) = [character(len=12) :: "Normal", "Heading 1", &
            "Heading 2", "Heading 3"]
        character(len=40), allocatable :: styles(:)
        used = .false.
        call row_begin(id="toolbar", wrap=.true.)
        if (button("open", "", icon="document-open", tooltip="Open (" // shortcut_text("mod+o") // ")")) &
            call file_dialog_open(w%chooser, "Open document", extensions=".docx,.odt,.pptx,.odp,.xlsx,.ods,.doc,.ppt,.xls")
        if (allocated(w%doc)) then
            cmds = w%doc%commands()
            do t = 1, size(TOOLS)
                if (TOOLS(t) == "|") cycle
                do k = 1, size(cmds)
                    if (trim(cmds(k)%id) /= trim(TOOLS(t))) cycle
                    if (button(trim(cmds(k)%id), "", icon=tool_icon(cmds(k)%id), tooltip=tip(cmds(k)), &
                        enabled=cmds(k)%enabled, pressed=cmds(k)%checked)) then
                        call run_command(w, trim(cmds(k)%id), st)
                        used = .true.
                    end if
                end do
                if (trim(TOOLS(t)) == "edit.paste") then
                    select type (d => w%doc)
                    type is (docx_kind_t)
                        call docx_kind_styles(d, styles, style)
                    class default
                        styles = [character(len=40) :: STYLES4]
                        style = current_style(cmds)
                    end select
                    if (dropdown("style", styles, style, width=110.0)) then
                        if (style > 0) call run_command(w, "format.style:" // trim(styles(style)), st)
                        used = .true.
                    end if
                    call font_pickers(w, picked)
                    used = used .or. picked
                end if
            end do
            ! typing goes on in the text after a tool or list was used
            if (used .and. .not. w%saving_as) call ui_focus("pages")
            ! the shortcuts of commands that are in no menu (the menus' items
            ! answer their own)
            do k = 1, size(cmds)
                if (len_trim(cmds(k)%shortcut) == 0) cycle
                if (any([(in_menu(cmds(k)%id, t), t = 1, size(MENUS))])) cycle
                if (ui_shortcut(trim(cmds(k)%shortcut))) then
                    if (cmds(k)%enabled) call run_command(w, trim(cmds(k)%id), st)
                end if
            end do
            call find_field(w)
            if (w%replacing) call replace_field(w)
        end if
        call row_end()
    end subroutine toolbar

    subroutine font_pickers(w, picked)
        !! The family and size of the text where the selection starts, chosen
        !! from lists, and menus of text colours and highlights; `picked`
        !! when one was chosen.
        type(office_window_t), intent(inout) :: w
        logical, intent(out) :: picked
        character(len=24), parameter :: FAMILIES(12) = [character(len=24) :: "Aptos", "Calibri", "Cambria", &
            "Arial", "Times New Roman", "Georgia", "Verdana", "Segoe UI", "Courier New", "Consolas", &
            "Garamond", "Liberation Sans"]
        character(len=4), parameter :: SIZES(16) = [character(len=4) :: "8", "9", "10", "10.5", "11", "12", &
            "14", "16", "18", "20", "22", "24", "28", "36", "48", "72"]
        character(len=16), parameter :: COLOURS(8) = [character(len=16) :: "Automatic", "Black", "Dark red", &
            "Red", "Orange", "Green", "Blue", "Purple"]
        character(len=6), parameter :: HEXES(8) = [character(len=6) :: "", "000000", "C00000", "FF0000", &
            "FFC000", "00B050", "0070C0", "7030A0"]
        character(len=16), parameter :: MARKS(6) = [character(len=16) :: "No highlight", "Yellow", "Green", &
            "Cyan", "Magenta", "Light grey"]
        ! Word's highlight colours of these names, "" none
        character(len=6), parameter :: MARK_HEXES(6) = [character(len=6) :: "", "FFFF00", "00FF00", "00FFFF", &
            "FF00FF", "C0C0C0"]
        type(rprops_t) :: rp
        type(status_t) :: st
        character(len=24), allocatable :: fams(:)
        character(len=:), allocatable :: fam
        character(len=8) :: buf
        integer :: k, f, z, pick
        picked = .false.
        select type (d => w%doc)
        type is (docx_kind_t)
            rp = docx_kind_rp(d)
            ! Word resolves theme fonts; OpenDocument names the family
            select type (doc => d%doc)
            type is (docx_t)
                fam = docx_font(doc, rp)
            class default
                fam = trim(rp%font)
            end select
            ! the list with the text's own family where it is not in it
            f = findloc(FAMILIES, fam, 1)
            if (f == 0 .and. len_trim(fam) > 0) then
                fams = [character(len=24) :: fam, FAMILIES]
                f = 1
            else
                fams = FAMILIES
            end if
            if (dropdown("font", fams, f, width=130.0)) then
                call run_command(w, "format.font:" // trim(fams(f)), st)
                picked = .true.
            end if
            z = 0
            do k = 1, size(SIZES)
                write (buf, '(f0.1)') real(merge(rp%size, 22, rp%size > 0)) / 2.0
                if (buf(len_trim(buf) - 1:len_trim(buf)) == ".0") buf = buf(1:len_trim(buf) - 2)
                if (trim(SIZES(k)) == trim(buf)) z = k
            end do
            if (dropdown("size", SIZES, z, width=72.0)) then
                call run_command(w, "format.size:" // trim(SIZES(z)), st)
                picked = .true.
            end if
            pick = menu("colour", "A", COLOURS, icon="draw-freehand")
            if (pick > 0) call run_command(w, "format.color:" // trim(HEXES(pick)), st)
            picked = picked .or. pick > 0
            pick = menu("highlight", "", MARKS, icon="draw-eraser")
            if (pick > 0) call run_command(w, "format.highlight:" // trim(MARK_HEXES(pick)), st)
            picked = picked .or. pick > 0
        end select
    end subroutine font_pickers

    subroutine run_command(w, id, st)
        !! A command of the kind; Save of an untitled document asks for a file.
        type(office_window_t), intent(inout) :: w
        character(*), intent(in) :: id
        type(status_t), intent(out) :: st
        if (id == "file.save") then
            select type (d => w%doc)
            type is (docx_kind_t)
                if (len(d%path) == 0) then
                    call start_save_as(w)
                    return
                end if
            end select
        end if
        call w%doc%run(id, st)
        if (.not. st%ok()) w%message = st%message
        if (st%ok()) then
            select case (id)
            case ("file.save"); call forty_react(w%forty, "save", ui_time())
            case ("file.export_pdf"); call forty_react(w%forty, "print", ui_time())
            case ("edit.undo"); call forty_react(w%forty, "undo", ui_time())
            end select
        end if
        if (id == "file.save" .and. st%ok()) then
            call recovery_drop(doc_path(w))
            w%autosaved = -1.0
        end if
    end subroutine run_command

    subroutine status_bar(w)
        !! Page, words, zoom, tracked changes and whether there is anything to save.
        type(office_window_t), intent(inout) :: w
        character(len=160) :: line
        character(len=64) :: words(5)
        integer :: n, k
        type(status_t) :: st
        select type (d => w%doc)
        type is (docx_kind_t)
            if (d%book .and. .not. d%pages) then
                line = docx_kind_sheet_status(d)
            else if (d%slides .or. d%odp) then
                write (line, '(a, i0, a, i0, a, i0, a)') "Slide ", d%pv%page, " of ", d%pv%count, "    ", &
                    nint(100.0 * d%pv%zoom * 72.0 / 96.0), " %"
                ! a terminal shows no zoom
                if (trim(ui_get_backend()) == "tui") line = line(1:index(line, "    ") - 1)
            else if (trim(ui_get_backend()) == "tui") then
                write (line, '(a, i0, a, i0, a, i0, a)') "Page ", d%pv%page, " of ", d%pv%count, "    ", &
                    d%words, " words"
            else
                write (line, '(a, i0, a, i0, a, i0, a, i0, a)') "Page ", d%pv%page, " of ", d%pv%count, "    ", &
                    d%words, " words    ", nint(100.0 * d%pv%zoom * 72.0 / 96.0), " %"
            end if
            if (d%tracking) line = trim(line) // "    Track changes"
            if (d%modified) line = trim(line) // "    Not saved"
            call row_begin(id="statusbar")
            call text(trim(line), style=UI_CAPTION)
            ! the misspelled word at the caret: its suggestions to click
            call docx_kind_suggestions(d, words, n)
            if (n > 0) call text("    Spelling:", style=UI_CAPTION)
            do k = 1, n
                if (button("suggest-" // itoa(k), trim(words(k)), emphasis=UI_EMPHASIS_QUIET)) then
                    call d%run("spell.replace:" // trim(words(k)), st)
                    exit
                end if
            end do
            call row_end()
        end select
    end subroutine status_bar

    subroutine start_save_as(w)
        type(office_window_t), intent(inout) :: w
        w%saving_as = .true.
        w%save_path = ""
        select type (d => w%doc)
        type is (docx_kind_t)
            w%save_path = d%path
        end select
        if (len(w%save_path) == 0) w%save_path = default_folder() // "/Untitled.docx"
        call ui_focus("save-path")
    end subroutine start_save_as

    subroutine save_as_dialog(w)
        !! The file to save to, typed or changed from the document's own.
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        logical :: submitted, go
        call modal_begin("save-as", "Save as", width=520.0, height=170.0)
        go = .false.
        if (text_input("save-path", w%save_path, placeholder="File", submitted=submitted)) continue
        if (submitted) go = .true.
        call row_begin(id="save-as-actions")
        if (button("save-as-ok", "Save", emphasis=UI_EMPHASIS_PRIMARY)) go = .true.
        if (button("save-as-cancel", "Cancel") .or. ui_key_pressed(KEY_ESCAPE)) w%saving_as = .false.
        call row_end()
        call modal_end()
        if (.not. go) return
        if (index(w%save_path, ".") == 0) w%save_path = w%save_path // ".docx"
        call w%doc%save(w%save_path, st)
        if (.not. st%ok()) then
            w%message = st%message
            return
        end if
        call recovery_drop(doc_path(w))
        select type (d => w%doc)
        type is (docx_kind_t)
            d%path = w%save_path
        end select
        call recent_add(w%save_path)
        w%autosaved = -1.0
        w%saving_as = .false.
        w%message = ""
        w%title = file_name(w%save_path) // " - fortoffice"
        call ui_set_title(w%title)
    end subroutine save_as_dialog

    subroutine close_dialog(w)
        !! Before closing a document with unsaved changes: save, discard or stay.
        type(office_window_t), intent(inout) :: w
        type(status_t) :: st
        character(len=:), allocatable :: name
        name = "this document"
        select type (d => w%doc)
        type is (docx_kind_t)
            if (len(d%path) > 0) name = file_name(d%path)
        end select
        call modal_begin("close", "Save changes?", width=460.0, height=170.0)
        call text("Save the changes to " // name // " before closing?")
        call row_begin(id="close-actions")
        if (button("close-save", "Save", emphasis=UI_EMPHASIS_PRIMARY)) then
            w%asking_close = .false.
            call run_command(w, "file.save", st)
            if (.not. w%saving_as .and. st%ok()) w%close_now = .true.
        end if
        if (button("close-discard", "Don't save")) then
            w%asking_close = .false.
            w%close_now = .true.
        end if
        if (button("close-cancel", "Cancel") .or. ui_key_pressed(KEY_ESCAPE)) w%asking_close = .false.
        call row_end()
        call modal_end()
    end subroutine close_dialog

    subroutine replace_field(w)
        !! Replace the selected match of Find by the text here, or all matches.
        type(office_window_t), intent(inout) :: w
        logical :: submitted
        integer :: n
        if (.not. allocated(w%replace_text)) w%replace_text = ""
        if (text_input("replace", w%replace_text, placeholder="Replace with", submitted=submitted, &
            width=140.0)) continue
        select type (d => w%doc)
        type is (docx_kind_t)
            if (button("replace-one", "Replace") .or. submitted) then
                if (len(w%find_text) > 0) call d%replace(w%find_text, w%replace_text, .false., n)
            end if
            if (button("replace-all", "All")) then
                if (len(w%find_text) > 0) then
                    call d%replace(w%find_text, w%replace_text, .true., n)
                    w%message = itoa(n) // " replaced"
                end if
            end if
        end select
    end subroutine replace_field

    function default_folder() result(dir)
        character(len=:), allocatable :: dir
        character(len=512) :: home
        integer :: n
        call get_environment_variable("HOME", home, n)
        dir = trim(home)
        if (n == 0) dir = "."
    end function default_folder

    integer function current_style(cmds) result(k)
        !! 1 Normal, 2..4 Heading 1..3, by the style commands' checked state.
        type(command_t), intent(in) :: cmds(:)
        integer :: j
        k = 1
        do j = 1, size(cmds)
            if (.not. cmds(j)%checked) cycle
            if (trim(cmds(j)%id) == "format.style.heading1") k = 2
            if (trim(cmds(j)%id) == "format.style.heading2") k = 3
            if (trim(cmds(j)%id) == "format.style.heading3") k = 4
        end do
    end function current_style

    function tip(c) result(s)
        !! A command's label with its shortcut.
        type(command_t), intent(in) :: c
        character(len=:), allocatable :: s
        s = trim(c%label)
        if (len_trim(c%shortcut) > 0) s = s // " (" // shortcut_text(trim(c%shortcut)) // ")"
    end function tip

    function menu_icon(id) result(icon)
        !! The toolbar's symbol of a command in its menu item, none for the rest.
        character(*), intent(in) :: id
        character(len=:), allocatable :: icon
        icon = tool_icon(id)
        if (icon == "more") icon = ""
    end function menu_icon

    function tool_icon(id) result(icon)
        character(*), intent(in) :: id
        character(len=:), allocatable :: icon
        select case (trim(id))
        case ("file.save"); icon = "document-save"
        case ("edit.undo"); icon = "edit-undo"
        case ("edit.redo"); icon = "edit-redo"
        case ("edit.cut"); icon = "edit-cut"
        case ("edit.copy"); icon = "edit-copy"
        case ("edit.paste"); icon = "edit-paste"
        case ("format.bold"); icon = "format-text-bold"
        case ("format.italic"); icon = "format-text-italic"
        case ("format.underline"); icon = "format-text-underline"
        case ("format.align_left"); icon = "format-justify-left"
        case ("format.align_center"); icon = "format-justify-center"
        case ("format.align_right"); icon = "format-justify-right"
        case ("format.justify"); icon = "format-justify-fill"
        case ("format.indent"); icon = "format-indent-more"
        case ("format.outdent"); icon = "format-indent-less"
        case ("insert.picture"); icon = "insert-image"
        case ("insert.table"); icon = "insert-table"
        case ("format.bullets"); icon = "format-list-unordered"
        case ("format.numbering"); icon = "format-list-ordered"
        case ("view.zoom_in"); icon = "zoom-in"
        case ("view.zoom_out"); icon = "zoom-out"
        case default; icon = "view-more"
        end select
    end function tool_icon

    function shortcut_text(chord) result(s)
        !! "mod+shift+s" as the platform writes it, "Ctrl+Shift+S".
        character(*), intent(in) :: chord
        character(len=:), allocatable :: s, part
        integer :: a, b
        s = ""
        a = 1
        do while (a <= len(chord))
            b = index(chord(a:), "+")
            if (b == 0 .or. a + b - 1 == len(chord)) then
                part = chord(a:)
                a = len(chord) + 1
            else
                part = chord(a:a + b - 2)
                a = a + b
            end if
            select case (part)
            case ("mod")
                part = mod_key()
            case ("shift")
                part = "Shift"
            case ("alt")
                part = merge("Option", "Alt   ", mod_key() == "Cmd")
                part = trim(part)
            case default
                if (len(part) == 1) part = upper1(part)
            end select
            if (len(s) > 0) s = s // "+"
            s = s // part
        end do
    contains
        function upper1(c) result(u)
            character(*), intent(in) :: c
            character(len=1) :: u
            u = c
            if (iachar(c) >= 97 .and. iachar(c) <= 122) u = achar(iachar(c) - 32)
        end function upper1
    end function shortcut_text

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

    pure function mod_key() result(s)
        character(len=:), allocatable :: s
#ifdef __APPLE__
        s = "Cmd"
#else
        s = "Ctrl"
#endif
    end function mod_key


    function setting_forty(key, default) result(v)
        !! Forty's setting `key`, or the one saved when it was called Punchy.
        character(*), intent(in) :: key, default
        character(len=:), allocatable :: v
        v = setting_get("forty." // key, setting_get("punchy." // key, default))
    end function setting_forty

end module office_app
