module office_app
    !! The `fortoffice` window: a menu bar, a toolbar, the document's pages and
    !! a status bar. Commands come from the document's kind; the menus, the
    !! toolbar and the shortcuts bind them. Supports one window per open document in a single
    !! process (macOS native document-window paradigm) as well as single-window
    !! offscreen tests via app_setup/app_open/app_frame.
    use fortstd, only: status_t, read_file
    use forthost, only: kind_t, command_t, kind_open, kind_register, kind_handles
    use fortui
    use fortui_backends, only: ui_window_open
    use fortui_files, only: file_name, file_parent
    use fortui_layout, only: layout_available
    use office_docx, only: make_docx_kind, docx_kind_t, docx_kind_rp, docx_kind_suggestions, &
        docx_kind_headings, docx_kind_go_para
    use fortooxml, only: rprops_t, docx_font
    use office_blank, only: blank_docx
    use fortui_print, only: print_document, print_result_t, PRINT_OK
    use office_pdf, only: export_pdf
    use iso_fortran_env, only: int8
    use office_prefs, only: recent_add, recent_list, recovery_path, recovery_exists, recovery_drop, recovery_ready
    use fortooxml, only: docx_save
    implicit none
    private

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
        integer :: outline_sel = 0
    end type office_window_t

    type(office_window_t), save :: default_win
    logical, save :: kinds_ready = .false.
    real, parameter :: STATUS_H = 26.0
    ! Menus in order, each with the prefix of its commands' ids.
    character(len=8), parameter :: MENUS(7) = [character(len=8) :: "File", "Edit", "View", "Insert", &
        "Format", "Table", "Review"]
    character(len=8), parameter :: PREFIXES(7) = [character(len=8) :: "file.", "edit.", "view.", &
        "insert.", "format.", "table.", "review."]
    ! The toolbar's commands, "|" between groups.
    character(len=24), parameter :: TOOLS(26) = [character(len=24) :: "file.save", "|", "edit.undo", &
        "edit.redo", "|", "edit.cut", "edit.copy", "edit.paste", "|", "format.bold", "format.italic", &
        "format.underline", "|", "format.align_left", "format.align_center", "format.align_right", &
        "format.justify", "format.bullets", "format.numbering", "format.outdent", "format.indent", "|", &
        "insert.picture", "insert.table", "view.zoom_out", "view.zoom_in"]

    public :: app_setup, app_open, app_frame, office_run

contains

    subroutine app_setup()
        if (.not. kinds_ready) then
            call kind_register("docx", make_docx_kind)
            kinds_ready = .true.
        end if
        if (allocated(default_win%doc)) deallocate (default_win%doc)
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

    subroutine window_open_doc(w, path)
        type(office_window_t), intent(inout) :: w
        character(*), intent(in) :: path
        type(status_t) :: st
        if (.not. kind_handles(path)) then
            w%message = "fortoffice opens Word documents (.docx): " // path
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
    end subroutine window_open_doc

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
            call docx_save(d%doc, recovery_path(d%path), st)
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
        else
            call text("Open a Word document with Open or " // mod_key() // &
                "+O, or start fortoffice FILE.docx.")
        end if
    end subroutine window_frame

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
                if (menu_item("&New", shortcut="mod+n", icon="document")) then
                    if (present(want_new)) want_new = .true.
                end if
                if (menu_item("&Open...", shortcut="mod+o", icon="folder")) &
                    call file_dialog_open(w%chooser, "Open document", extensions=".docx")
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
                if (menu_item("&Find", shortcut="mod+f", icon="search")) call ui_focus("find")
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
        call get_environment_variable("TMPDIR", dir, n)
        if (n == 0) dir = "/tmp"
        write (dir, '(a,a,i0,a)') trim(dir), "/fortoffice-print-", getpid(), ".pdf"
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
        character(len=12), parameter :: STYLES(4) = [character(len=12) :: "Normal", "Heading 1", &
            "Heading 2", "Heading 3"]
        call row_begin(id="toolbar", wrap=.true.)
        if (button("open", "", icon="folder", tooltip="Open (" // shortcut_text("mod+o") // ")")) &
            call file_dialog_open(w%chooser, "Open document", extensions=".docx")
        if (allocated(w%doc)) then
            cmds = w%doc%commands()
            do t = 1, size(TOOLS)
                if (TOOLS(t) == "|") cycle
                do k = 1, size(cmds)
                    if (trim(cmds(k)%id) /= trim(TOOLS(t))) cycle
                    if (button(trim(cmds(k)%id), "", icon=tool_icon(cmds(k)%id), tooltip=tip(cmds(k)), &
                        enabled=cmds(k)%enabled, pressed=cmds(k)%checked)) call run_command(w, trim(cmds(k)%id), st)
                end do
                if (trim(TOOLS(t)) == "edit.paste") then
                    style = current_style(cmds)
                    if (dropdown("style", STYLES, style, width=110.0)) call run_command(w, &
                        trim(style_command(style)), st)
                    call font_pickers(w)
                end if
            end do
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

    subroutine font_pickers(w)
        !! The family and size of the text where the selection starts, chosen
        !! from lists, and menus of text colours and highlights.
        type(office_window_t), intent(inout) :: w
        character(len=24), parameter :: FAMILIES(12) = [character(len=24) :: "Aptos", "Calibri", "Cambria", &
            "Arial", "Times New Roman", "Georgia", "Verdana", "Segoe UI", "Courier New", "Consolas", &
            "Garamond", "Liberation Sans"]
        character(len=4), parameter :: SIZES(16) = [character(len=4) :: "8", "9", "10", "10.5", "11", "12", &
            "14", "16", "18", "20", "22", "24", "28", "36", "48", "72"]
        character(len=16), parameter :: COLOURS(8) = [character(len=16) :: "Automatic", "Black", "Dark red", &
            "Red", "Orange", "Green", "Blue", "Purple"]
        character(len=6), parameter :: HEXES(8) = [character(len=6) :: "auto", "000000", "C00000", "FF0000", &
            "FFC000", "00B050", "0070C0", "7030A0"]
        character(len=16), parameter :: MARKS(6) = [character(len=16) :: "No highlight", "Yellow", "Green", &
            "Cyan", "Magenta", "Light grey"]
        character(len=12), parameter :: MARK_NAMES(6) = [character(len=12) :: "none", "yellow", "green", "cyan", &
            "magenta", "lightGray"]
        type(rprops_t) :: rp
        type(status_t) :: st
        character(len=24), allocatable :: fams(:)
        character(len=:), allocatable :: fam
        character(len=8) :: buf
        integer :: k, f, z, pick
        select type (d => w%doc)
        type is (docx_kind_t)
            rp = docx_kind_rp(d)
            fam = docx_font(d%doc, rp)
            ! the list with the text's own family where it is not in it
            f = findloc(FAMILIES, fam, 1)
            if (f == 0 .and. len_trim(fam) > 0) then
                fams = [character(len=24) :: fam, FAMILIES]
                f = 1
            else
                fams = FAMILIES
            end if
            if (dropdown("font", fams, f, width=130.0)) call run_command(w, "format.font:" // trim(fams(f)), st)
            z = 0
            do k = 1, size(SIZES)
                write (buf, '(f0.1)') real(merge(rp%size, 22, rp%size > 0)) / 2.0
                if (buf(len_trim(buf) - 1:len_trim(buf)) == ".0") buf = buf(1:len_trim(buf) - 2)
                if (trim(SIZES(k)) == trim(buf)) z = k
            end do
            if (dropdown("size", SIZES, z, width=56.0)) call run_command(w, "format.size:" // &
                half_points(SIZES(z)), st)
            pick = menu("colour", "A", COLOURS, icon="pen")
            if (pick > 0) call run_command(w, "format.color:" // trim(HEXES(pick)), st)
            pick = menu("highlight", "", MARKS, icon="eraser")
            if (pick > 0) call run_command(w, "format.highlight:" // trim(MARK_NAMES(pick)), st)
        end select
    contains
        function half_points(pt) result(s)
            character(*), intent(in) :: pt
            character(len=:), allocatable :: s
            real :: v
            integer :: ios
            read (pt, *, iostat=ios) v
            if (ios /= 0) v = 11.0
            s = itoa(nint(2.0 * v))
        end function half_points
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
            write (line, '(a, i0, a, i0, a, i0, a, i0, a)') "Page ", d%pv%page, " of ", d%pv%count, "    ", &
                d%words, " words    ", nint(100.0 * d%pv%zoom * 72.0 / 96.0), " %"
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

    function style_command(k) result(id)
        integer, intent(in) :: k
        character(len=:), allocatable :: id
        select case (k)
        case (2)
            id = "format.style.heading1"
        case (3)
            id = "format.style.heading2"
        case (4)
            id = "format.style.heading3"
        case default
            id = "format.style.normal"
        end select
    end function style_command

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
        case ("file.save"); icon = "save"
        case ("edit.undo"); icon = "undo"
        case ("edit.redo"); icon = "redo"
        case ("edit.cut"); icon = "cut"
        case ("edit.copy"); icon = "copy"
        case ("edit.paste"); icon = "paste"
        case ("format.bold"); icon = "bold"
        case ("format.italic"); icon = "italic"
        case ("format.underline"); icon = "underline"
        case ("format.align_left"); icon = "align-left"
        case ("format.align_center"); icon = "align-center"
        case ("format.align_right"); icon = "align-right"
        case ("format.justify"); icon = "align-justify"
        case ("format.indent"); icon = "indent"
        case ("format.outdent"); icon = "outdent"
        case ("insert.picture"); icon = "image"
        case ("insert.table"); icon = "table"
        case ("format.bullets"); icon = "list-bullet"
        case ("format.numbering"); icon = "list-number"
        case ("view.zoom_in"); icon = "zoom-in"
        case ("view.zoom_out"); icon = "zoom-out"
        case default; icon = "more"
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


end module office_app
