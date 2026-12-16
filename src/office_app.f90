module office_app
    !! The `fortoffice` window: a toolbar, the document's pages and a status
    !! line. Commands come from the document's kind; the toolbar and the
    !! shortcuts bind them. Supports one window per open document in a single
    !! process (macOS native document-window paradigm) as well as single-window
    !! offscreen tests via app_setup/app_open/app_frame.
    use fortstd, only: status_t
    use forthost, only: kind_t, command_t, kind_open, kind_register, kind_handles
    use fortui
    use fortui_backends, only: ui_window_open
    use fortui_files, only: file_name
    use office_docx, only: make_docx_kind, docx_kind_t
    implicit none
    private

    type, public :: office_window_t
        type(ui_window_t) :: ui
        class(kind_t), allocatable :: doc
        type(file_dialog_t) :: chooser
        character(len=:), allocatable :: message, title, find_text
    end type office_window_t

    type(office_window_t), save :: default_win
    logical, save :: kinds_ready = .false.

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
    end subroutine window_open_doc

    subroutine find_field(w)
        !! Ctrl+F puts the caret into the search field; Enter selects the next match.
        type(office_window_t), intent(inout) :: w
        logical :: submitted
        if (.not. allocated(w%find_text)) w%find_text = ""
        if (ui_shortcut("mod+f", label="Find")) call ui_focus("find")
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
        type(command_t), allocatable :: cmds(:)
        type(status_t) :: st
        integer :: k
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
        if (ui_shortcut("mod+w", label="Close")) call ui_request_quit()
        if (present(want_new)) then
            if (ui_shortcut("mod+n", label="New Window")) want_new = .true.
        end if
        call row_begin(id="toolbar", wrap=.true.)
        if (button("open", "Open", icon="document", tooltip="Open a document (" // mod_key() // "+O)") .or. &
            ui_shortcut("mod+o", label="Open")) &
            call file_dialog_open(w%chooser, "Open document", extensions=".docx")
        if (allocated(w%doc)) then
            cmds = w%doc%commands()
            do k = 1, size(cmds)
                if (toolbar_button(cmds(k)) .or. ui_shortcut(trim(cmds(k)%shortcut))) then
                    if (cmds(k)%enabled) call w%doc%run(trim(cmds(k)%id), st)
                end if
            end do
            call text(page_label(w))
            call find_field(w)
        end if
        call row_end()
        if (len(w%message) > 0) call text(w%message, tone=UI_TONE_NEGATIVE)
        if (allocated(w%doc)) then
            call w%doc%view("pages")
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
                        end if
                    end if
                end if
                if (ui_window_should_close(wins(i)%w%ui)) then
                    call ui_window_use(wins(i)%w%ui)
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

    pure function mod_key() result(s)
        character(len=:), allocatable :: s
#ifdef __APPLE__
        s = "Cmd"
#else
        s = "Ctrl"
#endif
    end function mod_key

    logical function toolbar_button(c) result(pressed)
        !! A command as a toolbar button with an icon where FortUI has one.
        type(command_t), intent(in) :: c
        character(len=:), allocatable :: icon
        select case (trim(c%id))
        case ("view.zoom_in")
            icon = "add"
        case ("view.zoom_out")
            icon = "remove"
        case ("view.fit_width")
            icon = "arrow-right"
        case ("go.previous_page")
            icon = "chevron-up"
        case ("go.next_page")
            icon = "chevron-down"
        case default
            icon = ""
        end select
        if (len(icon) > 0) then
            pressed = button(trim(c%id), "", icon=icon, tooltip=trim(c%label), enabled=c%enabled, &
                pressed=c%checked)
        else
            pressed = button(trim(c%id), trim(c%label), enabled=c%enabled)
        end if
    end function toolbar_button

    function page_label(w) result(s)
        !! "Page k of n" of the shown document.
        use office_docx, only: docx_kind_t
        type(office_window_t), intent(in) :: w
        character(len=:), allocatable :: s
        character(len=48) :: buf
        s = ""
        select type (d => w%doc)
        type is (docx_kind_t)
            write (buf, '(a, i0, a, i0)') "Page ", d%pv%page, " of ", d%pv%count
            s = trim(buf)
        end select
    end function page_label

end module office_app
