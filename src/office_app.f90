module office_app
    !! The `fortoffice` window: a toolbar, the document's pages and a status
    !! line. Commands come from the document's kind; the toolbar and the
    !! shortcuts bind them.
    use fortstd, only: status_t
    use forthost, only: kind_t, command_t, kind_open, kind_register, kind_handles
    use fortui
    use fortui_files, only: file_name
    use office_docx, only: make_docx_kind
    implicit none
    private

    class(kind_t), allocatable, save :: doc
    type(file_dialog_t), save :: chooser
    character(len=:), allocatable, save :: message, title

    public :: app_setup, app_open, app_frame

contains

    subroutine app_setup()
        call kind_register("docx", make_docx_kind)
        message = ""
        title = "fortoffice"
    end subroutine app_setup

    subroutine app_open(path)
        character(*), intent(in) :: path
        type(status_t) :: st
        if (.not. kind_handles(path)) then
            message = "fortoffice opens Word documents (.docx): " // path
            return
        end if
        call kind_open(path, doc, st)
        if (.not. st%ok()) then
            message = st%message
            if (allocated(doc)) deallocate (doc)
            return
        end if
        message = ""
        title = file_name(path) // " - fortoffice"
        call ui_set_title(title)
    end subroutine app_open

    subroutine app_frame()
        type(command_t), allocatable :: cmds(:)
        type(status_t) :: st
        integer :: k
        call file_dialog_poll(chooser)
        if (chooser%active) then
            call file_dialog_show(chooser)
            return
        end if
        if (chooser%status == FILE_ACCEPTED) then
            chooser%status = FILE_IDLE
            if (allocated(chooser%path)) call app_open(chooser%path)
        end if
        call row_begin(id="toolbar", wrap=.true.)
        if (button("open", "Open", icon="menu", tooltip="Open a document (Ctrl+O)") .or. &
            ui_shortcut("mod+o", label="Open")) &
            call file_dialog_open(chooser, "Open document", extensions=".docx")
        if (allocated(doc)) then
            cmds = doc%commands()
            do k = 1, size(cmds)
                if (toolbar_button(cmds(k)) .or. ui_shortcut(trim(cmds(k)%shortcut))) then
                    if (cmds(k)%enabled) call doc%run(trim(cmds(k)%id), st)
                end if
            end do
            call text(page_label())
        end if
        call row_end()
        if (len(message) > 0) call text(message, tone=UI_TONE_NEGATIVE)
        if (allocated(doc)) then
            call doc%view("pages")
        else
            call text("Open a Word document with Open or Ctrl+O, or start fortoffice FILE.docx.")
        end if
    end subroutine app_frame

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

    function page_label() result(s)
        !! "Page k of n" of the shown document.
        use office_docx, only: docx_kind_t
        character(len=:), allocatable :: s
        character(len=48) :: buf
        s = ""
        select type (d => doc)
        type is (docx_kind_t)
            write (buf, '(a, i0, a, i0)') "Page ", d%pv%page, " of ", d%pv%count
            s = trim(buf)
        end select
    end function page_label

end module office_app
