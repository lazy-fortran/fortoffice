program fortoffice
    !! fortoffice [FILE.docx]                      the document in a window
    !! fortoffice docx read|outline|info|layout FILE [--json]
    !! fortoffice docx find FILE TEXT [--json]
    !! fortoffice docx render FILE DIR [DPI]         pages as DIR/page-K.png
    !! fortoffice mcp                              MCP server over stdio
    use fortstd, only: status_t
    use fortui, only: ui_run, ui_shutdown
    use fortui_backends, only: ui_init
    use office_app, only: app_setup, app_open, app_frame
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
    use office_mcp, only: office_mcp_serve
    use office_render, only: render_pages
    implicit none
    character(len=:), allocatable :: args(:), out, verb, path, extra
    type(ui_measurer_t) :: m
    type(status_t) :: st
    logical :: json
    integer :: n, k, stat, used

    n = command_argument_count()
    allocate (character(len=4096) :: args(n))
    json = .false.
    used = 0
    do k = 1, n
        call get_command_argument(k, args(used + 1))
        if (trim(args(used + 1)) == "--json") then
            json = .true.
        else
            used = used + 1
        end if
    end do
    if (used >= 1) then
        select case (trim(args(1)))
        case ("-h", "--help")
            call usage(0)
        case ("mcp")
            call office_mcp_serve()
            stop
        case ("--version")
            print '(a)', "fortoffice 0.1.0"
            stop
        case ("docx")
            if (used < 3) call usage(2)
            verb = trim(args(2))
            path = trim(args(3))
            extra = ""
            if (used >= 4) extra = trim(args(4))
            if (verb == "render") call render(path, extra, used)
            call docx_command(verb, path, extra, json, m, out, st)
            if (.not. st%ok()) then
                write (0, '(a)') "fortoffice: " // st%message
                error stop 1
            end if
            write (*, '(a)', advance='no') out
            stop
        end select
    end if
    call app_setup()
    call ui_init("gui", 1100, 900, "fortoffice", stat=stat)
    if (stat /= 0) error stop "fortoffice could not start its window"
    if (used >= 1) call app_open(trim(args(1)))
    call ui_run(app_frame)
    call ui_shutdown()

contains

    subroutine render(path, dir, used)
        character(*), intent(in) :: path, dir
        integer, intent(in) :: used
        real :: dpi
        integer :: pages, ios
        if (len(dir) == 0) call usage(2)
        dpi = 96.0
        if (used >= 5) then
            read (args(5), *, iostat=ios) dpi
            if (ios /= 0 .or. dpi <= 0.0) call usage(2)
        end if
        call render_pages(path, dir, dpi, pages, st)
        if (.not. st%ok()) then
            write (0, '(a)') "fortoffice: " // st%message
            error stop 1
        end if
        print '(i0, a)', pages, " pages"
        stop
    end subroutine render

    subroutine usage(code)
        integer, intent(in) :: code
        write (merge(6, 0, code == 0), '(a)') &
            "usage: fortoffice [FILE.docx]" // achar(10) // &
            "       fortoffice docx read|outline|info|layout FILE [--json]" // achar(10) // &
            "       fortoffice docx find FILE TEXT [--json]" // achar(10) // &
            "       fortoffice docx render FILE DIR [DPI]" // achar(10) // &
            "       fortoffice mcp"
        if (code /= 0) error stop 2
        stop
    end subroutine usage

end program fortoffice
