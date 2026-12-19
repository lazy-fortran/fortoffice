program fortoffice
    !! fortoffice [FILE.docx ...]                  documents in windows
    !! fortoffice docx read|outline|info|layout FILE [--json]
    !! fortoffice docx find FILE TEXT [--json]
    !! fortoffice docx render FILE DIR [DPI] [A-B]   pages as DIR/page-K.png
    !! fortoffice docx pdf FILE [-o] [OUT.pdf] [--builds]  pages as PDF (default FILE.pdf),
    !!                                                a slide of builds as a page per click
    !! fortoffice mcp                              MCP server over stdio
    !! fortoffice notices                          licences of compiled-in hyphenation patterns
    !! fortoffice --install                        list fortoffice under Open With
    use fortstd, only: status_t
    use office_app, only: office_run
    use office_cli, only: docx_command
    use office_measure, only: ui_measurer_t
    use office_hyphen_data, only: embedded_notices
    use office_mcp, only: office_mcp_serve, office_tool_cli
    use office_render, only: render_pages
    use fortui, only: ui_instance_claim, ui_install_desktop_entry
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
        else if (index(args(used + 1), "-psn_") == 1) then
            ! Ignore macOS LaunchServices process serial number flag.
            cycle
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
        case ("tool")
            ! forty's way in: fortoffice tool --list | tool NAME ARGS-FILE
            if (used < 2) call usage(2)
            if (used >= 3) then
                call office_tool_cli(trim(args(2)), trim(args(3)))
            else
                call office_tool_cli(trim(args(2)), "")
            end if
            stop
        case ("--version")
            print '(a)', "fortoffice 0.1.0"
            stop
        case ("notices")
            out = embedded_notices()
            if (len(out) == 0) out = "no hyphenation patterns compiled in"
            write (*, '(a)') out
            stop
        case ("--install")
            if (ui_install_desktop_entry("fortoffice", "fortoffice", "Word documents", &
                "application/vnd.openxmlformats-officedocument.wordprocessingml.document;" // &
                "application/vnd.openxmlformats-officedocument.wordprocessingml.template", &
                "docx;dotx", "Office;WordProcessor")) then
                print '(a)', "fortoffice is listed under Open With for Word documents"
                stop
            end if
            error stop "fortoffice: could not list itself under Open With"
        case ("docx")
            if (used < 3) call usage(2)
            verb = trim(args(2))
            path = trim(args(3))
            extra = ""
            if (used >= 4) extra = trim(args(4))
            if (verb == "render") call render(path, extra, used)
            if (verb == "pdf") call pdf(path, used)
            call docx_command(verb, path, extra, json, m, out, st)
            if (.not. st%ok()) then
                write (0, '(a)') "fortoffice: " // st%message
                error stop 1
            end if
            write (*, '(a)', advance='no') out
            stop
        end select
    end if
    ! a running fortoffice on this display opens the documents in its windows
    if (.not. ui_instance_claim("fortoffice", args(1:used))) stop
    call office_run(args(1:used), stat)
    if (stat /= 0) error stop "fortoffice could not start its window"

contains

    subroutine render(path, dir, used)
        character(*), intent(in) :: path, dir
        integer, intent(in) :: used
        real :: dpi
        integer :: pages, ios, a, b
        if (len(dir) == 0) call usage(2)
        dpi = 96.0
        if (used >= 5) then
            read (args(5), *, iostat=ios) dpi
            if (ios /= 0 .or. dpi <= 0.0) call usage(2)
        end if
        if (used >= 6) then
            ! a range of pages, as 2-4
            read (args(6)(1:max(1, index(args(6), "-") - 1)), *, iostat=ios) a
            read (args(6)(index(args(6), "-") + 1:), *, iostat=ios) b
            if (ios /= 0 .or. a < 1 .or. b < a) call usage(2)
            call render_pages(path, dir, dpi, pages, st, a, b)
        else
            call render_pages(path, dir, dpi, pages, st)
        end if
        if (.not. st%ok()) then
            write (0, '(a)') "fortoffice: " // st%message
            error stop 1
        end if
        print '(i0, a)', pages, " pages"
        stop
    end subroutine render

    subroutine pdf(path, used)
        !! Any file the window opens (Word, PowerPoint, Excel, OpenDocument),
        !! laid out as the window lays it out.
        use office_docx, only: docx_kind_t
        use office_layout, only: layout_builds
        use office_pdf, only: export_pdf
        character(*), intent(in) :: path
        integer, intent(in) :: used
        character(len=:), allocatable :: out
        type(docx_kind_t) :: doc
        integer :: k
        logical :: builds
        out = pdf_name(path)
        builds = .false.
        do k = 4, used
            if (trim(args(k)) == "--builds") then
                builds = .true.
            else if (trim(args(k)) /= "-o") then
                out = trim(args(k))
            end if
        end do
        call doc%open(path, st)
        if (st%ok()) then
            ! a slide of builds as one page per click
            if (builds) doc%lay = layout_builds(doc%lay)
            call export_pdf(doc%doc, doc%lay, out, st)
        end if
        if (.not. st%ok()) then
            write (0, '(a)') "fortoffice: " // st%message
            error stop 1
        end if
        print '(i0, a)', size(doc%lay%pages), " pages to " // out
        stop
    end subroutine pdf

    function pdf_name(path) result(out)
        !! FILE.docx as FILE.pdf.
        character(*), intent(in) :: path
        character(len=:), allocatable :: out
        integer :: dot
        dot = index(path, ".", back=.true.)
        if (dot > index(path, "/", back=.true.)) then
            out = path(1:dot) // "pdf"
        else
            out = path // ".pdf"
        end if
    end function pdf_name

    subroutine usage(code)
        integer, intent(in) :: code
        write (merge(6, 0, code == 0), '(a)') &
            "usage: fortoffice [FILE.docx ...]" // achar(10) // &
            "       fortoffice docx read|outline|info|layout FILE [--json]" // achar(10) // &
            "       fortoffice docx find FILE TEXT [--json]" // achar(10) // &
            "       fortoffice docx render FILE DIR [DPI] [FIRST-LAST]" // achar(10) // &
            "       fortoffice docx pdf FILE [-o OUT.pdf] [--builds]" // achar(10) // &
            "       fortoffice mcp" // achar(10) // &
            "       fortoffice notices"
        if (code /= 0) error stop 2
        stop
    end subroutine usage

end program fortoffice
