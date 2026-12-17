module office_html
    !! Formatted text between fortoffice and other programs through the
    !! clipboard's HTML: what a copy of a selection gives (paragraphs,
    !! headings, bold, italic, underline, strikethrough, size, colour, font),
    !! and the pieces of text with their emphasis that a paste takes from
    !! the HTML of browsers, Word, LibreOffice and Google Docs.
    implicit none
    private

    public :: html_piece_t, html_pieces, html_escape, HTML_BOLD, HTML_ITALIC, HTML_UNDERLINE, &
        HTML_STRIKE

    integer, parameter :: HTML_BOLD = 1, HTML_ITALIC = 2, HTML_UNDERLINE = 4, HTML_STRIKE = 8

    type :: html_piece_t
        !! Text in one emphasis (HTML_* bits); `para` true for a paragraph end
        !! instead of text.
        character(len=:), allocatable :: text
        integer :: marks = 0
        logical :: para = .false.
    end type html_piece_t

    integer, parameter :: MAX_DEPTH = 64

contains

    subroutine html_pieces(html, pieces, n)
        !! The text of `html` as it reads, in pieces of one emphasis, with the
        !! ends of its paragraphs, headings, list items, rows and line breaks.
        !! Spaces collapse as a browser collapses them; styles, scripts and
        !! the head are left out.
        character(*), intent(in) :: html
        type(html_piece_t), allocatable, intent(out) :: pieces(:)
        integer, intent(out) :: n
        integer :: k, e, depth, marks_at(0:MAX_DEPTH), skip_depth
        character(len=:), allocatable :: tag, name, run
        logical :: closing, space_pending, line_start
        allocate (pieces(64))
        n = 0
        depth = 0
        marks_at = 0
        skip_depth = 0
        run = ""
        space_pending = .false.
        line_start = .true.
        k = 1
        ! only the fragment Word, Chromium and LibreOffice mark, where marked
        e = index(html, "<!--StartFragment-->")
        if (e > 0) k = e + 20
        do while (k <= len(html))
            if (html(k:k) == "<") then
                if (k + 3 <= len(html)) then
                    if (html(k:k + 3) == "<!--") then
                        if (index(html(k:), "<!--EndFragment-->") == 1) exit
                        e = index(html(k + 4:), "-->")
                        if (e == 0) exit
                        k = k + 4 + e + 2
                        cycle
                    end if
                end if
                e = index(html(k:), ">")
                if (e == 0) exit
                tag = html(k + 1:k + e - 2)
                k = k + e
                closing = .false.
                if (len(tag) > 0) closing = tag(1:1) == "/"
                if (closing) tag = tag(2:)
                name = lower(tag_name(tag))
                select case (name)
                case ("style", "script", "head", "title")
                    if (closing) then
                        skip_depth = max(0, skip_depth - 1)
                    else
                        skip_depth = skip_depth + 1
                    end if
                    cycle
                end select
                if (skip_depth > 0) cycle
                select case (name)
                case ("br")
                    call flush()
                    call add_para()
                case ("p", "div", "h1", "h2", "h3", "h4", "h5", "h6", "li", "tr", "blockquote", "pre")
                    call flush()
                    if (.not. line_start) call add_para()
                case ("td", "th")
                    if (closing) then
                        run = run // achar(9)
                        space_pending = .false.
                    end if
                case default
                    if (is_inline(name)) then
                        call flush()
                        if (closing) then
                            depth = max(0, depth - 1)
                        else if (.not. self_closing(tag)) then
                            depth = min(MAX_DEPTH, depth + 1)
                            marks_at(depth) = ior(marks_at(depth - 1), marks_of(name, tag))
                        end if
                    end if
                end select
            else
                if (skip_depth > 0) then
                    k = k + 1
                    cycle
                end if
                if (html(k:k) == " " .or. html(k:k) == achar(9) .or. html(k:k) == achar(10) .or. &
                    html(k:k) == achar(13)) then
                    if (.not. line_start .or. len(run) > 0) space_pending = .true.
                    k = k + 1
                    cycle
                end if
                if (space_pending .and. (len(run) > 0 .or. .not. line_start)) run = run // " "
                space_pending = .false.
                if (html(k:k) == "&") then
                    e = index(html(k:min(len(html), k + 10)), ";")
                    if (e > 0) then
                        run = run // entity(html(k + 1:k + e - 2))
                        k = k + e
                        line_start = .false.
                        cycle
                    end if
                end if
                run = run // html(k:k)
                line_start = .false.
                k = k + 1
            end if
        end do
        call flush()
        ! no paragraph end after the last text
        do while (n > 0)
            if (.not. pieces(n)%para) exit
            n = n - 1
        end do
    contains
        subroutine flush()
            if (len(run) == 0) return
            call push(html_piece_t(text=run, marks=marks_at(depth)))
            run = ""
        end subroutine flush
        subroutine add_para()
            call push(html_piece_t(text="", para=.true.))
            line_start = .true.
            space_pending = .false.
        end subroutine add_para
        subroutine push(p)
            type(html_piece_t), intent(in) :: p
            type(html_piece_t), allocatable :: more(:)
            if (n == size(pieces)) then
                allocate (more(2 * n))
                more(1:n) = pieces(1:n)
                call move_alloc(more, pieces)
            end if
            n = n + 1
            pieces(n) = p
        end subroutine push
    end subroutine html_pieces

    function tag_name(tag) result(name)
        character(*), intent(in) :: tag
        character(len=:), allocatable :: name
        integer :: k
        k = scan(tag, " /" // achar(9) // achar(10))
        if (k == 0) then
            name = tag
        else
            name = tag(1:k - 1)
        end if
    end function tag_name

    logical function self_closing(tag)
        character(*), intent(in) :: tag
        self_closing = .false.
        if (len(tag) > 0) self_closing = tag(len(tag):len(tag)) == "/"
    end function self_closing

    logical function is_inline(name)
        character(*), intent(in) :: name
        select case (name)
        case ("b", "strong", "i", "em", "u", "ins", "s", "strike", "del", "span", "font", "a", &
            "sub", "sup", "code", "small", "big", "mark", "cite", "var")
            is_inline = .true.
        case default
            is_inline = .false.
        end select
    end function is_inline

    integer function marks_of(name, tag) result(m)
        !! The emphasis a tag adds, from its name or its style attribute.
        character(*), intent(in) :: name, tag
        character(len=:), allocatable :: style
        m = 0
        select case (name)
        case ("b", "strong")
            m = HTML_BOLD
        case ("i", "em", "cite", "var")
            m = HTML_ITALIC
        case ("u", "ins")
            m = HTML_UNDERLINE
        case ("s", "strike", "del")
            m = HTML_STRIKE
        end select
        style = lower(tag)
        if (index(style, "font-weight:bold") > 0 .or. index(style, "font-weight: bold") > 0 .or. &
            index(style, "font-weight:700") > 0 .or. index(style, "font-weight: 700") > 0 .or. &
            index(style, "font-weight:600") > 0 .or. index(style, "font-weight: 600") > 0) &
            m = ior(m, HTML_BOLD)
        if (index(style, "font-style:italic") > 0 .or. index(style, "font-style: italic") > 0) &
            m = ior(m, HTML_ITALIC)
        if (index(style, "underline") > 0) m = ior(m, HTML_UNDERLINE)
        if (index(style, "line-through") > 0) m = ior(m, HTML_STRIKE)
    end function marks_of

    function entity(name) result(s)
        !! The character of an entity between & and ;.
        character(*), intent(in) :: name
        character(len=:), allocatable :: s
        integer :: code, ios
        select case (name)
        case ("amp")
            s = "&"
        case ("lt")
            s = "<"
        case ("gt")
            s = ">"
        case ("quot")
            s = '"'
        case ("apos")
            s = "'"
        case ("nbsp")
            s = achar(194) // achar(160)
        case default
            code = -1
            if (len(name) > 1) then
                if (name(1:1) == "#") then
                    if (name(2:2) == "x" .or. name(2:2) == "X") then
                        read (name(3:), '(z8)', iostat=ios) code
                    else
                        read (name(2:), *, iostat=ios) code
                    end if
                    if (ios /= 0) code = -1
                end if
            end if
            if (code > 0) then
                s = utf8(code)
            else
                s = "&" // name // ";"
            end if
        end select
    end function entity

    function utf8(u) result(s)
        integer, intent(in) :: u
        character(len=:), allocatable :: s
        if (u < 128) then
            s = achar(u)
        else if (u < 2048) then
            s = achar(192 + u / 64) // achar(128 + mod(u, 64))
        else if (u < 65536) then
            s = achar(224 + u / 4096) // achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        else
            s = achar(240 + u / 262144) // achar(128 + mod(u / 4096, 64)) // &
                achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        end if
    end function utf8

    function html_escape(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: k
        t = ""
        do k = 1, len(s)
            select case (s(k:k))
            case ("&")
                t = t // "&amp;"
            case ("<")
                t = t // "&lt;"
            case (">")
                t = t // "&gt;"
            case ('"')
                t = t // "&quot;"
            case default
                t = t // s(k:k)
            end select
        end do
    end function html_escape

    pure function lower(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i, c
        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 65 .and. c <= 90) t(i:i) = achar(c + 32)
        end do
    end function lower

end module office_html
