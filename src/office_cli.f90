module office_cli
    !! `fortoffice docx VERB FILE [ARG] [--json]`: the reader's operations
    !! without a window, with helpy's verbs and, for `read`, its output.
    use fortstd, only: builder_t, status_t, utf8_find_fold
    use office_blank, only: open_docx_file
    use fortooxml, only: docx_t, docx_open_file, docx_para_text, docx_body_paras, &
        BLOCK_TABLE, RUN_IMAGE
    use office_layout, only: layout_t, layout_document, measurer_t
    implicit none
    private

    public :: docx_command, json_string

contains

    subroutine docx_command(verb, path, arg, json, m, out, st)
        !! The output of one verb: read, outline, find, info, layout, items.
        character(*), intent(in) :: verb, path, arg
        logical, intent(in) :: json
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable, intent(out) :: out
        type(status_t), intent(out) :: st
        type(docx_t) :: d
        call open_docx_file(path, d, st)
        if (.not. st%ok()) then
            out = ""
            return
        end if
        select case (verb)
        case ("read")
            out = read_text(d, path, json)
        case ("outline")
            out = outline(d, json)
        case ("find")
            out = find(d, arg, json)
        case ("info")
            out = info(d, path, json, m)
        case ("layout")
            out = layout_report(d, m)
        case ("items")
            out = item_report(d, m)
        case default
            out = ""
            st%code = 5
            st%message = "unknown verb " // verb // " (read, outline, find, info, layout, items)"
        end select
    end subroutine docx_command

    function layout_report(d, m) result(out)
        !! Where each paragraph of the main document lies, in document order
        !! with table cells, one line per paragraph: index, first page,
        !! baseline of its first line in points from the page top, number of
        !! lines, last page, the number of ASCII letters and digits, which
        !! matches paragraphs to another renderer's, the top of its first line
        !! and its index among all paragraphs (as layout items give it).
        !! Paragraphs without text give page 0. A last line gives the number
        !! of pages.
        use office_layout, only: ITEM_TEXT
        type(docx_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable :: out
        type(layout_t) :: lay
        type(builder_t) :: b
        integer, allocatable :: first_page(:), last_page(:), lines(:)
        real, allocatable :: first_y(:), top(:)
        integer :: i, p, n, k
        character(len=32) :: y, t
        call layout_document(d, m, lay)
        n = d%n_paras
        allocate (first_page(n), last_page(n), lines(n), first_y(n), top(n))
        top = -1.0
        first_page = 0
        last_page = 0
        lines = 0
        first_y = 0.0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind /= ITEM_TEXT .or. it%para < 1 .or. it%run == 0) cycle
                p = it%para
                if (first_page(p) == 0 .or. it%page < first_page(p) .or. &
                    (it%page == first_page(p) .and. it%y < first_y(p))) then
                    first_page(p) = it%page
                    first_y(p) = it%y
                end if
                last_page(p) = max(last_page(p), it%page)
            end associate
        end do
        do i = 1, lay%n_lines
            p = lay%line_para(i)
            if (p < 1 .or. p > n) cycle
            lines(p) = lines(p) + 1
            if (top(p) < 0.0) top(p) = lay%line_top(i)
        end do
        k = 0
        do p = 1, n
            if (d%paras(p)%part /= 1 .or. d%paras(p)%in_box) cycle
            k = k + 1
            write (y, '(f0.2)') first_y(p)
            write (t, '(f0.2)') top(p)
            call b%add(itoa(k) // achar(9) // itoa(first_page(p)) // achar(9) // trim(y) // &
                achar(9) // itoa(lines(p)) // achar(9) // itoa(last_page(p)) // achar(9) // &
                itoa(alnum(docx_para_text(d, p))) // achar(9) // trim(t) // achar(9) // itoa(p) // achar(10))
        end do
        call b%add("pages" // achar(9) // itoa(size(lay%pages)) // achar(10))
        out = b%str()
    end function layout_report

    function item_report(d, m) result(out)
        !! The layout's items, one per line: kind (text, rect, image), page,
        !! x, y, w, h and size in points, paragraph, run, family and text.
        use office_layout, only: ITEM_TEXT, ITEM_RECT
        type(docx_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable :: out
        type(layout_t) :: lay
        type(builder_t) :: b
        character(len=96) :: nums
        integer :: i
        call layout_document(d, m, lay)
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                write (nums, '(i0, 4(1x, f0.2), 1x, f0.1, 2(1x, i0))') it%page, it%x, it%y, it%w, it%h, &
                    it%size, it%para, it%run
                if (it%kind == ITEM_TEXT) then
                    call b%add("text " // trim(nums) // " " // trim(it%family) // " |" // it%text // "|" // achar(10))
                else if (it%kind == ITEM_RECT) then
                    call b%add("rect " // trim(nums) // achar(10))
                else
                    call b%add("image " // trim(nums) // achar(10))
                end if
            end associate
        end do
        out = b%str()
    end function item_report

    pure integer function alnum(s) result(c)
        character(*), intent(in) :: s
        integer :: i
        c = 0
        do i = 1, len(s)
            select case (s(i:i))
            case ('A':'Z', 'a':'z', '0':'9')
                c = c + 1
            end select
        end do
    end function alnum

    function read_text(d, path, json) result(out)
        !! Body paragraphs: one per line, or helpy's JSON with id, index, style, text.
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: path
        logical, intent(in) :: json
        character(len=:), allocatable :: out
        type(builder_t) :: b
        integer, allocatable :: paras(:)
        integer :: k
        paras = docx_body_paras(d)
        if (json) then
            call b%add('{' // nl(2) // '"file": ' // json_string(path) // ',' // nl(2) // &
                '"paragraphs": [')
            do k = 1, size(paras)
                if (k > 1) call b%add(',')
                call b%add(nl(4) // '{' // nl(6) // '"id": "p' // itoa(k - 1) // '",' // nl(6) // &
                    '"index": ' // itoa(k - 1) // ',')
                if (len_trim(d%paras(paras(k))%pp%style) > 0) call b%add(nl(6) // '"style": ' // &
                    json_string(trim(d%paras(paras(k))%pp%style)) // ',')
                call b%add(nl(6) // '"text": ' // json_string(docx_para_text(d, paras(k))) // nl(4) // '}')
            end do
            call b%add(nl(2) // ']' // achar(10) // '}' // achar(10))
        else
            do k = 1, size(paras)
                call b%add(docx_para_text(d, paras(k)) // achar(10))
            end do
        end if
        out = b%str()
    end function read_text

    function outline(d, json) result(out)
        !! Headings with their outline level.
        type(docx_t), intent(in) :: d
        logical, intent(in) :: json
        character(len=:), allocatable :: out
        type(builder_t) :: b
        integer :: k, n
        n = 0
        if (json) call b%add('[')
        do k = 1, d%n_paras
            if (d%paras(k)%level < 0 .or. d%paras(k)%part /= 1) cycle
            n = n + 1
            if (json) then
                if (n > 1) call b%add(',')
                call b%add(nl(2) // '{"level": ' // itoa(d%paras(k)%level + 1) // ', "text": ' // &
                    json_string(docx_para_text(d, k)) // '}')
            else
                call b%add(repeat("  ", d%paras(k)%level) // docx_para_text(d, k) // achar(10))
            end if
        end do
        if (json) call b%add(achar(10) // ']' // achar(10))
        out = b%str()
    end function outline

    function find(d, query, json) result(out)
        !! Paragraphs that contain `query`, ignoring case.
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: query
        logical, intent(in) :: json
        character(len=:), allocatable :: out, t
        type(builder_t) :: b
        integer :: k, n
        n = 0
        if (json) call b%add('[')
        do k = 1, d%n_paras
            if (d%paras(k)%part /= 1) cycle
            t = docx_para_text(d, k)
            if (utf8_find_fold(t, query) == 0) cycle
            n = n + 1
            if (json) then
                if (n > 1) call b%add(',')
                call b%add(nl(2) // '{"paragraph": ' // itoa(k) // ', "text": ' // json_string(t) // '}')
            else
                call b%add(itoa(k) // ": " // t // achar(10))
            end if
        end do
        if (json) call b%add(achar(10) // ']' // achar(10))
        out = b%str()
    end function find

    function info(d, path, json, m) result(out)
        !! Counts, page size and the number of laid-out pages.
        type(docx_t), intent(in) :: d
        character(*), intent(in) :: path
        logical, intent(in) :: json
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable :: out
        type(layout_t) :: lay
        integer :: k, tables, images
        tables = 0
        do k = 1, d%n_blocks
            if (d%blocks(k)%kind == BLOCK_TABLE) tables = tables + 1
        end do
        images = count(d%runs(1:d%n_runs)%kind == RUN_IMAGE)
        call layout_document(d, m, lay)
        if (json) then
            out = '{"file": ' // json_string(path) // ', "pages": ' // itoa(size(lay%pages)) // &
                ', "paragraphs": ' // itoa(size(docx_body_paras(d))) // ', "tables": ' // itoa(tables) // &
                ', "images": ' // itoa(images) // ', "sections": ' // itoa(size(d%sections)) // '}' // &
                achar(10)
        else
            out = "Path: " // path // achar(10) // "Pages: " // itoa(size(lay%pages)) // achar(10) // &
                "Paragraphs: " // itoa(size(docx_body_paras(d))) // achar(10) // "Tables: " // &
                itoa(tables) // achar(10) // "Images: " // itoa(images) // achar(10) // &
                "Sections: " // itoa(size(d%sections)) // achar(10)
        end if
    end function info

    function json_string(s) result(t)
        !! A JSON string literal; control characters escaped, UTF-8 kept.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        type(builder_t) :: b
        character(len=6) :: u
        integer :: k, c
        call b%add('"')
        do k = 1, len(s)
            c = iachar(s(k:k))
            select case (c)
            case (34)
                call b%add('\"')
            case (92)
                call b%add('\\')
            case (10)
                call b%add('\n')
            case (9)
                call b%add('\t')
            case (13)
                call b%add('\r')
            case (0:8, 11:12, 14:31)
                write (u, '(a, z4.4)') '\u', c
                call b%add(u)
            case default
                call b%add(s(k:k))
            end select
        end do
        call b%add('"')
        t = b%str()
    end function json_string

    function nl(indent) result(s)
        integer, intent(in) :: indent
        character(len=:), allocatable :: s
        s = achar(10) // repeat(" ", indent)
    end function nl

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

end module office_cli
