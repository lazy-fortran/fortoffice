module office_select
    !! Places in laid-out text and selections between them. A place is a text
    !! item of the layout and a byte offset in its text; ordered by item, it
    !! follows the document. Hit testing maps a point on a page to the nearest
    !! place, and a selection gives its text from the document's runs and the
    !! rectangles that show it on a page.
    use fortstd, only: builder_t, utf8_find_fold
    use fortdoc, only: document_t, rprops_t, RUN_TEXT, RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK
    use office_html, only: html_escape
    use office_layout, only: layout_t, measurer_t, ITEM_TEXT
    implicit none
    private

    type, public :: place_t
        integer :: item = 0, byte = 0
    end type place_t

    type, public :: box_t
        real :: x = 0.0, y = 0.0, w = 0.0, h = 0.0
    end type box_t

    public :: selection_html
    public :: hit_place, word_range, paragraph_range, document_range, place_before, &
        selection_text, selection_boxes, selectable, holds_caret, find_next

contains

    logical function selectable(L, i)
        !! Text of the document's runs; list labels and empty items are not.
        type(layout_t), intent(in) :: L
        integer, intent(in) :: i
        selectable = .false.
        if (i < 1 .or. i > L%n_items) return
        selectable = L%items(i)%kind == ITEM_TEXT .and. L%items(i)%run > 0 .and. len(L%items(i)%text) > 0
    end function selectable

    logical function holds_caret(L, i)
        !! Selectable text, or the empty item of a line without text.
        type(layout_t), intent(in) :: L
        integer, intent(in) :: i
        holds_caret = selectable(L, i)
        if (holds_caret .or. i < 1 .or. i > L%n_items) return
        holds_caret = L%items(i)%kind == ITEM_TEXT .and. L%items(i)%run == 0 .and. &
            L%items(i)%para > 0 .and. len(L%items(i)%text) == 0
    end function holds_caret

    logical function place_before(a, b)
        type(place_t), intent(in) :: a, b
        place_before = a%item < b%item .or. (a%item == b%item .and. a%byte < b%byte)
    end function place_before

    type(place_t) function hit_place(L, m, page, x, y) result(at)
        !! The place nearest to (x, y) on `page`: of the lines whose band holds
        !! y (else the nearest lines), the nearest item across, and on it the
        !! nearest character.
        type(layout_t), intent(in) :: L
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: page
        real, intent(in) :: x, y
        integer :: i, best
        real :: d, best_d, dx, best_dx
        best = 0
        best_d = huge(1.0)
        do i = 1, L%n_items
            if (.not. holds_caret(L, i)) cycle
            if (L%items(i)%page /= page) cycle
            best_d = min(best_d, band_distance(L, i, y))
        end do
        ! of the items whose lines are that near, the nearest across: lines
        ! side by side (table cells, text boxes) need not share a baseline
        best_dx = huge(1.0)
        do i = 1, L%n_items
            if (.not. holds_caret(L, i)) cycle
            if (L%items(i)%page /= page) cycle
            d = band_distance(L, i, y)
            if (d > best_d + 0.01) cycle
            dx = max(0.0, L%items(i)%x - x, x - (L%items(i)%x + L%items(i)%w))
            if (dx < best_dx - 0.01) then
                best_dx = dx
                best = i
            end if
        end do
        if (best == 0) return
        at%item = best
        at%byte = byte_at(L, m, best, x - L%items(best)%x)
    end function hit_place

    real function band_distance(L, i, y) result(d)
        !! Distance of y from the line band of item i (0 inside it).
        type(layout_t), intent(in) :: L
        integer, intent(in) :: i
        real, intent(in) :: y
        real :: top, bottom
        top = L%items(i)%y - 0.95 * L%items(i)%size
        bottom = L%items(i)%y + 0.3 * L%items(i)%size
        d = max(0.0, top - y, y - bottom)
    end function band_distance

    integer function byte_at(L, m, i, dx) result(k)
        !! The character boundary of item i nearest to dx from its start.
        type(layout_t), intent(in) :: L
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: i
        real, intent(in) :: dx
        integer :: pos, next
        real :: w, wnext
        k = 0
        if (dx <= 0.0) return
        k = len(L%items(i)%text)
        if (dx >= L%items(i)%w) return
        pos = 0
        w = 0.0
        do while (pos < len(L%items(i)%text))
            next = pos + utf8_length(L%items(i)%text(pos + 1:pos + 1))
            wnext = advance_of(L, m, i, next)
            if (dx < 0.5 * (w + wnext)) then
                k = pos
                return
            end if
            pos = next
            w = wnext
        end do
        k = len(L%items(i)%text)
    end function byte_at

    real function advance_of(L, m, i, bytes) result(w)
        !! Advance of the first `bytes` of item i.
        type(layout_t), intent(in) :: L
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: i, bytes
        w = 0.0
        if (bytes <= 0) return
        associate (it => L%items(i))
            w = m%advance(trim(it%family), it%bold, it%italic, it%size, &
                it%text(1:min(bytes, len(it%text))), it%kern) * it%scale / m%stretch(trim(it%family), it%bold)
        end associate
    end function advance_of

    pure integer function utf8_length(lead) result(n)
        character, intent(in) :: lead
        integer :: c
        c = iachar(lead)
        n = 1
        if (c >= 240) then
            n = 4
        else if (c >= 224) then
            n = 3
        else if (c >= 192) then
            n = 2
        end if
    end function utf8_length

    subroutine word_range(L, at, a, b)
        !! The word (text item) at a place.
        type(layout_t), intent(in) :: L
        type(place_t), intent(in) :: at
        type(place_t), intent(out) :: a, b
        a = place_t(at%item, 0)
        b = place_t(at%item, 0)
        if (at%item > 0) b%byte = len(L%items(at%item)%text)
    end subroutine word_range

    subroutine paragraph_range(L, at, a, b)
        !! All selectable items of the paragraph of a place.
        type(layout_t), intent(in) :: L
        type(place_t), intent(in) :: at
        type(place_t), intent(out) :: a, b
        integer :: i, p
        a = at
        b = at
        if (at%item == 0) return
        p = L%items(at%item)%para
        do i = 1, L%n_items
            if (.not. selectable(L, i) .or. L%items(i)%para /= p) cycle
            if (a%item == at%item .or. i < a%item) a = place_t(i, 0)
            if (i >= b%item) b = place_t(i, len(L%items(i)%text))
        end do
        a%byte = 0
    end subroutine paragraph_range

    subroutine document_range(L, a, b)
        type(layout_t), intent(in) :: L
        type(place_t), intent(out) :: a, b
        integer :: i
        a = place_t()
        b = place_t()
        do i = 1, L%n_items
            if (.not. selectable(L, i)) cycle
            if (a%item == 0) a = place_t(i, 0)
            b = place_t(i, len(L%items(i)%text))
        end do
    end subroutine document_range

    function selection_text(d, L, p, q) result(s)
        !! The document's text between two places: runs as written (tabs as
        !! TAB, line breaks and paragraph ends as LF), in document order.
        class(document_t), intent(in) :: d
        type(layout_t), intent(in) :: L
        type(place_t), intent(in) :: p, q
        character(len=:), allocatable :: s
        type(place_t) :: a, b
        type(builder_t) :: out
        integer :: pa, pb, ra, rb, oa, ob, k, j, lo, hi
        s = ""
        a = p
        b = q
        if (place_before(b, a)) then
            a = q
            b = p
        end if
        if (a%item == 0 .or. b%item == 0) return
        pa = L%items(a%item)%para
        pb = L%items(b%item)%para
        ra = L%items(a%item)%run
        rb = L%items(b%item)%run
        oa = L%items(a%item)%offset + a%byte
        ob = L%items(b%item)%offset + b%byte
        do k = min(pa, pb), max(pa, pb)
            if (d%paras(k)%part /= d%paras(pa)%part) cycle
            do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
                if (k == pa .and. j < ra) cycle
                if (k == pb .and. j > rb) exit
                select case (d%runs(j)%kind)
                case (RUN_TEXT)
                    lo = 1
                    hi = len(d%runs(j)%text)
                    if (k == pa .and. j == ra) lo = oa + 1
                    if (k == pb .and. j == rb) hi = min(hi, ob)
                    if (hi >= lo) call out%add(d%runs(j)%text(lo:hi))
                case (RUN_TAB)
                    call out%add(achar(9))
                case (RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                    call out%add(achar(10))
                end select
            end do
            if (k < max(pa, pb)) call out%add(achar(10))
        end do
        s = out%str()
    end function selection_text

    function selection_html(d, L, p, q) result(s)
        !! The text between two places as HTML for other programs: paragraphs
        !! and headings, and in them the runs' bold, italic, underline,
        !! strikethrough, size, colour and font as written on the runs.
        class(document_t), intent(in) :: d
        type(layout_t), intent(in) :: L
        type(place_t), intent(in) :: p, q
        character(len=:), allocatable :: s, tag
        type(place_t) :: a, b
        type(builder_t) :: out
        integer :: pa, pb, ra, rb, oa, ob, k, j, lo, hi
        s = ""
        a = p
        b = q
        if (place_before(b, a)) then
            a = q
            b = p
        end if
        if (a%item == 0 .or. b%item == 0) return
        pa = L%items(a%item)%para
        pb = L%items(b%item)%para
        ra = L%items(a%item)%run
        rb = L%items(b%item)%run
        oa = L%items(a%item)%offset + a%byte
        ob = L%items(b%item)%offset + b%byte
        call out%add('<meta charset="utf-8">')
        do k = min(pa, pb), max(pa, pb)
            if (d%paras(k)%part /= d%paras(pa)%part) cycle
            tag = "p"
            if (d%paras(k)%level >= 0 .and. d%paras(k)%level <= 5) tag = "h" // achar(49 + d%paras(k)%level)
            call out%add("<" // tag // ">")
            do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
                if (k == pa .and. j < ra) cycle
                if (k == pb .and. j > rb) exit
                select case (d%runs(j)%kind)
                case (RUN_TEXT)
                    lo = 1
                    hi = len(d%runs(j)%text)
                    if (k == pa .and. j == ra) lo = oa + 1
                    if (k == pb .and. j == rb) hi = min(hi, ob)
                    if (hi >= lo) call out%add(styled(d%runs(j)%rp, html_escape(d%runs(j)%text(lo:hi))))
                case (RUN_TAB)
                    call out%add("&#9;")
                case (RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                    call out%add("<br>")
                end select
            end do
            call out%add("</" // tag // ">")
        end do
        s = out%str()
    end function selection_html

    function styled(rp, text) result(s)
        !! `text` in the tags and style of a run's properties.
        type(rprops_t), intent(in) :: rp
        character(*), intent(in) :: text
        character(len=:), allocatable :: s, style
        character(len=16) :: buf
        s = text
        if (rp%bold > 0) s = "<b>" // s // "</b>"
        if (rp%italic > 0) s = "<i>" // s // "</i>"
        if (rp%underline > 0) s = "<u>" // s // "</u>"
        if (rp%strike > 0) s = "<s>" // s // "</s>"
        style = ""
        if (rp%size > 0) then
            write (buf, '(f0.1)') rp%size / 2.0
            style = style // "font-size:" // trim(buf) // "pt;"
        end if
        if (rp%color >= 0) then
            write (buf, '(z6.6)') rp%color
            style = style // "color:#" // trim(buf) // ";"
        end if
        if (len_trim(rp%font) > 0) style = style // "font-family:'" // trim(rp%font) // "';"
        if (len(style) > 0) s = '<span style="' // style // '">' // s // "</span>"
    end function styled

    subroutine selection_boxes(L, m, p, q, page, boxes, n)
        !! Rectangles on `page` that show the selection between two places:
        !! one per selected item, reaching to the next selected item on its line.
        type(layout_t), intent(in) :: L
        class(measurer_t), intent(inout) :: m
        type(place_t), intent(in) :: p, q
        integer, intent(in) :: page
        type(box_t), allocatable, intent(out) :: boxes(:)
        integer, intent(out) :: n
        type(place_t) :: a, b
        integer :: i, next
        real :: x0, x1
        allocate (boxes(64))
        n = 0
        a = p
        b = q
        if (place_before(b, a)) then
            a = q
            b = p
        end if
        if (a%item == 0 .or. (a%item == b%item .and. a%byte == b%byte)) return
        do i = a%item, b%item
            if (.not. selectable(L, i) .or. L%items(i)%page /= page) cycle
            associate (it => L%items(i))
                x0 = it%x
                if (i == a%item) x0 = it%x + advance_of(L, m, i, a%byte)
                x1 = it%x + it%w
                if (i == b%item) then
                    x1 = it%x + advance_of(L, m, i, b%byte)
                else
                    next = i + 1
                    do while (next <= b%item)
                        if (selectable(L, next)) exit
                        next = next + 1
                    end do
                    if (next <= b%item) then
                        if (L%items(next)%page == page .and. abs(L%items(next)%y - it%y) < 0.5 .and. &
                            L%items(next)%x > x1) x1 = L%items(next)%x
                    end if
                end if
                if (x1 <= x0) cycle
                if (n == size(boxes)) boxes = [boxes, boxes]
                n = n + 1
                boxes(n) = box_t(x0, it%y - 0.95 * it%size, x1 - x0, 1.25 * it%size)
            end associate
        end do
    end subroutine selection_boxes

    logical function find_next(d, L, from, needle, a, b) result(found)
        !! The next match of `needle` (case-insensitive, within one run) after
        !! place `from`, wrapping around to the document's start.
        class(document_t), intent(in) :: d
        type(layout_t), intent(in) :: L
        type(place_t), intent(in) :: from
        character(*), intent(in) :: needle
        type(place_t), intent(out) :: a, b
        integer :: pass, i, at, start
        found = .false.
        if (len(needle) == 0) return
        do pass = 1, 2
            do i = 1, L%n_items
                if (.not. selectable(L, i)) cycle
                if (pass == 1 .and. i < from%item) cycle
                if (pass == 2 .and. i > from%item) exit
                associate (r => d%runs(L%items(i)%run))
                    if (r%kind /= RUN_TEXT) cycle
                    start = L%items(i)%offset + 1
                    if (pass == 1 .and. i == from%item) start = start + from%byte
                    at = utf8_find_fold(r%text, needle, start)
                    ! a match that starts in this item's part of the run
                    if (at == 0 .or. at > L%items(i)%offset + len(L%items(i)%text)) cycle
                    a = place_t(i, at - 1 - L%items(i)%offset)
                    b = place_from_run(L, i, at - 1 + len(needle))
                    found = .true.
                    return
                end associate
            end do
        end do
    end function find_next

    type(place_t) function place_from_run(L, i, offset) result(at)
        !! The place at byte `offset` of the run of item i, in it or a later item.
        type(layout_t), intent(in) :: L
        integer, intent(in) :: i, offset
        integer :: j
        at = place_t(i, len(L%items(i)%text))
        do j = i, L%n_items
            if (.not. selectable(L, j)) cycle
            if (L%items(j)%run /= L%items(i)%run) exit
            if (offset <= L%items(j)%offset + len(L%items(j)%text)) then
                at = place_t(j, max(0, offset - L%items(j)%offset))
                return
            end if
            at = place_t(j, len(L%items(j)%text))
        end do
    end function place_from_run

end module office_select
