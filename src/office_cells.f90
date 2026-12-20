module office_cells
    !! A laid-out document or deck as character cells for a terminal. The
    !! layout is made with one cell a character (office_measure's in_cells),
    !! so each item's x gives its column; its lines become rows in order,
    !! with an empty row where the pages leave a gap and a rule between
    !! pages. Shading and shape fills colour the rows they cover, pictures
    !! show as a labelled band.
    use iso_fortran_env, only: int32
    use fortui, only: ui_rgba, CELL_BOLD, CELL_ITALIC, CELL_UNDERLINE
    use office_layout, only: layout_t, ITEM_TEXT, ITEM_RECT, ITEM_IMAGE, ITEM_PATH
    use office_measure, only: CELL_W, CELL_H
    implicit none
    private

    public :: cell_map_t, cell_map, cell_paint, cell_rows, cell_col, cell_mark
    public :: utf8_chars

    type :: cell_map_t
        ! per item: its first and last row (0: not shown) and its column
        integer, allocatable :: row(:), last(:), col(:)
        ! per row: its page (-p: the rule before page p) and the y on that
        ! page of the lines it shows
        integer, allocatable :: row_page(:)
        real, allocatable :: row_y(:)
        ! per page: its first and last row of lines
        integer, allocatable :: first(:), final(:)
        integer :: rows = 0, cols = 0
        ! the x of column 0, and the layout the map was made for
        real :: x0 = 0.0, sig = -1.0
        integer :: n_items = -1
    end type cell_map_t

    ! a gap between lines wider than this many lines leaves an empty row
    real, parameter :: GAP = 1.7

contains

    real function signature(L) result(s)
        !! Changes with the layout's items, to know when to map again.
        type(layout_t), intent(in) :: L
        integer :: i
        s = real(L%n_items)
        do i = 1, L%n_items
            s = s + 0.37 * L%items(i)%x + 0.61 * L%items(i)%y + real(mod(i, 7)) * L%items(i)%w
        end do
    end function signature

    subroutine cell_map(L, map)
        !! The rows and columns of L's items, made again only when L changed.
        type(layout_t), intent(in) :: L
        type(cell_map_t), intent(inout) :: map
        integer :: n, np, i, p, k, j, cur, nk
        integer, allocatable :: count(:), at(:), by_page(:)
        real, allocatable :: keys(:), ys(:)
        integer, allocatable :: rowk(:)
        real :: s, xmax, y, top, bottom
        s = signature(L)
        if (map%n_items == L%n_items .and. map%sig == s) return
        map%n_items = L%n_items
        map%sig = s
        n = L%n_items
        np = size(L%pages)
        if (allocated(map%row)) deallocate (map%row, map%last, map%col, map%row_page, map%row_y, &
            map%first, map%final)
        allocate (map%row(n), map%last(n), map%col(n), map%first(np), map%final(np))
        allocate (map%row_page(64), map%row_y(64))
        map%row = 0
        map%last = 0
        map%col = 0
        map%first = 1
        map%final = 0
        ! the text's left edge is column 0
        map%x0 = huge(1.0)
        xmax = 0.0
        do i = 1, n
            associate (it => L%items(i))
                if (it%kind /= ITEM_TEXT .and. it%kind /= ITEM_IMAGE) cycle
                map%x0 = min(map%x0, it%x)
                xmax = max(xmax, it%x + it%w)
            end associate
        end do
        if (map%x0 > xmax) map%x0 = 0.0
        map%cols = ceiling((xmax - map%x0) / CELL_W) + 1
        do i = 1, n
            map%col(i) = cell_col(map, L%items(i)%x)
        end do
        ! the items page by page
        allocate (count(np + 1), at(np + 1), by_page(n))
        count = 0
        do i = 1, n
            p = min(max(L%items(i)%page, 1), np)
            count(p + 1) = count(p + 1) + 1
        end do
        at(1) = 1
        do p = 1, np
            at(p + 1) = at(p) + count(p + 1)
        end do
        count(1:np) = at(1:np)
        do i = 1, n
            p = min(max(L%items(i)%page, 1), np)
            by_page(count(p)) = i
            count(p) = count(p) + 1
        end do
        cur = 0
        do p = 1, np
            ! the lines' y: text by its baseline, a picture by its foot
            nk = 0
            allocate (keys(at(p + 1) - at(p)))
            do k = at(p), at(p + 1) - 1
                i = by_page(k)
                select case (L%items(i)%kind)
                case (ITEM_TEXT)
                    nk = nk + 1
                    keys(nk) = L%items(i)%y
                case (ITEM_IMAGE)
                    nk = nk + 1
                    keys(nk) = L%items(i)%y + L%items(i)%h
                end select
            end do
            call sort_reals(keys(1:nk))
            if (p > 1) call add_row(-p, 0.0)
            map%first(p) = cur + 1
            ! lines closer than half a line share a row
            allocate (ys(nk), rowk(nk))
            j = 0
            do k = 1, nk
                if (j > 0) then
                    if (keys(k) - ys(j) < 0.5 * CELL_H) cycle
                    if (keys(k) - ys(j) > GAP * CELL_H) call add_row(p, 0.5 * (keys(k) + ys(j)))
                    if (keys(k) - ys(j) > 4.0 * CELL_H) call add_row(p, 0.5 * (keys(k) + ys(j)))
                end if
                j = j + 1
                ys(j) = keys(k)
                call add_row(p, keys(k))
                rowk(j) = cur
            end do
            if (j == 0) call add_row(p, 0.0)
            map%final(p) = cur
            do k = at(p), at(p + 1) - 1
                i = by_page(k)
                associate (it => L%items(i))
                    select case (it%kind)
                    case (ITEM_TEXT)
                        map%row(i) = nearest(it%y)
                        map%last(i) = map%row(i)
                    case (ITEM_IMAGE)
                        map%row(i) = nearest(it%y + it%h)
                        map%last(i) = map%row(i)
                    case (ITEM_RECT, ITEM_PATH)
                        top = it%y
                        bottom = it%y + it%h
                        if (it%kind == ITEM_PATH) then
                            if (.not. allocated(it%pts)) cycle
                            if (size(it%pts, 2) == 0) cycle
                            top = minval(it%pts(2, :))
                            bottom = maxval(it%pts(2, :))
                        end if
                        call cell_rows(map, p, top, bottom, map%row(i), map%last(i))
                    end select
                end associate
            end do
            deallocate (keys, ys, rowk)
        end do
        map%rows = cur
    contains
        subroutine add_row(page, yy)
            integer, intent(in) :: page
            real, intent(in) :: yy
            integer, allocatable :: tp(:)
            real, allocatable :: ty(:)
            if (cur == size(map%row_page)) then
                allocate (tp(2 * cur), ty(2 * cur))
                tp(1:cur) = map%row_page
                ty(1:cur) = map%row_y
                call move_alloc(tp, map%row_page)
                call move_alloc(ty, map%row_y)
            end if
            cur = cur + 1
            map%row_page(cur) = page
            map%row_y(cur) = yy
        end subroutine add_row

        integer function nearest(yy) result(r)
            !! The row of the lines nearest to yy on this page.
            real, intent(in) :: yy
            integer :: q
            real :: best
            r = map%first(p)
            best = huge(1.0)
            do q = 1, j
                if (abs(ys(q) - yy) < best) then
                    best = abs(ys(q) - yy)
                    r = rowk(q)
                end if
            end do
        end function nearest
    end subroutine cell_map

    subroutine cell_rows(map, p, top, bottom, r1, r2)
        !! The rows of page p whose lines lie between y top and bottom (r1 >
        !! r2 for none).
        type(cell_map_t), intent(in) :: map
        integer, intent(in) :: p
        real, intent(in) :: top, bottom
        integer, intent(out) :: r1, r2
        integer :: r
        r1 = 1
        r2 = 0
        if (p < 1 .or. p > size(map%first)) return
        r1 = map%final(p) + 1
        do r = map%first(p), map%final(p)
            if (map%row_y(r) > top + 0.1 * CELL_H .and. map%row_y(r) <= bottom + 0.1 * CELL_H) then
                if (r1 > r) r1 = r
                r2 = r
            end if
        end do
    end subroutine cell_rows

    integer function cell_col(map, x) result(c)
        !! The column of x.
        type(cell_map_t), intent(in) :: map
        real, intent(in) :: x
        c = nint((x - map%x0) / CELL_W)
    end function cell_col

    subroutine cell_paint(L, map, top, left, nc, nr, cp, fg, bg, at)
        !! Rows top + 1 .. top + nr and columns left .. left + nc - 1 of the
        !! map into the cells (row by row from the top).
        type(layout_t), intent(in) :: L
        type(cell_map_t), intent(in) :: map
        integer, intent(in) :: top, left, nc, nr
        integer(int32), intent(inout) :: cp(:), fg(:), bg(:), at(:)
        integer :: i, r, c, k, a, ink, rule, pass
        character(len=:), allocatable :: t
        ink = ui_rgba(0, 0, 0, 255)
        rule = ui_rgba(150, 150, 150, 255)
        cp = 32
        fg = ink
        bg = ui_rgba(255, 255, 255, 255)
        at = 0
        do r = top + 1, min(map%rows, top + nr)
            if (map%row_page(r) >= 0) cycle
            do c = 0, nc - 1
                call put_char(c, r - top - 1, 9472, rule, -1, 0)
            end do
            t = " " // itoa(-map%row_page(r)) // " "
            call put_text(max(0, -left) + 2, r - top - 1, t, rule, -1, 0)
        end do
        ! fills behind, then the fills over them, then pictures and text
        do pass = 1, 3
            do i = 1, L%n_items
                associate (it => L%items(i))
                    if (map%row(i) == 0) cycle
                    if (map%last(i) <= top .or. map%row(i) > top + nr) cycle
                    select case (it%kind)
                    case (ITEM_RECT, ITEM_PATH)
                        if (pass == 3 .or. (pass == 1 .neqv. it%behind)) cycle
                        if (it%color < 0 .or. it%opacity < 0.3) cycle
                        if (it%kind == ITEM_RECT .and. it%w < 1.5 .and. it%h > 0.8 * CELL_H) then
                            ! a cell's side
                            do r = map%row(i), map%last(i)
                                call put_char(map%col(i) - left, r - top - 1, 9474, rule, -1, 0)
                            end do
                            cycle
                        end if
                        if (it%w < 1.5 .or. it%h < 1.5) cycle
                        do r = map%row(i), map%last(i)
                            do c = map%col(i), cell_col(map, it%x + it%w) - 1
                                call put_back(c - left, r - top - 1, colour(it%color))
                            end do
                        end do
                    case (ITEM_IMAGE)
                        if (pass /= 3) cycle
                        k = max(1, nint(it%w / CELL_W))
                        do c = map%col(i), map%col(i) + k - 1
                            call put_char(c - left, map%row(i) - top - 1, 9618, rule, &
                                ui_rgba(235, 235, 235, 255), 0)
                        end do
                        t = " picture "
                        if (allocated(it%media)) t = merge(" video ", " sound ", it%video)
                        if (k > len(t)) call put_text(map%col(i) + (k - len(t)) / 2 - left, &
                            map%row(i) - top - 1, t, ink, ui_rgba(235, 235, 235, 255), 0)
                    case (ITEM_TEXT)
                        if (pass /= 3 .or. .not. allocated(it%text)) cycle
                        a = 0
                        if (it%bold .or. it%size >= 14.0) a = ior(a, CELL_BOLD)
                        if (it%italic) a = ior(a, CELL_ITALIC)
                        if (it%underline) a = ior(a, CELL_UNDERLINE)
                        call put_text(map%col(i) - left, map%row(i) - top - 1, it%text, colour(it%color), -1, a)
                    end select
                end associate
            end do
        end do
    contains
        subroutine put_char(x, y, code, f, b, attr)
            integer, intent(in) :: x, y, code, f, b, attr
            integer :: q
            if (x < 0 .or. x >= nc .or. y < 0 .or. y >= nr) return
            q = y * nc + x + 1
            cp(q) = code
            fg(q) = f
            if (b /= -1) bg(q) = b
            at(q) = attr
        end subroutine put_char

        subroutine put_back(x, y, b)
            integer, intent(in) :: x, y, b
            if (x < 0 .or. x >= nc .or. y < 0 .or. y >= nr) return
            bg(y * nc + x + 1) = b
        end subroutine put_back

        subroutine put_text(x, y, s, f, b, attr)
            integer, intent(in) :: x, y, f, b, attr
            character(*), intent(in) :: s
            integer :: j, code, nb, xx
            j = 1
            xx = x
            do while (j <= len(s))
                call decode(s, j, code, nb)
                ! tabs, breaks and other controls show as a space
                if (code < 32) code = 32
                call put_char(xx, y, code, f, b, attr)
                j = j + nb
                xx = xx + 1
            end do
        end subroutine put_text
    end subroutine cell_paint

    subroutine cell_mark(map, page, x, y, w, h, left, top, nc, nr, f, b, bg_only, fg, bg)
        !! The cells of the box (x, y, w, h) on `page` in colours f and b
        !! (only the background with bg_only), as a selection or caret shows.
        type(cell_map_t), intent(in) :: map
        integer, intent(in) :: page, left, top, nc, nr, f, b
        real, intent(in) :: x, y, w, h
        logical, intent(in) :: bg_only
        integer(int32), intent(inout) :: fg(:), bg(:)
        integer :: r1, r2, r, c, c2, q
        call cell_rows(map, page, y, y + h, r1, r2)
        c2 = max(cell_col(map, x + w) - 1, cell_col(map, x))
        do r = r1, r2
            if (r - top - 1 < 0 .or. r - top - 1 >= nr) cycle
            do c = cell_col(map, x), c2
                if (c - left < 0 .or. c - left >= nc) cycle
                q = (r - top - 1) * nc + c - left + 1
                bg(q) = b
                if (.not. bg_only) fg(q) = f
            end do
        end do
    end subroutine cell_mark

    integer(int32) function colour(rgb) result(c)
        integer, intent(in) :: rgb
        c = ui_rgba(iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255), 255)
    end function colour

    function itoa(n) result(t)
        integer, intent(in) :: n
        character(len=:), allocatable :: t
        character(len=12) :: b
        write (b, '(i0)') n
        t = trim(b)
    end function itoa

    integer function utf8_chars(t) result(n)
        !! The characters of UTF-8 text t.
        character(*), intent(in) :: t
        integer :: k
        n = 0
        do k = 1, len(t)
            if (iand(iachar(t(k:k)), 192) /= 128) n = n + 1
        end do
    end function utf8_chars

    subroutine decode(t, i, code, n)
        !! The code point of the UTF-8 character at byte i of t, n its bytes.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        integer, intent(out) :: code, n
        integer :: b
        b = iachar(t(i:i))
        n = 1
        code = b
        if (b >= 240 .and. i + 3 <= len(t)) then
            n = 4
            code = iand(b, 7) * 262144 + iand(iachar(t(i + 1:i + 1)), 63) * 4096 + &
                iand(iachar(t(i + 2:i + 2)), 63) * 64 + iand(iachar(t(i + 3:i + 3)), 63)
        else if (b >= 224 .and. i + 2 <= len(t)) then
            n = 3
            code = iand(b, 15) * 4096 + iand(iachar(t(i + 1:i + 1)), 63) * 64 + iand(iachar(t(i + 2:i + 2)), 63)
        else if (b >= 192 .and. i + 1 <= len(t)) then
            n = 2
            code = iand(b, 31) * 64 + iand(iachar(t(i + 1:i + 1)), 63)
        end if
    end subroutine decode

    subroutine sort_reals(a)
        !! a in ascending order (insertion: a page's lines come mostly in order).
        real, intent(inout) :: a(:)
        integer :: i, j
        real :: v
        do i = 2, size(a)
            v = a(i)
            j = i - 1
            do while (j >= 1)
                if (a(j) <= v) exit
                a(j + 1) = a(j)
                j = j - 1
            end do
            a(j + 1) = v
        end do
    end subroutine sort_reals
end module office_cells
