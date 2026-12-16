module office_math
    !! Equations laid out as nested boxes: each node of an Office Math tree
    !! gives a box (width, ascent and descent around its baseline) with the
    !! glyphs and rules that draw it, relative to its origin. Letters are set
    !! in the mathematical italic alphabet unless upright. Fractions, scripts,
    !! radicals, delimiters, operators with limits, accents, bars and matrices
    !! sit around the math axis as TeX places them, simplified. Units are
    !! points, y grows downwards from the baseline.
    use fortstd, only: utf8_encode, utf8_next
    use fortooxml, only: math_t, M_ROW, M_TEXT, M_FRAC, M_SUP, M_SUB, M_SUBSUP, M_PRE, M_RAD, &
        M_DELIM, M_NARY, M_FUNC, M_ACC, M_BAR, M_GROUP, M_LIMLOW, M_LIMUPP, M_BOX, M_MATRIX, M_EQARR
    use office_measurer, only: measurer_t
    implicit none
    private

    integer, parameter, public :: MOP_TEXT = 1, MOP_RULE = 2

    type, public :: mop_t
        integer :: kind = MOP_TEXT
        ! text: baseline start at (x, y); rules: top left (x, y), w by h
        real :: x = 0.0, y = 0.0, w = 0.0, h = 0.0, size = 0.0
        logical :: bold = .false.
        character(len=:), allocatable :: text
    end type mop_t

    type, public :: mbox_t
        real :: w = 0.0, asc = 0.0, desc = 0.0
        type(mop_t), allocatable :: ops(:)
        integer :: n = 0
    end type mbox_t

    character(*), parameter :: CANDIDATES(4) = [character(24) :: "Cambria Math", "STIX Two Math", &
        "DejaVu Math TeX Gyre", "Noto Sans Math"]
    real, parameter :: SCRIPT = 0.7       ! script size factor

    public :: math_box, math_family

contains

    function math_family(m) result(f)
        !! The first installed math font, Word's own first.
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable :: f
        integer :: k
        do k = 1, size(CANDIDATES)
            if (m%installed(trim(CANDIDATES(k)))) then
                f = trim(CANDIDATES(k))
                return
            end if
        end do
        f = trim(CANDIDATES(1))
    end function math_family

    subroutine push(b, op)
        type(mbox_t), intent(inout) :: b
        type(mop_t), intent(in) :: op
        type(mop_t), allocatable :: grown(:)
        if (.not. allocated(b%ops)) allocate (b%ops(16))
        if (b%n == size(b%ops)) then
            allocate (grown(2 * b%n))
            grown(1:b%n) = b%ops(1:b%n)
            call move_alloc(grown, b%ops)
        end if
        b%n = b%n + 1
        b%ops(b%n) = op
    end subroutine push

    subroutine place(b, c, dx, dy)
        !! Box c drawn into b with its origin at (dx, dy).
        type(mbox_t), intent(inout) :: b
        type(mbox_t), intent(in) :: c
        real, intent(in) :: dx, dy
        integer :: i
        type(mop_t) :: op
        do i = 1, c%n
            op = c%ops(i)
            op%x = op%x + dx
            op%y = op%y + dy
            call push(b, op)
        end do
    end subroutine place

    subroutine rule(b, x, y, w, h)
        type(mbox_t), intent(inout) :: b
        real, intent(in) :: x, y, w, h
        type(mop_t) :: op
        op%kind = MOP_RULE
        op%x = x
        op%y = y
        op%w = w
        op%h = h
        op%text = ""
        call push(b, op)
    end subroutine rule

    subroutine glyphs(m, fam, t, size, bold, b)
        !! A run of characters on the baseline; ascent and descent from size.
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam, t
        real, intent(in) :: size
        logical, intent(in) :: bold
        type(mbox_t), intent(out) :: b
        type(mop_t) :: op
        b%w = m%advance(fam, bold, .false., size, t)
        b%asc = 0.75 * size
        b%desc = 0.25 * size
        if (len(t) == 0) return
        op%kind = MOP_TEXT
        op%text = t
        op%size = size
        op%bold = bold
        op%w = b%w
        call push(b, op)
    end subroutine glyphs

    function italic(t) result(s)
        !! Latin letters as mathematical italic (h is U+210E).
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        integer :: k, cp
        s = ""
        k = 1
        do while (k <= len(t))
            call utf8_next(t, k, cp)
            if (cp == iachar("h")) then
                cp = 8462
            else if (cp >= iachar("a") .and. cp <= iachar("z")) then
                cp = 119886 + cp - iachar("a")
            else if (cp >= iachar("A") .and. cp <= iachar("Z")) then
                cp = 119860 + cp - iachar("A")
            end if
            s = s // utf8_encode(cp)
        end do
    end function italic

    recursive subroutine math_box(mt, m, fam, k, size, display, b)
        !! The box of node k at font size `size`; `display` for display style.
        type(math_t), intent(in) :: mt
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam
        integer, intent(in) :: k
        real, intent(in) :: size
        logical, intent(in) :: display
        type(mbox_t), intent(out) :: b
        type(mbox_t) :: c1, c2, c3, part
        real :: axis, gap, s, x, y, w, rt, hd, top
        integer :: j, r, cidx, nk
        real, allocatable :: colw(:), rowa(:), rowd(:)
        axis = 0.25 * size
        gap = 0.15 * size
        rt = max(0.4, 0.05 * size)
        associate (node => mt%nodes(k))
            nk = size_of(node%kids)
            select case (node%kind)
            case (M_TEXT)
                if (node%plain) then
                    call glyphs(m, fam, node%text, size, node%bold, b)
                else
                    call glyphs(m, fam, italic(node%text), size, node%bold, b)
                end if
            case (M_ROW, M_BOX, M_EQARR)
                if (node%kind == M_EQARR) then
                    ! rows stacked, centred on the axis
                    y = 0.0
                    do j = 1, nk
                        call math_box(mt, m, fam, node%kids(j), size, display, c1)
                        if (j > 1) y = y + c1%asc + gap
                        call place(b, c1, 0.0, y)
                        b%w = max(b%w, c1%w)
                        if (j == 1) b%asc = c1%asc
                        b%desc = y + c1%desc
                        y = y + c1%desc
                    end do
                    call shift_to_axis(b, axis)
                else
                    do j = 1, nk
                        call math_box(mt, m, fam, node%kids(j), size, display, c1)
                        call place(b, c1, b%w, 0.0)
                        b%w = b%w + c1%w
                        b%asc = max(b%asc, c1%asc)
                        b%desc = max(b%desc, c1%desc)
                    end do
                end if
            case (M_FRAC)
                s = size
                if (.not. display) s = SCRIPT * size
                call math_box(mt, m, fam, node%kids(1), s, .false., c1)
                call math_box(mt, m, fam, node%kids(2), s, .false., c2)
                if (node%linear) then
                    call glyphs(m, fam, "/", size, .false., c3)
                    call place(b, c1, 0.0, 0.0)
                    call place(b, c3, c1%w, 0.0)
                    call place(b, c2, c1%w + c3%w, 0.0)
                    b%w = c1%w + c3%w + c2%w
                    b%asc = max(c1%asc, c2%asc, c3%asc)
                    b%desc = max(c1%desc, c2%desc, c3%desc)
                else
                    w = max(c1%w, c2%w) + 0.2 * size
                    call place(b, c1, 0.5 * (w - c1%w), -axis - gap - c1%desc)
                    call place(b, c2, 0.5 * (w - c2%w), -axis + gap + c2%asc)
                    if (.not. node%no_bar) call rule(b, 0.05 * size, -axis - 0.5 * rt, w - 0.1 * size, rt)
                    b%w = w
                    b%asc = axis + gap + c1%desc + c1%asc
                    b%desc = -axis + gap + c2%asc + c2%desc
                end if
            case (M_SUP, M_SUB, M_SUBSUP)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                call place(b, c1, 0.0, 0.0)
                b%w = c1%w
                b%asc = c1%asc
                b%desc = c1%desc
                x = c1%w + 0.05 * size
                w = 0.0
                if (node%kind == M_SUP .or. node%kind == M_SUBSUP) then
                    call math_box(mt, m, fam, node%kids(size_of(node%kids)), SCRIPT * size, .false., c2)
                    y = -max(0.45 * size, c1%asc - 0.3 * size)
                    call place(b, c2, x, y)
                    w = max(w, c2%w)
                    b%asc = max(b%asc, -y + c2%asc)
                end if
                if (node%kind == M_SUB .or. node%kind == M_SUBSUP) then
                    call math_box(mt, m, fam, node%kids(2), SCRIPT * size, .false., c3)
                    y = max(0.2 * size, c1%desc + 0.1 * size)
                    call place(b, c3, x, y)
                    w = max(w, c3%w)
                    b%desc = max(b%desc, y + c3%desc)
                end if
                b%w = x + w
            case (M_PRE)
                call math_box(mt, m, fam, node%kids(2), SCRIPT * size, .false., c2)
                call math_box(mt, m, fam, node%kids(3), SCRIPT * size, .false., c3)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                w = max(c2%w, c3%w)
                call place(b, c3, w - c3%w, -0.45 * size)
                call place(b, c2, w - c2%w, 0.2 * size)
                call place(b, c1, w + 0.05 * size, 0.0)
                b%w = w + 0.05 * size + c1%w
                b%asc = max(c1%asc, 0.45 * size + c3%asc)
                b%desc = max(c1%desc, 0.2 * size + c2%desc)
            case (M_RAD)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                hd = c1%asc + c1%desc + 2.0 * gap
                s = max(size, hd)
                call glyphs(m, fam, utf8_encode(8730), s, .false., c3)
                ! the radical sign spans the radicand, the bar runs above it
                call place(b, c3, 0.0, c1%desc + gap - 0.25 * s)
                top = -(c1%asc + gap)
                call rule(b, c3%w, top - rt, c1%w + 0.1 * size, rt)
                call place(b, c1, c3%w + 0.05 * size, 0.0)
                b%w = c3%w + c1%w + 0.15 * size
                b%asc = -top + rt
                b%desc = c1%desc + gap
                if (.not. node%hide .and. nk >= 2) then
                    call math_box(mt, m, fam, node%kids(2), 0.5 * size, .false., c2)
                    if (c2%n > 0) call place(b, c2, 0.0, top + 0.4 * hd)
                end if
            case (M_DELIM)
                ! the contents with separators, between delimiters as tall as they are
                do j = 1, nk
                    if (j > 1 .and. len_trim(node%sep) > 0) then
                        call glyphs(m, fam, trim(node%sep), size, .false., c3)
                        call place(part, c3, part%w, 0.0)
                        part%w = part%w + c3%w
                    end if
                    call math_box(mt, m, fam, node%kids(j), size, display, c1)
                    call place(part, c1, part%w, 0.0)
                    part%w = part%w + c1%w
                    part%asc = max(part%asc, c1%asc)
                    part%desc = max(part%desc, c1%desc)
                end do
                hd = 2.0 * max(part%asc - axis, part%desc + axis)
                s = max(size, 0.9 * hd)
                x = 0.0
                if (len_trim(node%beg) > 0) then
                    call glyphs(m, fam, trim(node%beg), s, .false., c3)
                    call place(b, c3, 0.0, -axis + 0.25 * s)
                    x = c3%w
                end if
                call place(b, part, x, 0.0)
                x = x + part%w
                if (len_trim(node%end) > 0) then
                    call glyphs(m, fam, trim(node%end), s, .false., c3)
                    call place(b, c3, x, -axis + 0.25 * s)
                    x = x + c3%w
                end if
                b%w = x
                b%asc = max(part%asc, axis + 0.5 * s)
                b%desc = max(part%desc, 0.5 * s - axis)
            case (M_NARY)
                s = merge(1.6, 1.2, display) * size
                call glyphs(m, fam, node%text, s, .false., c3)
                call math_box(mt, m, fam, node%kids(2), SCRIPT * size, .false., c1)
                call math_box(mt, m, fam, node%kids(3), SCRIPT * size, .false., c2)
                call math_box(mt, m, fam, node%kids(1), size, display, part)
                y = -axis + 0.25 * s
                if (node%below) then
                    w = max(c3%w, c1%w, c2%w)
                    call place(b, c3, 0.5 * (w - c3%w), y)
                    call place(b, c2, 0.5 * (w - c2%w), y - 0.75 * s - gap - c2%desc)
                    call place(b, c1, 0.5 * (w - c1%w), y + 0.25 * s + gap + c1%asc)
                    b%asc = -y + 0.75 * s + gap + c2%desc + c2%asc
                    b%desc = y + 0.25 * s + gap + c1%asc + c1%desc
                else
                    call place(b, c3, 0.0, y)
                    call place(b, c2, c3%w, y - 0.6 * s)
                    call place(b, c1, c3%w, y + 0.15 * s)
                    w = c3%w + max(c1%w, c2%w)
                    b%asc = max(-y + 0.75 * s, -y + 0.6 * s + c2%asc)
                    b%desc = max(y + 0.25 * s, y + 0.15 * s + c1%desc)
                end if
                call place(b, part, w + 0.1 * size, 0.0)
                b%w = w + 0.1 * size + part%w
                b%asc = max(b%asc, part%asc)
                b%desc = max(b%desc, part%desc)
            case (M_FUNC)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                call plain_names(c1)
                call math_box(mt, m, fam, node%kids(2), size, display, c2)
                call place(b, c1, 0.0, 0.0)
                call place(b, c2, c1%w + 0.17 * size, 0.0)
                b%w = c1%w + 0.17 * size + c2%w
                b%asc = max(c1%asc, c2%asc)
                b%desc = max(c1%desc, c2%desc)
            case (M_ACC, M_GROUP)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                call glyphs(m, fam, node%text, size, .false., c3)
                call place(b, c1, 0.0, 0.0)
                b%w = max(c1%w, c3%w)
                if (node%kind == M_GROUP .and. node%below) then
                    call place(b, c3, 0.5 * (c1%w - c3%w), c1%desc + 0.5 * size)
                    b%asc = c1%asc
                    b%desc = c1%desc + 0.75 * size
                else
                    call place(b, c3, 0.5 * (c1%w - c3%w), -c1%asc + 0.55 * size)
                    b%asc = c1%asc + 0.3 * size
                    b%desc = c1%desc
                end if
            case (M_BAR)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                call place(b, c1, 0.0, 0.0)
                b%w = c1%w
                b%asc = c1%asc
                b%desc = c1%desc
                if (node%below) then
                    call rule(b, 0.0, c1%desc + gap, c1%w, rt)
                    b%desc = c1%desc + gap + rt
                else
                    call rule(b, 0.0, -c1%asc - gap - rt, c1%w, rt)
                    b%asc = c1%asc + gap + rt
                end if
            case (M_LIMLOW, M_LIMUPP)
                call math_box(mt, m, fam, node%kids(1), size, display, c1)
                call math_box(mt, m, fam, node%kids(2), SCRIPT * size, .false., c2)
                w = max(c1%w, c2%w)
                call place(b, c1, 0.5 * (w - c1%w), 0.0)
                if (node%kind == M_LIMLOW) then
                    call place(b, c2, 0.5 * (w - c2%w), c1%desc + gap + c2%asc)
                    b%asc = c1%asc
                    b%desc = c1%desc + gap + c2%asc + c2%desc
                else
                    call place(b, c2, 0.5 * (w - c2%w), -c1%asc - gap - c2%desc)
                    b%asc = c1%asc + gap + c2%desc + c2%asc
                    b%desc = c1%desc
                end if
                b%w = w
            case (M_MATRIX)
                if (node%rows < 1 .or. node%cols < 1) return
                allocate (colw(node%cols), rowa(node%rows), rowd(node%rows))
                colw = 0.0
                rowa = 0.0
                rowd = 0.0
                cidx = 0
                do r = 1, node%rows
                    do j = 1, node%cols
                        cidx = cidx + 1
                        if (cidx > nk) exit
                        call math_box(mt, m, fam, node%kids(cidx), size, .false., c1)
                        colw(j) = max(colw(j), c1%w)
                        rowa(r) = max(rowa(r), c1%asc)
                        rowd(r) = max(rowd(r), c1%desc)
                    end do
                end do
                y = 0.0
                cidx = 0
                do r = 1, node%rows
                    if (r > 1) y = y + rowd(r - 1) + gap + rowa(r)
                    x = 0.0
                    do j = 1, node%cols
                        cidx = cidx + 1
                        if (cidx > nk) exit
                        call math_box(mt, m, fam, node%kids(cidx), size, .false., c1)
                        call place(b, c1, x + 0.5 * (colw(j) - c1%w), y)
                        x = x + colw(j) + 0.6 * size
                    end do
                end do
                b%w = sum(colw) + 0.6 * size * (node%cols - 1)
                b%asc = rowa(1)
                b%desc = y + rowd(node%rows)
                call shift_to_axis(b, axis)
            end select
        end associate
    contains
        subroutine plain_names(c)
            !! Function names upright: undo the italic letters.
            type(mbox_t), intent(inout) :: c
            integer :: i
            do i = 1, c%n
                if (c%ops(i)%kind == MOP_TEXT) c%ops(i)%text = upright(c%ops(i)%text)
            end do
            c%w = 0.0
            do i = 1, c%n
                if (c%ops(i)%kind == MOP_TEXT) then
                    c%ops(i)%w = m%advance(fam, c%ops(i)%bold, .false., c%ops(i)%size, c%ops(i)%text)
                    c%ops(i)%x = c%w
                    c%w = c%w + c%ops(i)%w
                end if
            end do
        end subroutine plain_names
    end subroutine math_box

    function upright(t) result(s)
        !! Mathematical italic letters back to Latin ones.
        character(*), intent(in) :: t
        character(len=:), allocatable :: s
        integer :: k, cp
        s = ""
        k = 1
        do while (k <= len(t))
            call utf8_next(t, k, cp)
            if (cp == 8462) then
                cp = iachar("h")
            else if (cp >= 119886 .and. cp < 119886 + 26) then
                cp = iachar("a") + cp - 119886
            else if (cp >= 119860 .and. cp < 119860 + 26) then
                cp = iachar("A") + cp - 119860
            end if
            s = s // utf8_encode(cp)
        end do
    end function upright

    subroutine shift_to_axis(b, axis)
        !! A stacked box moved so that its middle sits on the math axis.
        type(mbox_t), intent(inout) :: b
        real, intent(in) :: axis
        real :: total, dy
        integer :: i
        total = b%asc + b%desc
        dy = -axis - 0.5 * total + b%asc
        do i = 1, b%n
            b%ops(i)%y = b%ops(i)%y + dy
        end do
        b%asc = axis + 0.5 * total
        b%desc = 0.5 * total - axis
    end subroutine shift_to_axis

    pure integer function size_of(a)
        integer, intent(in), allocatable :: a(:)
        size_of = 0
        if (allocated(a)) size_of = size(a)
    end function size_of

end module office_math
