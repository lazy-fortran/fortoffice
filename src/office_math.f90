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
        ! text: the class of its first and last character (OP_REL relation,
        ! OP_BIN binary operator, OP_PUNCT punctuation, 0 other), whose
        ! space to the neighbouring boxes the row adds
        integer :: lead = 0, trail = 0
        ! text: its last character takes part as a binary operator
        logical :: trail_binary = .false.
    end type mbox_t

    integer, parameter :: OP_REL = 1, OP_BIN = 2, OP_PUNCT = 3
    ! spaces around operators in ems: thin after punctuation, medium around
    ! binary operators, thick around relations, as TeX and Word set them
    real, parameter :: THIN = 3.0 / 18.0, MEDIUM = 4.0 / 18.0, THICK = 5.0 / 18.0
    ! the size of the equation being laid out (math_equation): scripts,
    ! smaller than it, set their operators without spaces
    real, save :: equation_size = 0.0

    character(*), parameter :: CANDIDATES(4) = [character(24) :: "Cambria Math", "STIX Two Math", &
        "DejaVu Math TeX Gyre", "Noto Sans Math"]
    real, parameter :: SCRIPT = 0.7       ! script size factor

    public :: math_box, math_family, math_equation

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

    subroutine spaced_glyphs(m, fam, t, size, bold, b)
        !! A run of math text with the spaces around its operators: thick
        !! around relations, medium around binary operators that stand between
        !! operands, thin after punctuation. Its edges' classes are left for
        !! the row to space against its neighbours.
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam, t
        real, intent(in) :: size
        logical, intent(in) :: bold
        type(mbox_t), intent(out) :: b
        type(mbox_t) :: piece
        integer :: k, next, cp, cls, prev_cls, first, n
        real :: x
        logical :: operand_before
        real :: sp
        b%asc = 0.75 * size
        b%desc = 0.25 * size
        if (len(t) == 0) return
        ! scripts without spaces around their operators
        sp = size
        if (size < 0.9 * equation_size) sp = 0.0
        x = 0.0
        k = 1
        n = 0
        prev_cls = -1
        operand_before = .false.
        first = 1
        do while (k <= len(t))
            next = k
            call utf8_next(t, next, cp)
            cls = op_class(cp)
            n = n + 1
            if (cls /= 0 .or. prev_cls > 0) then
                ! close the operand text before an operator, or the operator itself
                if (k > first) call put(t(first:k - 1))
                first = k
            end if
            if (cls /= 0) then
                if (n == 1) b%lead = cls
                if (n > 1) then
                    if (cls == OP_REL) x = x + THICK * sp
                    if (cls == OP_BIN .and. operand_before) x = x + MEDIUM * sp
                end if
                call put(t(k:next - 1))
                first = next
                if (next <= len(t)) then
                    if (cls == OP_REL) x = x + THICK * sp
                    if (cls == OP_BIN .and. operand_before) x = x + MEDIUM * sp
                    if (cls == OP_PUNCT) x = x + THIN * sp
                end if
                b%trail_binary = cls == OP_BIN .and. operand_before
                operand_before = .false.
            else
                operand_before = .true.
            end if
            prev_cls = cls
            k = next
        end do
        if (first <= len(t)) call put(t(first:))
        b%trail = max(prev_cls, 0)
        if (b%trail /= OP_BIN) b%trail_binary = .false.
        b%w = x
    contains
        subroutine put(s)
            character(*), intent(in) :: s
            call glyphs(m, fam, s, size, bold, piece)
            call place(b, piece, x, 0.0)
            x = x + piece%w
        end subroutine put
    end subroutine spaced_glyphs

    pure integer function op_class(cp) result(c)
        !! Relations, binary operators and punctuation of math text.
        integer, intent(in) :: cp
        integer, parameter :: RELS(*) = [61, 60, 62, int(z'2264'), int(z'2265'), int(z'2260'), &
            int(z'2248'), int(z'2261'), int(z'2245'), int(z'223C'), int(z'2243'), int(z'221D'), &
            int(z'2208'), int(z'2209'), int(z'220B'), int(z'2282'), int(z'2283'), int(z'2286'), &
            int(z'2287'), int(z'2284'), int(z'2192'), int(z'2190'), int(z'2194'), int(z'21D2'), &
            int(z'21D0'), int(z'21D4'), int(z'21A6'), int(z'2223'), int(z'22A5'), int(z'2225'), &
            int(z'227A'), int(z'227B'), int(z'2AAF'), int(z'2AB0'), int(z'226A'), int(z'226B'), &
            int(z'2254')]
        integer, parameter :: BINS(*) = [43, 45, int(z'2212'), int(z'00B1'), int(z'2213'), &
            int(z'00D7'), int(z'00F7'), int(z'00B7'), int(z'22C5'), int(z'2218'), int(z'2217'), &
            int(z'222A'), int(z'2229'), int(z'2227'), int(z'2228'), int(z'2295'), int(z'2297'), &
            int(z'2216'), int(z'228E'), 42]
        c = 0
        if (any(RELS == cp)) then
            c = OP_REL
        else if (any(BINS == cp)) then
            c = OP_BIN
        else if (cp == 44 .or. cp == 59) then
            c = OP_PUNCT
        end if
    end function op_class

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

    subroutine math_equation(mt, m, fam, k, size, display, b)
        !! The box of the equation with root node k at font size `size`.
        type(math_t), intent(in) :: mt
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam
        integer, intent(in) :: k
        real, intent(in) :: size
        logical, intent(in) :: display
        type(mbox_t), intent(out) :: b
        equation_size = size
        call math_box(mt, m, fam, k, size, display, b)
    end subroutine math_equation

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
        integer :: j, r, cidx, nk, prev_trail
        logical :: prev_binary
        real, allocatable :: colw(:), rowa(:), rowd(:)
        axis = 0.25 * size
        gap = 0.15 * size
        rt = max(0.4, 0.05 * size)
        associate (node => mt%nodes(k))
            nk = size_of(node%kids)
            select case (node%kind)
            case (M_TEXT)
                if (node%plain) then
                    call spaced_glyphs(m, fam, node%text, size, node%bold, b)
                else
                    call spaced_glyphs(m, fam, italic(node%text), size, node%bold, b)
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
                    prev_trail = 0
                    prev_binary = .false.
                    do j = 1, nk
                        call math_box(mt, m, fam, node%kids(j), size, display, c1)
                        ! spaces where operators meet the boxes beside them
                        if (j > 1 .and. size >= 0.9 * equation_size) then
                            if (c1%lead == OP_REL .or. prev_trail == OP_REL) then
                                b%w = b%w + THICK * size
                            else if (c1%lead == OP_BIN .and. prev_trail == 0) then
                                b%w = b%w + MEDIUM * size
                            else if (prev_trail == OP_BIN .and. prev_binary) then
                                b%w = b%w + MEDIUM * size
                            else if (prev_trail == OP_PUNCT) then
                                b%w = b%w + THIN * size
                            end if
                        end if
                        prev_trail = c1%trail
                        prev_binary = c1%trail_binary
                        if (j == 1) b%lead = c1%lead
                        if (j == nk) then
                            b%trail = c1%trail
                            b%trail_binary = c1%trail_binary
                        end if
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
                ! Word's default places the limits beside the operator in text
                if (node%below .and. (display .or. .not. node%lim_auto)) then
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
