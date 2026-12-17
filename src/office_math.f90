module office_math
    !! Office Math equations laid out by fortmath: the equation tree of a
    !! document becomes a math list, which fortmath sets from the MATH table
    !! of the math font (Cambria Math where installed, as in Word). The box
    !! gives glyphs by their index in that font, so stretched delimiters and
    !! size variants draw as Word draws them. Units are points, y grows
    !! downwards from the baseline.
    use iso_fortran_env, only: dp => real64
    use fortstd, only: utf8_encode, utf8_next
    use fortfont, only: font_t, font_open_file, font_has_math
    use fortui, only: ui_font_file, ui_text_advance, ui_font_metrics
    use fortooxml, only: math_t, M_ROW, M_TEXT, M_FRAC, M_SUP, M_SUB, M_SUBSUP, M_PRE, M_RAD, &
        M_DELIM, M_NARY, M_FUNC, M_ACC, M_BAR, M_GROUP, M_LIMLOW, M_LIMUPP, M_BOX, M_MATRIX, M_EQARR
    use fortmath_list, only: math_arena_t, math_arena_init, new_noad, math_field_t, MATHLIST_NULL, &
        FIELD_CHAR, FIELD_LIST, FIELD_TEXT, NOAD_ORD, NOAD_OP, NOAD_FRAC, NOAD_RADICAL, NOAD_ACC, NOAD_OVER, &
        NOAD_FENCE, NOAD_MATRIX, NOAD_GLUE, NOAD_STYLE, MS_TEXT, MV_ITALIC, MV_UPRIGHT, MV_BOLD, MV_BOLDITALIC, MV_CAL, MV_FRAK, MV_BB, MV_SANS, MV_MONO
    use fortmath_symbols, only: symbol_class
    use fortmath_layout, only: math_layout, math_box_t, math_options_t, MATH_ITEM_GLYPH, MATH_ITEM_TEXT
    use office_measurer, only: measurer_t
    implicit none
    private

    integer, parameter, public :: MOP_TEXT = 1, MOP_RULE = 2

    type, public :: mop_t
        !! A glyph with its baseline start at (x, y), or a rule with its top
        !! left at (x, y), w by h.
        integer :: kind = MOP_TEXT
        real :: x = 0.0, y = 0.0, w = 0.0, h = 0.0, size = 0.0
        logical :: bold = .false.
        ! the glyph's index in the math font, and the character it shows
        ! ("" for the parts of a stretched delimiter)
        integer :: glyph = 0
        character(len=:), allocatable :: text
        ! normal text: the text font's family ("" for the math font's glyphs)
        character(len=:), allocatable :: family
    end type mop_t

    type, public :: mbox_t
        real :: w = 0.0, asc = 0.0, desc = 0.0
        type(mop_t), allocatable :: ops(:)
        integer :: n = 0
    end type mbox_t

    ! Word's math fonts first, then free ones with a MATH table
    character(*), parameter :: CANDIDATES(6) = [character(24) :: "Cambria Math", "STIX Two Math", &
        "Latin Modern Math", "DejaVu Math TeX Gyre", "Noto Sans Math", "TeX Gyre Termes Math"]

    ! the math font, opened once
    type(font_t), save :: font
    character(len=:), allocatable, save :: family
    logical, save :: searched = .false.
    ! the family normal text in equations is set in (math_equation's text_family)
    character(len=:), allocatable, save :: text_fam

    public :: math_family, math_equation

contains

    function math_family(m) result(f)
        !! The math font's family, "" when no math font is installed.
        class(measurer_t), intent(inout) :: m
        character(len=:), allocatable :: f
        call open_font()
        f = family
    end function math_family

    subroutine open_font()
        character(len=:), allocatable :: path
        integer :: k, face
        if (searched) return
        searched = .true.
        family = ""
        do k = 1, size(CANDIDATES)
            call ui_font_file(trim(CANDIDATES(k)), .false., .false., path, face)
            if (len(path) == 0) cycle
            if (.not. font_open_file(font, path, 20, face)) cycle
            if (.not. font_has_math(font)) cycle
            family = trim(CANDIDATES(k))
            return
        end do
    end subroutine open_font

    subroutine math_equation(mt, m, fam, root, size, display, b, text_family)
        !! Equation `root` at `size` points, in display or inline style;
        !! normal text in `text_family` (Calibri without).
        type(math_t), intent(in) :: mt
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam
        integer, intent(in) :: root
        real, intent(in) :: size
        logical, intent(in) :: display
        type(mbox_t), intent(out) :: b
        character(*), intent(in), optional :: text_family
        type(math_arena_t) :: a
        type(math_box_t) :: box
        type(math_options_t) :: opt
        integer :: head, j
        call open_font()
        allocate (b%ops(0))
        if (len(family) == 0 .or. root < 1) return
        call math_arena_init(a)
        head = row(mt, a, root)
        ! Word sets capital Greek letters italic, as ISO 80000 does, and
        ! spaces delimited formulas as ordinary atoms
        opt%italic_capital_greek = .true.
        opt%inner_fences = .false.
        ! delimiters cover the whole formula; display operators grow
        opt%delimiter_factor = 1.0_dp
        opt%delimiter_shortfall = 0.0_dp
        opt%display_variant = .true.
        opt%delimiter_extent = .true.
        ! matrix rows 1.276 em apart (Word 2024, Cambria Math at 11 pt)
        opt%row_height = 1.002_dp
        opt%row_depth = 0.274_dp
        ! normal text in the document's text font, as Word sets it
        text_fam = "Calibri"
        if (present(text_family)) then
            if (len_trim(text_family) > 0) text_fam = trim(text_family)
        end if
        opt%measure => measure_text
        call math_layout(font, a, head, real(size, dp), display, box, opt)
        b%w = real(box%w)
        b%asc = real(box%asc)
        b%desc = real(box%desc)
        b%n = box%n
        deallocate (b%ops)
        allocate (b%ops(box%n))
        do j = 1, box%n
            associate (it => box%items(j), op => b%ops(j))
                op%x = real(it%x)
                op%y = real(it%y)
                op%family = ""
                if (it%kind == MATH_ITEM_TEXT) then
                    op%kind = MOP_TEXT
                    op%size = real(it%size)
                    op%w = real(it%w)
                    op%text = it%text
                    op%family = text_fam
                else if (it%kind == MATH_ITEM_GLYPH) then
                    op%kind = MOP_TEXT
                    op%glyph = it%glyph
                    op%size = real(it%size)
                    op%w = real(it%w)
                    op%text = ""
                    if (it%codepoint > 0) op%text = utf8_encode(it%codepoint)
                else
                    op%kind = MOP_RULE
                    op%w = real(it%w)
                    op%h = real(it%h)
                    op%text = ""
                end if
            end associate
        end do
    end subroutine math_equation

    subroutine measure_text(text, size, w, asc, desc)
        !! Normal text in the text family.
        character(*), intent(in) :: text
        real(dp), intent(in) :: size
        real(dp), intent(out) :: w, asc, desc
        real :: a, d, h
        w = ui_text_advance(text_fam, .false., .false., real(size), text)
        call ui_font_metrics(text_fam, .false., .false., real(size), a, d, h)
        asc = a
        desc = d
    end subroutine measure_text

    ! --- the equation tree as a math list ----------------------------------

    recursive integer function row(mt, a, k) result(head)
        !! The noads of node k in a list: a row's children in turn, any other
        !! node as one or more noads.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer :: tail, j
        head = MATHLIST_NULL
        tail = MATHLIST_NULL
        if (k < 1) return
        if (mt%nodes(k)%kind == M_ROW) then
            do j = 1, size(mt%nodes(k)%kids)
                call node(mt, a, mt%nodes(k)%kids(j), head, tail)
            end do
        else
            call node(mt, a, k, head, tail)
        end if
    end function row

    recursive subroutine node(mt, a, k, head, tail)
        !! The noads of node k appended to the list head..tail. Lists are
        !! built before a noad refers to them: building grows the arena.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer, intent(inout) :: head, tail
        integer :: id, j, body, sep, r1, r2, r3, g
        associate (n => mt%nodes(k))
            select case (n%kind)
            case (M_ROW)
                do j = 1, size(n%kids)
                    call node(mt, a, n%kids(j), head, tail)
                end do
            case (M_TEXT)
                call text(a, n%text, n%plain, n%bold, n%normal, trim(n%script), head, tail)
            case (M_FRAC)
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                if (n%linear) then
                    g = group(a, r1)
                    call append(a, head, tail, g)
                    g = char_noad(a, 47, MV_UPRIGHT)
                    call append(a, head, tail, g)
                    g = group(a, r2)
                    call append(a, head, tail, g)
                else
                    id = new_noad(a)
                    a%noads(id)%kind = NOAD_FRAC
                    a%noads(id)%num_id = r1
                    a%noads(id)%den_id = r2
                    a%noads(id)%fraction_rule = .not. n%no_bar
                    call append(a, head, tail, id)
                end if
            case (M_SUP, M_SUB, M_SUBSUP)
                id = base(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                r3 = MATHLIST_NULL
                if (n%kind == M_SUBSUP) r3 = row(mt, a, n%kids(3))
                if (n%kind == M_SUP) then
                    a%noads(id)%sup = list_field(r2)
                else
                    a%noads(id)%sub = list_field(r2)
                    if (n%kind == M_SUBSUP) a%noads(id)%sup = list_field(r3)
                end if
                call append(a, head, tail, id)
            case (M_PRE)
                ! scripts before the base: on an empty nucleus
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                r3 = row(mt, a, n%kids(3))
                id = new_noad(a)
                a%noads(id)%nucleus = list_field(MATHLIST_NULL)
                a%noads(id)%sub = list_field(r2)
                a%noads(id)%sup = list_field(r3)
                call append(a, head, tail, id)
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_RAD)
                r1 = row(mt, a, n%kids(1))
                r2 = MATHLIST_NULL
                if (.not. n%hide) r2 = row(mt, a, n%kids(2))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_RADICAL
                a%noads(id)%body_id = r1
                a%noads(id)%index_id = r2
                call append(a, head, tail, id)
            case (M_DELIM)
                body = MATHLIST_NULL
                sep = MATHLIST_NULL
                if (size(n%kids) > 1) then
                    ! elements between separators are inline math (Word)
                    g = new_noad(a)
                    a%noads(g)%kind = NOAD_STYLE
                    a%noads(g)%style = MS_TEXT
                    call append(a, body, sep, g)
                end if
                do j = 1, size(n%kids)
                    if (j > 1 .and. len_trim(n%sep) > 0) then
                        g = char_noad(a, first_cp(trim(n%sep)), MV_UPRIGHT)
                        call append(a, body, sep, g)
                    end if
                    r1 = row(mt, a, n%kids(j))
                    g = group(a, r1)
                    call append(a, body, sep, g)
                end do
                id = new_noad(a)
                a%noads(id)%kind = NOAD_FENCE
                a%noads(id)%body_id = body
                a%noads(id)%left_delim_cp = first_cp(trim(n%beg))
                a%noads(id)%right_delim_cp = first_cp(trim(n%end))
                call append(a, head, tail, id)
            case (M_NARY)
                r1 = row(mt, a, n%kids(1))
                r2 = MATHLIST_NULL
                r3 = MATHLIST_NULL
                if (.not. n%hide) then
                    if (.not. empty(mt, n%kids(2))) r2 = row(mt, a, n%kids(2))
                    if (.not. empty(mt, n%kids(3))) r3 = row(mt, a, n%kids(3))
                end if
                id = new_noad(a)
                a%noads(id)%kind = NOAD_OP
                a%noads(id)%atom_class = NOAD_OP
                a%noads(id)%nucleus = math_field_t(kind=FIELD_CHAR, codepoint=first_cp(n%text), &
                    variant=MV_UPRIGHT)
                a%noads(id)%limits = n%below
                if (r2 /= MATHLIST_NULL) a%noads(id)%sub = list_field(r2)
                if (r3 /= MATHLIST_NULL) a%noads(id)%sup = list_field(r3)
                call append(a, head, tail, id)
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_FUNC)
                ! the function name an operator, so a thin space follows it
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                id = group(a, r1)
                a%noads(id)%kind = NOAD_OP
                a%noads(id)%atom_class = NOAD_OP
                call append(a, head, tail, id)
                g = group(a, r2)
                call append(a, head, tail, g)
            case (M_ACC)
                r1 = row(mt, a, n%kids(1))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_ACC
                a%noads(id)%body_id = r1
                a%noads(id)%accent_cp = first_cp(n%text)
                call append(a, head, tail, id)
            case (M_BAR, M_GROUP)
                r1 = row(mt, a, n%kids(1))
                id = new_noad(a)
                a%noads(id)%kind = NOAD_OVER
                a%noads(id)%body_id = r1
                if (n%kind == M_BAR) then
                    a%noads(id)%accent_cp = merge(-2, -1, n%below)
                else
                    a%noads(id)%accent_cp = first_cp(n%text)
                    a%noads(id)%below = n%below
                end if
                call append(a, head, tail, id)
            case (M_LIMLOW, M_LIMUPP)
                r1 = row(mt, a, n%kids(1))
                r2 = row(mt, a, n%kids(2))
                id = group(a, r1)
                a%noads(id)%stack = .true.
                if (n%kind == M_LIMLOW) then
                    a%noads(id)%sub = list_field(r2)
                else
                    a%noads(id)%sup = list_field(r2)
                end if
                call append(a, head, tail, id)
            case (M_BOX)
                r1 = row(mt, a, n%kids(1))
                g = group(a, r1)
                call append(a, head, tail, g)
            case (M_MATRIX)
                block
                    integer, allocatable :: cells(:)
                    allocate (cells(max(1, n%rows) * max(1, n%cols)))
                    cells = MATHLIST_NULL
                    do j = 1, min(size(n%kids), size(cells))
                        cells(j) = row(mt, a, n%kids(j))
                    end do
                    id = new_noad(a)
                    a%noads(id)%kind = NOAD_MATRIX
                    a%noads(id)%matrix_nrows = max(1, n%rows)
                    a%noads(id)%matrix_ncols = max(1, n%cols)
                    call move_alloc(cells, a%noads(id)%matrix_cells)
                end block
                call append(a, head, tail, id)
            case (M_EQARR)
                call equation_array(mt, a, n%kids, id)
                call append(a, head, tail, id)
            end select
        end associate
    end subroutine node

    subroutine equation_array(mt, a, rows, id)
        !! Rows aligned at their & marks: the pieces between marks are
        !! columns, right and left aligned in turn.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: rows(:)
        integer, intent(out) :: id
        integer, allocatable :: heads(:), cells(:, :)
        integer :: nr, nc, i, j, cur, nxt, c, g
        logical :: marked
        nr = max(1, size(rows))
        allocate (heads(nr))
        heads = MATHLIST_NULL
        nc = 1
        marked = .false.
        do i = 1, size(rows)
            heads(i) = row(mt, a, rows(i))
            c = 1
            cur = heads(i)
            do while (cur /= MATHLIST_NULL)
                if (a%noads(cur)%kind == NOAD_GLUE) c = c + 1
                cur = a%noads(cur)%next
            end do
            nc = max(nc, c)
        end do
        marked = nc > 1
        allocate (cells(nc, nr))
        cells = MATHLIST_NULL
        do i = 1, size(rows)
            ! cut the row's list at its marks
            c = 1
            cur = heads(i)
            cells(1, i) = cur
            j = MATHLIST_NULL
            do while (cur /= MATHLIST_NULL)
                nxt = a%noads(cur)%next
                if (a%noads(cur)%kind == NOAD_GLUE) then
                    if (j /= MATHLIST_NULL) then
                        a%noads(j)%next = MATHLIST_NULL
                    else
                        cells(c, i) = MATHLIST_NULL
                    end if
                    c = c + 1
                    ! an empty atom before the piece, so a relation after a
                    ! mark keeps its space (TeX's {}= in align)
                    g = new_noad(a)
                    a%noads(g)%nucleus = list_field(MATHLIST_NULL)
                    a%noads(g)%next = nxt
                    cells(c, i) = g
                    j = MATHLIST_NULL
                else
                    j = cur
                end if
                cur = nxt
            end do
        end do
        id = new_noad(a)
        a%noads(id)%kind = NOAD_MATRIX
        a%noads(id)%matrix_nrows = nr
        a%noads(id)%matrix_ncols = nc
        a%noads(id)%matrix_align = marked
        a%noads(id)%matrix_cells = reshape(cells, [nr * nc])
    end subroutine equation_array

    integer function base(mt, a, k) result(id)
        !! The nucleus for scripts: a single character's own noad (so its
        !! italic correction and cut-ins count), else the row as a group.
        type(math_t), intent(in) :: mt
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: k
        integer :: head
        head = row(mt, a, k)
        if (head /= MATHLIST_NULL) then
            if (a%noads(head)%next == MATHLIST_NULL .and. a%noads(head)%kind == NOAD_ORD .and. &
                a%noads(head)%nucleus%kind == FIELD_CHAR .and. &
                a%noads(head)%sup%kind == 0 .and. a%noads(head)%sub%kind == 0) then
                id = head
                return
            end if
        end if
        id = group(a, head)
    end function base

    logical function empty(mt, k)
        type(math_t), intent(in) :: mt
        integer, intent(in) :: k
        empty = .true.
        if (k < 1) return
        if (mt%nodes(k)%kind /= M_ROW) then
            empty = .false.
        else
            empty = size(mt%nodes(k)%kids) == 0
        end if
    end function empty

    subroutine text(a, s, plain, bold, normal, script, head, tail)
        !! A math run: one noad per character, letters italic unless plain or
        !! in another alphabet, each with the class of its character; spaces
        !! count only in normal text.
        type(math_arena_t), intent(inout) :: a
        character(*), intent(in) :: s, script
        logical, intent(in) :: plain, bold, normal
        integer, intent(inout) :: head, tail
        integer :: pos, cp, variant, id
        if (normal) then
            ! normal text: one run in the text font, spaces and all
            if (len(s) == 0) return
            id = new_noad(a)
            a%noads(id)%nucleus%kind = FIELD_TEXT
            a%noads(id)%nucleus%text = s
            a%noads(id)%nucleus%variant = MV_UPRIGHT
            a%noads(id)%text_run = .true.
            call append(a, head, tail, id)
            return
        end if
        pos = 1
        do while (pos <= len(s))
            call utf8_next(s, pos, cp)
            if (cp == 32 .and. .not. normal) cycle
            if (cp == 38) then
                ! an alignment mark of an equation array
                id = new_noad(a)
                a%noads(id)%kind = NOAD_GLUE
                call append(a, head, tail, id)
                cycle
            end if
            variant = MV_UPRIGHT
            if (letter(cp)) then
                if (plain) then
                    variant = merge(MV_BOLD, MV_UPRIGHT, bold)
                else
                    variant = merge(MV_BOLDITALIC, MV_ITALIC, bold)
                end if
            else if (bold) then
                variant = MV_BOLD
            end if
            if (letter(cp) .or. (cp >= 48 .and. cp <= 57)) then
                select case (script)
                case ("script"); variant = MV_CAL
                case ("fraktur"); variant = MV_FRAK
                case ("double-struck"); variant = MV_BB
                case ("sans-serif"); variant = MV_SANS
                case ("monospace"); variant = MV_MONO
                end select
            end if
            id = char_noad(a, cp, variant)
            a%noads(id)%kind = max(0, min(7, symbol_class(cp) - 1))
            a%noads(id)%atom_class = a%noads(id)%kind
            call append(a, head, tail, id)
        end do
    end subroutine text

    pure logical function letter(cp)
        integer, intent(in) :: cp
        letter = (cp >= 65 .and. cp <= 90) .or. (cp >= 97 .and. cp <= 122) .or. &
            (cp >= int(z'391') .and. cp <= int(z'3C9'))
    end function letter

    integer function char_noad(a, cp, variant) result(id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: cp, variant
        id = new_noad(a)
        a%noads(id)%nucleus = math_field_t(kind=FIELD_CHAR, codepoint=cp, variant=variant)
    end function char_noad

    integer function group(a, head) result(id)
        !! An ordinary noad holding a list.
        type(math_arena_t), intent(inout) :: a
        integer, intent(in) :: head
        id = new_noad(a)
        a%noads(id)%nucleus = list_field(head)
    end function group

    type(math_field_t) function list_field(head) result(f)
        integer, intent(in) :: head
        f = math_field_t(kind=FIELD_LIST, list_id=head)
    end function list_field

    subroutine append(a, head, tail, id)
        type(math_arena_t), intent(inout) :: a
        integer, intent(inout) :: head, tail
        integer, intent(in) :: id
        if (id == MATHLIST_NULL) return
        if (head == MATHLIST_NULL) then
            head = id
        else
            a%noads(tail)%next = id
        end if
        tail = id
        do while (a%noads(tail)%next /= MATHLIST_NULL)
            tail = a%noads(tail)%next
        end do
    end subroutine append

    integer function first_cp(s) result(cp)
        !! The first character of s, 0 for an empty string (no delimiter).
        character(*), intent(in) :: s
        integer :: pos
        cp = 0
        if (len(s) == 0) return
        pos = 1
        call utf8_next(s, pos, cp)
    end function first_cp

end module office_math
