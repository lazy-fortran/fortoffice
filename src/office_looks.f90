module office_looks
    !! What a sheet's conditional formats make of its cells: colour scales
    !! from the numbers of their ranges, expressions and comparisons
    !! calculated for each cell by fortsheet, their looks (fill, font colour,
    !! bold, italic) given in priority order, as Excel does; and a cell's
    !! look for drawing.
    use fortdoc, only: document_t, sheet_t, cell_look_t, cond_format_t, COND_SCALE, COND_EXPRESSION, &
        COND_CELL_IS, CELL_NUMBER, offset_formula
    use fortsheet, only: book_t, formula_value, value_t, compare_values, V_NUMBER, V_BOOL
    use office_calc, only: book_of
    implicit none
    private

    public :: condition_looks, cell_look

    ! cells evaluated for one workbook at most, so a sheet of many rules
    ! stays quick to open
    integer, parameter :: MAX_EVALUATIONS = 200000

contains

    subroutine condition_looks(d)
        !! The looks of every sheet's conditional formats, from the cells'
        !! current values, in d's sheets' `looks` (sorted by row and column).
        class(document_t), intent(inout) :: d
        type(book_t) :: b
        logical :: built
        integer :: k, budget
        if (.not. allocated(d%sheets)) return
        built = .false.
        budget = MAX_EVALUATIONS
        do k = 1, size(d%sheets)
            if (allocated(d%sheets(k)%looks)) deallocate (d%sheets(k)%looks)
            allocate (d%sheets(k)%looks(0))
            if (.not. allocated(d%sheets(k)%conds)) cycle
            if (size(d%sheets(k)%conds) == 0) cycle
            if (.not. built) then
                b = book_of(d)
                built = .true.
            end if
            call sheet_looks(d%sheets(k), b, k, budget)
        end do
    end subroutine condition_looks

    subroutine sheet_looks(s, b, sheet, budget)
        type(sheet_t), intent(inout) :: s
        type(book_t), intent(inout) :: b
        integer, intent(in) :: sheet
        integer, intent(inout) :: budget
        type(cell_look_t), allocatable :: looks(:)
        integer :: n, q, maxr, maxc, j
        allocate (looks(64))
        n = 0
        maxr = 0
        maxc = 0
        do j = 1, s%n_cells
            maxr = max(maxr, s%cells(j)%row)
            maxc = max(maxc, s%cells(j)%col)
        end do
        do q = 1, size(s%conds)
            select case (s%conds(q)%kind)
            case (COND_SCALE)
                call scale_looks(s%conds(q))
            case (COND_EXPRESSION, COND_CELL_IS)
                call rule_looks(s%conds(q))
            end select
        end do
        call sort_looks(looks(1:n))
        s%looks = looks(1:n)
    contains
        subroutine scale_looks(cf)
            !! Each number of the ranges coloured between the scale's points.
            type(cond_format_t), intent(in) :: cf
            real(8), allocatable :: values(:)
            real(8) :: at(3), t
            integer :: j2, i, p
            integer :: c3(3)
            if (cf%n_points < 2) return
            allocate (values(0))
            do j2 = 1, s%n_cells
                if (s%cells(j2)%kind /= CELL_NUMBER) cycle
                if (.not. inside(cf, s%cells(j2)%row, s%cells(j2)%col)) cycle
                values = [values, s%cells(j2)%value]
            end do
            if (size(values) == 0) return
            do p = 1, cf%n_points
                at(p) = point(cf, p, values)
            end do
            c3 = cf%point_colour
            do j2 = 1, s%n_cells
                if (s%cells(j2)%kind /= CELL_NUMBER) cycle
                if (.not. inside(cf, s%cells(j2)%row, s%cells(j2)%col)) cycle
                t = s%cells(j2)%value
                i = slot(s%cells(j2)%row, s%cells(j2)%col)
                if (looks(i)%fill >= 0) cycle
                if (cf%n_points == 2) then
                    looks(i)%fill = blend(c3(1), c3(2), fraction(t, at(1), at(2)))
                else if (t <= at(2)) then
                    looks(i)%fill = blend(c3(1), c3(2), fraction(t, at(1), at(2)))
                else
                    looks(i)%fill = blend(c3(2), c3(3), fraction(t, at(2), at(3)))
                end if
            end do
        end subroutine scale_looks

        subroutine rule_looks(cf)
            !! The rule's look on each cell of its ranges where it holds: an
            !! expression true, or the cell's value in the operator's relation
            !! to the formulas, each written for the first range's top left.
            type(cond_format_t), intent(in) :: cf
            integer :: g, r, c, r0, c0, i
            logical :: holds
            if (.not. allocated(cf%formula)) return
            r0 = cf%ranges(1, 1)
            c0 = cf%ranges(2, 1)
            do g = 1, size(cf%ranges, 2)
                ! rows to the last used one (whole columns stay cheap), and
                ! columns to the used ones or 64 past the range's first
                do r = cf%ranges(1, g), min(cf%ranges(3, g), max(maxr, cf%ranges(1, g)))
                    do c = cf%ranges(2, g), min(cf%ranges(4, g), max(maxc, cf%ranges(2, g) + 63))
                        if (budget <= 0) return
                        budget = budget - 1
                        if (cf%kind == COND_EXPRESSION) then
                            holds = truthy(formula_value(b, sheet, offset_formula(cf%formula, r - r0, c - c0)))
                        else
                            holds = compares(cf, r, c, r - r0, c - c0)
                        end if
                        if (.not. holds) cycle
                        i = slot(r, c)
                        if (looks(i)%fill < 0) looks(i)%fill = cf%fill
                        if (looks(i)%colour < 0) looks(i)%colour = cf%colour
                        if (looks(i)%bold < 0) looks(i)%bold = cf%bold
                        if (looks(i)%italic < 0) looks(i)%italic = cf%italic
                    end do
                end do
            end do
        end subroutine rule_looks

        logical function compares(cf, r, c, dr, dc) result(ok)
            !! cellIs: the cell's value against the formula(s).
            type(cond_format_t), intent(in) :: cf
            integer, intent(in) :: r, c, dr, dc
            type(value_t) :: v, a, z
            integer :: ab, az
            v = cell_value_of(r, c)
            a = formula_value(b, sheet, offset_formula(cf%formula, dr, dc))
            ab = compare_values(v, a)
            ok = .false.
            select case (trim(cf%operator))
            case ("equal"); ok = ab == 0
            case ("notEqual"); ok = ab /= 0
            case ("greaterThan"); ok = ab > 0
            case ("lessThan"); ok = ab < 0
            case ("greaterThanOrEqual"); ok = ab >= 0
            case ("lessThanOrEqual"); ok = ab <= 0
            case ("between", "notBetween")
                if (.not. allocated(cf%formula2)) return
                z = formula_value(b, sheet, offset_formula(cf%formula2, dr, dc))
                az = compare_values(v, z)
                ok = ab >= 0 .and. az <= 0
                if (trim(cf%operator) == "notBetween") ok = .not. ok
            end select
        end function compares

        type(value_t) function cell_value_of(r, c) result(v)
            integer, intent(in) :: r, c
            character(len=24) :: ref
            write (ref, '(a, i0)') column_name(c), r
            v = formula_value(b, sheet, trim(ref))
        end function cell_value_of

        integer function slot(r, c) result(i)
            !! The look of cell (r, c), added where there is none yet.
            integer, intent(in) :: r, c
            type(cell_look_t), allocatable :: grown(:)
            do i = n, 1, -1
                if (looks(i)%row == r .and. looks(i)%col == c) return
            end do
            if (n == size(looks)) then
                allocate (grown(2 * n))
                grown(1:n) = looks(1:n)
                call move_alloc(grown, looks)
            end if
            n = n + 1
            looks(n) = cell_look_t(row=r, col=c)
            i = n
        end function slot
    end subroutine sheet_looks

    logical function truthy(v)
        !! A formula's result as a condition: TRUE, or a number not 0.
        type(value_t), intent(in) :: v
        truthy = .false.
        select case (v%kind)
        case (V_BOOL)
            truthy = v%bool
        case (V_NUMBER)
            truthy = v%num /= 0
        end select
    end function truthy

    logical function inside(cf, r, c)
        type(cond_format_t), intent(in) :: cf
        integer, intent(in) :: r, c
        integer :: g
        inside = .false.
        do g = 1, size(cf%ranges, 2)
            if (r >= cf%ranges(1, g) .and. r <= cf%ranges(3, g) .and. c >= cf%ranges(2, g) .and. &
                c <= cf%ranges(4, g)) then
                inside = .true.
                return
            end if
        end do
    end function inside

    real(8) function point(cf, p, values) result(x)
        !! A scale point's value among the range's numbers.
        type(cond_format_t), intent(in) :: cf
        integer, intent(in) :: p
        real(8), intent(in) :: values(:)
        real(8), allocatable :: sorted(:)
        real(8) :: pos
        integer :: lo
        select case (trim(cf%point_kind(p)))
        case ("min"); x = minval(values)
        case ("max"); x = maxval(values)
        case ("num"); x = cf%point_value(p)
        case ("percent")
            x = minval(values) + (maxval(values) - minval(values)) * cf%point_value(p) / 100
        case ("percentile")
            ! Excel's PERCENTILE: interpolated between the sorted values
            sorted = values
            call sort_reals(sorted)
            pos = (size(sorted) - 1) * cf%point_value(p) / 100 + 1
            lo = max(1, min(size(sorted), int(pos)))
            x = sorted(lo)
            if (lo < size(sorted)) x = x + (pos - lo) * (sorted(lo + 1) - sorted(lo))
        case default
            x = merge(minval(values), maxval(values), p == 1)
        end select
    end function point

    real(8) function fraction(t, a, z)
        real(8), intent(in) :: t, a, z
        if (z <= a) then
            fraction = merge(0.0d0, 1.0d0, t <= a)
        else
            fraction = max(0.0d0, min(1.0d0, (t - a) / (z - a)))
        end if
    end function fraction

    integer function blend(a, z, f) result(c)
        !! The colour a share f of the way from a to z (0xRRGGBB).
        integer, intent(in) :: a, z
        real(8), intent(in) :: f
        integer :: k, ca, cz
        c = 0
        do k = 0, 2
            ca = iand(ishft(max(a, 0), -8 * k), 255)
            cz = iand(ishft(max(z, 0), -8 * k), 255)
            c = ior(c, ishft(nint(ca + f * (cz - ca)), 8 * k))
        end do
    end function blend

    subroutine sort_reals(a)
        real(8), intent(inout) :: a(:)
        real(8) :: v
        integer :: i, j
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

    subroutine sort_looks(a)
        !! Looks by row, then column, for cell_look's bisection.
        type(cell_look_t), intent(inout) :: a(:)
        type(cell_look_t) :: v
        integer :: i, j
        do i = 2, size(a)
            v = a(i)
            j = i - 1
            do while (j >= 1)
                if (a(j)%row < v%row .or. (a(j)%row == v%row .and. a(j)%col <= v%col)) exit
                a(j + 1) = a(j)
                j = j - 1
            end do
            a(j + 1) = v
        end do
    end subroutine sort_looks

    type(cell_look_t) function cell_look(s, r, c) result(look)
        !! The look conditional formats give cell (r, c) of s (-1: none).
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: r, c
        integer :: lo, hi, mid
        look = cell_look_t(row=r, col=c)
        if (.not. allocated(s%looks)) return
        lo = 1
        hi = size(s%looks)
        do while (lo <= hi)
            mid = (lo + hi) / 2
            if (s%looks(mid)%row < r .or. (s%looks(mid)%row == r .and. s%looks(mid)%col < c)) then
                lo = mid + 1
            else if (s%looks(mid)%row == r .and. s%looks(mid)%col == c) then
                look = s%looks(mid)
                return
            else
                hi = mid - 1
            end if
        end do
    end function cell_look

    function column_name(c) result(s)
        integer, intent(in) :: c
        character(len=:), allocatable :: s
        integer :: n
        s = ""
        n = c
        do while (n > 0)
            s = achar(iachar("A") + mod(n - 1, 26)) // s
            n = (n - 1) / 26
        end do
    end function column_name
end module office_looks
