module office_calc
    !! A workbook's formulas calculated by fortsheet after an edit, their
    !! results stored in the file as each format keeps them, so that the
    !! pages, other programs and agents see them without calculating.
    !! Formulas fortsheet cannot calculate (an unknown function, a cycle)
    !! keep the result the file had.
    use fortstd, only: status_t
    use fortdoc, only: document_t, sheet_t, CELL_NUMBER, CELL_STRING, CELL_BOOL, CELL_ERROR, CELL_EMPTY
    use fortooxml, only: xlsx_t, xlsx_set_results
    use fortodf, only: odt_t, ods_set_cell
    use fortsheet, only: book_t, book_add_sheet, book_calculate, sheet_set_formula, sheet_set_value, sheet_value, &
        value_t, number_value, text_value, bool_value, error_value, V_NUMBER, V_TEXT, V_BOOL, V_ERROR, V_EMPTY
    implicit none
    private
    public :: calculate_xlsx, calculate_ods, book_of

contains

    function book_of(d) result(b)
        !! d's sheets as a fortsheet workbook: formulas, and the values of
        !! the other cells.
        class(document_t), intent(in) :: d
        type(book_t) :: b
        integer :: k, j, s
        if (.not. allocated(d%sheets)) return
        do k = 1, size(d%sheets)
            s = book_add_sheet(b, sheet_name(d%sheets(k), k))
            do j = 1, d%sheets(k)%n_cells
                associate (c => d%sheets(k)%cells(j))
                    if (allocated(c%formula)) then
                        if (len(c%formula) > 0) then
                            call sheet_set_formula(b%sheets(s), c%row, c%col, c%formula)
                            cycle
                        end if
                    end if
                    select case (c%kind)
                    case (CELL_NUMBER)
                        call sheet_set_value(b%sheets(s), c%row, c%col, number_value(c%value))
                    case (CELL_BOOL)
                        call sheet_set_value(b%sheets(s), c%row, c%col, bool_value(c%value /= 0))
                    case (CELL_ERROR)
                        call sheet_set_value(b%sheets(s), c%row, c%col, error_value(text_of(c%text)))
                    case (CELL_STRING)
                        call sheet_set_value(b%sheets(s), c%row, c%col, text_value(text_of(c%text)))
                    end select
                end associate
            end do
        end do
    end function book_of

    subroutine calculate_xlsx(d, st)
        !! d's formulas calculated, the changed results stored.
        type(xlsx_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        type(book_t) :: b
        integer, allocatable :: rows(:), cols(:), kinds(:)
        real(8), allocatable :: nums(:)
        character(len=256), allocatable :: texts(:)
        integer :: k
        st = status_t()
        if (.not. allocated(d%sheets)) return
        b = book_of(d)
        call book_calculate(b)
        do k = 1, size(d%sheets)
            call changed(d%sheets(k), b, k, rows, cols, kinds, nums, texts)
            if (size(rows) == 0) cycle
            call xlsx_set_results(d, k, rows, cols, kinds, nums, texts, st)
            if (.not. st%ok()) return
        end do
    end subroutine calculate_xlsx

    subroutine calculate_ods(d, st)
        !! d's formulas calculated, the changed results stored.
        type(odt_t), intent(inout) :: d
        type(status_t), intent(out) :: st
        type(book_t) :: b
        integer, allocatable :: rows(:), cols(:), kinds(:)
        real(8), allocatable :: nums(:)
        character(len=256), allocatable :: texts(:)
        character(len=:), allocatable :: formula
        integer :: k, j, i
        st = status_t()
        if (.not. allocated(d%sheets)) return
        b = book_of(d)
        call book_calculate(b)
        do k = 1, size(d%sheets)
            call changed(d%sheets(k), b, k, rows, cols, kinds, nums, texts)
            do i = 1, size(rows)
                formula = ""
                do j = 1, d%sheets(k)%n_cells
                    if (d%sheets(k)%cells(j)%row == rows(i) .and. d%sheets(k)%cells(j)%col == cols(i)) &
                        formula = d%sheets(k)%cells(j)%formula
                end do
                call ods_set_cell(d, k, rows(i), cols(i), "=" // formula, st, kinds(i), nums(i), trim(texts(i)))
                if (.not. st%ok()) return
            end do
        end do
    end subroutine calculate_ods

    subroutine changed(s, b, k, rows, cols, kinds, nums, texts)
        !! The formula cells of sheet s whose calculated result in b's
        !! sheet k differs from the one s holds.
        type(sheet_t), intent(in) :: s
        type(book_t), intent(in) :: b
        integer, intent(in) :: k
        integer, allocatable, intent(out) :: rows(:), cols(:), kinds(:)
        real(8), allocatable, intent(out) :: nums(:)
        character(len=256), allocatable, intent(out) :: texts(:)
        type(value_t) :: v
        integer :: j, kind
        real(8) :: x
        character(len=:), allocatable :: t
        allocate (rows(0), cols(0), kinds(0), nums(0), texts(0))
        do j = 1, s%n_cells
            associate (c => s%cells(j))
                if (.not. allocated(c%formula)) cycle
                if (len(c%formula) == 0) cycle
                v = sheet_value(b%sheets(k), c%row, c%col)
                x = 0.0d0
                t = ""
                select case (v%kind)
                case (V_NUMBER)
                    kind = CELL_NUMBER
                    x = v%num
                case (V_TEXT)
                    kind = CELL_STRING
                    t = v%text
                case (V_BOOL)
                    kind = CELL_BOOL
                    x = merge(1.0d0, 0.0d0, v%bool)
                case (V_ERROR)
                    ! what fortsheet cannot calculate keeps the file's result
                    if (v%text == "#NAME?" .or. v%text == "#CIRC!") cycle
                    kind = CELL_ERROR
                    t = v%text
                case default
                    kind = CELL_NUMBER
                end select
                if (c%kind == kind) then
                    if (kind == CELL_NUMBER .or. kind == CELL_BOOL) then
                        if (c%value == x) cycle
                    else if (text_of(c%text) == t) then
                        cycle
                    end if
                end if
                rows = [rows, c%row]
                cols = [cols, c%col]
                kinds = [kinds, kind]
                nums = [nums, x]
                texts = [character(len=256) :: texts, t]
            end associate
        end do
    end subroutine changed

    function sheet_name(s, k) result(name)
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: k
        character(len=:), allocatable :: name
        character(len=12) :: t
        if (allocated(s%name)) then
            name = s%name
        else
            write (t, '("Sheet", i0)') k
            name = trim(t)
        end if
    end function sheet_name

    function text_of(s) result(t)
        character(len=:), allocatable, intent(in) :: s
        character(len=:), allocatable :: t
        t = ""
        if (allocated(s)) t = s
    end function text_of
end module office_calc
