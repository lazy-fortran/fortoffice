module office_math
    !! Equations of a document (fortmath math lists, whatever notation they
    !! were written in) laid out by fortmath from the MATH table
    !! of the math font (Cambria Math where installed, as in Word). The box
    !! gives glyphs by their index in that font, so stretched delimiters and
    !! size variants draw as Word draws them. Units are points, y grows
    !! downwards from the baseline.
    use iso_fortran_env, only: dp => real64
    use fortstd, only: utf8_encode, utf8_next
    use fortfont, only: font_t, font_open_file, font_has_math
    use fortui, only: ui_font_file, ui_text_advance, ui_font_metrics
    use fortui_measure, only: ui_font_used
    use fortmath_list, only: math_arena_t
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
    character(*), parameter :: CANDIDATES(7) = [character(24) :: "Cambria Math", "STIX Two Math", &
        "STIX Math", "Latin Modern Math", "DejaVu Math TeX Gyre", "Noto Sans Math", "TeX Gyre Termes Math"]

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
            ! the family itself, not a stand-in for it (DejaVu Sans for a
            ! missing Cambria Math has a MATH table but no math letters)
            if (.not. same_name(ui_font_used(trim(CANDIDATES(k)), .false., .false.), trim(CANDIDATES(k)))) cycle
            if (.not. font_open_file(font, path, 20, face)) cycle
            if (.not. font_has_math(font)) cycle
            family = trim(CANDIDATES(k))
            return
        end do
    end subroutine open_font

    subroutine math_equation(a, m, fam, head, size, display, b, text_family)
        !! The equation of math list `head` at `size` points, in display or
        !! inline style; normal text in `text_family` (Calibri without).
        type(math_arena_t), intent(in) :: a
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: fam
        integer, intent(in) :: head
        real, intent(in) :: size
        logical, intent(in) :: display
        type(mbox_t), intent(out) :: b
        character(*), intent(in), optional :: text_family
        type(math_box_t) :: box
        type(math_options_t) :: opt
        integer :: j
        call open_font()
        allocate (b%ops(0))
        if (len(family) == 0 .or. head < 1) return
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
        opt%row_pitch = 1.276_dp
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

    logical function same_name(a, b)
        !! Two family names alike but for case.
        character(*), intent(in) :: a, b
        integer :: k
        same_name = len_trim(a) == len_trim(b)
        if (.not. same_name) return
        do k = 1, len_trim(a)
            if (low(a(k:k)) /= low(b(k:k))) then
                same_name = .false.
                return
            end if
        end do
    contains
        character function low(c)
            character, intent(in) :: c
            low = c
            if (c >= "A" .and. c <= "Z") low = achar(iachar(c) + 32)
        end function low
    end function same_name

end module office_math
