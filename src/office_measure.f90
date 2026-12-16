module office_measure
    !! Measurement of text by FortUI's fonts (fortfont on the desktop).
    use fortui, only: ui_text_advance, ui_font_metrics
    use fortui_measure, only: ui_font_substitute
    use fortui_fonts, only: font_lookup
    use office_layout, only: measurer_t
    implicit none
    private

    type, extends(measurer_t), public :: ui_measurer_t
    contains
        procedure :: advance => ui_advance
        procedure :: metrics => ui_metrics
        procedure :: has_family => ui_has_family
        procedure :: installed => ui_installed
    end type ui_measurer_t

    ! families asked before, and whether they are installed
    character(len=64), save :: known(256)
    logical, save :: present_(256)
    integer, save :: n_known = 0

contains

    real function ui_advance(self, family, bold, italic, size, text) result(w)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family, text
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        w = ui_text_advance(family, bold, italic, size, text)
    end function ui_advance

    subroutine ui_metrics(self, family, bold, italic, size, ascent, descent, height)
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        real, intent(out) :: ascent, descent, height
        call ui_font_metrics(family, bold, italic, size, ascent, descent, height)
    end subroutine ui_metrics

    logical function ui_has_family(self, family) result(yes)
        !! Installed, or replaced by a metric-compatible font.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        integer :: k
        do k = 1, n_known
            if (known(k) == family) then
                yes = present_(k)
                return
            end if
        end do
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0 .or. len(ui_font_substitute(family)) > 0
        if (n_known < size(known)) then
            n_known = n_known + 1
            known(n_known) = family
            present_(n_known) = yes
        end if
    end function ui_has_family

    logical function ui_installed(self, family) result(yes)
        !! The family itself is installed, not a substitute for it.
        class(ui_measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        character(len=:), allocatable :: path
        call font_lookup(family, "", 0, path)
        yes = len(path) > 0
    end function ui_installed

end module office_measure
