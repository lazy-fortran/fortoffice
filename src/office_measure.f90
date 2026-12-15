module office_measure
    !! Measurement of text by FortUI's fonts (fortfont on the desktop).
    use fortui, only: ui_text_advance, ui_font_metrics
    use office_layout, only: measurer_t
    implicit none
    private

    type, extends(measurer_t), public :: ui_measurer_t
    contains
        procedure :: advance => ui_advance
        procedure :: metrics => ui_metrics
    end type ui_measurer_t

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

end module office_measure
