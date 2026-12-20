module office_measurer
    !! What layout needs to know of fonts: advances, line metrics and
    !! whether a family is installed. The desktop measures with FortUI's
    !! fonts; tests and browsers bring their own.
    implicit none
    private

    type, abstract, public :: measurer_t
        ! lines set as PowerPoint sets them, not with Word's font metrics
        logical :: powerpoint = .false.
    contains

        procedure(advance_i), deferred :: advance
        procedure(metrics_i), deferred :: metrics
        procedure :: has_family => any_family
        procedure :: installed => any_family
        procedure :: covers => any_char
        procedure :: stretch => no_stretch
    end type measurer_t

    abstract interface
        real function advance_i(self, family, bold, italic, size, text, kern)
            !! The width of `text`, with `kern` the font's pair kerning.
            import :: measurer_t
            class(measurer_t), intent(inout) :: self
            character(*), intent(in) :: family, text
            logical, intent(in) :: bold, italic
            real, intent(in) :: size
            logical, intent(in), optional :: kern
        end function advance_i
        subroutine metrics_i(self, family, bold, italic, size, ascent, descent, height)
            import :: measurer_t
            class(measurer_t), intent(inout) :: self
            character(*), intent(in) :: family
            logical, intent(in) :: bold, italic
            real, intent(in) :: size
            real, intent(out) :: ascent, descent, height
        end subroutine metrics_i
    end interface

contains

    logical function any_family(self, family)
        !! Whether `family` or a metric-compatible substitute is installed
        !! (`installed`: the family itself); measurers without fonts accept
        !! every family.
        class(measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        any_family = .true.
    end function any_family

    logical function any_char(self, family, codepoint)
        !! Whether the font that draws `family` has a glyph for `codepoint`;
        !! measurers without fonts have them all.
        class(measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        integer, intent(in) :: codepoint
        any_char = .true.
        if (len(family) < 0 .or. codepoint < 0) any_char = .false.
    end function any_char

    real function no_stretch(self, family, bold) result(s)
        !! The width a family's stand-in is scaled to, as a factor: 1 for
        !! measurers that draw every family in its own font.
        class(measurer_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold
        s = 1.0
        if (len(family) < 0 .or. bold) s = 1.0
    end function no_stretch

end module office_measurer
