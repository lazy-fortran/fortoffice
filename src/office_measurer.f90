module office_measurer
    !! What layout needs to know of fonts: advances, line metrics and
    !! whether a family is installed. The desktop measures with FortUI's
    !! fonts; tests and browsers bring their own.
    implicit none
    private

    type, abstract, public :: measurer_t
    contains
        procedure(advance_i), deferred :: advance
        procedure(metrics_i), deferred :: metrics
        procedure :: has_family => any_family
        procedure :: installed => any_family
    end type measurer_t

    abstract interface
        real function advance_i(self, family, bold, italic, size, text)
            import :: measurer_t
            class(measurer_t), intent(inout) :: self
            character(*), intent(in) :: family, text
            logical, intent(in) :: bold, italic
            real, intent(in) :: size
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

end module office_measurer
