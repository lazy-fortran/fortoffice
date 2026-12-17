module office_hyphen_data
    !! Hyphenation patterns compiled into the program where the build fetched
    !! them (packaging/fetch_hyphen.sh, then -DFORTOFFICE_HYPHEN); without
    !! them only the system's dictionaries hyphenate.
    use fortstd, only: builder_t
    implicit none
    private

    public :: embedded_patterns, embedded_notices

contains

    subroutine embedded_patterns(tag, text, left, right)
        !! The patterns of language `tag` ("de", "en-US", ...), one per line,
        !! "" when the program has none; the fewest letters before and after
        !! a hyphen.
        character(*), intent(in) :: tag
        character(len=:), allocatable, intent(out) :: text
        integer, intent(out) :: left, right
        type(builder_t) :: b
        left = 2
        right = 2
        select case (tag)
#ifdef FORTOFFICE_HYPHEN
#include "hyphen_data.inc"
#endif
        case default
            continue
        end select
        text = b%str()
    contains
        subroutine add(s)
            !! Patterns separated by spaces, as lines.
            character(*), intent(in) :: s
            integer :: i
            do i = 1, len(s)
                if (s(i:i) == " ") then
                    call b%add(achar(10))
                else
                    call b%add(s(i:i))
                end if
            end do
            call b%add(achar(10))
        end subroutine add
    end subroutine embedded_patterns

    function embedded_notices() result(text)
        !! The titles, copyrights and licences of the compiled-in patterns.
        character(len=:), allocatable :: text
        type(builder_t) :: b
#ifdef FORTOFFICE_HYPHEN
#include "hyphen_notices.inc"
#endif
        text = b%str()
    contains
        subroutine note(s)
            character(*), intent(in) :: s
            call b%add(s // achar(10))
        end subroutine note
    end function embedded_notices

end module office_hyphen_data
