module office_bidi
    !! Arabic and Hebrew words as fonts draw them: Arabic letters in the
    !! contextual form (isolated, final, initial, medial) of the Unicode
    !! presentation forms, lam with alef as one ligature, and every word's
    !! characters in visual order, right to left.
    implicit none
    private

    public :: is_rtl_char, is_strong_ltr, rtl_visual

    ! joining of U+0621 to U+064A: 0 none, 1 right (joins the letter before
    ! only), 2 dual; and the isolated presentation form, which the final,
    ! initial and medial forms follow
    integer, parameter :: JOIN(1569:1610) = [0, 1, 1, 1, 1, 2, 1, 2, 1, 2, 2, 2, 2, 2, 1, 1, 1, 1, 2, 2, &
        2, 2, 2, 2, 2, 2, 0, 0, 0, 0, 0, 0, 2, 2, 2, 2, 2, 2, 2, 1, 1, 2]
    integer, parameter :: FORM(1569:1610) = [65152, 65153, 65155, 65157, 65159, 65161, 65165, 65167, &
        65171, 65173, 65177, 65181, 65185, 65189, 65193, 65195, 65197, 65199, 65201, 65205, 65209, &
        65213, 65217, 65221, 65225, 65229, 0, 0, 0, 0, 0, 0, 65233, 65237, 65241, 65245, 65249, 65253, &
        65257, 65261, 65263, 65265]

contains

    pure logical function is_rtl_char(c)
        !! Hebrew, Arabic, Syriac, Thaana and their presentation forms.
        integer, intent(in) :: c
        is_rtl_char = (c >= int(z'0590') .and. c <= int(z'08FF')) .or. &
            (c >= int(z'FB1D') .and. c <= int(z'FDFF')) .or. (c >= int(z'FE70') .and. c <= int(z'FEFF'))
    end function is_rtl_char

    pure logical function is_strong_ltr(c)
        !! Letters of left-to-right scripts (Latin, Greek, Cyrillic, CJK, ...).
        integer, intent(in) :: c
        is_strong_ltr = (c >= 65 .and. c <= 90) .or. (c >= 97 .and. c <= 122) .or. &
            (c >= 192 .and. c <= 591 .and. c /= 215 .and. c /= 247) .or. &
            (c >= int(z'0370') .and. c <= int(z'058F')) .or. (c >= int(z'0900') .and. c <= int(z'1FFF')) .or. &
            (c >= int(z'3040') .and. c <= int(z'D7AF'))
    end function is_strong_ltr

    function rtl_visual(s) result(t)
        !! UTF-8 word `s` of a right-to-left script shaped and reversed.
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer, allocatable :: cp(:), out(:)
        integer :: n, i, j, c, prev, next, k, m
        logical :: from_prev, to_next
        allocate (cp(len(s)), out(len(s)))
        n = 0
        i = 1
        do while (i <= len(s))
            n = n + 1
            cp(n) = decode(s, i)
        end do
        m = 0
        i = 1
        do while (i <= n)
            c = cp(i)
            prev = joining_neighbour(cp, n, i, -1)
            next = joining_neighbour(cp, n, i, 1)
            ! lam and alef: one ligature
            if (c == 1604 .and. i < n) then
                k = lam_alef(cp(i + 1))
                if (k > 0) then
                    from_prev = joins_after(prev)
                    m = m + 1
                    out(m) = k + merge(1, 0, from_prev)
                    i = i + 2
                    cycle
                end if
            end if
            if (c >= 1569 .and. c <= 1610) then
                if (FORM(c) > 0) then
                    from_prev = joins_after(prev)
                    to_next = JOIN(c) == 2 .and. joins_before(next)
                    k = FORM(c)
                    if (JOIN(c) == 0) then
                        c = k
                    else if (from_prev .and. to_next) then
                        c = k + 3
                    else if (to_next) then
                        c = k + 2
                    else if (from_prev) then
                        c = k + 1
                    else
                        c = k
                    end if
                end if
            end if
            m = m + 1
            out(m) = c
            i = i + 1
        end do
        t = ""
        ! marks after their letter: keep each letter with its marks when reversing
        j = m
        do while (j >= 1)
            k = j
            do while (k > 1 .and. is_mark(out(k)))
                k = k - 1
            end do
            do i = k, j
                t = t // encode(out(i))
            end do
            j = k - 1
        end do
    end function rtl_visual

    pure logical function is_mark(c)
        integer, intent(in) :: c
        is_mark = (c >= 1611 .and. c <= 1631) .or. c == 1648 .or. (c >= 1425 .and. c <= 1479)
    end function is_mark

    pure integer function joining_neighbour(cp, n, i, step) result(c)
        !! The letter before (step -1) or after (+1) i, skipping marks; 0 at
        !! the word's edge.
        integer, intent(in) :: cp(:), n, i, step
        integer :: j
        c = 0
        j = i + step
        do while (j >= 1 .and. j <= n)
            if (.not. is_mark(cp(j))) then
                c = cp(j)
                return
            end if
            j = j + step
        end do
    end function joining_neighbour

    pure logical function joins_after(c)
        !! Letter c connects to the letter that follows it.
        integer, intent(in) :: c
        joins_after = c == 1600
        if (c >= 1569 .and. c <= 1610) joins_after = JOIN(c) == 2
    end function joins_after

    pure logical function joins_before(c)
        !! Letter c connects to the letter before it.
        integer, intent(in) :: c
        joins_before = c == 1600
        if (c >= 1569 .and. c <= 1610) joins_before = JOIN(c) >= 1
    end function joins_before

    pure integer function lam_alef(c) result(k)
        !! The isolated lam-alef ligature for alef c, 0 for other letters.
        integer, intent(in) :: c
        select case (c)
        case (1570)
            k = 65269
        case (1571)
            k = 65271
        case (1573)
            k = 65273
        case (1575)
            k = 65275
        case default
            k = 0
        end select
    end function lam_alef

    integer function decode(s, i) result(c)
        character(*), intent(in) :: s
        integer, intent(inout) :: i
        integer :: b0, n, k
        b0 = iachar(s(i:i))
        if (b0 < 128) then
            n = 0
            c = b0
        else if (b0 >= 240) then
            n = 3
            c = iand(b0, 7)
        else if (b0 >= 224) then
            n = 2
            c = iand(b0, 15)
        else
            n = 1
            c = iand(b0, 31)
        end if
        do k = 1, n
            if (i + k > len(s)) exit
            c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
        end do
        i = i + n + 1
    end function decode

    function encode(u) result(s)
        integer, intent(in) :: u
        character(len=:), allocatable :: s
        if (u < 128) then
            s = achar(u)
        else if (u < 2048) then
            s = achar(192 + u / 64) // achar(128 + mod(u, 64))
        else if (u < 65536) then
            s = achar(224 + u / 4096) // achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        else
            s = achar(240 + u / 262144) // achar(128 + mod(u / 4096, 64)) // &
                achar(128 + mod(u / 64, 64)) // achar(128 + mod(u, 64))
        end if
    end function encode

end module office_bidi
