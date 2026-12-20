module office_emf
    !! EMF metafiles written in tenths of a point, for the drawings fortoffice
    !! makes itself (charts, SmartArt): lines, polygons, rectangles, ellipses
    !! and text, which fortimg then turns into pixels like any metafile.
    use iso_fortran_env, only: int8
    use fortui, only: ui_text_advance
    implicit none
    private

    public :: emf_t, emf_begin, emf_end, line, polyline, polygon, rect, ellipse, text, text_color, advance

    type :: emf_t
        integer(int8), allocatable :: b(:)
        integer :: n = 0, records = 0, handles = 1
        ! the family of text, Calibri unless set
        character(len=64) :: font = "Calibri"
    end type emf_t

contains

    ! --- EMF records -----------------------------------------------------------

    subroutine emf_begin(e, w, h)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: w, h
        allocate (e%b(4096))
        e%n = 0
        ! the header: bounds, frame (0.01 mm), signature, version, sizes
        ! (patched at the end), device and millimetres
        call rec(e, 1, [i32(0), i32(0), i32(u(w) - 1), i32(u(h) - 1), i32(0), i32(0), &
            i32(nint(w * 2540.0 / 72.0)), i32(nint(h * 2540.0 / 72.0)), i32(int(z'464D4520')), &
            i32(int(z'00010000')), i32(0), i32(0), i16(0), i16(0), i32(0), i32(0), i32(0), &
            i32(u(w)), i32(u(h)), i32(nint(w * 25.4 / 72.0)), i32(nint(h * 25.4 / 72.0))])
        call rec(e, 37, [i32(int(z'80000008'))])     ! NULL_PEN
        call rec(e, 24, [i32(0)])                    ! black text
    end subroutine emf_begin

    subroutine emf_end(e)
        type(emf_t), intent(inout) :: e
        integer(int8) :: b(4)
        call rec(e, 14, [i32(0), i32(16), i32(20)])
        b = i32(e%n)
        e%b(49:52) = b
        b = i32(e%records)
        e%b(53:56) = b
        e%b(57:58) = i16(e%handles + 3)
    end subroutine emf_end

    subroutine line(e, x0, y0, x1, y1, color, width)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x0, y0, x1, y1, width
        integer, intent(in) :: color
        call polyline(e, [x0, x1], [y0, y1], color, width)
    end subroutine line

    subroutine polyline(e, x, y, color, width)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x(:), y(:), width
        integer, intent(in) :: color
        call pen(e, color, width)
        call rec(e, 87, [bounds(x, y), i32(size(x)), points16(x, y)])
        call rec(e, 37, [i32(int(z'80000008'))])
        call rec(e, 40, [i32(1)])
    end subroutine polyline

    subroutine polygon(e, x, y, color)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x(:), y(:)
        integer, intent(in) :: color
        call brush(e, color)
        call rec(e, 86, [bounds(x, y), i32(size(x)), points16(x, y)])
        call rec(e, 37, [i32(int(z'80000005'))])
        call rec(e, 40, [i32(2)])
    end subroutine polygon

    subroutine rect(e, x0, y0, x1, y1, color)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x0, y0, x1, y1
        integer, intent(in) :: color
        call polygon(e, [x0, x1, x1, x0], [y0, y0, y1, y1], color)
    end subroutine rect

    subroutine ellipse(e, x0, y0, x1, y1, color)
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x0, y0, x1, y1
        integer, intent(in) :: color
        call brush(e, color)
        call rec(e, 42, [i32(u(x0)), i32(u(y0)), i32(u(x1)), i32(u(y1))])
        call rec(e, 37, [i32(int(z'80000005'))])
        call rec(e, 40, [i32(2)])
    end subroutine ellipse

    subroutine pen(e, color, width)
        type(emf_t), intent(inout) :: e
        integer, intent(in) :: color
        real, intent(in) :: width
        call rec(e, 38, [i32(1), i32(0), i32(u(width)), i32(0), rgb(color)])
        call rec(e, 37, [i32(1)])
    end subroutine pen

    subroutine brush(e, color)
        type(emf_t), intent(inout) :: e
        integer, intent(in) :: color
        call rec(e, 39, [i32(2), i32(0), rgb(color), i32(0)])
        call rec(e, 37, [i32(2)])
    end subroutine brush

    subroutine text_color(e, color)
        !! The colour of the text drawn after, 0xRRGGBB.
        type(emf_t), intent(inout) :: e
        integer, intent(in) :: color
        call rec(e, 24, rgb(color))
    end subroutine text_color

    subroutine text(e, s, x, y, size, bold, escapement, halign, valign)
        !! `s` at (x, y): halign 0 left, 2 right, 6 centre of the point;
        !! valign 0 top, 1 middle, 2 baseline; turned by `escapement`.
        type(emf_t), intent(inout) :: e
        character(*), intent(in) :: s
        real, intent(in) :: x, y, size
        logical, intent(in) :: bold
        integer, intent(in) :: escapement, halign, valign
        integer(int8), allocatable :: face(:), str(:)
        integer :: n, k, align
        real :: yy, xx
        if (len_trim(s) == 0) return
        allocate (face(64))
        face = 0_int8
        do k = 1, min(32, len_trim(e%font))
            face(2 * k - 1) = int(iachar(e%font(k:k)), int8)
        end do
        call rec(e, 82, [i32(3), i32(-u(size)), i32(0), i32(escapement), i32(escapement), &
            i32(merge(700, 400, bold)), i32(0), i32(0), face])
        call rec(e, 37, [i32(3)])
        str = utf16(s, n)
        align = halign
        xx = x
        yy = y
        ! middle: from the top, half the cell up
        if (valign == 1) then
            if (escapement == 0) then
                yy = y - 0.62 * size
            else
                xx = x - 0.62 * size
            end if
        end if
        if (valign == 2) align = align + 24
        call rec(e, 22, [i32(align)])
        call rec(e, 84, [i32(0), i32(0), i32(0), i32(0), i32(1), i32(0), i32(0), i32(u(xx)), i32(u(yy)), &
            i32(n), i32(76), i32(0), i32(0), i32(0), i32(0), i32(0), i32(0), str])
        call rec(e, 40, [i32(3)])
    end subroutine text

    function utf16(s, n) result(b)
        !! UTF-8 s as UTF-16LE padded to 4 bytes; n units.
        character(*), intent(in) :: s
        integer, intent(out) :: n
        integer(int8), allocatable :: b(:)
        integer :: i, c, b0, k, m
        allocate (b(4 * len(s) + 4))
        b = 0_int8
        n = 0
        i = 1
        do while (i <= len(s))
            b0 = iachar(s(i:i))
            if (b0 < 128) then
                c = b0
                m = 0
            else if (b0 >= 224) then
                c = iand(b0, 15)
                m = 2
            else
                c = iand(b0, 31)
                m = 1
            end if
            do k = 1, m
                if (i + k <= len(s)) c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
            end do
            i = i + m + 1
            if (c > 65535) c = 63
            b(2 * n + 1:2 * n + 2) = i16(c)
            n = n + 1
        end do
        b = b(1:4 * ((2 * n + 3) / 4))
    end function utf16

    real function advance(s, size, bold, family)
        !! The width of s in points, in `family` (Calibri unless given).
        character(*), intent(in) :: s
        real, intent(in) :: size
        logical, intent(in) :: bold
        character(*), intent(in), optional :: family
        if (present(family)) then
            advance = ui_text_advance(family, bold, .false., size, s)
        else
            advance = ui_text_advance("Calibri", bold, .false., size, s)
        end if
        ! without any font installed: half an em a character, as wide as
        ! digits in most faces
        if (advance <= 0.0 .and. len_trim(s) > 0) advance = 0.5 * size * len_trim(s)
    end function advance

    subroutine rec(e, kind, body)
        type(emf_t), intent(inout) :: e
        integer, intent(in) :: kind
        integer(int8), intent(in) :: body(:)
        integer(int8), allocatable :: more(:)
        integer :: n
        n = 8 + size(body)
        if (e%n + n > size(e%b)) then
            allocate (more(2 * (e%n + n)))
            more(1:e%n) = e%b(1:e%n)
            call move_alloc(more, e%b)
        end if
        e%b(e%n + 1:e%n + 4) = i32(kind)
        e%b(e%n + 5:e%n + 8) = i32(n)
        e%b(e%n + 9:e%n + n) = body
        e%n = e%n + n
        e%records = e%records + 1
    end subroutine rec

    function bounds(x, y) result(b)
        real, intent(in) :: x(:), y(:)
        integer(int8) :: b(16)
        b = [i32(u(minval(x))), i32(u(minval(y))), i32(u(maxval(x))), i32(u(maxval(y)))]
    end function bounds

    function points16(x, y) result(b)
        real, intent(in) :: x(:), y(:)
        integer(int8), allocatable :: b(:)
        integer :: k
        allocate (b(4 * size(x)))
        do k = 1, size(x)
            b(4 * k - 3:4 * k) = [i16(u(x(k))), i16(u(y(k)))]
        end do
    end function points16

    pure integer function u(v)
        !! Points in the metafile's tenths of a point.
        real, intent(in) :: v
        u = nint(10.0 * v)
    end function u

    function rgb(color) result(b)
        !! 0xRRGGBB as a COLORREF.
        integer, intent(in) :: color
        integer(int8) :: b(4)
        b = i32(ior(ior(ishft(iand(color, 255), 16), iand(color, int(z'FF00'))), iand(ishft(color, -16), 255)))
    end function rgb

    pure function i32(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(4)
        integer :: k, x
        do k = 1, 4
            x = iand(ishft(v, -8 * (k - 1)), 255)
            if (x > 127) x = x - 256
            b(k) = int(x, int8)
        end do
    end function i32

    pure function i16(v) result(b)
        integer, intent(in) :: v
        integer(int8) :: b(2)
        integer :: k, x
        do k = 1, 2
            x = iand(ishft(v, -8 * (k - 1)), 255)
            if (x > 127) x = x - 256
            b(k) = int(x, int8)
        end do
    end function i16


end module office_emf
