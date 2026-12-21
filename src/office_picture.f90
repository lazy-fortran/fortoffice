module office_picture
    !! The pixels of a document's picture part: images and metafiles through
    !! fortimg, charts (DrawingML or OpenDocument) drawn from their chart part at the size they stand in.
    use iso_fortran_env, only: int8, int32
    use iso_c_binding, only: c_ptr, c_int, c_f_pointer
    use fortstd, only: str_to_bytes
    use fortimg, only: image_t, image_decode, metafile_decode, image_convert
    use fortooxml, only: document_t
    use office_metatext, only: metatext_install
    use office_chart, only: is_chart, chart_emf, model_emf
    use fortodf, only: odf_chart_read, is_odf_chart
    use fortdoc_chart, only: chart_t
    use fortstd, only: status_t
    use office_diagram, only: is_diagram, diagram_emf
    implicit none
    private

    public :: picture_decode, picture_part, picture_effects, picture_raster, picture_pixels
    public :: picture_work_t, picture_work

    type :: picture_work_t
        !! A raster picture decoded on a thread: the part's bytes and the
        !! image key (with its effects) in, pixels packed with ui_rgba out.
        character(len=:), allocatable :: data, key
        integer(int32), allocatable :: rgba(:, :)
        logical :: ok = .false.
    end type picture_work_t

contains

    subroutine picture_decode(d, data, w, h, img, status)
        !! Part `data` of document d shown w by h points.
        class(document_t), intent(in) :: d
        character(*), intent(in) :: data
        real, intent(in) :: w, h
        type(image_t), intent(out) :: img
        integer, intent(out) :: status
        integer(int8), allocatable :: emf(:)
        type(chart_t) :: chart
        type(status_t) :: st
        call metatext_install()
        if (is_odf_chart(data)) then
            call odf_chart_read(data, chart, st)
            call model_emf(chart, max(w, 10.0), max(h, 10.0), emf)
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else if (is_chart(data)) then
            call chart_emf(data, d%theme_colors, max(w, 10.0), max(h, 10.0), emf)
            ! about 150 dots per inch
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else if (is_diagram(data)) then
            call diagram_emf(data, d%theme_colors, max(w, 10.0), max(h, 10.0), emf)
            call metafile_decode(emf, img, status, max_side=max(64, nint(2.1 * max(w, h))))
        else
            call image_decode(str_to_bytes(data), img, status, upright=.true.)
        end if
    end subroutine picture_decode

    logical function picture_raster(data)
        !! A PNG or JPEG: decoded by fortimg alone, so on any thread (charts,
        !! diagrams and metafiles use the shared fonts).
        character(*), intent(in) :: data
        picture_raster = .false.
        if (len(data) >= 8) picture_raster = data(1:8) == achar(137) // "PNG" // achar(13) // &
            achar(10) // achar(26) // achar(10)
        if (len(data) >= 3) picture_raster = picture_raster .or. &
            data(1:3) == achar(255) // achar(216) // achar(255)
    end function picture_raster

    subroutine picture_pixels(img, key, rgba)
        !! A decoded picture with the effects its key lists, as FortUI pixels.
        type(image_t), intent(inout) :: img
        character(*), intent(in) :: key
        integer(int32), allocatable, intent(out) :: rgba(:, :)
        call picture_effects(img, key)
        call image_convert(img, 4)
        ! R, G, B, A bytes are ui_rgba's layout in memory: one block copy
        rgba = reshape(transfer(img%pixels, 0_int32, img%width * img%height), [img%width, img%height])
    end subroutine picture_pixels

    integer(c_int) function picture_work(data) bind(c)
        !! The thread of a picture_work_t.
        type(c_ptr), value :: data
        type(picture_work_t), pointer :: w
        type(image_t) :: img
        integer :: status
        call c_f_pointer(data, w)
        call image_decode(str_to_bytes(w%data), img, status, upright=.true.)
        if (status == 0) then
            call picture_pixels(img, w%key, w%rgba)
            w%ok = .true.
        end if
        deallocate (w%data)
        picture_work = 0
    end function picture_work

    function picture_part(key) result(part)
        !! The part an image key names: the key without its effects after `#`.
        character(*), intent(in) :: key
        character(len=:), allocatable :: part
        integer :: k
        k = index(key, "#")
        if (k == 0) then
            part = trim(key)
        else
            part = key(1:k - 1)
        end if
    end function picture_part

    pure logical function in_polygon(px, py, x, y)
        !! Whether (x, y) lies inside the polygon (px, py), by the even-odd rule.
        real, intent(in) :: px(:), py(:), x, y
        integer :: a, b
        in_polygon = .false.
        b = size(px)
        do a = 1, size(px)
            if ((py(a) > y) .neqv. (py(b) > y)) then
                if (x < px(a) + (px(b) - px(a)) * (y - py(a)) / (py(b) - py(a))) in_polygon = .not. in_polygon
            end if
            b = a
        end do
    end function in_polygon

    subroutine picture_effects(img, key)
        !! The effects an image key lists after `#` done to img, in
        !! PowerPoint's order: crop, colour change, brightness and contrast,
        !! grey, opacity, duotone, flips, quarter turns. img becomes RGBA.
        type(image_t), intent(inout) :: img
        character(*), intent(in) :: key
        character(len=:), allocatable :: fx, tok
        integer :: k, e, ios
        real :: crop(4), v(2)
        integer :: turns, amt, pair(2)
        real :: ramp(3)
        k = index(key, "#")
        if (k == 0) return
        fx = trim(key(k + 1:))
        call image_convert(img, 4)
        do while (len(fx) > 0)
            e = index(fx, ";")
            if (e == 0) e = len(fx) + 1
            tok = fx(1:e - 1)
            fx = fx(min(e + 1, len(fx) + 1):)
            if (len(tok) == 0) cycle
            select case (tok(1:1))
            case ("c")
                read (tok(3:), *, iostat=ios) crop
                if (ios == 0) call crop_image(img, crop)
            case ("l")
                read (tok(3:), *, iostat=ios) v
                if (ios == 0) call lum(img, v(1) / 100000.0, v(2) / 100000.0)
            case ("g")
                call gray(img)
            case ("k")
                read (tok(3:), *, iostat=ios) pair
                if (ios == 0) call change(img, pair(1), pair(2))
            case ("d")
                read (tok(3:), *, iostat=ios) pair
                if (ios == 0) call duotone(img, pair(1), pair(2))
            case ("e")
                read (tok(3:), *, iostat=ios) v
                if (ios == 0) call soften(img, v(1), v(2))
            case ("m")
                read (tok(3:), *, iostat=ios) ramp
                if (ios == 0) call fade(img, ramp(1), ramp(2), ramp(3))
            case ("a")
                read (tok(3:), *, iostat=ios) amt
                if (ios == 0) img%pixels(4, :, :) = int(nint(real(iand(int(img%pixels(4, :, :)), 255)) * &
                    max(0.0, min(1.0, amt / 100000.0))), kind(img%pixels))
            case ("h")
                img%pixels = img%pixels(:, img%width:1:-1, :)
            case ("v")
                img%pixels = img%pixels(:, :, img%height:1:-1)
            case ("r")
                read (tok(3:), *, iostat=ios) turns
                if (ios == 0) call turn(img, turns)
            case ("p")
                call mask(img, tok(3:))
            end select
        end do
    contains
        subroutine mask(im, list)
            !! Pixels outside the outline (x, y shares of the picture, in
            !! turn) made transparent, its edge smoothed by four samples a
            !! pixel.
            type(image_t), intent(inout) :: im
            character(*), intent(in) :: list
            real, allocatable :: v(:), px(:), py(:)
            integer :: n, i, j, s, inside, ios
            real :: x, y
            n = 1
            do i = 1, len(list)
                if (list(i:i) == ",") n = n + 1
            end do
            if (n < 6 .or. mod(n, 2) /= 0) return
            allocate (v(n))
            read (list, *, iostat=ios) v
            if (ios /= 0) return
            px = v(1::2) * im%width
            py = v(2::2) * im%height
            do j = 1, im%height
                do i = 1, im%width
                    inside = 0
                    do s = 0, 3
                        x = real(i - 1) + 0.25 + 0.5 * mod(s, 2)
                        y = real(j - 1) + 0.25 + 0.5 * (s / 2)
                        if (in_polygon(px, py, x, y)) inside = inside + 1
                    end do
                    if (inside == 4) cycle
                    im%pixels(4, i, j) = int(iand(int(im%pixels(4, i, j)), 255) * inside / 4, kind(im%pixels))
                end do
            end do
        end subroutine mask

        subroutine soften(im, sx, sy)
            !! Edges fading to transparent over the shares sx and sy of the
            !! width and height (a:softEdge).
            type(image_t), intent(inout) :: im
            real, intent(in) :: sx, sy
            integer :: x, y
            real :: k, u, v
            do y = 1, im%height
                v = (min(y - 0.5, im%height - y + 0.5) / im%height) / max(sy, 1.0e-6)
                do x = 1, im%width
                    u = (min(x - 0.5, im%width - x + 0.5) / im%width) / max(sx, 1.0e-6)
                    k = max(0.0, min(1.0, u, v))
                    if (k >= 1.0) cycle
                    im%pixels(4, x, y) = int(nint(iand(int(im%pixels(4, x, y)), 255) * k) - &
                        merge(256, 0, nint(iand(int(im%pixels(4, x, y)), 255) * k) > 127), kind(im%pixels))
                end do
            end do
        end subroutine soften
        subroutine fade(im, top, bottom, reach)
            !! Opacity from `top` at the first row to `bottom` at the share
            !! `reach` of the height, none below (a reflection's).
            type(image_t), intent(inout) :: im
            real, intent(in) :: top, bottom, reach
            integer :: x, y, q
            real :: t, k
            do y = 1, im%height
                t = (y - 0.5) / im%height
                k = 0.0
                if (t <= reach .and. reach > 0.0) k = top + (bottom - top) * t / reach
                do x = 1, im%width
                    q = nint(iand(int(im%pixels(4, x, y)), 255) * max(0.0, min(1.0, k)))
                    im%pixels(4, x, y) = int(merge(q - 256, q, q > 127), kind(im%pixels))
                end do
            end do
        end subroutine fade
        subroutine change(im, from, to)
            !! Pixels of colour `from` (within a few levels) turned into `to`,
            !! or made transparent when `to` is -1 (a:clrChange).
            type(image_t), intent(inout) :: im
            integer, intent(in) :: from, to
            integer :: x, y, ch, f(3), t(3), p(3)
            do ch = 1, 3
                f(ch) = iand(ishft(from, -8 * (3 - ch)), 255)
                t(ch) = iand(ishft(max(to, 0), -8 * (3 - ch)), 255)
            end do
            do y = 1, im%height
                do x = 1, im%width
                    p = iand(int(im%pixels(1:3, x, y)), 255)
                    if (any(abs(p - f) > 8)) cycle
                    if (to < 0) then
                        im%pixels(4, x, y) = 0
                    else
                        im%pixels(1:3, x, y) = int(merge(t - 256, t, t > 127), kind(im%pixels))
                    end if
                end do
            end do
        end subroutine change
        subroutine duotone(im, dark, light)
            !! Each pixel's luminance as the blend from `dark` at black to
            !! `light` at white (a:duotone).
            type(image_t), intent(inout) :: im
            integer, intent(in) :: dark, light
            integer :: x, y, ch, a(3), b(3), q
            real :: v
            do ch = 1, 3
                a(ch) = iand(ishft(dark, -8 * (3 - ch)), 255)
                b(ch) = iand(ishft(light, -8 * (3 - ch)), 255)
            end do
            do y = 1, im%height
                do x = 1, im%width
                    v = (0.299 * iand(int(im%pixels(1, x, y)), 255) + 0.587 * iand(int(im%pixels(2, x, y)), 255) + &
                        0.114 * iand(int(im%pixels(3, x, y)), 255)) / 255.0
                    do ch = 1, 3
                        q = nint(a(ch) + (b(ch) - a(ch)) * v)
                        im%pixels(ch, x, y) = int(merge(q - 256, q, q > 127), kind(im%pixels))
                    end do
                end do
            end do
        end subroutine duotone
        subroutine crop_image(im, c)
            !! The share c of each edge (left, top, right, bottom) cut off; a
            !! negative share pads that edge with transparent pixels, as
            !! PowerPoint shows a picture smaller than its frame.
            type(image_t), intent(inout) :: im
            real, intent(in) :: c(4)
            integer :: x0, y0, nw, nh, xa, xb, ya, yb
            integer(kind(im%pixels)), allocatable :: px(:, :, :)
            x0 = nint(c(1) * im%width)
            y0 = nint(c(2) * im%height)
            nw = im%width - x0 - nint(c(3) * im%width)
            nh = im%height - y0 - nint(c(4) * im%height)
            if (nw < 1 .or. nh < 1) return
            allocate (px(4, nw, nh))
            px = 0
            ! the part of the frame that the image covers
            xa = max(1, 1 - x0)
            xb = min(nw, im%width - x0)
            ya = max(1, 1 - y0)
            yb = min(nh, im%height - y0)
            if (xa <= xb .and. ya <= yb) px(:, xa:xb, ya:yb) = &
                im%pixels(:, xa + x0:xb + x0, ya + y0:yb + y0)
            call move_alloc(px, im%pixels)
            im%width = nw
            im%height = nh
        end subroutine crop_image
        subroutine lum(im, bright, contrast)
            !! Contrast about the middle grey and half the brightness added,
            !! in linear light: PowerPoint's washout (70 %, -70 %) keeps white
            !! and lifts a grey of 90 to 222 (PowerPoint 224).
            type(image_t), intent(inout) :: im
            real, intent(in) :: bright, contrast
            real :: c, table(0:255)
            integer :: x, y, ch, j
            do j = 0, 255
                c = real(j) / 255.0
                if (c <= 0.04045) then
                    c = c / 12.92
                else
                    c = ((c + 0.055) / 1.055)**2.4
                end if
                c = max(0.0, min(1.0, (c - 0.5) * (1.0 + contrast) + 0.5 + bright / 2.0))
                if (c <= 0.0031308) then
                    c = 12.92 * c
                else
                    c = 1.055 * c**(1.0 / 2.4) - 0.055
                end if
                table(j) = 255.0 * c
            end do
            do y = 1, im%height
                do x = 1, im%width
                    do ch = 1, 3
                        im%pixels(ch, x, y) = int(nint(table(iand(int(im%pixels(ch, x, y)), 255))), &
                            kind(im%pixels))
                    end do
                end do
            end do
        end subroutine lum
        subroutine gray(im)
            type(image_t), intent(inout) :: im
            integer :: x, y, g
            do y = 1, im%height
                do x = 1, im%width
                    g = nint(0.299 * iand(int(im%pixels(1, x, y)), 255) + 0.587 * iand(int(im%pixels(2, x, y)), &
                        255) + 0.114 * iand(int(im%pixels(3, x, y)), 255))
                    im%pixels(1:3, x, y) = int(g, kind(im%pixels))
                end do
            end do
        end subroutine gray
        subroutine turn(im, n)
            !! n quarter turns clockwise.
            type(image_t), intent(inout) :: im
            integer, intent(in) :: n
            integer(kind(im%pixels)), allocatable :: px(:, :, :)
            integer :: x, y, j
            do j = 1, modulo(n, 4)
                allocate (px(4, im%height, im%width))
                do y = 1, im%height
                    do x = 1, im%width
                        px(:, im%height - y + 1, x) = im%pixels(:, x, y)
                    end do
                end do
                call move_alloc(px, im%pixels)
                x = im%width
                im%width = im%height
                im%height = x
            end do
        end subroutine turn
    end subroutine picture_effects

end module office_picture
