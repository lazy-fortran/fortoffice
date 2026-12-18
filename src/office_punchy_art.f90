module office_punchy_art
    !! Punchy's parts, a punch card with a face: drawn once (anti-aliased, 4 x
    !! 4 samples a pixel) and packed into one texture, which the window
    !! uploads once and animates as sprites.
    use iso_fortran_env, only: int32
    implicit none
    private

    public :: part_t, punchy_atlas, PART_SCALE
    integer, parameter, public :: P_BODY = 1, P_EYE = 2, P_HOLE = 3, P_BROW = 4, P_CHEEK = 5, &
        P_ARM = 6, P_HAND = 7, P_LEG = 8, P_SHOE = 9, P_HAT = 10, P_Z = 11, P_Q = 12, P_SPARK = 13, &
        P_LAMP = 14, P_EAR = 15, P_SHADOW = 16, P_SHEET = 17, P_BIT = 18, N_PARTS = 22

    ! texture pixels per unit; the card is 160 x 70 units
    real, parameter :: PART_SCALE = 3.0, S = PART_SCALE
    real, parameter :: PI = 3.14159265

    type :: part_t
        integer :: w = 0, h = 0             ! texture pixels
        real :: px = 0.0, py = 0.0          ! the point it turns about, in units
        real :: u0 = 0.0, v0 = 0.0, u1 = 0.0, v1 = 0.0   ! its place in the atlas
        real, allocatable :: c(:, :, :)     ! premultiplied rgba(4, w, h), 0 to 1
    end type part_t

    real, parameter :: CARD(3) = [243, 231, 192], EDGE(3) = [146, 122, 78], PRINT(3) = [214, 196, 152], &
        HOLE(3) = [46, 39, 35], CHEEK(3) = [239, 140, 130], HAT(3) = [247, 192, 38], &
        HATEDGE(3) = [176, 122, 18], ZC(3) = [92, 112, 168], QC(3) = [214, 88, 60], SHOE(3) = [120, 84, 54]
    real, parameter :: CONFETTI(3, 0:4) = reshape([242.0, 89.0, 89.0, 77.0, 166.0, 242.0, 250.0, 204.0, 51.0, &
        102.0, 204.0, 115.0, 191.0, 115.0, 230.0], [3, 5])

contains

    subroutine punchy_atlas(parts, atlas)
        !! The parts and the texture holding them, rows of parts by height,
        !! 2 pixels apart; colours straight (not premultiplied), ui_rgba packed.
        type(part_t), allocatable, intent(out) :: parts(:)
        integer(int32), allocatable, intent(out) :: atlas(:, :)
        integer, parameter :: W = 1024
        integer :: order(N_PARTS), k, j, x, y, shelf, h, i, a
        integer :: px(N_PARTS), py(N_PARTS)
        real :: c(4)
        call make_parts(parts)
        ! tallest first
        order = [(k, k = 1, N_PARTS)]
        do k = 2, N_PARTS
            j = k
            do while (j > 1)
                if (parts(order(j - 1))%h >= parts(order(j))%h) exit
                order([j - 1, j]) = order([j, j - 1])
                j = j - 1
            end do
        end do
        x = 1
        y = 1
        shelf = 0
        do k = 1, N_PARTS
            associate (p => parts(order(k)))
                if (x + p%w + 1 > W) then
                    x = 1
                    y = y + shelf + 2
                    shelf = 0
                end if
                px(order(k)) = x
                py(order(k)) = y
                x = x + p%w + 2
                shelf = max(shelf, p%h)
            end associate
        end do
        h = y + shelf + 1
        allocate (atlas(W, h))
        atlas = 0
        do k = 1, N_PARTS
            associate (p => parts(k))
                p%u0 = real(px(k) - 1) / W
                p%v0 = real(py(k) - 1) / h
                p%u1 = real(px(k) - 1 + p%w) / W
                p%v1 = real(py(k) - 1 + p%h) / h
                do j = 1, p%h
                    do i = 1, p%w
                        c = p%c(:, i, j)
                        if (c(4) <= 0.0) cycle
                        a = nint(255.0 * c(4))
                        atlas(px(k) + i - 1, py(k) + j - 1) = rgba(nint(255.0 * c(1) / c(4)), &
                            nint(255.0 * c(2) / c(4)), nint(255.0 * c(3) / c(4)), a)
                    end do
                end do
                deallocate (p%c)
            end associate
        end do
    end subroutine punchy_atlas

    pure integer(int32) function rgba(r, g, b, a)
        !! As ui_rgba packs it: bytes R, G, B, A in memory.
        integer, intent(in) :: r, g, b, a
        integer :: top
        top = iand(a, 255)
        if (top > 127) top = top - 256
        rgba = int(iand(r, 255), int32) + ishft(int(iand(g, 255), int32), 8) + &
            ishft(int(iand(b, 255), int32), 16) + ishft(int(top, int32), 24)
    end function rgba

    subroutine make_parts(parts)
        !! Every part of Punchy drawn in texture pixels.
        type(part_t), allocatable, intent(out) :: parts(:)
        integer :: r, k
        real :: x, y
        allocate (parts(N_PARTS))
        ! the card: a cut corner, printed digit marks, a few punched columns
        call new_part(parts(P_BODY), 160.0, 70.0, 80.0, 35.0)
        call fill(parts(P_BODY), card_poly(160.0, 70.0, 14.0, 0.0), EDGE, 1.0)
        call fill(parts(P_BODY), card_poly(160.0, 70.0, 14.0, 1.6), CARD, 1.0)
        do r = 0, 9
            do k = 0, 34
                x = 9.0 + 4.2 * k
                y = 8.0 + 5.6 * r
                if (x > 40.0 .and. x < 120.0 .and. y > 10.0 .and. y < 60.0) cycle
                if (x + y < 26.0) cycle
                call fill(parts(P_BODY), rrect(x, y, x + 1.4, y + 2.6, 0.5), PRINT, 1.0)
            end do
        end do
        do k = 0, 3
            do r = 0, 9
                if (mod(7 * k + 3 * r, 5) /= 0) cycle
                x = 132.0 + 4.2 * k
                y = 8.0 + 5.6 * r
                call fill(parts(P_BODY), rrect(x - 0.3, y - 0.6, x + 1.7, y + 3.2, 0.6), HOLE, 1.0)
            end do
        end do
        ! an eye: a punched hole with a glint
        call new_part(parts(P_EYE), 11.0, 17.0, 5.5, 8.5)
        call fill(parts(P_EYE), rrect(1.0, 1.0, 10.0, 16.0, 3.0), HOLE, 1.0)
        call fill(parts(P_EYE), ellipse(3.8, 4.6, 1.7, 1.9), [255.0, 255.0, 255.0], 0.95)
        ! a mouth hole
        call new_part(parts(P_HOLE), 6.0, 6.0, 3.0, 3.0)
        call fill(parts(P_HOLE), rrect(0.6, 0.6, 5.4, 5.4, 1.2), HOLE, 1.0)
        call new_part(parts(P_BROW), 13.0, 4.0, 6.5, 2.0)
        call fill(parts(P_BROW), capsule(2.0, 2.0, 11.0, 2.0, 1.4), HOLE, 1.0)
        call new_part(parts(P_CHEEK), 13.0, 8.0, 6.5, 4.0)
        call fill(parts(P_CHEEK), ellipse(6.5, 4.0, 5.5, 3.2), CHEEK, 0.45)
        ! a paper strip arm or leg, turning about its first end
        call new_part(parts(P_ARM), 24.0, 7.0, 3.5, 3.5)
        call fill(parts(P_ARM), capsule(3.5, 3.5, 20.5, 3.5, 3.4), EDGE, 1.0)
        call fill(parts(P_ARM), capsule(3.5, 3.5, 20.5, 3.5, 2.2), CARD, 1.0)
        call new_part(parts(P_HAND), 11.0, 11.0, 5.5, 5.5)
        call fill(parts(P_HAND), ellipse(5.5, 5.5, 5.0, 5.0), EDGE, 1.0)
        call fill(parts(P_HAND), ellipse(5.5, 5.5, 3.8, 3.8), CARD, 1.0)
        call new_part(parts(P_LEG), 7.0, 20.0, 3.5, 3.5)
        call fill(parts(P_LEG), capsule(3.5, 3.5, 3.5, 16.5, 3.3), EDGE, 1.0)
        call fill(parts(P_LEG), capsule(3.5, 3.5, 3.5, 16.5, 2.1), CARD, 1.0)
        call new_part(parts(P_SHOE), 16.0, 8.0, 6.0, 4.0)
        call fill(parts(P_SHOE), ellipse(8.0, 4.0, 7.5, 3.6), SHOE, 1.0)
        call fill(parts(P_SHOE), ellipse(6.0, 2.8, 2.5, 0.9), [255.0, 255.0, 255.0], 0.35)
        ! a hard hat
        call new_part(parts(P_HAT), 56.0, 26.0, 28.0, 24.0)
        call fill(parts(P_HAT), half_ellipse(28.0, 20.0, 20.0, 18.0), HATEDGE, 1.0)
        call fill(parts(P_HAT), half_ellipse(28.0, 20.0, 18.5, 16.5), HAT, 1.0)
        call fill(parts(P_HAT), rrect(1.0, 19.0, 55.0, 25.0, 2.5), HATEDGE, 1.0)
        call fill(parts(P_HAT), rrect(2.0, 20.0, 54.0, 24.0, 2.0), HAT, 1.0)
        call fill(parts(P_HAT), rrect(25.5, 3.0, 30.5, 20.0, 1.5), HATEDGE, 1.0)
        call new_part(parts(P_Z), 12.0, 12.0, 6.0, 6.0)
        call stroke(parts(P_Z), [2.0, 10.0, 2.0, 10.0], [2.0, 2.0, 10.0, 10.0], 1.4, ZC)
        call new_part(parts(P_Q), 14.0, 22.0, 7.0, 11.0)
        call stroke(parts(P_Q), arc_x(7.0, 7.0, 5.0, 200.0, 430.0, 12), arc_y(7.0, 7.0, 5.0, 200.0, 430.0, 12), &
            1.7, QC)
        call stroke(parts(P_Q), [8.7, 7.0, 7.0], [11.7, 13.0, 15.0], 1.7, QC)
        call fill(parts(P_Q), ellipse(7.0, 19.0, 1.9, 1.9), QC, 1.0)
        do k = 0, 4
            call new_part(parts(P_BIT + k), 5.0, 7.0, 2.5, 3.5)
            call fill(parts(P_BIT + k), rrect(0.5, 0.5, 4.5, 6.5, 0.8), CONFETTI(:, k), 1.0)
        end do
        call new_part(parts(P_SHEET), 16.0, 11.0, 8.0, 5.5)
        call fill(parts(P_SHEET), rrect(0.5, 0.5, 15.5, 10.5, 1.0), EDGE, 1.0)
        call fill(parts(P_SHEET), rrect(1.3, 1.3, 14.7, 9.7, 0.6), CARD, 1.0)
        call fill(parts(P_SHEET), rrect(3.0, 3.5, 5.0, 6.5, 0.4), HOLE, 1.0)
        call fill(parts(P_SHEET), rrect(8.0, 4.5, 10.0, 7.5, 0.4), HOLE, 1.0)
        call new_part(parts(P_SPARK), 12.0, 12.0, 6.0, 6.0)
        call fill(parts(P_SPARK), star(6.0, 6.0, 5.8, 1.5), [255.0, 210.0, 70.0], 1.0)
        call new_part(parts(P_LAMP), 8.0, 8.0, 4.0, 4.0)
        call fill(parts(P_LAMP), ellipse(4.0, 4.0, 3.8, 3.8), [255.0, 220.0, 90.0], 0.35)
        call fill(parts(P_LAMP), rrect(2.6, 2.4, 5.4, 5.6, 0.8), [255.0, 214.0, 60.0], 1.0)
        ! a dog-eared corner, folded over the top right
        call new_part(parts(P_EAR), 20.0, 20.0, 20.0, 0.0)
        call fill(parts(P_EAR), tri(0.0, 0.0, 20.0, 20.0, 0.0, 20.0), EDGE, 1.0)
        call fill(parts(P_EAR), tri(2.0, 3.0, 16.5, 18.5, 2.0, 18.5), [228.0, 212.0, 168.0], 1.0)
        call new_part(parts(P_SHADOW), 120.0, 12.0, 60.0, 6.0)
        call fill(parts(P_SHADOW), ellipse(60.0, 6.0, 56.0, 4.5), [0.0, 0.0, 0.0], 0.16)
    end subroutine make_parts

    subroutine new_part(p, wu, hu, px, py)
        !! An empty part wu x hu units turning about (px, py).
        type(part_t), intent(out) :: p
        real, intent(in) :: wu, hu, px, py
        p%w = nint(wu * S)
        p%h = nint(hu * S)
        p%px = px
        p%py = py
        allocate (p%c(4, p%w, p%h))
        p%c = 0.0
    end subroutine new_part

    subroutine fill(p, xy, col, alpha)
        !! Polygon xy(2, n) in part units, nonzero rule, 4 x 4 samples a pixel.
        type(part_t), intent(inout) :: p
        real, intent(in) :: xy(:, :), col(3), alpha
        integer :: i, j, i0, i1, j0, j1, a, bb, hits
        real :: x, y, cov
        i0 = max(1, floor(minval(xy(1, :)) * S))
        i1 = min(p%w, ceiling(maxval(xy(1, :)) * S) + 1)
        j0 = max(1, floor(minval(xy(2, :)) * S))
        j1 = min(p%h, ceiling(maxval(xy(2, :)) * S) + 1)
        do j = j0, j1
            do i = i0, i1
                hits = 0
                do bb = 0, 3
                    do a = 0, 3
                        x = (real(i - 1) + (a + 0.5) / 4.0) / S
                        y = (real(j - 1) + (bb + 0.5) / 4.0) / S
                        if (inside(xy, x, y)) hits = hits + 1
                    end do
                end do
                if (hits == 0) cycle
                cov = alpha * hits / 16.0
                p%c(1:3, i, j) = col / 255.0 * cov + p%c(1:3, i, j) * (1.0 - cov)
                p%c(4, i, j) = cov + p%c(4, i, j) * (1.0 - cov)
            end do
        end do
    end subroutine fill

    subroutine stroke(p, xs, ys, r, col)
        type(part_t), intent(inout) :: p
        real, intent(in) :: xs(:), ys(:), r, col(3)
        integer :: k
        do k = 1, size(xs) - 1
            call fill(p, capsule(xs(k), ys(k), xs(k + 1), ys(k + 1), r), col, 1.0)
        end do
    end subroutine stroke

    pure logical function inside(xy, x, y)
        real, intent(in) :: xy(:, :), x, y
        integer :: k, n, w, k2
        n = size(xy, 2)
        w = 0
        do k = 1, n
            k2 = mod(k, n) + 1
            if (xy(2, k) <= y) then
                if (xy(2, k2) > y .and. side(k, k2) > 0.0) w = w + 1
            else
                if (xy(2, k2) <= y .and. side(k, k2) < 0.0) w = w - 1
            end if
        end do
        inside = w /= 0
    contains
        pure real function side(i, j)
            integer, intent(in) :: i, j
            side = (xy(1, j) - xy(1, i)) * (y - xy(2, i)) - (x - xy(1, i)) * (xy(2, j) - xy(2, i))
        end function side
    end function inside

    ! --- shapes (units) ---------------------------------------------------------

    function card_poly(w, h, cut, t) result(xy)
        real, intent(in) :: w, h, cut, t
        real, allocatable :: xy(:, :)
        real :: c
        c = cut + t * (sqrt(2.0) - 1.0)
        xy = reshape([c, t, w - t, t, w - t, h - t, t, h - t, t, c], [2, 5])
    end function card_poly

    function rrect(x0, y0, x1, y1, r) result(xy)
        real, intent(in) :: x0, y0, x1, y1, r
        real, allocatable :: xy(:, :)
        real :: cx(4), cy(4), a
        integer :: k, j
        cx = [x1 - r, x1 - r, x0 + r, x0 + r]
        cy = [y0 + r, y1 - r, y1 - r, y0 + r]
        allocate (xy(2, 4 * 7))
        do k = 1, 4
            do j = 0, 6
                a = (-90.0 + 90.0 * (k - 1) + 15.0 * j) * PI / 180.0
                xy(:, 7 * (k - 1) + j + 1) = [cx(k) + r * cos(a), cy(k) + r * sin(a)]
            end do
        end do
    end function rrect

    function ellipse(cx, cy, rx, ry) result(xy)
        real, intent(in) :: cx, cy, rx, ry
        real, allocatable :: xy(:, :)
        integer :: k
        allocate (xy(2, 40))
        do k = 1, 40
            xy(:, k) = [cx + rx * cos(2 * PI * k / 40.0), cy + ry * sin(2 * PI * k / 40.0)]
        end do
    end function ellipse

    function half_ellipse(cx, cy, rx, ry) result(xy)
        real, intent(in) :: cx, cy, rx, ry
        real, allocatable :: xy(:, :)
        integer :: k
        allocate (xy(2, 21))
        do k = 0, 20
            xy(:, k + 1) = [cx - rx * cos(PI * k / 20.0), cy - ry * sin(PI * k / 20.0)]
        end do
    end function half_ellipse

    function capsule(x0, y0, x1, y1, r) result(xy)
        real, intent(in) :: x0, y0, x1, y1, r
        real, allocatable :: xy(:, :)
        real :: a, b
        integer :: k
        a = atan2(y1 - y0, x1 - x0)
        allocate (xy(2, 26))
        do k = 0, 12
            b = a - PI / 2 + PI * k / 12.0
            xy(:, k + 1) = [x1 + r * cos(b), y1 + r * sin(b)]
            xy(:, k + 14) = [x0 + r * cos(b + PI), y0 + r * sin(b + PI)]
        end do
    end function capsule

    function tri(x0, y0, x1, y1, x2, y2) result(xy)
        real, intent(in) :: x0, y0, x1, y1, x2, y2
        real, allocatable :: xy(:, :)
        xy = reshape([x0, y0, x1, y1, x2, y2], [2, 3])
    end function tri

    function star(cx, cy, ro, ri) result(xy)
        real, intent(in) :: cx, cy, ro, ri
        real, allocatable :: xy(:, :)
        integer :: k
        real :: r, a
        allocate (xy(2, 8))
        do k = 0, 7
            r = merge(ro, ri, mod(k, 2) == 0)
            a = -PI / 2 + PI * k / 4.0
            xy(:, k + 1) = [cx + r * cos(a), cy + r * sin(a)]
        end do
    end function star

    function arc_x(cx, cy, r, a0, a1, n) result(x)
        real, intent(in) :: cx, cy, r, a0, a1
        integer, intent(in) :: n
        real :: x(n)
        integer :: k
        do k = 1, n
            x(k) = cx + r * cos((a0 + (a1 - a0) * (k - 1) / (n - 1)) * PI / 180.0)
        end do
    end function arc_x

    function arc_y(cx, cy, r, a0, a1, n) result(y)
        real, intent(in) :: cx, cy, r, a0, a1
        integer, intent(in) :: n
        real :: y(n)
        integer :: k
        do k = 1, n
            y(k) = cy + r * sin((a0 + (a1 - a0) * (k - 1) / (n - 1)) * PI / 180.0)
        end do
    end function arc_y

end module office_punchy_art
