module office_anim
    !! Slide animations as a show plays them: how an effect changes a shape
    !! at a moment, from the behaviours PowerPoint stores (visibility,
    !! filters such as fade and wipe, keyed values of the shape's centre,
    !! size and rotation given as formulas, scale, rotation and motion
    !! paths), with their easing, repeats and reversal.
    use fortdoc, only: effect_t, motion_t
    implicit none
    private

    type, public :: look_t
        !! How a shape shows: at all, its opacity, its move (points), its
        !! scale and turn (degrees clockwise) about its centre, and a filter
        !! revealing it (`filter` "" none) that far (0 nothing, 1 whole).
        logical :: shown = .true.
        real :: alpha = 1.0, dx = 0.0, dy = 0.0, sx = 1.0, sy = 1.0, turn = 0.0
        character(len=40) :: filter = ""
        real :: progress = 1.0
        ! colour changes of its text (1), fill (2) and outline (3): towards
        ! a colour (-1 none) that far, and by hue (degrees), saturation and
        ! lightness (shares)
        integer :: colour_to(3) = -1
        real :: colour_mix(3) = 0.0, hsl(3, 3) = 0.0
    end type look_t

    public :: effect_look, effect_end, anim_eval, filter_rects, recolour

contains

    integer function effect_end(fx) result(ms)
        !! When effect fx ends, in ms after its click.
        type(effect_t), intent(in) :: fx
        integer :: j
        ms = fx%start_ms
        if (.not. allocated(fx%motions)) return
        do j = 1, size(fx%motions)
            associate (m => fx%motions(j))
                if (m%repeats >= 1000.0) cycle
                ms = max(ms, fx%start_ms + m%start_ms + nint(m%dur_ms * m%repeats * merge(2, 1, m%reverse)))
            end associate
        end do
    end function effect_end

    subroutine effect_look(fx, t, box, slide_w, slide_h, look)
        !! Effect fx's change of `look` at t ms after its click (huge for
        !! long after), for a shape whose frame is box (x, y, width,
        !! height in points) on a slide slide_w by slide_h points.
        type(effect_t), intent(in) :: fx
        real, intent(in) :: t, box(4), slide_w, slide_h
        type(look_t), intent(inout) :: look
        real :: local, p, v, base(4)
        integer :: j
        logical :: ended
        local = t - real(fx%start_ms)
        ! an entrance hides its shape until it starts
        if (local < 0.0) then
            if (fx%class == "entr") look%shown = .false.
            return
        end if
        if (.not. allocated(fx%motions)) return
        base = [(box(1) + 0.5 * box(3)) / slide_w, (box(2) + 0.5 * box(4)) / slide_h, box(3) / slide_w, &
            box(4) / slide_h]
        do j = 1, size(fx%motions)
            associate (m => fx%motions(j))
                if (local < real(m%start_ms)) cycle
                call progress(m, local - real(m%start_ms), p, ended)
                select case (m%kind)
                case ("set")
                    if (m%attr == "style.visibility" .and. allocated(m%values)) then
                        if (size(m%values) > 0) look%shown = trim(m%values(1)) /= "hidden"
                    end if
                case ("filter")
                    if (ended) then
                        if (m%out) look%shown = .false.
                    else
                        call reveal(trim(m%filter), merge(1.0 - p, p, m%out))
                    end if
                case ("anim")
                    v = value_at(m, p, base)
                    select case (trim(m%attr))
                    case ("ppt_x")
                        look%dx = look%dx + (v - base(1)) * slide_w
                    case ("ppt_y")
                        look%dy = look%dy + (v - base(2)) * slide_h
                    case ("ppt_w")
                        if (base(3) > 0.0) look%sx = look%sx * v / base(3)
                    case ("ppt_h")
                        if (base(4) > 0.0) look%sy = look%sy * v / base(4)
                    case ("r", "style.rotation")
                        look%turn = look%turn + v
                    case ("style.opacity")
                        look%alpha = look%alpha * max(0.0, min(1.0, v))
                    case ("drawProgress")
                        if (.not. ended) call reveal("wipe(right)", max(0.0, min(1.0, v)))
                    end select
                case ("scale")
                    call scaled(m, p)
                case ("rotate")
                    look%turn = look%turn + m%turn_by * p
                case ("motion")
                    if (allocated(m%path)) call moved(m%path, p)
                case ("colour")
                    call coloured(m, p)
                end select
            end associate
        end do
    contains
        subroutine reveal(filter, q)
            !! A filter reveals the shape to q; fades and dissolves as opacity.
            character(*), intent(in) :: filter
            real, intent(in) :: q
            if (filter == "fade" .or. index(filter, "dissolve") == 1 .or. index(filter, "randombar") == 1 .or. &
                index(filter, "wheel") == 1 .or. index(filter, "wedge") == 1 .or. index(filter, "image") == 1) then
                look%alpha = look%alpha * max(0.0, min(1.0, q))
            else
                look%filter = filter
                look%progress = max(0.0, min(1.0, q))
            end if
        end subroutine reveal

        subroutine coloured(m, p)
            !! A colour change of the text, fill or outline, p of the way.
            type(motion_t), intent(in) :: m
            real, intent(in) :: p
            integer :: k
            select case (trim(m%attr))
            case ("style.color")
                k = 1
            case ("fillcolor", "fill.color")
                k = 2
            case ("stroke.color")
                k = 3
            case default
                return
            end select
            if (m%colour_to >= 0) then
                look%colour_to(k) = m%colour_to
                look%colour_mix(k) = p
            else
                look%hsl(:, k) = look%hsl(:, k) + m%hsl_by * p
            end if
        end subroutine coloured

        subroutine scaled(m, p)
            type(motion_t), intent(in) :: m
            real, intent(in) :: p
            real :: a(2), b(2)
            a = [1.0, 1.0]
            b = a
            if (all(m%scale_from >= 0.0)) a = m%scale_from
            if (all(m%scale_to >= 0.0)) b = m%scale_to
            if (all(m%scale_by >= 0.0)) b = a * m%scale_by
            look%sx = look%sx * (a(1) + (b(1) - a(1)) * p)
            look%sy = look%sy * (a(2) + (b(2) - a(2)) * p)
        end subroutine scaled

        subroutine moved(path, p)
            !! The motion path's point at p (shares of the slide from the
            !! shape's place).
            real, intent(in) :: path(:, :)
            real, intent(in) :: p
            real :: xy(2)
            xy = path_point(path, p)
            look%dx = look%dx + xy(1) * slide_w
            look%dy = look%dy + xy(2) * slide_h
        end subroutine moved
    end subroutine effect_look

    subroutine progress(m, local, p, ended)
        !! Behaviour m's eased progress p (0 to 1) at `local` ms after its
        !! start, with its repeats and reversal; `ended` once it is over.
        type(motion_t), intent(in) :: m
        real, intent(in) :: local
        real, intent(out) :: p
        logical, intent(out) :: ended
        real :: cycle, total, a, b, r
        ended = .false.
        if (m%dur_ms <= 0) then
            p = 1.0
            ended = .true.
            return
        end if
        cycle = real(m%dur_ms) * merge(2.0, 1.0, m%reverse)
        total = cycle * m%repeats
        if (local >= total) then
            ended = .true.
            p = merge(0.0, 1.0, m%reverse)
            if (.not. m%reverse .and. m%repeats /= real(nint(m%repeats))) &
                p = m%repeats - real(int(m%repeats))
            return
        end if
        p = modulo(local, cycle) / real(m%dur_ms)
        if (p > 1.0) p = 2.0 - p
        ! SMIL's acceleration and deceleration at constant mean speed
        a = max(0.0, m%accel)
        b = max(0.0, m%decel)
        if (a + b > 1.0) then
            a = a / (a + b)
            b = 1.0 - a
        end if
        if (a + b <= 0.0) return
        r = 1.0 / (1.0 - 0.5 * a - 0.5 * b)
        if (p < a) then
            p = r * p * p / (2.0 * a)
        else if (p <= 1.0 - b) then
            p = r * (p - 0.5 * a)
        else
            p = 1.0 - r * (1.0 - p)**2 / (2.0 * b)
        end if
    end subroutine progress

    real function value_at(m, p, base) result(v)
        !! An anim behaviour's value at progress p: between its key times,
        !! or from, to and by; `base` the shape's #ppt_x, #ppt_y, #ppt_w and
        !! #ppt_h.
        type(motion_t), intent(in) :: m
        real, intent(in) :: p, base(4)
        real :: a, b, u
        integer :: k, n
        logical :: ok
        v = attr_base(m%attr, base)
        n = 0
        if (allocated(m%times)) n = size(m%times)
        if (n > 0) then
            k = 1
            do while (k < n)
                if (m%times(k + 1) > p) exit
                k = k + 1
            end do
            u = 0.0
            if (k < n) then
                if (m%times(k + 1) > m%times(k)) u = (p - m%times(k)) / (m%times(k + 1) - m%times(k))
            end if
            u = max(0.0, min(1.0, u))
            a = anim_eval(m%values(k), base, u, ok)
            if (.not. ok) a = v
            if (len_trim(m%formulas(k)) > 0) then
                a = anim_eval(m%formulas(k), base, u, ok, a)
                if (.not. ok) a = v
            end if
            if (k == n .or. m%discrete .or. len_trim(m%formulas(k)) > 0) then
                v = a
                return
            end if
            b = anim_eval(m%values(k + 1), base, u, ok)
            if (.not. ok) b = v
            v = a + (b - a) * u
            return
        end if
        a = v
        if (len_trim(m%from) > 0) a = anim_eval(m%from, base, p, ok)
        if (len_trim(m%to) > 0) then
            b = anim_eval(m%to, base, p, ok)
        else if (len_trim(m%by) > 0) then
            b = a + anim_eval(m%by, base, p, ok)
        else
            b = a
        end if
        v = a + (b - a) * p
    end function value_at

    real function attr_base(attr, base) result(v)
        !! An attribute's value before the effect.
        character(*), intent(in) :: attr
        real, intent(in) :: base(4)
        select case (trim(attr))
        case ("ppt_x"); v = base(1)
        case ("ppt_y"); v = base(2)
        case ("ppt_w"); v = base(3)
        case ("ppt_h"); v = base(4)
        case ("style.opacity"); v = 1.0
        case default; v = 0.0
        end select
    end function attr_base

    real function anim_eval(text, base, dollar, ok, own) result(v)
        !! A formula of PowerPoint's animations: numbers, + - * / ^, unary
        !! minus, brackets, #ppt_x, #ppt_y, #ppt_w, #ppt_h (`base`), $
        !! (`dollar`), pi, e and the functions sin, cos, tan, asin, acos,
        !! atan, sqrt, abs, ln, exp, min, max, floor, ceil and rand; `own`
        !! stands for the key's value in a key formula. `ok` false where
        !! it does not parse.
        character(*), intent(in) :: text
        real, intent(in) :: base(4), dollar
        logical, intent(out) :: ok
        real, intent(in), optional :: own
        integer :: at
        double precision :: r
        at = 1
        ok = .true.
        r = sum_of()
        call blanks()
        if (at <= len_trim(text)) ok = .false.
        v = real(r)
        if (.not. ok) v = 0.0
    contains
        recursive double precision function sum_of() result(r)
            double precision :: b
            r = product_of()
            do
                call blanks()
                if (at > len(text)) return
                select case (text(at:at))
                case ("+")
                    at = at + 1
                    b = product_of()
                    r = r + b
                case ("-")
                    at = at + 1
                    b = product_of()
                    r = r - b
                case default
                    return
                end select
            end do
        end function sum_of

        recursive double precision function product_of() result(r)
            double precision :: b
            r = power_of()
            do
                call blanks()
                if (at > len(text)) return
                select case (text(at:at))
                case ("*")
                    at = at + 1
                    b = power_of()
                    r = r * b
                case ("/")
                    at = at + 1
                    b = power_of()
                    if (b /= 0.0d0) then
                        r = r / b
                    else
                        r = 0.0d0
                    end if
                case default
                    return
                end select
            end do
        end function product_of

        recursive double precision function power_of() result(r)
            double precision :: b
            r = unary()
            call blanks()
            if (at <= len(text)) then
                if (text(at:at) == "^") then
                    at = at + 1
                    b = power_of()
                    if (r > 0.0d0 .or. b == dble(nint(b))) then
                        r = r**b
                    else
                        r = 0.0d0
                    end if
                end if
            end if
        end function power_of

        recursive double precision function unary() result(r)
            call blanks()
            if (at <= len(text)) then
                if (text(at:at) == "-") then
                    at = at + 1
                    r = -unary()
                    return
                end if
                if (text(at:at) == "+") then
                    at = at + 1
                    r = unary()
                    return
                end if
            end if
            r = atom()
        end function unary

        recursive double precision function atom() result(r)
            integer :: s, ios
            double precision :: a, b
            character(len=:), allocatable :: name
            r = 0.0d0
            call blanks()
            if (at > len(text)) then
                ok = .false.
                return
            end if
            select case (text(at:at))
            case ("(")
                at = at + 1
                r = sum_of()
                call expect(")")
            case ("$")
                at = at + 1
                r = dollar
            case ("#")
                s = at
                at = at + 1
                do while (at <= len(text))
                    if (index("abcdefghijklmnopqrstuvwxyz_", text(at:at)) == 0) exit
                    at = at + 1
                end do
                select case (text(s:at - 1))
                case ("#ppt_x"); r = base(1)
                case ("#ppt_y"); r = base(2)
                case ("#ppt_w"); r = base(3)
                case ("#ppt_h"); r = base(4)
                case default; ok = .false.
                end select
            case ("0":"9", ".")
                s = at
                do while (at <= len(text))
                    if (index("0123456789.", text(at:at)) == 0) then
                        if (at > s .and. (text(at:at) == "e" .or. text(at:at) == "E")) then
                            if (at < len(text)) then
                                if (index("0123456789+-", text(at + 1:at + 1)) > 0) then
                                    at = at + 2
                                    cycle
                                end if
                            end if
                        end if
                        exit
                    end if
                    at = at + 1
                end do
                read (text(s:at - 1), *, iostat=ios) r
                if (ios /= 0) ok = .false.
            case ("a":"z", "A":"Z")
                s = at
                do while (at <= len(text))
                    if (index("abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ", text(at:at)) == 0) exit
                    at = at + 1
                end do
                name = text(s:at - 1)
                select case (name)
                case ("pi"); r = acos(-1.0d0)
                case ("e"); r = exp(1.0d0)
                case ("value", "val")
                    if (present(own)) then
                        r = own
                    else
                        ok = .false.
                    end if
                case ("min", "max")
                    call expect("(")
                    a = sum_of()
                    call expect(",")
                    b = sum_of()
                    call expect(")")
                    r = merge(min(a, b), max(a, b), name == "min")
                case ("rand")
                    call expect("(")
                    a = sum_of()
                    call expect(")")
                    call random_number(b)
                    r = a * b
                case default
                    call expect("(")
                    a = sum_of()
                    call expect(")")
                    select case (name)
                    case ("sin"); r = sin(a)
                    case ("cos"); r = cos(a)
                    case ("tan"); r = tan(a)
                    case ("asin"); r = asin(max(-1.0d0, min(1.0d0, a)))
                    case ("acos"); r = acos(max(-1.0d0, min(1.0d0, a)))
                    case ("atan"); r = atan(a)
                    case ("sqrt"); r = sqrt(max(0.0d0, a))
                    case ("abs"); r = abs(a)
                    case ("ln"); r = log(max(tiny(1.0d0), a))
                    case ("exp"); r = exp(min(700.0d0, a))
                    case ("floor"); r = floor(a)
                    case ("ceil"); r = ceiling(a)
                    case default; ok = .false.
                    end select
                end select
            case default
                ok = .false.
                at = len(text) + 1
            end select
        end function atom

        subroutine expect(c)
            character, intent(in) :: c
            call blanks()
            if (at <= len(text)) then
                if (text(at:at) == c) then
                    at = at + 1
                    return
                end if
            end if
            ok = .false.
        end subroutine expect

        subroutine blanks()
            do while (at <= len(text))
                if (text(at:at) /= " ") exit
                at = at + 1
            end do
        end subroutine blanks
    end function anim_eval

    function path_point(path, p) result(xy)
        !! The point at share p of the length of a motion path's points.
        real, intent(in) :: path(:, :), p
        real :: xy(2), total, goal, seg
        integer :: j
        xy = 0.0
        if (size(path, 2) == 0) return
        xy = path(:, 1)
        total = 0.0
        do j = 2, size(path, 2)
            total = total + norm2(path(:, j) - path(:, j - 1))
        end do
        if (total <= 0.0) return
        goal = max(0.0, min(1.0, p)) * total
        do j = 2, size(path, 2)
            seg = norm2(path(:, j) - path(:, j - 1))
            if (goal <= seg .and. seg > 0.0) then
                xy = path(:, j - 1) + (path(:, j) - path(:, j - 1)) * goal / seg
                return
            end if
            goal = goal - seg
        end do
        xy = path(:, size(path, 2))
    end function path_point

    subroutine filter_rects(filter, q, box, rects, n)
        !! The parts of box (x, y, width, height) a filter shows at q (0
        !! nothing, 1 whole), up to six rectangles; shapes PowerPoint cuts
        !! round (circle, diamond, plus) open as boxes do.
        character(*), intent(in) :: filter
        real, intent(in) :: q, box(4)
        real, intent(out) :: rects(4, 6)
        integer, intent(out) :: n
        real :: x, y, w, h
        integer :: k
        character(len=:), allocatable :: kind, dir
        x = box(1)
        y = box(2)
        w = box(3)
        h = box(4)
        n = 1
        rects(:, 1) = box
        k = index(filter, "(")
        if (k > 0) then
            kind = filter(:k - 1)
            dir = filter(k + 1:len_trim(filter) - 1)
        else
            kind = trim(filter)
            dir = ""
        end if
        select case (kind)
        case ("wipe", "slide", "strips")
            select case (dir)
            case ("up", "fromBottom", "upLeft", "upRight")
                rects(:, 1) = [x, y + h * (1.0 - q), w, h * q]
            case ("left", "fromRight")
                rects(:, 1) = [x + w * (1.0 - q), y, w * q, h]
            case ("right", "fromLeft")
                rects(:, 1) = [x, y, w * q, h]
            case default
                rects(:, 1) = [x, y, w, h * q]
            end select
        case ("barn")
            select case (dir)
            case ("inVertical")
                n = 2
                rects(:, 1) = [x, y, 0.5 * w * q, h]
                rects(:, 2) = [x + w - 0.5 * w * q, y, 0.5 * w * q, h]
            case ("inHorizontal")
                n = 2
                rects(:, 1) = [x, y, w, 0.5 * h * q]
                rects(:, 2) = [x, y + h - 0.5 * h * q, w, 0.5 * h * q]
            case ("outHorizontal")
                rects(:, 1) = [x, y + 0.5 * h * (1.0 - q), w, h * q]
            case default
                rects(:, 1) = [x + 0.5 * w * (1.0 - q), y, w * q, h]
            end select
        case ("blinds", "checkerboard")
            n = 6
            do k = 1, 6
                if (dir == "vertical" .or. dir == "across") then
                    rects(:, k) = [x + (k - 1) * w / 6.0, y, q * w / 6.0, h]
                else
                    rects(:, k) = [x, y + (k - 1) * h / 6.0, w, q * h / 6.0]
                end if
            end do
        case ("box", "circle", "diamond", "plus")
            if (dir == "in") then
                ! the edges first, closing towards the centre
                n = 4
                rects(:, 1) = [x, y, w, 0.5 * h * q]
                rects(:, 2) = [x, y + h - 0.5 * h * q, w, 0.5 * h * q]
                rects(:, 3) = [x, y, 0.5 * w * q, h]
                rects(:, 4) = [x + w - 0.5 * w * q, y, 0.5 * w * q, h]
            else
                rects(:, 1) = [x + 0.5 * w * (1.0 - q), y + 0.5 * h * (1.0 - q), w * q, h * q]
            end if
        end select
    end subroutine filter_rects
    integer function recolour(rgb, look, k) result(c)
        !! Colour rgb (0xRRGGBB) of target k (text 1, fill 2, outline 3) as
        !! look's colour changes have it.
        integer, intent(in) :: rgb, k
        type(look_t), intent(in) :: look
        real :: r(3), h, sat, l
        c = rgb
        if (rgb < 0) return
        if (look%colour_to(k) < 0 .and. all(look%hsl(:, k) == 0.0)) return
        r = real([iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255)]) / 255.0
        if (look%colour_to(k) >= 0) r = r + (real([iand(ishft(look%colour_to(k), -16), 255), &
            iand(ishft(look%colour_to(k), -8), 255), iand(look%colour_to(k), 255)]) / 255.0 - r) * look%colour_mix(k)
        if (any(look%hsl(:, k) /= 0.0)) then
            call to_hsl(r, h, sat, l)
            h = modulo(h + look%hsl(1, k), 360.0)
            sat = max(0.0, min(1.0, sat + look%hsl(2, k)))
            l = max(0.0, min(1.0, l + look%hsl(3, k)))
            r = from_hsl(h, sat, l)
        end if
        c = ishft(nint(255 * r(1)), 16) + ishft(nint(255 * r(2)), 8) + nint(255 * r(3))
    end function recolour

    pure subroutine to_hsl(rgb, h, s, l)
        real, intent(in) :: rgb(3)
        real, intent(out) :: h, s, l
        real :: hi, lo, d
        hi = maxval(rgb)
        lo = minval(rgb)
        l = 0.5 * (hi + lo)
        d = hi - lo
        h = 0.0
        s = 0.0
        if (d <= 0.0) return
        s = d / (1.0 - abs(2.0 * l - 1.0))
        if (hi == rgb(1)) then
            h = 60.0 * modulo((rgb(2) - rgb(3)) / d, 6.0)
        else if (hi == rgb(2)) then
            h = 60.0 * ((rgb(3) - rgb(1)) / d + 2.0)
        else
            h = 60.0 * ((rgb(1) - rgb(2)) / d + 4.0)
        end if
    end subroutine to_hsl

    pure function from_hsl(h, s, l) result(rgb)
        real, intent(in) :: h, s, l
        real :: rgb(3), c, x, m
        c = (1.0 - abs(2.0 * l - 1.0)) * s
        x = c * (1.0 - abs(modulo(h / 60.0, 2.0) - 1.0))
        m = l - 0.5 * c
        select case (int(h / 60.0))
        case (0); rgb = [c, x, 0.0]
        case (1); rgb = [x, c, 0.0]
        case (2); rgb = [0.0, c, x]
        case (3); rgb = [0.0, x, c]
        case (4); rgb = [x, 0.0, c]
        case default; rgb = [c, 0.0, x]
        end select
        rgb = max(0.0, min(1.0, rgb + m))
    end function from_hsl
end module office_anim
