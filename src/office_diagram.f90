module office_diagram
    !! SmartArt diagrams drawn from the drawing part Word keeps beside their
    !! data: each shape (ellipse, rectangle, rounded rectangle, triangle,
    !! arrow, chevron) at its place with its fill, outline and centred text,
    !! as an EMF metafile that fortimg turns into pixels.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t
    use fortooxml, only: xml_doc_t, xml_parse, xml_local, xml_attr, xml_has_attr, xml_content, XML_ELEMENT
    use office_emf, only: emf_t, emf_begin, emf_end, polygon, polyline, text, text_color, advance
    implicit none
    private

    public :: is_diagram, diagram_emf

    real, parameter :: EMU = 12700.0     ! EMU per point

contains

    logical function is_diagram(data)
        character(*), intent(in) :: data
        is_diagram = index(data(1:min(len(data), 600)), "dsp:drawing") > 0
    end function is_diagram

    subroutine diagram_emf(data, theme, w, h, bytes)
        !! The drawing part `data` in a w by h points EMF; `theme` holds the
        !! twelve theme colours (dk1, lt1, dk2, lt2, accent1 to 6, hyperlinks).
        character(*), intent(in) :: data
        integer, intent(in) :: theme(12)
        real, intent(in) :: w, h
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        type(emf_t) :: e
        integer :: k
        real :: sx, sy, ext(2)
        call xml_parse(data, x, st)
        ! the drawing's extent: the union of its shapes, scaled into the frame
        ext = [1.0, 1.0]
        do k = 1, x%n
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) /= "sp") cycle
            ext = max(ext, corner(x, k))
        end do
        sx = w / max(ext(1), 1.0)
        sy = h / max(ext(2), 1.0)
        sx = min(sx, sy)
        sy = sx
        call emf_begin(e, w, h)
        do k = 1, x%n
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == "sp") call shape(x, k, theme, sx, e)
        end do
        call emf_end(e)
        bytes = e%b(1:e%n)
    end subroutine diagram_emf

    function corner(x, sp) result(c)
        !! The bottom right corner of a shape in points.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: sp
        real :: c(2)
        integer :: xf
        c = 0.0
        xf = find(x, child(x, sp, "spPr"), "xfrm")
        if (xf == 0) return
        c = [num(x, child(x, xf, "off"), "x") + num(x, child(x, xf, "ext"), "cx"), &
            num(x, child(x, xf, "off"), "y") + num(x, child(x, xf, "ext"), "cy")] / EMU
    end function corner

    subroutine shape(x, sp, theme, s, e)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: sp, theme(12)
        real, intent(in) :: s
        type(emf_t), intent(inout) :: e
        integer :: pr, xf, style, fill, line, tb, txf
        real :: x0, y0, w, h, lw
        character(len=:), allocatable :: geom
        pr = child(x, sp, "spPr")
        xf = find(x, pr, "xfrm")
        if (xf == 0) return
        x0 = s * num(x, child(x, xf, "off"), "x") / EMU
        y0 = s * num(x, child(x, xf, "off"), "y") / EMU
        w = s * num(x, child(x, xf, "ext"), "cx") / EMU
        h = s * num(x, child(x, xf, "ext"), "cy") / EMU
        geom = "rect"
        if (find(x, pr, "prstGeom") > 0) geom = xml_attr(x, find(x, pr, "prstGeom"), "prst")
        style = child(x, sp, "style")
        fill = fill_color(x, pr, style, theme)
        line = line_color(x, pr, style, theme)
        lw = 0.75
        if (child(x, pr, "ln") > 0) then
            if (xml_has_attr(x, child(x, pr, "ln"), "w")) lw = max(0.25, num(x, child(x, pr, "ln"), "w") / EMU)
        end if
        call outline_shape(e, geom, x0, y0, w, h, fill, line, lw)
        ! text in the text box of the shape, else the shape itself
        tb = child(x, sp, "txBody")
        if (tb == 0) return
        txf = child(x, sp, "txXfrm")
        if (txf > 0) then
            x0 = s * num(x, child(x, txf, "off"), "x") / EMU
            y0 = s * num(x, child(x, txf, "off"), "y") / EMU
            w = s * num(x, child(x, txf, "ext"), "cx") / EMU
            h = s * num(x, child(x, txf, "ext"), "cy") / EMU
        end if
        call body_text(x, tb, style, theme, s, x0, y0, w, h, e)
    end subroutine shape

    subroutine outline_shape(e, geom, x0, y0, w, h, fill, line, lw)
        type(emf_t), intent(inout) :: e
        character(*), intent(in) :: geom
        real, intent(in) :: x0, y0, w, h, lw
        integer, intent(in) :: fill, line
        real, allocatable :: px(:), py(:)
        integer :: k
        real :: t
        select case (geom)
        case ("ellipse", "flowChartConnector", "donut", "pie", "circularArrow", "blockArc")
            allocate (px(48), py(48))
            do k = 1, 48
                t = 6.2831853 * (k - 1) / 48.0
                px(k) = x0 + 0.5 * w * (1.0 + cos(t))
                py(k) = y0 + 0.5 * h * (1.0 + sin(t))
            end do
        case ("triangle", "flowChartExtract")
            px = [x0 + 0.5 * w, x0 + w, x0]
            py = [y0, y0 + h, y0 + h]
        case ("rightArrow")
            px = [x0, x0 + 0.6 * w, x0 + 0.6 * w, x0 + w, x0 + 0.6 * w, x0 + 0.6 * w, x0]
            py = [y0 + 0.25 * h, y0 + 0.25 * h, y0, y0 + 0.5 * h, y0 + h, y0 + 0.75 * h, y0 + 0.75 * h]
        case ("leftArrow")
            px = [x0 + w, x0 + 0.4 * w, x0 + 0.4 * w, x0, x0 + 0.4 * w, x0 + 0.4 * w, x0 + w]
            py = [y0 + 0.25 * h, y0 + 0.25 * h, y0, y0 + 0.5 * h, y0 + h, y0 + 0.75 * h, y0 + 0.75 * h]
        case ("chevron")
            px = [x0, x0 + 0.75 * w, x0 + w, x0 + 0.75 * w, x0, x0 + 0.25 * w]
            py = [y0, y0, y0 + 0.5 * h, y0 + h, y0 + h, y0 + 0.5 * h]
        case ("homePlate")
            px = [x0, x0 + 0.8 * w, x0 + w, x0 + 0.8 * w, x0]
            py = [y0, y0, y0 + 0.5 * h, y0 + h, y0 + h]
        case ("diamond", "flowChartDecision")
            px = [x0 + 0.5 * w, x0 + w, x0 + 0.5 * w, x0]
            py = [y0, y0 + 0.5 * h, y0 + h, y0 + 0.5 * h]
        case default
            px = [x0, x0 + w, x0 + w, x0]
            py = [y0, y0, y0 + h, y0 + h]
        end select
        if (fill >= 0) call polygon(e, px, py, fill)
        if (line >= 0) call polyline(e, [px, px(1)], [py, py(1)], line, lw)
    end subroutine outline_shape

    subroutine body_text(x, tb, style, theme, s, x0, y0, w, h, e)
        !! The paragraphs of a text body, each line centred (or aligned as
        !! its a:pPr algn says), the block centred in the box.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: tb, style, theme(12)
        real, intent(in) :: s, x0, y0, w, h
        type(emf_t), intent(inout) :: e
        character(len=256) :: lines(64)
        real :: sizes(64), total, y, lx
        logical :: bolds(64)
        integer :: colors(64), aligns(64), n, k, p, r, color, align
        character(len=:), allocatable :: line, word
        real :: fsz
        logical :: bold
        n = 0
        color = font_color(x, style, theme)
        p = x%nodes(tb)%first
        do while (p > 0)
            if (x%nodes(p)%kind == XML_ELEMENT .and. xml_local(x, p) == "p") then
                line = ""
                fsz = 18.0
                bold = .false.
                align = 6
                if (find(x, child(x, p, "pPr"), "pPr") > 0) then
                    select case (xml_attr(x, child(x, p, "pPr"), "algn"))
                    case ("l")
                        align = 0
                    case ("r")
                        align = 2
                    end select
                end if
                r = x%nodes(p)%first
                do while (r > 0)
                    if (x%nodes(r)%kind == XML_ELEMENT) then
                        select case (xml_local(x, r))
                        case ("r")
                            if (child(x, r, "rPr") > 0) then
                                if (xml_has_attr(x, child(x, r, "rPr"), "sz")) &
                                    fsz = num(x, child(x, r, "rPr"), "sz") / 100.0
                                bold = xml_attr(x, child(x, r, "rPr"), "b") == "1"
                            end if
                            word = xml_content(x, child(x, r, "t"))
                            line = line // word
                        case ("br")
                            call add_line()
                            line = ""
                        end select
                    end if
                    r = x%nodes(r)%next
                end do
                call add_line()
            end if
            p = x%nodes(p)%next
        end do
        if (n == 0) return
        total = sum(sizes(1:n) * 1.2)
        y = y0 + 0.5 * (h - total)
        do k = 1, n
            select case (aligns(k))
            case (0)
                lx = x0 + 2.0
            case (2)
                lx = x0 + w - 2.0
            case default
                lx = x0 + 0.5 * w
            end select
            call text_color(e, colors(k))
            call text(e, trim(lines(k)), lx, y + 0.1 * sizes(k), sizes(k), bolds(k), 0, aligns(k), 0)
            y = y + sizes(k) * 1.2
        end do
    contains
        subroutine add_line()
            !! The words of `line` broken to the box's width.
            character(len=:), allocatable :: rest, part
            integer :: sp
            real :: fs
            fs = fsz * s
            rest = trim(line)
            do while (len(rest) > 0 .and. n < size(lines))
                part = rest
                do while (advance(part, fs, bold) > w - 4.0)
                    sp = index(part, " ", back=.true.)
                    if (sp <= 1) exit
                    part = part(1:sp - 1)
                end do
                n = n + 1
                lines(n) = part
                sizes(n) = fs
                bolds(n) = bold
                colors(n) = color
                aligns(n) = align
                rest = adjustl(rest(len(part) + 1:))
                rest = trim(rest)
            end do
        end subroutine add_line
    end subroutine body_text

    integer function fill_color(x, pr, style, theme) result(c)
        !! The shape's fill: its own solid or gradient fill (the middle
        !! stop), none for noFill, else the style's fill colour.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: pr, style, theme(12)
        integer :: f
        c = -1
        if (child(x, pr, "noFill") > 0) return
        f = child(x, pr, "solidFill")
        if (f > 0) then
            c = color_of(x, f, theme)
            return
        end if
        f = child(x, pr, "gradFill")
        if (f > 0) then
            c = color_of(x, middle_stop(x, f), theme)
            return
        end if
        f = child(x, style, "fillRef")
        if (f > 0) then
            if (num(x, f, "idx") > 0.0) c = color_of(x, f, theme)
        end if
    end function fill_color

    integer function middle_stop(x, grad) result(g)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: grad
        integer :: k, n, list
        list = child(x, grad, "gsLst")
        g = 0
        n = 0
        k = x%nodes(list)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) n = n + 1
            k = x%nodes(k)%next
        end do
        k = x%nodes(list)%first
        n = (n + 1) / 2
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                n = n - 1
                if (n == 0) then
                    g = k
                    return
                end if
            end if
            k = x%nodes(k)%next
        end do
    end function middle_stop

    integer function line_color(x, pr, style, theme) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: pr, style, theme(12)
        integer :: ln, f
        c = -1
        ln = child(x, pr, "ln")
        if (ln > 0) then
            if (child(x, ln, "noFill") > 0) return
            f = child(x, ln, "solidFill")
            if (f > 0) then
                c = color_of(x, f, theme)
                return
            end if
        end if
        f = child(x, style, "lnRef")
        if (f > 0) then
            if (num(x, f, "idx") > 0.0) c = color_of(x, f, theme)
        end if
    end function line_color

    integer function font_color(x, style, theme) result(c)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: style, theme(12)
        c = 0
        if (child(x, style, "fontRef") > 0) c = max(0, color_of(x, child(x, style, "fontRef"), theme))
    end function font_color

    integer function color_of(x, holder, theme) result(c)
        !! The colour inside `holder`: sRGB, or a scheme colour with its
        !! lumMod and lumOff, shade and tint applied.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder, theme(12)
        integer :: k, sc, ios
        real :: rgb(3), f
        character(len=:), allocatable :: hexval
        c = -1
        if (holder <= 0) return
        k = child(x, holder, "srgbClr")
        if (k > 0) then
            hexval = xml_attr(x, k, "val")
            read (hexval, '(z6)', iostat=ios) c
            if (ios /= 0) c = -1
            return
        end if
        sc = child(x, holder, "schemeClr")
        if (sc == 0) return
        select case (xml_attr(x, sc, "val"))
        case ("dk1", "tx1")
            c = theme(1)
        case ("lt1", "bg1")
            c = theme(2)
        case ("dk2", "tx2")
            c = theme(3)
        case ("lt2", "bg2")
            c = theme(4)
        case ("accent1")
            c = theme(5)
        case ("accent2")
            c = theme(6)
        case ("accent3")
            c = theme(7)
        case ("accent4")
            c = theme(8)
        case ("accent5")
            c = theme(9)
        case ("accent6")
            c = theme(10)
        case default
            c = theme(5)
        end select
        rgb = [real(iand(ishft(c, -16), 255)), real(iand(ishft(c, -8), 255)), real(iand(c, 255))] / 255.0
        k = x%nodes(sc)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                f = num(x, k, "val") / 100000.0
                select case (xml_local(x, k))
                case ("shade")
                    rgb = rgb * f
                case ("tint")
                    rgb = 1.0 - (1.0 - rgb) * f
                case ("lumMod")
                    rgb = rgb * f
                case ("lumOff")
                    rgb = rgb + f
                end select
            end if
            k = x%nodes(k)%next
        end do
        rgb = max(0.0, min(1.0, rgb))
        c = 65536 * nint(255 * rgb(1)) + 256 * nint(255 * rgb(2)) + nint(255 * rgb(3))
    end function color_of

    integer function child(x, parent, name) result(k)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        k = 0
        if (parent <= 0) return
        k = x%nodes(parent)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                if (xml_local(x, k) == name) return
            end if
            k = x%nodes(k)%next
        end do
    end function child

    integer function find(x, top, name) result(k)
        !! `top` itself or its first descendant named `name`.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: top
        character(*), intent(in) :: name
        integer :: p
        k = 0
        if (top <= 0) return
        do k = top, x%n
            if (k > top) then
                p = x%nodes(k)%parent
                do while (p > 0 .and. p /= top)
                    p = x%nodes(p)%parent
                end do
                if (p /= top) exit
            end if
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == name) return
        end do
        k = 0
    end function find

    real function num(x, node, attr) result(v)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(*), intent(in) :: attr
        integer :: ios
        character(len=:), allocatable :: t
        v = 0.0
        if (node <= 0) return
        t = xml_attr(x, node, attr)
        if (len(t) == 0) return
        read (t, *, iostat=ios) v
        if (ios /= 0) v = 0.0
    end function num

end module office_diagram
