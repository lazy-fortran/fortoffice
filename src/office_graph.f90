module office_graph
    !! Diagrams from text: a Mermaid flowchart (its common subset) read into
    !! nodes and edges, and laid out in layers (Sugiyama's method: cycles
    !! broken, nodes layered by longest path, ordered by barycentres to
    !! keep crossings few, placed at their neighbours' median) into a box,
    !! for slides to draw as native shapes and glued connectors.
    implicit none
    private

    public :: graph_t, node_t, edge_t, graph_parse, graph_layout

    type :: node_t
        character(len=:), allocatable :: id, text
        ! a preset geometry: rect, roundRect, ellipse, flowChartDecision, ...
        character(len=32) :: geometry = "rect"
        ! its layer and place in it, its frame in EMU once laid out
        integer :: layer = 0, order = 0
        real :: x = 0.0, y = 0.0, w = 0.0, h = 0.0
        logical :: dummy = .false.
        ! its colours as RRGGBB ("" for the theme's): fill, outline, text;
        ! the class it takes them from (classDef)
        character(len=6) :: fill = "", stroke = "", color = ""
        character(len=:), allocatable :: class
    end type node_t

    type :: class_t
        character(len=:), allocatable :: name
        character(len=6) :: fill = "", stroke = "", color = ""
    end type class_t

    type :: edge_t
        integer :: from = 0, to = 0
        character(len=:), allocatable :: label
        logical :: arrow = .true., dashed = .false., thick = .false.
        ! drawn against the layers (a back edge of a cycle)
        logical :: back = .false.
    end type edge_t

    type :: graph_t
        type(node_t), allocatable :: nodes(:)
        type(edge_t), allocatable :: edges(:)
        integer :: n = 0, m = 0
        ! TD (top down), BT, LR or RL
        character(len=2) :: direction = "TD"
        ! one closed cycle through all nodes, laid out on a circle
        logical :: ring = .false.
    end type graph_t

contains

    ! --- reading ----------------------------------------------------------------------------

    subroutine graph_parse(text, g, error)
        !! Mermaid flowchart text into g; `error` names the first line it
        !! cannot read ("" when all is read). Colours come from `style`,
        !! `classDef` with `class` or `:::`.
        character(*), intent(in) :: text
        type(graph_t), intent(out) :: g
        character(len=:), allocatable, intent(out) :: error
        character(len=:), allocatable :: line
        integer :: a, b, no, k, c
        logical :: header
        type(class_t), allocatable :: classes(:)
        allocate (g%nodes(16), g%edges(16), classes(0))
        error = ""
        header = .false.
        a = 1
        no = 0
        do while (a <= len(text))
            b = index(text(a:), achar(10))
            if (b == 0) then
                b = len(text) + 1
            else
                b = a + b - 1
            end if
            line = trim(adjustl(text(a:b - 1)))
            a = b + 1
            no = no + 1
            ! statements may also be separated by semicolons
            call statements(line)
            if (len(error) > 0) return
        end do
        if (.not. header) error = "line 1: a flowchart starts with `flowchart TD` (or LR, BT, RL)"
        if (len(error) == 0 .and. g%n == 0) error = "no nodes"
        ! classes may be defined after their use; a node's own style wins
        do k = 1, g%n
            if (.not. allocated(g%nodes(k)%class)) cycle
            do c = 1, size(classes)
                if (classes(c)%name /= g%nodes(k)%class) cycle
                if (len_trim(g%nodes(k)%fill) == 0) g%nodes(k)%fill = classes(c)%fill
                if (len_trim(g%nodes(k)%stroke) == 0) g%nodes(k)%stroke = classes(c)%stroke
                if (len_trim(g%nodes(k)%color) == 0) g%nodes(k)%color = classes(c)%color
            end do
        end do
    contains
        subroutine statements(l)
            character(*), intent(in) :: l
            integer :: s, e
            s = 1
            do while (s <= len(l))
                e = index(l(s:), ";")
                if (e == 0) then
                    e = len(l) + 1
                else
                    e = s + e - 1
                end if
                call statement(trim(adjustl(l(s:e - 1))))
                if (len(error) > 0) return
                s = e + 1
            end do
        end subroutine statements

        subroutine statement(st)
            character(*), intent(in) :: st
            character(len=:), allocatable :: rest, word
            integer :: p, prev, cur
            type(edge_t) :: e
            if (len(st) == 0) return
            if (index(st, "%%") == 1) return
            if (.not. header) then
                word = first_word(st)
                if (word /= "flowchart" .and. word /= "graph") then
                    error = "line " // itoa(no) // ": a flowchart starts with `flowchart TD` (or LR, BT, RL), not `" &
                        // st // "`"
                    return
                end if
                header = .true.
                rest = trim(adjustl(st(len(word) + 1:)))
                select case (rest)
                case ("TD", "TB", "")
                    g%direction = "TD"
                case ("BT", "LR", "RL")
                    g%direction = rest
                case default
                    error = "line " // itoa(no) // ": unknown direction `" // rest // "`; use TD, BT, LR or RL"
                end select
                return
            end if
            word = first_word(st)
            select case (word)
            case ("style")
                rest = trim(adjustl(st(len(word) + 1:)))
                p = node_of(g, first_word(rest))
                call colours(trim(adjustl(rest(len(first_word(rest)) + 1:))), g%nodes(p)%fill, &
                    g%nodes(p)%stroke, g%nodes(p)%color)
                return
            case ("classDef")
                rest = trim(adjustl(st(len(word) + 1:)))
                call define(first_word(rest), trim(adjustl(rest(len(first_word(rest)) + 1:))))
                return
            case ("class")
                rest = trim(adjustl(st(len(word) + 1:)))
                call assign(first_word(rest), trim(adjustl(rest(len(first_word(rest)) + 1:))))
                return
            case ("linkStyle", "click", "direction")
                return
            case ("subgraph", "end")
                error = "line " // itoa(no) // ": subgraphs are not drawn yet; leave them out"
                return
            end select
            ! a chain: node (edge node)...
            p = 1
            call node_at(st, p, prev)
            if (len(error) > 0) return
            do
                call skip_blanks(st, p)
                if (p > len(st)) exit
                call edge_at(st, p, e)
                if (len(error) > 0) return
                call node_at(st, p, cur)
                if (len(error) > 0) return
                e%from = prev
                e%to = cur
                call add_edge(g, e)
                prev = cur
            end do
        end subroutine statement

        subroutine node_at(st, p, k)
            !! A node reference at p: its id and, at its first mention or
            !! again, its shape and text.
            character(*), intent(in) :: st
            integer, intent(inout) :: p
            integer, intent(out) :: k
            integer :: s
            character(len=:), allocatable :: id, open, close, geom, label
            call skip_blanks(st, p)
            s = p
            do while (p <= len(st))
                if (scan(st(p:p), " []{}()>|-=.&;:") > 0) exit
                p = p + 1
            end do
            k = 0
            if (p == s) then
                error = "line " // itoa(no) // ": a node id expected at `" // st(s:) // "`"
                return
            end if
            id = st(s:p - 1)
            k = node_of(g, id)
            call take_class(st, p, k)
            if (p > len(st)) return
            ! its shape by its brackets, longest first
            geom = ""
            if (starts(st(p:), "([")) then
                open = "(["; close = "])"; geom = "flowChartTerminator"
            else if (starts(st(p:), "((")) then
                open = "(("; close = "))"; geom = "ellipse"
            else if (starts(st(p:), "[[")) then
                open = "[["; close = "]]"; geom = "flowChartPredefinedProcess"
            else if (starts(st(p:), "[(")) then
                open = "[("; close = ")]"; geom = "can"
            else if (starts(st(p:), "{{")) then
                open = "{{"; close = "}}"; geom = "hexagon"
            else if (starts(st(p:), "[/")) then
                open = "[/"; close = "/]"; geom = "parallelogram"
            else if (starts(st(p:), "[")) then
                open = "["; close = "]"; geom = "rect"
            else if (starts(st(p:), "(")) then
                open = "("; close = ")"; geom = "roundRect"
            else if (starts(st(p:), "{")) then
                open = "{"; close = "}"; geom = "flowChartDecision"
            end if
            if (len(geom) == 0) return
            s = index(st(p + len(open):), close)
            if (s == 0) then
                error = "line " // itoa(no) // ": `" // open // "` of node " // id // " is not closed by `" // close // "`"
                return
            end if
            label = st(p + len(open):p + len(open) + s - 2)
            if (len(label) >= 2) then
                if (label(1:1) == '"' .and. label(len(label):len(label)) == '"') label = label(2:len(label) - 1)
            end if
            g%nodes(k)%text = label
            g%nodes(k)%geometry = geom
            p = p + len(open) + s - 1 + len(close)
            call take_class(st, p, k)
        end subroutine node_at

        subroutine take_class(st, p, k)
            !! A `:::name` after node k's reference at p.
            character(*), intent(in) :: st
            integer, intent(inout) :: p
            integer, intent(in) :: k
            integer :: q
            if (p + 2 > len(st)) return
            if (st(p:p + 2) /= ":::") return
            q = p + 3
            do while (q <= len(st))
                if (scan(st(q:q), " ;-=.&") > 0) exit
                q = q + 1
            end do
            g%nodes(k)%class = st(p + 3:q - 1)
            p = q
        end subroutine take_class

        subroutine define(names, props)
            !! classDef a,b fill:#..,stroke:#..,color:#..
            character(*), intent(in) :: names, props
            integer :: s0, e0
            type(class_t) :: c
            call colours(props, c%fill, c%stroke, c%color)
            s0 = 1
            do while (s0 <= len(names))
                e0 = index(names(s0:), ",")
                if (e0 == 0) then
                    e0 = len(names) + 1
                else
                    e0 = s0 + e0 - 1
                end if
                c%name = names(s0:e0 - 1)
                call add_class(classes, c)
                s0 = e0 + 1
            end do
        end subroutine define

        subroutine assign(ids, name)
            !! class a,b name
            character(*), intent(in) :: ids, name
            integer :: s0, e0, q
            s0 = 1
            do while (s0 <= len(ids))
                e0 = index(ids(s0:), ",")
                if (e0 == 0) then
                    e0 = len(ids) + 1
                else
                    e0 = s0 + e0 - 1
                end if
                q = node_of(g, trim(adjustl(ids(s0:e0 - 1))))
                g%nodes(q)%class = trim(name)
                s0 = e0 + 1
            end do
        end subroutine assign

        subroutine edge_at(st, p, e)
            !! An edge at p: -->, ---, -.->, ==>, with |label| after it or
            !! -- label --> around its text.
            character(*), intent(in) :: st
            integer, intent(inout) :: p
            type(edge_t), intent(out) :: e
            integer :: s, q
            e%label = ""
            s = p
            if (starts(st(p:), "-.")) then
                e%dashed = .true.
                q = index(st(p:), ".-")
                if (q == 0) then
                    error = "line " // itoa(no) // ": a dotted edge is written -.-> or -.-"
                    return
                end if
                p = p + q + 1
            else if (starts(st(p:), "==")) then
                e%thick = .true.
                do while (p <= len(st))
                    if (st(p:p) /= "=") exit
                    p = p + 1
                end do
            else if (starts(st(p:), "--")) then
                do while (p <= len(st))
                    if (st(p:p) /= "-") exit
                    p = p + 1
                end do
                ! -- label --> : text up to the arrow (after exactly two dashes)
                q = p
                call skip_blanks(st, p)
                if (p <= len(st) .and. q - s == 2) then
                    if (scan(st(p:p), ">-|") == 0) then
                        q = index(st(p:), "--")
                        if (q == 0) q = index(st(p:), "==")
                        if (q > 0) then
                            e%label = trim(st(p:p + q - 2))
                            p = p + q - 1
                            do while (p <= len(st))
                                if (st(p:p) /= "-" .and. st(p:p) /= "=") exit
                                p = p + 1
                            end do
                        end if
                    end if
                end if
            else
                error = "line " // itoa(no) // ": an edge (-->, ---, -.->, ==>) expected at `" // st(s:) // "`"
                return
            end if
            e%arrow = .false.
            if (p <= len(st)) then
                if (st(p:p) == ">") then
                    e%arrow = .true.
                    p = p + 1
                end if
            end if
            call skip_blanks(st, p)
            if (p <= len(st)) then
                if (st(p:p) == "|") then
                    q = index(st(p + 1:), "|")
                    if (q == 0) then
                        error = "line " // itoa(no) // ": an edge label |...| is not closed"
                        return
                    end if
                    e%label = st(p + 1:p + q - 1)
                    p = p + q + 1
                end if
            end if
        end subroutine edge_at
    end subroutine graph_parse

    subroutine colours(props, fill, stroke, color)
        !! fill:#f9f,stroke:#333,color:white as RRGGBB; others left alone.
        character(*), intent(in) :: props
        character(len=6), intent(inout) :: fill, stroke, color
        integer :: s, e, c
        character(len=:), allocatable :: item, key, val
        s = 1
        do while (s <= len(props))
            e = index(props(s:), ",")
            if (e == 0) then
                e = len(props) + 1
            else
                e = s + e - 1
            end if
            item = trim(adjustl(props(s:e - 1)))
            s = e + 1
            if (len(item) > 0) then
                if (item(len(item):len(item)) == ";") item = item(:len(item) - 1)
            end if
            c = index(item, ":")
            if (c == 0) cycle
            key = trim(item(:c - 1))
            val = trim(adjustl(item(c + 1:)))
            select case (key)
            case ("fill"); fill = hex_of(val)
            case ("stroke"); stroke = hex_of(val)
            case ("color"); color = hex_of(val)
            end select
        end do
    end subroutine colours

    function hex_of(v) result(h)
        !! A CSS colour (#rgb, #rrggbb or a common name) as RRGGBB, "" if
        !! not known.
        character(*), intent(in) :: v
        character(len=6) :: h
        integer :: j
        h = ""
        if (len(v) == 7 .and. v(1:1) == "#") then
            h = v(2:7)
        else if (len(v) == 4 .and. v(1:1) == "#") then
            h = v(2:2) // v(2:2) // v(3:3) // v(3:3) // v(4:4) // v(4:4)
        else
            select case (v)
            case ("white"); h = "FFFFFF"
            case ("black"); h = "000000"
            case ("red"); h = "FF0000"
            case ("green"); h = "008000"
            case ("blue"); h = "0000FF"
            case ("yellow"); h = "FFFF00"
            case ("orange"); h = "FFA500"
            case ("gray", "grey"); h = "808080"
            case ("lightgray", "lightgrey"); h = "D3D3D3"
            case ("purple"); h = "800080"
            case ("pink"); h = "FFC0CB"
            case ("navy"); h = "000080"
            case ("teal"); h = "008080"
            end select
        end if
        do j = 1, 6
            if (h(j:j) >= "a" .and. h(j:j) <= "f") h(j:j) = achar(iachar(h(j:j)) - 32)
        end do
        if (verify(h, "0123456789ABCDEF") /= 0) h = ""
    end function hex_of

    integer function node_of(g, id) result(k)
        !! The node with id `id`, added (its text the id) at its first use.
        type(graph_t), intent(inout) :: g
        character(*), intent(in) :: id
        type(node_t), allocatable :: more(:)
        do k = 1, g%n
            if (g%nodes(k)%id == id) return
        end do
        if (g%n == size(g%nodes)) then
            allocate (more(2 * g%n))
            more(:g%n) = g%nodes(:g%n)
            call move_alloc(more, g%nodes)
        end if
        g%n = g%n + 1
        k = g%n
        g%nodes(k)%id = id
        g%nodes(k)%text = id
    end function node_of

    subroutine add_edge(g, e)
        type(graph_t), intent(inout) :: g
        type(edge_t), intent(in) :: e
        type(edge_t), allocatable :: more(:)
        if (g%m == size(g%edges)) then
            allocate (more(2 * g%m))
            more(:g%m) = g%edges(:g%m)
            call move_alloc(more, g%edges)
        end if
        g%m = g%m + 1
        g%edges(g%m) = e
    end subroutine add_edge

    ! --- layout -----------------------------------------------------------------------------

    subroutine graph_layout(g, box, font, gap)
        !! g's nodes placed in box (x, y, w, h in EMU): layered along its
        !! direction, each sized for its text at `font` points (a line of
        !! about 0.55 em a character, wrapped at 22 characters), layers and
        !! neighbours `gap` EMU apart before the whole is scaled to fill
        !! the box (its text enlarged to 28 pt at most) and centred in it.
        type(graph_t), intent(inout) :: g
        real, intent(in) :: box(4), font, gap
        integer :: nl, i, k
        real :: along, s, extent(4)
        real, allocatable :: size_along(:), pos(:)
        logical :: horizontal
        if (g%n == 0) return
        if (is_ring(g)) then
            call ring_layout(g, box, font)
            return
        end if
        horizontal = g%direction == "LR" .or. g%direction == "RL"
        call break_cycles(g)
        call assign_layers(g, nl)
        call add_dummies(g, nl)
        call order_layers(g, nl)
        ! node sizes from their text
        do k = 1, g%n
            if (g%nodes(k)%dummy) then
                g%nodes(k)%w = 0.0
                g%nodes(k)%h = 0.0
                cycle
            end if
            call text_size(g%nodes(k)%text, g%nodes(k)%geometry, font, g%nodes(k)%w, g%nodes(k)%h)
        end do
        ! along the flow: each layer as deep as its largest node
        allocate (size_along(nl), pos(nl))
        size_along = 0.0
        do k = 1, g%n
            if (horizontal) then
                size_along(g%nodes(k)%layer) = max(size_along(g%nodes(k)%layer), g%nodes(k)%w)
            else
                size_along(g%nodes(k)%layer) = max(size_along(g%nodes(k)%layer), g%nodes(k)%h)
            end if
        end do
        along = 0.0
        do i = 1, nl
            pos(i) = along + size_along(i) / 2
            along = along + size_along(i) + 1.0 * gap
        end do
        ! across: within each layer in order, then pulled towards the
        ! median of the neighbours, keeping a gap
        call place_across(g, nl, gap, horizontal)
        do k = 1, g%n
            if (horizontal) then
                g%nodes(k)%x = pos(g%nodes(k)%layer)
            else
                g%nodes(k)%y = pos(g%nodes(k)%layer)
            end if
        end do
        ! centres to frames, flipped for BT and RL, then fitted to the box
        do k = 1, g%n
            if (g%direction == "BT") g%nodes(k)%y = -g%nodes(k)%y
            if (g%direction == "RL") g%nodes(k)%x = -g%nodes(k)%x
            g%nodes(k)%x = g%nodes(k)%x - g%nodes(k)%w / 2
            g%nodes(k)%y = g%nodes(k)%y - g%nodes(k)%h / 2
        end do
        extent = [huge(1.0), huge(1.0), -huge(1.0), -huge(1.0)]
        do k = 1, g%n
            if (g%nodes(k)%dummy) cycle
            extent(1) = min(extent(1), g%nodes(k)%x)
            extent(2) = min(extent(2), g%nodes(k)%y)
            extent(3) = max(extent(3), g%nodes(k)%x + g%nodes(k)%w)
            extent(4) = max(extent(4), g%nodes(k)%y + g%nodes(k)%h)
        end do
        ! scaled to fill the box, its text up to 28 pt
        s = min(max(1.0, 28.0 / font), box(3) / max(1.0, extent(3) - extent(1)), &
            box(4) / max(1.0, extent(4) - extent(2)))
        do k = 1, g%n
            g%nodes(k)%x = box(1) + (box(3) - s * (extent(3) - extent(1))) / 2 + s * (g%nodes(k)%x - extent(1))
            g%nodes(k)%y = box(2) + (box(4) - s * (extent(4) - extent(2))) / 2 + s * (g%nodes(k)%y - extent(2))
            g%nodes(k)%w = s * g%nodes(k)%w
            g%nodes(k)%h = s * g%nodes(k)%h
        end do
    end subroutine graph_layout

    logical function is_ring(g)
        !! Whether g is one cycle through all its three or more nodes:
        !! each node with one edge in and one out, all reached from the
        !! first.
        type(graph_t), intent(in) :: g
        integer :: k, v, steps, e
        is_ring = .false.
        if (g%n < 3 .or. g%m /= g%n) return
        do k = 1, g%n
            if (count(g%edges(:g%m)%from == k) /= 1 .or. count(g%edges(:g%m)%to == k) /= 1) return
        end do
        v = 1
        do steps = 1, g%n
            do e = 1, g%m
                if (g%edges(e)%from == v) exit
            end do
            v = g%edges(e)%to
            if (v == 1) exit
        end do
        is_ring = v == 1 .and. steps == g%n
    end function is_ring

    subroutine ring_layout(g, box, font)
        !! A cycle's nodes on an ellipse in the box, clockwise in the
        !! cycle's order from the top, each sized for its text.
        type(graph_t), intent(inout) :: g
        real, intent(in) :: box(4), font
        integer :: k, v, e, i
        real :: rx, ry, cx, cy, wmax, hmax, a
        g%ring = .true.
        do k = 1, g%n
            call text_size(g%nodes(k)%text, g%nodes(k)%geometry, font, g%nodes(k)%w, g%nodes(k)%h)
        end do
        wmax = maxval(g%nodes(:g%n)%w)
        hmax = maxval(g%nodes(:g%n)%h)
        cx = box(1) + box(3) / 2
        cy = box(2) + box(4) / 2
        rx = max(wmax, min((box(3) - wmax) / 2, 1.6 * (box(4) - hmax) / 2))
        ry = max(hmax, (box(4) - hmax) / 2)
        v = 1
        do i = 0, g%n - 1
            a = -acos(-1.0) / 2 + 2 * acos(-1.0) * i / g%n
            g%nodes(v)%x = cx + rx * cos(a) - g%nodes(v)%w / 2
            g%nodes(v)%y = cy + ry * sin(a) - g%nodes(v)%h / 2
            g%nodes(v)%order = i + 1
            do e = 1, g%m
                if (g%edges(e)%from == v) exit
            end do
            v = g%edges(e)%to
        end do
    end subroutine ring_layout

    subroutine text_size(text, geometry, font, w, h)
        !! A node's size in EMU for its text: lines of up to 22 characters
        !! at 0.55 em each, 1.2 em high, with 0.45 em above and below (more in a
        !! diamond or an ellipse, whose text box is smaller than its frame).
        character(*), intent(in) :: text, geometry
        real, intent(in) :: font
        real, intent(out) :: w, h
        integer :: lines, longest
        real :: em
        em = font * 12700.0
        call wrap_count(text, 22, lines, longest)
        w = max(6.0, real(longest)) * 0.55 * em + 1.6 * em
        h = real(lines) * 1.2 * em + 0.9 * em
        select case (geometry)
        case ("flowChartDecision")
            w = w * 1.6
            h = h * 1.6
        case ("ellipse", "hexagon")
            w = w * 1.35
            h = h * 1.35
        case ("flowChartTerminator", "roundRect")
            w = w + em
        end select
        w = max(w, 4.0 * em)
    end subroutine text_size

    subroutine wrap_count(text, width, lines, longest)
        !! Lines and the longest line's characters of text wrapped at word
        !! boundaries to `width` characters.
        character(*), intent(in) :: text
        integer, intent(in) :: width
        integer, intent(out) :: lines, longest
        integer :: p, q, cur, wl
        lines = 1
        longest = 0
        cur = 0
        p = 1
        do while (p <= len(text))
            q = index(text(p:), " ")
            if (q == 0) then
                q = len(text) + 1
            else
                q = p + q - 1
            end if
            wl = q - p
            if (cur > 0 .and. cur + 1 + wl > width) then
                lines = lines + 1
                longest = max(longest, cur)
                cur = wl
            else if (cur > 0) then
                cur = cur + 1 + wl
            else
                cur = wl
            end if
            p = q + 1
        end do
        longest = max(longest, cur)
    end subroutine wrap_count

    subroutine break_cycles(g)
        !! Back edges of a depth-first search marked, so the rest is
        !! acyclic; edges from a node to itself are dropped.
        type(graph_t), intent(inout) :: g
        integer, allocatable :: state(:)
        integer :: k
        allocate (state(g%n))
        state = 0
        do k = 1, g%n
            if (state(k) == 0) call visit(k)
        end do
    contains
        recursive subroutine visit(v)
            integer, intent(in) :: v
            integer :: e
            state(v) = 1
            do e = 1, g%m
                if (g%edges(e)%from /= v .or. g%edges(e)%back) cycle
                if (state(g%edges(e)%to) == 1) then
                    g%edges(e)%back = .true.
                else if (state(g%edges(e)%to) == 0) then
                    call visit(g%edges(e)%to)
                end if
            end do
            state(v) = 2
        end subroutine visit
    end subroutine break_cycles

    subroutine assign_layers(g, nl)
        !! Longest-path layers (sources first), each node then moved down
        !! to just above its nearest successor.
        type(graph_t), intent(inout) :: g
        integer, intent(out) :: nl
        integer :: e, k, changed, f, t, lo
        g%nodes(:g%n)%layer = 1
        do changed = 1, g%n
            k = 0
            do e = 1, g%m
                call ends(g%edges(e), f, t)
                if (f == t) cycle
                if (g%nodes(t)%layer < g%nodes(f)%layer + 1) then
                    g%nodes(t)%layer = g%nodes(f)%layer + 1
                    k = 1
                end if
            end do
            if (k == 0) exit
        end do
        ! sources with successors only further down sit just above them
        do k = 1, g%n
            lo = huge(1)
            do e = 1, g%m
                call ends(g%edges(e), f, t)
                if (f == k .and. t /= k) lo = min(lo, g%nodes(t)%layer)
            end do
            if (lo == huge(1)) cycle
            if (any_into(k)) cycle
            g%nodes(k)%layer = max(g%nodes(k)%layer, lo - 1)
        end do
        nl = maxval(g%nodes(:g%n)%layer)
    contains
        logical function any_into(v)
            integer, intent(in) :: v
            integer :: q, ff, tt
            any_into = .false.
            do q = 1, g%m
                call ends(g%edges(q), ff, tt)
                if (tt == v .and. ff /= v) any_into = .true.
            end do
        end function any_into
    end subroutine assign_layers

    subroutine ends(e, f, t)
        !! An edge's ends along the layers: a back edge turned round.
        type(edge_t), intent(in) :: e
        integer, intent(out) :: f, t
        if (e%back) then
            f = e%to
            t = e%from
        else
            f = e%from
            t = e%to
        end if
    end subroutine ends

    subroutine add_dummies(g, nl)
        !! Edges over more than one layer split by dummy nodes in the
        !! layers between, so that ordering sees where they pass; the
        !! edges themselves stay as they are (the chain is kept apart).
        type(graph_t), intent(inout) :: g
        integer, intent(in) :: nl
        integer :: e, f, t, l, k, m0
        m0 = g%m
        do e = 1, m0
            call ends(g%edges(e), f, t)
            if (g%nodes(t)%layer - g%nodes(f)%layer <= 1) cycle
            do l = g%nodes(f)%layer + 1, g%nodes(t)%layer - 1
                k = node_of(g, "~" // itoa(e) // "." // itoa(l))
                g%nodes(k)%dummy = .true.
                g%nodes(k)%layer = l
                g%nodes(k)%text = ""
            end do
        end do
        if (nl < 0) continue
    end subroutine add_dummies

    subroutine order_layers(g, nl)
        !! Each layer's order: first by appearance, then sweeps down and up
        !! sorting by the barycentre of the neighbours in the layer before.
        type(graph_t), intent(inout) :: g
        integer, intent(in) :: nl
        integer :: l, k, sweep, cnt
        real, allocatable :: key(:)
        integer, allocatable :: nb(:, :), nnb(:)
        call neighbours(g, nb, nnb)
        do l = 1, nl
            cnt = 0
            do k = 1, g%n
                if (g%nodes(k)%layer /= l) cycle
                cnt = cnt + 1
                g%nodes(k)%order = cnt
            end do
        end do
        allocate (key(g%n))
        do sweep = 1, 12
            if (mod(sweep, 2) == 1) then
                do l = 2, nl
                    call sort_layer(l, l - 1)
                end do
            else
                do l = nl - 1, 1, -1
                    call sort_layer(l, l + 1)
                end do
            end if
        end do
    contains
        subroutine sort_layer(l, ref)
            integer, intent(in) :: l, ref
            integer :: k, j, q, c, tmp
            integer, allocatable :: members(:)
            real :: total
            members = pack([(k, k = 1, g%n)], g%nodes(:g%n)%layer == l)
            do j = 1, size(members)
                k = members(j)
                total = 0.0
                c = 0
                do q = 1, nnb(k)
                    if (g%nodes(nb(q, k))%layer /= ref) cycle
                    total = total + g%nodes(nb(q, k))%order
                    c = c + 1
                end do
                key(k) = real(g%nodes(k)%order)
                if (c > 0) key(k) = total / c
            end do
            ! insertion sort by key, ties kept in order
            do j = 2, size(members)
                tmp = members(j)
                q = j - 1
                do while (q >= 1)
                    if (key(members(q)) <= key(tmp)) exit
                    members(q + 1) = members(q)
                    q = q - 1
                end do
                members(q + 1) = tmp
            end do
            do j = 1, size(members)
                g%nodes(members(j))%order = j
            end do
        end subroutine sort_layer
    end subroutine order_layers

    subroutine neighbours(g, nb, nnb)
        !! Each node's neighbours in the layers next to it, through dummy
        !! chains: an edge over several layers links its ends to the
        !! dummies between them in turn.
        type(graph_t), intent(in) :: g
        integer, allocatable, intent(out) :: nb(:, :), nnb(:)
        integer :: e, f, t, l, prev, cur
        allocate (nb(max(4, 2 * g%m + 2), g%n), nnb(g%n))
        nnb = 0
        do e = 1, g%m
            call ends(g%edges(e), f, t)
            if (f == t) cycle
            prev = f
            do l = g%nodes(f)%layer + 1, g%nodes(t)%layer
                if (l == g%nodes(t)%layer) then
                    cur = t
                else
                    cur = find(g, "~" // itoa(e) // "." // itoa(l))
                end if
                if (cur == 0) exit
                call link(prev, cur)
                prev = cur
            end do
        end do
    contains
        subroutine link(a, b)
            integer, intent(in) :: a, b
            nnb(a) = nnb(a) + 1
            nb(nnb(a), a) = b
            nnb(b) = nnb(b) + 1
            nb(nnb(b), b) = a
        end subroutine link
    end subroutine neighbours

    integer function find(g, id) result(k)
        type(graph_t), intent(in) :: g
        character(*), intent(in) :: id
        do k = 1, g%n
            if (g%nodes(k)%id == id) return
        end do
        k = 0
    end function find

    subroutine place_across(g, nl, gap, horizontal)
        !! Across the flow: each layer packed in order with `gap` between
        !! nodes, then a few rounds pulling each node to the median of its
        !! neighbours' centres while keeping the order and the gaps, and
        !! the whole centred about zero.
        type(graph_t), intent(inout) :: g
        integer, intent(in) :: nl
        real, intent(in) :: gap
        logical, intent(in) :: horizontal
        integer, allocatable :: nb(:, :), nnb(:), members(:)
        real, allocatable :: c(:), want(:), wid(:)
        integer :: l, j, k, round
        real :: at
        call neighbours(g, nb, nnb)
        allocate (c(g%n), want(g%n), wid(g%n))
        do k = 1, g%n
            wid(k) = merge(g%nodes(k)%h, g%nodes(k)%w, horizontal)
            if (g%nodes(k)%dummy) wid(k) = 0.2 * gap
        end do
        do l = 1, nl
            members = layer_members(l)
            at = 0.0
            do j = 1, size(members)
                k = members(j)
                c(k) = at + wid(k) / 2
                at = at + wid(k) + gap
            end do
            c(members) = c(members) - (at - gap) / 2
        end do
        ! alternate passes against the layer above and the one below,
        ! ending with one from the top, so that chains run straight down
        do round = 1, 7
            if (mod(round, 2) == 1) then
                do l = 2, nl
                    call settle(l, l - 1)
                end do
            else
                do l = nl - 1, 1, -1
                    call settle(l, l + 1)
                end do
            end if
        end do
        do k = 1, g%n
            if (horizontal) then
                g%nodes(k)%y = c(k)
            else
                g%nodes(k)%x = c(k)
            end if
        end do
    contains
        subroutine settle(l, ref)
            !! Layer l's nodes at the median of their neighbours in layer
            !! ref; siblings wanting one place spread evenly about it; the
            !! order and the gaps kept.
            integer, intent(in) :: l, ref
            integer :: j, k, q, cnt, j2, i
            real :: lo, med, span, at
            real, allocatable :: vals(:)
            members = layer_members(l)
            do j = 1, size(members)
                k = members(j)
                allocate (vals(nnb(k)))
                cnt = 0
                do q = 1, nnb(k)
                    if (g%nodes(nb(q, k))%layer /= ref) cycle
                    cnt = cnt + 1
                    vals(cnt) = c(nb(q, k))
                end do
                want(k) = c(k)
                if (cnt > 0) then
                    call sort_real(vals(:cnt))
                    med = vals((cnt + 1) / 2)
                    if (mod(cnt, 2) == 0) med = (vals(cnt / 2) + vals(cnt / 2 + 1)) / 2
                    want(k) = med
                end if
                deallocate (vals)
            end do
            ! siblings: neighbours in order wanting the same place
            j = 1
            do while (j <= size(members))
                j2 = j
                do while (j2 < size(members))
                    if (abs(want(members(j2 + 1)) - want(members(j))) > 1.0) exit
                    j2 = j2 + 1
                end do
                if (j2 > j) then
                    span = sum(wid(members(j:j2))) + gap * (j2 - j)
                    at = want(members(j)) - span / 2
                    do i = j, j2
                        want(members(i)) = at + wid(members(i)) / 2
                        at = at + wid(members(i)) + gap
                    end do
                end if
                j = j2 + 1
            end do
            lo = -huge(1.0)
            do j = 1, size(members)
                k = members(j)
                c(k) = max(want(k), lo + wid(k) / 2)
                lo = c(k) + wid(k) / 2 + gap
            end do
            lo = huge(1.0)
            do j = size(members), 1, -1
                k = members(j)
                c(k) = min(c(k), lo - wid(k) / 2)
                lo = c(k) - wid(k) / 2 - gap
            end do
        end subroutine settle

        function layer_members(l) result(ms)
            integer, intent(in) :: l
            integer, allocatable :: ms(:)
            integer :: a, b, t
            ms = pack([(a, a = 1, g%n)], g%nodes(:g%n)%layer == l)
            do a = 2, size(ms)
                t = ms(a)
                b = a - 1
                do while (b >= 1)
                    if (g%nodes(ms(b))%order <= g%nodes(t)%order) exit
                    ms(b + 1) = ms(b)
                    b = b - 1
                end do
                ms(b + 1) = t
            end do
        end function layer_members
    end subroutine place_across

    subroutine sort_real(v)
        real, intent(inout) :: v(:)
        integer :: i, j
        real :: t
        do i = 2, size(v)
            t = v(i)
            j = i - 1
            do while (j >= 1)
                if (v(j) <= t) exit
                v(j + 1) = v(j)
                j = j - 1
            end do
            v(j + 1) = t
        end do
    end subroutine sort_real

    ! --- text helpers -----------------------------------------------------------------------

    function first_word(s) result(w)
        character(*), intent(in) :: s
        character(len=:), allocatable :: w
        integer :: k
        k = scan(s, " ")
        if (k == 0) then
            w = s
        else
            w = s(:k - 1)
        end if
    end function first_word

    logical function starts(s, prefix)
        character(*), intent(in) :: s, prefix
        starts = .false.
        if (len(s) >= len(prefix)) starts = s(:len(prefix)) == prefix
    end function starts

    subroutine skip_blanks(s, p)
        character(*), intent(in) :: s
        integer, intent(inout) :: p
        do while (p <= len(s))
            if (s(p:p) /= " " .and. s(p:p) /= achar(9)) exit
            p = p + 1
        end do
    end subroutine skip_blanks

    function itoa(n) result(s)
        integer, intent(in) :: n
        character(len=:), allocatable :: s
        character(len=16) :: b
        write (b, '(i0)') n
        s = trim(b)
    end function itoa

    subroutine add_class(classes, c)
        !! c after the classes; grown by hand, as gfortran's array
        !! constructors mishandle deferred-length components
        type(class_t), allocatable, intent(inout) :: classes(:)
        type(class_t), intent(in) :: c
        type(class_t), allocatable :: grown(:)
        integer :: j
        allocate (grown(size(classes) + 1))
        do j = 1, size(classes)
            call move_alloc(classes(j)%name, grown(j)%name)
            grown(j)%fill = classes(j)%fill
            grown(j)%stroke = classes(j)%stroke
            grown(j)%color = classes(j)%color
        end do
        grown(size(grown)) = c
        call move_alloc(grown, classes)
    end subroutine add_class

end module office_graph
