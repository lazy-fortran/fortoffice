module office_chart
    !! Charts of Word documents (DrawingML chart parts) drawn from the values
    !! cached in the part: line, column, bar, area, pie, doughnut and scatter
    !! charts with their title, axes, gridlines and legend, laid out as Excel
    !! lays them out by default. The drawing is written as an EMF metafile,
    !! which fortimg turns into pixels like any other picture.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t
    use fortooxml, only: xml_doc_t, xml_parse, xml_local, xml_attr, xml_has_attr, xml_content, XML_ELEMENT
    use fortui, only: ui_text_advance
    implicit none
    private

    public :: is_chart, chart_emf

    type :: series_t
        character(len=:), allocatable :: name
        real, allocatable :: v(:), x(:)
        logical, allocatable :: have(:)
        integer :: color = -1
    end type series_t

    type :: chart_t
        character(len=16) :: kind = ""          ! line, bar, area, pie, scatter
        logical :: horizontal = .false., stacked = .false., percent = .false.
        logical :: doughnut = .false., date_axis = .false.
        character(len=:), allocatable :: title, val_title, cat_format, val_format
        character(len=64), allocatable :: cats(:)
        real, allocatable :: cat_num(:)
        type(series_t), allocatable :: ser(:)
        integer :: n_ser = 0, n_cat = 0
        logical :: legend = .false., gridlines = .false., val_deleted = .false., cat_deleted = .false.
        character(len=1) :: legend_pos = "r"
        logical :: have_min = .false., have_max = .false.
        real :: vmin = 0.0, vmax = 0.0
        integer :: gap = 150
    end type chart_t

    ! the EMF being written, in tenths of a point
    type :: emf_t
        integer(int8), allocatable :: b(:)
        integer :: n = 0, records = 0, handles = 1
    end type emf_t

    character(*), parameter :: FONT = "Calibri"
    real, parameter :: TEXT_PT = 10.0, TITLE_PT = 14.0

contains

    logical function is_chart(data)
        !! A DrawingML chart part.
        character(*), intent(in) :: data
        is_chart = index(data(1:min(len(data), 600)), "chartSpace") > 0
    end function is_chart

    subroutine chart_emf(data, accents, w, h, bytes)
        !! The chart part `data` drawn into a w by h points EMF; `accents`
        !! are the theme's six accent colours, which series take in turn.
        character(*), intent(in) :: data
        integer, intent(in) :: accents(6)
        real, intent(in) :: w, h
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(xml_doc_t) :: x
        type(status_t) :: st
        type(chart_t) :: c
        type(emf_t) :: e
        call xml_parse(data, x, st)
        call read_chart(x, c, accents)
        call emf_begin(e, w, h)
        call draw(c, e, w, h)
        call emf_end(e)
        bytes = e%b(1:e%n)
    end subroutine chart_emf

    ! --- reading -------------------------------------------------------------

    subroutine read_chart(x, c, accents)
        type(xml_doc_t), intent(in) :: x
        type(chart_t), intent(inout) :: c
        integer, intent(in) :: accents(6)
        integer :: chart, plot, k, t, s, n
        c%title = ""
        c%val_title = ""
        c%cat_format = ""
        c%val_format = ""
        allocate (c%ser(0), c%cats(0), c%cat_num(0))
        chart = find(x, 1, "chart")
        if (chart == 0) return
        t = child(x, chart, "title")
        if (t > 0) c%title = rich_text(x, t)
        plot = child(x, chart, "plotArea")
        if (plot == 0) return
        k = x%nodes(plot)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT .and. c%kind == "") then
                select case (xml_local(x, k))
                case ("lineChart", "line3DChart")
                    c%kind = "line"
                case ("barChart", "bar3DChart")
                    c%kind = "bar"
                    c%horizontal = attr_val(x, child(x, k, "barDir")) == "bar"
                case ("areaChart", "area3DChart")
                    c%kind = "area"
                case ("pieChart", "pie3DChart", "ofPieChart")
                    c%kind = "pie"
                case ("doughnutChart")
                    c%kind = "pie"
                    c%doughnut = .true.
                case ("scatterChart")
                    c%kind = "scatter"
                end select
                if (c%kind /= "") then
                    c%stacked = index(attr_val(x, child(x, k, "grouping")), "tacked") > 0
                    c%percent = attr_val(x, child(x, k, "grouping")) == "percentStacked"
                    if (child(x, k, "gapWidth") > 0) c%gap = int_of(attr_val(x, child(x, k, "gapWidth")), 150)
                    call read_series(x, k, c, accents)
                end if
            end if
            k = x%nodes(k)%next
        end do
        ! axes: the value axis' range, format, gridlines and title; dates
        k = x%nodes(plot)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT) then
                select case (xml_local(x, k))
                case ("valAx")
                    if (c%kind == "scatter" .and. attr_val(x, child(x, k, "axPos")) == "b") then
                        k = x%nodes(k)%next
                        cycle
                    end if
                    s = child(x, k, "scaling")
                    if (child(x, s, "min") > 0) then
                        c%have_min = .true.
                        c%vmin = real_of(attr_val(x, child(x, s, "min")))
                    end if
                    if (child(x, s, "max") > 0) then
                        c%have_max = .true.
                        c%vmax = real_of(attr_val(x, child(x, s, "max")))
                    end if
                    c%gridlines = child(x, k, "majorGridlines") > 0
                    c%val_deleted = attr_val(x, child(x, k, "delete")) == "1"
                    if (child(x, k, "numFmt") > 0) c%val_format = xml_attr(x, child(x, k, "numFmt"), "formatCode")
                    t = child(x, k, "title")
                    if (t > 0) c%val_title = rich_text(x, t)
                case ("catAx", "dateAx")
                    c%date_axis = xml_local(x, k) == "dateAx"
                    c%cat_deleted = attr_val(x, child(x, k, "delete")) == "1"
                    if (child(x, k, "numFmt") > 0 .and. len(c%cat_format) == 0) &
                        c%cat_format = xml_attr(x, child(x, k, "numFmt"), "formatCode")
                end select
            end if
            k = x%nodes(k)%next
        end do
        ! a single series without a title of its own is titled by its name
        if (t == 0 .and. attr_val(x, child(x, chart, "autoTitleDeleted")) == "0" .and. c%n_ser == 1) &
            c%title = c%ser(1)%name
        k = child(x, chart, "legend")
        c%legend = k > 0
        if (k > 0) then
            if (child(x, k, "legendPos") > 0) c%legend_pos = attr_val(x, child(x, k, "legendPos"))
        end if
        n = c%n_cat
        if (c%date_axis .and. n > 1 .and. size(c%cat_num) == n) call sort_by_date(c)
    end subroutine read_chart

    subroutine read_series(x, group, c, accents)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: group, accents(6)
        type(chart_t), intent(inout) :: c
        type(series_t), allocatable :: more(:)
        type(series_t) :: s
        integer :: k, t, vals, cats, n, idx
        k = x%nodes(group)%first
        do while (k > 0)
            if (x%nodes(k)%kind == XML_ELEMENT .and. xml_local(x, k) == "ser") then
                s = series_t()
                s%name = ""
                t = child(x, k, "tx")
                if (t > 0) s%name = trim(xml_content(x, find(x, t, "v")))
                if (t > 0 .and. len(s%name) == 0) s%name = trim(xml_content(x, t))
                idx = int_of(attr_val(x, child(x, k, "idx")), c%n_ser)
                s%color = series_color(x, k, c%kind == "line" .or. c%kind == "scatter")
                if (s%color < 0) s%color = accents(mod(idx, 6) + 1)
                vals = child(x, k, "val")
                if (vals == 0) vals = child(x, k, "yVal")
                cats = child(x, k, "cat")
                if (cats == 0) cats = child(x, k, "xVal")
                n = 0
                if (vals > 0) n = point_count(x, vals)
                if (cats > 0) n = max(n, point_count(x, cats))
                allocate (s%v(n), s%x(n), s%have(n))
                s%v = 0.0
                s%have = .false.
                do idx = 1, n
                    s%x(idx) = real(idx)
                end do
                if (vals > 0) call points(x, vals, s%v, s%have)
                if (cats > 0 .and. c%n_cat == 0) call read_cats(x, cats, n, c)
                if (cats > 0 .and. c%kind == "scatter") call numbers(x, cats, s%x)
                allocate (more(c%n_ser + 1))
                if (c%n_ser > 0) more(1:c%n_ser) = c%ser(1:c%n_ser)
                more(c%n_ser + 1) = s
                call move_alloc(more, c%ser)
                c%n_ser = c%n_ser + 1
                c%n_cat = max(c%n_cat, n)
            end if
            k = x%nodes(k)%next
        end do
    end subroutine read_series

    integer function series_color(x, ser, line) result(color)
        !! The series' own colour: its line's for lines, else its fill's.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: ser
        logical, intent(in) :: line
        integer :: sp, f
        color = -1
        sp = child(x, ser, "spPr")
        if (sp == 0) return
        f = 0
        if (line .and. child(x, sp, "ln") > 0) f = child(x, child(x, sp, "ln"), "solidFill")
        if (f == 0) f = child(x, sp, "solidFill")
        if (f == 0) return
        if (child(x, f, "srgbClr") > 0) color = hex(attr_val(x, child(x, f, "srgbClr")))
    end function series_color

    integer function point_count(x, holder) result(n)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder
        integer :: pc
        n = 0
        pc = find(x, holder, "ptCount")
        if (pc > 0) n = int_of(attr_val(x, pc), 0)
    end function point_count

    subroutine points(x, holder, v, have)
        !! The cached numbers of a reference or literal: v(idx + 1).
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder
        real, intent(inout) :: v(:)
        logical, intent(inout) :: have(:)
        integer :: k, idx
        do k = holder + 1, x%n
            if (.not. inside(x, k, holder)) exit
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) /= "pt") cycle
            idx = int_of(xml_attr(x, k, "idx"), -1) + 1
            if (idx < 1 .or. idx > size(v)) cycle
            v(idx) = real_of(xml_content(x, find(x, k, "v")))
            have(idx) = .true.
        end do
    end subroutine points

    subroutine numbers(x, holder, v)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder
        real, intent(inout) :: v(:)
        logical, allocatable :: have(:)
        allocate (have(size(v)))
        have = .false.
        call points(x, holder, v, have)
    end subroutine numbers

    subroutine read_cats(x, holder, n, c)
        !! Category labels: strings, or numbers in their format.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: holder, n
        type(chart_t), intent(inout) :: c
        integer :: k, idx, fc
        logical, allocatable :: have(:)
        deallocate (c%cats, c%cat_num)
        allocate (c%cats(n), c%cat_num(n), have(n))
        c%cats = ""
        c%cat_num = 0.0
        have = .false.
        fc = find(x, holder, "formatCode")
        if (fc > 0 .and. len(c%cat_format) == 0) c%cat_format = trim(xml_content(x, fc))
        do k = holder + 1, x%n
            if (.not. inside(x, k, holder)) exit
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) /= "pt") cycle
            idx = int_of(xml_attr(x, k, "idx"), -1) + 1
            if (idx < 1 .or. idx > n) cycle
            c%cats(idx) = trim(xml_content(x, find(x, k, "v")))
            c%cat_num(idx) = real_of(c%cats(idx))
        end do
        if (find(x, holder, "numCache") > 0 .or. find(x, holder, "numLit") > 0) then
            do idx = 1, n
                if (len_trim(c%cats(idx)) > 0) c%cats(idx) = format_number(c%cat_num(idx), c%cat_format)
            end do
        else
            c%date_axis = .false.
        end if
    end subroutine read_cats

    subroutine sort_by_date(c)
        !! A date axis runs from the earliest date: points in date order.
        type(chart_t), intent(inout) :: c
        integer :: i, j, n, s
        integer, allocatable :: order(:)
        n = c%n_cat
        allocate (order(n))
        order = [(i, i = 1, n)]
        do i = 2, n
            j = i
            do while (j > 1)
                if (c%cat_num(order(j - 1)) <= c%cat_num(order(j))) exit
                order(j - 1:j) = [order(j), order(j - 1)]
                j = j - 1
            end do
        end do
        c%cats = c%cats(order)
        c%cat_num = c%cat_num(order)
        do s = 1, c%n_ser
            if (size(c%ser(s)%v) /= n) cycle
            c%ser(s)%v = c%ser(s)%v(order)
            c%ser(s)%have = c%ser(s)%have(order)
        end do
    end subroutine sort_by_date

    function rich_text(x, t) result(s)
        !! The text of a title: its runs, else "".
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: t
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = t + 1, x%n
            if (.not. inside(x, k, t)) exit
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == "t") s = s // xml_content(x, k)
            if (xml_local(x, k) == "v" .and. len(s) == 0) s = xml_content(x, k)
        end do
    end function rich_text

    ! --- drawing -------------------------------------------------------------

    subroutine draw(c, e, w, h)
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        real, intent(in) :: w, h
        real :: top, left, right, bottom, lw, step, lo, hi, y, xv, label_w, cat_h, band, bw, base
        real :: pad, gx, gy
        integer :: s, i, k, nticks
        logical :: rotated
        character(len=:), allocatable :: lab
        real, allocatable :: px(:), py(:)
        pad = 7.0
        top = pad
        ! title
        if (len(c%title) > 0) then
            call text(e, c%title, 0.5 * w, top, TITLE_PT, .true., 0, 6, 0)
            top = top + TITLE_PT * 1.3 + 4.0
        end if
        right = w - pad
        bottom = h - pad
        left = pad
        ! legend at the right (or the bottom)
        if (c%legend .and. c%n_ser > 0) then
            if (c%legend_pos == "b") then
                bottom = bottom - TEXT_PT * 1.4 - 4.0
                call legend_bottom(c, e, w, bottom + 4.0)
            else
                lw = 0.0
                if (c%kind == "pie") then
                    do i = 1, c%n_cat
                        lw = max(lw, advance(trim(c%cats(i)), TEXT_PT, .false.))
                    end do
                else
                    do s = 1, c%n_ser
                        lw = max(lw, advance(c%ser(s)%name, TEXT_PT, .false.))
                    end do
                end if
                lw = lw + 28.0
                right = right - lw - 6.0
                call legend_right(c, e, right + 6.0, top, bottom)
            end if
        end if
        if (c%kind == "pie") then
            call draw_pie(c, e, left, top, right, bottom)
            return
        end if
        ! value axis range and its labels' width
        call value_range(c, lo, hi, step)
        nticks = nint((hi - lo) / step)
        label_w = 0.0
        if (.not. c%val_deleted) then
            do k = 0, nticks
                label_w = max(label_w, advance(format_number(lo + k * step, c%val_format), TEXT_PT, .false.))
            end do
        end if
        if (len(c%val_title) > 0) left = left + TEXT_PT * 1.3 + 4.0
        if (.not. c%horizontal) left = left + label_w + 6.0
        ! category labels: across, or turned upright when they do not fit
        cat_h = 0.0
        rotated = .false.
        if (.not. c%cat_deleted .and. c%n_cat > 0) then
            band = (right - left) / real(max(1, c%n_cat))
            lw = 0.0
            do i = 1, c%n_cat
                lw = max(lw, advance(trim(c%cats(i)), TEXT_PT, .false.))
            end do
            rotated = lw > band - 2.0 .and. .not. c%horizontal
            cat_h = merge(lw, TEXT_PT * 1.3, rotated) + 6.0
        end if
        if (c%horizontal) then
            lw = 0.0
            do i = 1, c%n_cat
                lw = max(lw, advance(trim(c%cats(i)), TEXT_PT, .false.))
            end do
            left = left + lw + 6.0
            cat_h = TEXT_PT * 1.3 + 6.0
        end if
        bottom = bottom - cat_h
        top = top + TEXT_PT * 0.6
        if (len(c%val_title) > 0) call text(e, c%val_title, pad, 0.5 * (top + bottom), TEXT_PT, .true., 900, 6, 0)
        ! gridlines and value labels
        do k = 0, nticks
            xv = lo + k * step
            if (c%horizontal) then
                gx = left + (xv - lo) / (hi - lo) * (right - left)
                if (c%gridlines) call line(e, gx, top, gx, bottom, int(z'868686'), 0.75)
                if (.not. c%val_deleted) call text(e, format_number(xv, c%val_format), gx, bottom + 3.0, &
                    TEXT_PT, .false., 0, 6, 0)
            else
                gy = bottom - (xv - lo) / (hi - lo) * (bottom - top)
                if (c%gridlines) call line(e, left, gy, right, gy, int(z'868686'), 0.75)
                if (.not. c%val_deleted) call text(e, format_number(xv, c%val_format), left - 4.0, gy, &
                    TEXT_PT, .false., 0, 2, 1)
            end if
        end do
        ! axis lines
        call line(e, left, bottom, right, bottom, int(z'868686'), 0.75)
        call line(e, left, top, left, bottom, int(z'868686'), 0.75)
        ! category labels
        if (c%n_cat > 0) then
            band = merge(bottom - top, right - left, c%horizontal) / real(c%n_cat)
            do i = 1, c%n_cat
                if (c%cat_deleted) exit
                lab = trim(c%cats(i))
                if (c%horizontal) then
                    call text(e, lab, left - 4.0, bottom - (i - 0.5) * band, TEXT_PT, .false., 0, 2, 1)
                else if (rotated) then
                    call text(e, lab, left + (i - 0.5) * band, bottom + 4.0, TEXT_PT, .false., 900, 2, 1)
                else
                    call text(e, lab, left + (i - 0.5) * band, bottom + 3.0, TEXT_PT, .false., 0, 6, 0)
                end if
            end do
        end if
        ! the data
        select case (c%kind)
        case ("line", "scatter", "area")
            do s = 1, c%n_ser
                allocate (px(0), py(0))
                do i = 1, size(c%ser(s)%v)
                    if (.not. c%ser(s)%have(i)) cycle
                    y = stacked_value(c, s, i)
                    if (c%kind == "scatter") then
                        px = [px, left + (c%ser(s)%x(i) - minval(c%ser(s)%x)) / &
                            max(1.0e-9, maxval(c%ser(s)%x) - minval(c%ser(s)%x)) * (right - left)]
                    else
                        px = [px, left + (i - 0.5) * (right - left) / real(max(1, c%n_cat))]
                    end if
                    py = [py, bottom - (y - lo) / (hi - lo) * (bottom - top)]
                end do
                if (size(px) > 1) then
                    if (c%kind == "area") then
                        call polygon(e, [px(1), px, px(size(px))], [bottom, py, bottom], c%ser(s)%color)
                    else
                        call polyline(e, px, py, c%ser(s)%color, 2.25)
                    end if
                end if
                deallocate (px, py)
            end do
        case ("bar")
            band = merge(bottom - top, right - left, c%horizontal) / real(max(1, c%n_cat))
            bw = band / (1.0 + c%gap / 100.0)
            if (.not. c%stacked) bw = bw / real(max(1, c%n_ser))
            base = max(lo, min(hi, 0.0))
            do s = 1, c%n_ser
                do i = 1, size(c%ser(s)%v)
                    if (.not. c%ser(s)%have(i)) cycle
                    y = stacked_value(c, s, i)
                    xv = y - merge(c%ser(s)%v(i), 0.0, c%stacked)
                    if (c%stacked) then
                        gx = (i - 1) * band + 0.5 * (band - bw)
                    else
                        gx = (i - 1) * band + 0.5 * (band - bw * c%n_ser) + (s - 1) * bw
                    end if
                    if (.not. c%stacked) xv = base
                    if (c%horizontal) then
                        call rect(e, left + (min(xv, y) - lo) / (hi - lo) * (right - left), &
                            bottom - gx - bw, left + (max(xv, y) - lo) / (hi - lo) * (right - left), &
                            bottom - gx, c%ser(s)%color)
                    else
                        call rect(e, left + gx, bottom - (max(xv, y) - lo) / (hi - lo) * (bottom - top), &
                            left + gx + bw, bottom - (min(xv, y) - lo) / (hi - lo) * (bottom - top), c%ser(s)%color)
                    end if
                end do
            end do
        end select
    end subroutine draw

    real function stacked_value(c, s, i) result(y)
        !! The value of series s at point i, on top of the series before it
        !! in stacked charts, as a percentage of the point's sum in 100 % ones.
        type(chart_t), intent(in) :: c
        integer, intent(in) :: s, i
        integer :: j
        real :: total
        y = c%ser(s)%v(i)
        if (.not. c%stacked) return
        do j = 1, s - 1
            if (i <= size(c%ser(j)%v)) y = y + c%ser(j)%v(i)
        end do
        if (c%percent) then
            total = 0.0
            do j = 1, c%n_ser
                if (i <= size(c%ser(j)%v)) total = total + c%ser(j)%v(i)
            end do
            if (abs(total) > 0.0) y = 100.0 * y / total
        end if
    end function stacked_value

    subroutine value_range(c, lo, hi, step)
        !! Excel's automatic axis: from 0 unless the data stay far from it,
        !! to a round number above the largest value, in 5 to 10 round steps.
        type(chart_t), intent(in) :: c
        real, intent(out) :: lo, hi, step
        real :: dmin, dmax, mag, r
        integer :: s, i
        dmin = huge(1.0)
        dmax = -huge(1.0)
        do s = 1, c%n_ser
            do i = 1, size(c%ser(s)%v)
                if (.not. c%ser(s)%have(i)) cycle
                dmin = min(dmin, stacked_value(c, s, i))
                dmax = max(dmax, stacked_value(c, s, i))
            end do
        end do
        if (dmin > dmax) then
            dmin = 0.0
            dmax = 1.0
        end if
        if (c%percent) then
            dmin = 0.0
            dmax = 100.0
        end if
        if (dmin > 0.0) then
            if (dmax - dmin > dmax / 6.0) dmin = 0.0
        else if (dmax < 0.0) then
            if (dmax - dmin > abs(dmin) / 6.0) dmax = 0.0
        end if
        if (c%have_min) dmin = c%vmin
        if (c%have_max) dmax = c%vmax
        if (dmax <= dmin) dmax = dmin + 1.0
        r = dmax - dmin
        mag = 10.0 ** floor(log10(r / 5.0))
        step = mag
        if (r / step > 10.0) step = 2.0 * mag
        if (r / step > 10.0) step = 5.0 * mag
        if (r / step > 10.0) step = 10.0 * mag
        lo = dmin
        if (.not. c%have_min) lo = step * floor(dmin / step)
        hi = step * ceiling(dmax / step - 1.0e-6)
        if (c%have_max) hi = dmax
        if (hi <= lo) hi = lo + step
    end subroutine value_range

    subroutine legend_right(c, e, x, top, bottom)
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x, top, bottom
        real :: y, lh
        integer :: s, n
        lh = TEXT_PT * 1.4
        n = merge(c%n_cat, c%n_ser, c%kind == "pie")
        y = 0.5 * (top + bottom) - 0.5 * lh * n
        do s = 1, n
            call key(c, e, s, x, y + 0.5 * lh)
            call text(e, legend_name(c, s), x + 24.0, y + 0.5 * lh, TEXT_PT, .false., 0, 0, 1)
            y = y + lh
        end do
    end subroutine legend_right

    subroutine legend_bottom(c, e, w, y)
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        real, intent(in) :: w, y
        real :: total, x
        integer :: s, n
        n = merge(c%n_cat, c%n_ser, c%kind == "pie")
        total = 0.0
        do s = 1, n
            total = total + advance(legend_name(c, s), TEXT_PT, .false.) + 34.0
        end do
        x = 0.5 * (w - total)
        do s = 1, n
            call key(c, e, s, x, y + 0.5 * TEXT_PT)
            call text(e, legend_name(c, s), x + 24.0, y + 0.5 * TEXT_PT, TEXT_PT, .false., 0, 0, 1)
            x = x + advance(legend_name(c, s), TEXT_PT, .false.) + 34.0
        end do
    end subroutine legend_bottom

    function legend_name(c, s) result(name)
        type(chart_t), intent(in) :: c
        integer, intent(in) :: s
        character(len=:), allocatable :: name
        if (c%kind == "pie") then
            name = trim(c%cats(min(s, size(c%cats))))
        else
            name = c%ser(s)%name
        end if
    end function legend_name

    subroutine key(c, e, s, x, y)
        !! A legend's sample: a line for lines, a square for the rest.
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        integer, intent(in) :: s
        real, intent(in) :: x, y
        integer :: color
        if (c%kind == "pie") then
            color = pie_color(c, s)
        else
            color = c%ser(s)%color
        end if
        if (c%kind == "line" .or. c%kind == "scatter") then
            call line(e, x, y, x + 20.0, y, color, 2.25)
        else
            call rect(e, x + 6.0, y - 3.5, x + 13.0, y + 3.5, color)
        end if
    end subroutine key

    integer function pie_color(c, i) result(color)
        !! Pie slices take the accents in turn, darker and lighter after six.
        type(chart_t), intent(in) :: c
        integer, intent(in) :: i
        integer, parameter :: OFFICE(6) = [int(z'4F81BD'), int(z'C0504D'), int(z'9BBB59'), int(z'8064A2'), &
            int(z'4BACC6'), int(z'F79646')]
        color = OFFICE(mod(i - 1, 6) + 1)
        if (c%n_ser > 0 .and. i == 1 .and. c%ser(1)%color >= 0 .and. c%n_cat == 1) color = c%ser(1)%color
    end function pie_color

    subroutine draw_pie(c, e, left, top, right, bottom)
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        real, intent(in) :: left, top, right, bottom
        real :: cx, cy, r, total, a0, a1, t
        real, allocatable :: px(:), py(:)
        integer :: i, k, steps
        if (c%n_ser == 0) return
        cx = 0.5 * (left + right)
        cy = 0.5 * (top + bottom)
        r = 0.45 * min(right - left, bottom - top)
        total = sum(abs(c%ser(1)%v), mask=c%ser(1)%have)
        if (total <= 0.0) return
        a0 = 0.0
        do i = 1, size(c%ser(1)%v)
            if (.not. c%ser(1)%have(i)) cycle
            a1 = a0 + abs(c%ser(1)%v(i)) / total * 6.2831853
            steps = max(2, nint((a1 - a0) / 0.05))
            allocate (px(steps + 2), py(steps + 2))
            px(1) = cx
            py(1) = cy
            do k = 0, steps
                ! from twelve o'clock, clockwise
                t = a0 + (a1 - a0) * k / steps
                px(k + 2) = cx + r * sin(t)
                py(k + 2) = cy - r * cos(t)
            end do
            call polygon(e, px, py, pie_color(c, i))
            call polyline(e, px, py, int(z'FFFFFF'), 0.75)
            deallocate (px, py)
            a0 = a1
        end do
        if (c%doughnut) call ellipse(e, cx - 0.5 * r, cy - 0.5 * r, cx + 0.5 * r, cy + 0.5 * r, int(z'FFFFFF'))
    end subroutine draw_pie

    ! --- numbers -------------------------------------------------------------

    function format_number(v, fmt) result(s)
        !! v in an Excel number format: dates (d, m, y), percentages, a
        !! number of decimals, thousands separators; General otherwise.
        real, intent(in) :: v
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s, f
        integer :: dot, dec, k
        real :: x
        character(len=32) :: buf
        f = fmt
        k = index(f, ";")
        if (k > 0) f = f(1:k - 1)
        if (scan(f, "dmy") > 0 .and. index(f, "General") == 0) then
            s = format_date(v, f)
            return
        end if
        x = v
        if (index(f, "%") > 0) x = 100.0 * v
        dot = index(f, ".")
        dec = 0
        if (dot > 0) then
            do k = dot + 1, len(f)
                if (f(k:k) /= "0" .and. f(k:k) /= "#") exit
                dec = dec + 1
            end do
        end if
        if (len_trim(f) == 0 .or. index(f, "General") > 0) then
            write (buf, '(g0)') x
            s = trim(adjustl(buf))
            if (index(s, ".") > 0 .and. index(s, "E") == 0) then
                do while (s(len(s):len(s)) == "0")
                    s = s(1:len(s) - 1)
                end do
                if (s(len(s):len(s)) == ".") s = s(1:len(s) - 1)
            end if
            if (abs(x - nint(x)) < 1.0e-6 * max(1.0, abs(x))) then
                write (buf, '(i0)') nint(x)
                s = trim(buf)
            else
                write (buf, '(f0.4)') x
                s = trim(adjustl(buf))
                do while (s(len(s):len(s)) == "0")
                    s = s(1:len(s) - 1)
                end do
                if (s(1:1) == ".") s = "0" // s
                if (s(1:2) == "-.") s = "-0" // s(2:)
            end if
        else
            write (buf, '(f0.' // achar(48 + min(9, dec)) // ')') x
            s = trim(adjustl(buf))
            if (s(1:1) == ".") s = "0" // s
            if (s(1:2) == "-.") s = "-0" // s(2:)
            if (dec == 0 .and. s(len(s):len(s)) == ".") s = s(1:len(s) - 1)
            if (index(f, ",") > 0 .and. index(f, ",") < max(dot, len(f) + 1)) s = thousands(s)
        end if
        if (index(f, "%") > 0) s = s // "%"
    end function format_number

    function thousands(s) result(t)
        character(*), intent(in) :: s
        character(len=:), allocatable :: t
        integer :: dot, k, n
        dot = index(s, ".")
        if (dot == 0) dot = len(s) + 1
        t = s(dot:)
        n = 0
        do k = dot - 1, 1, -1
            if (n == 3 .and. s(k:k) /= "-") then
                t = "," // t
                n = 0
            end if
            t = s(k:k) // t
            n = n + 1
        end do
    end function thousands

    function format_date(serial, f) result(s)
        !! An Excel date serial (1900 system) in the date format f.
        real, intent(in) :: serial
        character(*), intent(in) :: f
        character(len=:), allocatable :: s
        character(*), parameter :: MONTHS = "JanFebMarAprMayJunJulAugSepOctNovDec"
        integer :: y, m, d, k, run
        character(len=8) :: buf
        call civil(int(serial), y, m, d)
        s = ""
        k = 1
        do while (k <= len(f))
            run = 1
            do while (k + run <= len(f))
                if (f(k + run:k + run) /= f(k:k)) exit
                run = run + 1
            end do
            select case (f(k:k))
            case ("y")
                if (run >= 3) then
                    write (buf, '(i4.4)') y
                else
                    write (buf, '(i2.2)') mod(y, 100)
                end if
                s = s // trim(buf)
            case ("m")
                if (run >= 3) then
                    s = s // MONTHS(3 * m - 2:3 * m)
                else if (run == 2) then
                    write (buf, '(i2.2)') m
                    s = s // trim(buf)
                else
                    write (buf, '(i0)') m
                    s = s // trim(buf)
                end if
            case ("d")
                if (run == 2) then
                    write (buf, '(i2.2)') d
                else
                    write (buf, '(i0)') d
                end if
                s = s // trim(buf)
            case ("\", '"', "[")
                run = 1
            case default
                s = s // f(k:k + run - 1)
            end select
            k = k + run
        end do
    end function format_date

    subroutine civil(serial, y, m, d)
        !! Day `serial` of Excel's 1900 date system (1 = 1 January 1900,
        !! with its 29 February 1900) as year, month and day.
        integer, intent(in) :: serial
        integer, intent(out) :: y, m, d
        integer :: z, era, doe, yoe, doy, mp
        ! days since 1970-01-01: serial 25569 is 1970-01-01
        z = serial - 25569 + 719468
        era = merge(z, z - 146096, z >= 0) / 146097
        doe = z - era * 146097
        yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
        y = yoe + era * 400
        doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
        mp = (5 * doy + 2) / 153
        d = doy - (153 * mp + 2) / 5 + 1
        m = mp + merge(3, -9, mp < 10)
        if (m <= 2) y = y + 1
    end subroutine civil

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
        do k = 1, len(FONT)
            face(2 * k - 1) = int(iachar(FONT(k:k)), int8)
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

    real function advance(s, size, bold)
        character(*), intent(in) :: s
        real, intent(in) :: size
        logical, intent(in) :: bold
        advance = ui_text_advance(FONT, bold, .false., size, s)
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

    ! --- XML -----------------------------------------------------------------

    integer function child(x, parent, name) result(k)
        !! The first child element of `parent` with local name `name`.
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
        !! The first element named `name` at or below `top`.
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: top
        character(*), intent(in) :: name
        do k = max(1, top), x%n
            if (k > top .and. top > 0) then
                if (.not. inside(x, k, top)) exit
            end if
            if (x%nodes(k)%kind /= XML_ELEMENT) cycle
            if (xml_local(x, k) == name) return
        end do
        k = 0
    end function find

    logical function inside(x, k, top)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: k, top
        integer :: p
        inside = .false.
        p = x%nodes(k)%parent
        do while (p > 0)
            if (p == top) then
                inside = .true.
                return
            end if
            p = x%nodes(p)%parent
        end do
    end function inside

    function attr_val(x, node) result(v)
        type(xml_doc_t), intent(in) :: x
        integer, intent(in) :: node
        character(len=:), allocatable :: v
        v = ""
        if (node > 0) v = xml_attr(x, node, "val")
    end function attr_val

    integer function int_of(s, default) result(v)
        character(*), intent(in) :: s
        integer, intent(in) :: default
        integer :: ios
        read (s, *, iostat=ios) v
        if (ios /= 0) v = default
    end function int_of

    real function real_of(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0.0
    end function real_of

    integer function hex(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        read (s, '(z6)', iostat=ios) v
        if (ios /= 0) v = 0
    end function hex

end module office_chart
