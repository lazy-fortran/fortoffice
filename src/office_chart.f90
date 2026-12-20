module office_chart
    !! Charts of the common model (read by fortooxml from DrawingML chart
    !! parts of Word, Excel and PowerPoint) drawn from their cached values: line, column, bar, area, pie, doughnut and scatter
    !! charts with their title, axes, gridlines and legend, laid out as Excel
    !! lays them out by default. The drawing is written as an EMF metafile,
    !! which fortimg turns into pixels like any other picture.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t
    use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
    use fortooxml, only: chart_read, excel_format
    use fortdoc_chart, only: model_chart_t => chart_t, CHART_LINE, CHART_RADAR, CHART_OTHER, CHART_COLUMN, &
        CHART_BAR, CHART_AREA, CHART_PIE, CHART_DOUGHNUT, CHART_SCATTER, GROUP_CLUSTERED, GROUP_PERCENT, &
        AT_NONE => LEGEND_NONE, AT_LEFT => LEGEND_LEFT, AT_TOP => LEGEND_TOP, AT_BOTTOM => LEGEND_BOTTOM
    use office_emf, only: emf_t, emf_begin, emf_end, line, polyline, polygon, rect, ellipse, text, advance
    implicit none
    private

    public :: is_chart, chart_emf, model_emf

    type :: series_t
        character(len=:), allocatable :: name
        real, allocatable :: v(:), x(:)
        logical, allocatable :: have(:)
        integer :: color = -1
        ! markers at the points, and no line between them
        logical :: markers = .false., no_line = .false.
        ! data labels (value, share of the whole, category) and how far each
        ! pie slice is pulled out, in shares of the radius
        logical :: label_value = .false., label_percent = .false., label_category = .false.
        real, allocatable :: explode(:)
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
        ! the plot area placed by hand: left, top, width, height in shares
        ! of the chart (-1 automatic)
        real :: plot(4) = -1.0
    end type chart_t


    real, parameter :: TEXT_PT = 10.0, TITLE_PT = 14.0

contains

    logical function is_chart(data)
        !! A DrawingML chart part.
        character(*), intent(in) :: data
        is_chart = index(data(1:min(len(data), 600)), "chartSpace") > 0
    end function is_chart

    subroutine chart_emf(data, theme, w, h, bytes)
        !! The chart part `data` drawn into a w by h points EMF; `theme` holds
        !! the theme's colours (dk1, lt1, dk2, lt2, accent1..6, hlink,
        !! folHlink), whose accents series take in turn.
        character(*), intent(in) :: data
        integer, intent(in) :: theme(12)
        real, intent(in) :: w, h
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(model_chart_t) :: m
        type(status_t) :: st
        call chart_read(data, theme, m, st)
        call model_emf(m, w, h, bytes)
    end subroutine chart_emf

    subroutine model_emf(m, w, h, bytes)
        !! Chart m of the common model drawn into a w by h points EMF.
        type(model_chart_t), intent(in) :: m
        real, intent(in) :: w, h
        integer(int8), allocatable, intent(out) :: bytes(:)
        type(chart_t) :: c
        type(emf_t) :: e
        call from_model(m, c)
        call emf_begin(e, w, h)
        call draw(c, e, w, h)
        call emf_end(e)
        bytes = e%b(1:e%n)
    end subroutine model_emf

    ! --- the model -----------------------------------------------------------

    subroutine from_model(m, c)
        !! The drawing's view of a chart of the common model.
        type(model_chart_t), intent(in) :: m
        type(chart_t), intent(out) :: c
        integer :: k, n, j
        select case (m%kind)
        case (CHART_LINE, CHART_RADAR, CHART_OTHER); c%kind = "line"
        case (CHART_COLUMN, CHART_BAR); c%kind = "bar"
        case (CHART_AREA); c%kind = "area"
        case (CHART_PIE, CHART_DOUGHNUT); c%kind = "pie"
        case (CHART_SCATTER); c%kind = "scatter"
        end select
        c%horizontal = m%kind == CHART_BAR
        c%doughnut = m%kind == CHART_DOUGHNUT
        c%stacked = m%grouping /= GROUP_CLUSTERED
        c%percent = m%grouping == GROUP_PERCENT
        c%gap = m%gap
        c%plot = m%plot
        c%title = ""
        if (allocated(m%title)) c%title = m%title
        c%val_title = ""
        if (allocated(m%val_axis%title)) c%val_title = m%val_axis%title
        c%cat_format = ""
        if (allocated(m%cat_axis%num_fmt)) c%cat_format = m%cat_axis%num_fmt
        c%val_format = ""
        if (allocated(m%val_axis%num_fmt)) c%val_format = m%val_axis%num_fmt
        c%date_axis = m%cat_axis%date .and. m%numeric_categories
        c%gridlines = m%val_axis%gridlines
        c%val_deleted = .not. m%val_axis%shown
        c%cat_deleted = .not. m%cat_axis%shown
        c%have_min = .not. m%val_axis%auto_min
        c%have_max = .not. m%val_axis%auto_max
        c%vmin = real(m%val_axis%min)
        c%vmax = real(m%val_axis%max)
        c%legend = m%legend /= AT_NONE
        select case (m%legend)
        case (AT_LEFT); c%legend_pos = "l"
        case (AT_TOP); c%legend_pos = "t"
        case (AT_BOTTOM); c%legend_pos = "b"
        case default; c%legend_pos = "r"
        end select
        c%n_ser = 0
        if (allocated(m%series)) c%n_ser = size(m%series)
        allocate (c%ser(c%n_ser))
        n = 0
        do k = 1, c%n_ser
            associate (ms => m%series(k), s => c%ser(k))
                s%name = ""
                if (allocated(ms%name)) s%name = ms%name
                j = 0
                if (allocated(ms%values)) j = size(ms%values)
                allocate (s%v(j), s%x(j), s%have(j))
                s%have = .false.
                s%v = 0.0
                if (j > 0) then
                    s%have = .not. ieee_is_nan(ms%values)
                    where (s%have) s%v = real(ms%values)
                end if
                do j = 1, size(s%x)
                    s%x(j) = real(j)
                end do
                s%label_value = ms%label_value
                s%label_percent = ms%label_percent
                s%label_category = ms%label_category
                allocate (s%explode(size(s%v)))
                s%explode = ms%explosion / 100.0
                if (allocated(ms%point_explosion)) then
                    do j = 1, min(size(s%explode), size(ms%point_explosion))
                        if (ms%point_explosion(j) >= 0) s%explode(j) = ms%point_explosion(j) / 100.0
                    end do
                end if
                if (allocated(ms%x) .and. m%kind == CHART_SCATTER) then
                    ! a point without an x value is left out; its x is another's
                    do j = 1, size(s%x)
                        if (j <= size(ms%x)) then
                            if (.not. ieee_is_nan(ms%x(j))) then
                                s%x(j) = real(ms%x(j))
                                cycle
                            end if
                        end if
                        s%have(j) = .false.
                    end do
                    if (any(s%have)) then
                        where (.not. s%have) s%x = minval(s%x, mask=s%have)
                    end if
                end if
                s%color = ms%fill
                if (s%color < 0) s%color = m%palette(mod(ms%idx, 6) + 1)
                s%markers = ms%markers
                s%no_line = ms%no_line
                n = max(n, size(s%v))
            end associate
        end do
        j = 0
        if (allocated(m%categories)) j = size(m%categories)
        c%n_cat = max(n, j)
        allocate (c%cats(c%n_cat), c%cat_num(c%n_cat))
        c%cats = ""
        c%cat_num = 0.0
        do k = 1, min(j, c%n_cat)
            c%cats(k) = m%categories(k)%s
            c%cat_num(k) = real_of(m%categories(k)%s)
            if (m%numeric_categories .and. len_trim(c%cats(k)) > 0) &
                c%cats(k) = format_number(c%cat_num(k), c%cat_format)
        end do
    end subroutine from_model

    real function real_of(s) result(v)
        character(*), intent(in) :: s
        integer :: ios
        v = 0.0
        read (s, *, iostat=ios) v
        if (ios /= 0) v = 0.0
    end function real_of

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
                ! a long name wraps: the legend takes at most a quarter
                ! of the chart's width (Excel's automatic layout)
                lw = min(lw, max(40.0, 0.25 * w - 28.0))
                right = right - lw - 28.0 - 6.0
                call legend_right(c, e, right + 6.0, top, bottom, lw)
            end if
        end if
        if (c%kind == "pie") then
            call placed(left, top, right, bottom)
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
        call placed(left, top, right, bottom)
        ! room for the half of the last value label past the axis's end
        if (c%horizontal .and. .not. c%val_deleted) right = right - 0.5 * label_w
        ! coarser steps where the labels would crowd the axis
        if (c%horizontal) then
            k = int((right - left) / (label_w + 10.0)) - 1
        else
            k = int((bottom - top) / (TEXT_PT * 1.6)) - 1
        end if
        if (nticks > k) then
            call value_range(c, lo, hi, step, k)
            nticks = nint((hi - lo) / step)
        end if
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
                    else if (.not. c%ser(s)%no_line) then
                        call polyline(e, px, py, c%ser(s)%color, 2.25)
                    end if
                end if
                ! markers: circles of 5 pt
                if (c%kind /= "area" .and. c%ser(s)%markers) then
                    do i = 1, size(px)
                        call ellipse(e, px(i) - 2.5, py(i) - 2.5, px(i) + 2.5, py(i) + 2.5, c%ser(s)%color)
                    end do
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
                    ! a data label beyond the bar's end
                    lab = data_label(c, s, i, 0.0)
                    if (len(lab) > 0 .and. .not. c%ser(s)%label_percent) then
                        if (c%horizontal) then
                            call text(e, lab, left + (max(xv, y) - lo) / (hi - lo) * (right - left) + 3.0, &
                                bottom - gx - 0.5 * bw, TEXT_PT, .false., 0, 0, 1)
                        else
                            call text(e, lab, left + gx + 0.5 * bw, bottom - (max(xv, y) - lo) / (hi - lo) * &
                                (bottom - top) - 2.0 - TEXT_PT, TEXT_PT, .false., 0, 6, 0)
                        end if
                    end if
                end do
            end do
        end select
    contains
        subroutine placed(l, t, r, b)
            !! The plot area where the chart places it by hand.
            real, intent(inout) :: l, t, r, b
            if (any(c%plot < 0.0)) return
            l = c%plot(1) * w
            t = c%plot(2) * h
            r = (c%plot(1) + c%plot(3)) * w
            b = (c%plot(2) + c%plot(4)) * h
        end subroutine placed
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

    subroutine value_range(c, lo, hi, step, most)
        !! Excel's automatic axis: from 0 unless the data stay far from it,
        !! to a round number at least a twentieth of the range above the
        !! largest value, in 5 to 10 round steps, or fewer and coarser ones
        !! when only `most` labels fit along the axis.
        type(chart_t), intent(in) :: c
        real, intent(out) :: lo, hi, step
        integer, intent(in), optional :: most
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
        do
            lo = dmin
            if (.not. c%have_min) lo = step * floor(dmin / step)
            hi = step * ceiling(dmax / step - 1.0e-6)
            if (.not. c%have_max .and. hi - dmax < 0.05 * r) hi = hi + step
            if (c%have_max) hi = dmax
            if (hi <= lo) hi = lo + step
            if (.not. present(most)) exit
            if (nint((hi - lo) / step) <= max(1, most)) exit
            ! the next round step: 1, 2, 5, 10, ...
            mag = 10.0 ** floor(log10(step) + 1.0e-6)
            if (step < 1.5 * mag) then
                step = 2.0 * mag
            else if (step < 3.5 * mag) then
                step = 5.0 * mag
            else
                step = 10.0 * mag
            end if
        end do
    end subroutine value_range

    subroutine legend_right(c, e, x, top, bottom, width)
        !! The legend's entries one under another at x, centred between top
        !! and bottom, each name wrapped to `width`.
        type(chart_t), intent(in) :: c
        type(emf_t), intent(inout) :: e
        real, intent(in) :: x, top, bottom, width
        real :: y, lh, total
        integer :: s, n, j
        character(len=:), allocatable :: name
        character(len=256), allocatable :: lines(:)
        lh = TEXT_PT * 1.4
        n = merge(c%n_cat, c%n_ser, c%kind == "pie")
        total = 0.0
        do s = 1, n
            lines = wrapped(legend_name(c, s), width)
            total = total + lh * size(lines) + 0.3 * lh
        end do
        y = 0.5 * (top + bottom) - 0.5 * total
        do s = 1, n
            name = legend_name(c, s)
            lines = wrapped(name, width)
            call key(c, e, s, x, y + 0.5 * lh)
            do j = 1, size(lines)
                call text(e, trim(lines(j)), x + 24.0, y + 0.5 * lh, TEXT_PT, .false., 0, 0, 1)
                y = y + TEXT_PT * 1.15
            end do
            y = y + lh - TEXT_PT * 1.15 + 0.3 * lh
        end do
    end subroutine legend_right

    function wrapped(text, width) result(lines)
        !! text broken at spaces into lines no wider than `width`.
        character(*), intent(in) :: text
        real, intent(in) :: width
        character(len=256), allocatable :: lines(:)
        character(len=:), allocatable :: line, word, rest
        integer :: k
        allocate (lines(0))
        line = ""
        rest = trim(text)
        do while (len(rest) > 0)
            k = index(rest, " ")
            if (k == 0) then
                word = rest
                rest = ""
            else
                word = rest(:k - 1)
                rest = rest(k + 1:)
            end if
            if (len(line) > 0 .and. advance(line // " " // word, TEXT_PT, .false.) > width) then
                lines = [character(len=256) :: lines, line]
                line = word
            else if (len(line) > 0) then
                line = line // " " // word
            else
                line = word
            end if
        end do
        lines = [character(len=256) :: lines, line]
    end function wrapped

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
        real :: cx, cy, r, total, a0, a1, t, out, sx, sy
        real, allocatable :: px(:), py(:)
        integer :: i, k, steps
        character(len=:), allocatable :: lab
        if (c%n_ser == 0) return
        cx = 0.5 * (left + right)
        cy = 0.5 * (top + bottom)
        ! the pie fills its plot area; a pulled-out slice takes room from it
        r = 0.5 * min(right - left, bottom - top)
        if (allocated(c%ser(1)%explode)) then
            if (size(c%ser(1)%explode) > 0) r = min(right - left, bottom - top) / &
                (2.0 + max(0.0, maxval(c%ser(1)%explode)))
        end if
        total = sum(abs(c%ser(1)%v), mask=c%ser(1)%have)
        if (total <= 0.0) return
        a0 = 0.0
        do i = 1, size(c%ser(1)%v)
            if (.not. c%ser(1)%have(i)) cycle
            a1 = a0 + abs(c%ser(1)%v(i)) / total * 6.2831853
            ! the slice's centre, moved out along its middle by its explosion
            out = 0.0
            if (allocated(c%ser(1)%explode)) out = r * c%ser(1)%explode(i)
            sx = cx + out * sin(0.5 * (a0 + a1))
            sy = cy - out * cos(0.5 * (a0 + a1))
            steps = max(2, nint((a1 - a0) / 0.05))
            allocate (px(steps + 2), py(steps + 2))
            px(1) = sx
            py(1) = sy
            do k = 0, steps
                ! from twelve o'clock, clockwise
                t = a0 + (a1 - a0) * k / steps
                px(k + 2) = sx + r * sin(t)
                py(k + 2) = sy - r * cos(t)
            end do
            call polygon(e, px, py, pie_color(c, i))
            call polyline(e, px, py, int(z'FFFFFF'), 0.75)
            deallocate (px, py)
            lab = data_label(c, 1, i, abs(c%ser(1)%v(i)) / total)
            if (len(lab) > 0) call text(e, lab, sx + 0.65 * r * sin(0.5 * (a0 + a1)), &
                sy - 0.65 * r * cos(0.5 * (a0 + a1)), TEXT_PT, .false., 0, 6, 1)
            a0 = a1
        end do
        if (c%doughnut) call ellipse(e, cx - 0.5 * r, cy - 0.5 * r, cx + 0.5 * r, cy + 0.5 * r, int(z'FFFFFF'))
    end subroutine draw_pie

    function data_label(c, s, i, share) result(lab)
        !! The data label of point i of series s: its category, value and
        !! share of the whole (a fraction) as the series shows them.
        type(chart_t), intent(in) :: c
        integer, intent(in) :: s, i
        real, intent(in) :: share
        character(len=:), allocatable :: lab
        character(len=16) :: buf
        lab = ""
        associate (ser => c%ser(s))
            if (ser%label_category .and. i <= c%n_cat) lab = trim(c%cats(i))
            if (ser%label_value) then
                if (len(lab) > 0) lab = lab // "; "
                lab = lab // format_number(ser%v(i), c%val_format)
            end if
            if (ser%label_percent) then
                if (len(lab) > 0) lab = lab // "; "
                write (buf, '(i0, "%")') nint(100.0 * share)
                lab = lab // trim(buf)
            end if
        end associate
    end function data_label

    ! --- numbers -------------------------------------------------------------

    function format_number(v, fmt) result(s)
        !! v in an Excel number format (General where none), with the
        !! locale's separators.
        real, intent(in) :: v
        character(*), intent(in) :: fmt
        character(len=:), allocatable :: s
        character(len=32) :: buf
        real(kind(1.0d0)) :: x
        ! v to the seven digits a real holds, so that 3.7 shows as 3.7
        write (buf, '(es15.6e3)') v
        read (buf, *) x
        if (len_trim(fmt) == 0) then
            s = excel_format(x, "General", .false.)
        else
            s = excel_format(x, fmt, .false.)
        end if
    end function format_number

end module office_chart
