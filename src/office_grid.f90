module office_grid
    !! A workbook's sheet as a grid of cells, as a spreadsheet shows it:
    !! column letters and row numbers, gridlines, the cells' text, fills and
    !! fonts, frozen rows and columns, the chosen cell and range, and the
    !! pointer and keys that move through it and type into a cell. The grid
    !! changes no cell itself: an edit comes back as an action for its owner.
    use iso_fortran_env, only: int32
    use fortdoc, only: document_t, sheet_t, sheet_cell_t, CELL_NUMBER, CELL_STRING, CELL_BOOL, CELL_ERROR, &
        HALIGN_GENERAL, HALIGN_LEFT, HALIGN_CENTER, HALIGN_RIGHT, UNSET
    use fortui, only: ui_focus, ui_get_backend, ui_cell_metrics, canvas_cells, canvas_begin, canvas_end, canvas_rect, canvas_run, canvas_keys, canvas_clip, &
        canvas_unclip, canvas_view_t, canvas_events_t, key_press_t, ui_rgba, ui_text_advance, &
        KEY_ENTER, KEY_TAB, KEY_ESCAPE, KEY_DELETE, KEY_BACKSPACE, KEY_ARROW_LEFT, &
        KEY_ARROW_RIGHT, KEY_ARROW_UP, KEY_ARROW_DOWN, KEY_HOME, KEY_END, KEY_PAGE_UP, KEY_PAGE_DOWN, &
        KEY_F1, MOD_SHIFT, MOD_CTRL, MOD_META, MOD_ALT
    use fortui_input, only: KEY_NONE
    use fortdoc, only: cell_look_t
    use office_looks, only: cell_look
    implicit none
    private

    public :: grid_t, grid_view, grid_cell_text, grid_range
    public :: GRID_NONE, GRID_COMMIT, GRID_CLEAR, GRID_FILTER

    ! what the owner is asked to do after a frame: write `text` into the cell
    ! edited, clear the range, or filter column drop_col of the filter range
    ! to the rows showing `text` (all rows for "")
    integer, parameter :: GRID_NONE = 0, GRID_COMMIT = 1, GRID_CLEAR = 2, GRID_FILTER = 3
    ! the filter list's first entry, which shows every row
    character(*), parameter :: SHOW_ALL = "(Show all)"
    ! a filter button's side, and the height of a filter list's entry, in points
    real, save :: BUTTON = 11.0, ENTRY = 15.0

    ! the headers' size, in points, and logical pixels a point across and
    ! down (100 %: 96/72). On a terminal the grid counts in character cells
    ! instead: a column as wide as its width in characters, a row a line.
    real, save :: HEAD_H = 15.0, HEAD_W = 34.0, SX = 96.0 / 72.0, SY = 96.0 / 72.0
    logical, save :: cells = .false.
    ! the cells' picture drawn in this frame, for the terminal's retained grid:
    ! its size, code points, colours and attributes, row by row
    integer, save :: generation = 0, nc = 0, nr = 0
    integer, allocatable, save :: cp(:), fg(:), bg(:), at(:)

    type :: grid_t
        integer :: sheet = 1
        ! the first row and column scrolled into view, past the frozen ones
        integer :: top = 1, left = 1
        ! the active cell, and the other corner of the chosen range
        integer :: row = 1, col = 1, row0 = 1, col0 = 1
        ! rows and columns that stay in view (the sheet's frozen panes)
        integer :: freeze_rows = 0, freeze_cols = 0
        ! the text typed into the active cell, while editing
        logical :: editing = .false.
        character(len=:), allocatable :: edit
        ! the cell an edit was committed into (the active cell may have moved on)
        integer :: edit_row = 0, edit_col = 0
        logical :: selecting = .false.
        ! whether the grid has taken the keyboard once, when it first shows
        logical :: focused = .false.
        ! rows and columns that fit, from the last frame
        integer :: rows_shown = 20, cols_shown = 8
        type(canvas_view_t) :: view
        ! a filter range switched on but not yet filtering (the sheet keeps
        ! only a filter that hides rows): first row, column, last row, column
        integer :: filter(4) = 0
        ! the open filter list: its column (0 none), entries and place
        integer :: drop_col = 0
        character(len=64), allocatable :: drop_items(:)
        real :: drop_x = 0.0, drop_y = 0.0, drop_w = 0.0
    end type grid_t

contains

    subroutine grid_view(g, d, id, action, text, height)
        !! Sheet g%sheet of d drawn into a canvas `id`, the pointer and keys
        !! taken; `action` asks the owner to write `text` into the active cell
        !! (GRID_COMMIT) or to clear the chosen range (GRID_CLEAR).
        type(grid_t), intent(inout) :: g
        class(document_t), intent(in) :: d
        character(*), intent(in) :: id
        integer, intent(out) :: action
        character(len=:), allocatable, intent(out) :: text
        !! the grid's height in logical pixels (default: what is left)
        real, intent(in), optional :: height
        type(canvas_events_t) :: ev
        real :: w, h
        action = GRID_NONE
        text = ""
        if (.not. allocated(d%sheets)) return
        if (g%sheet < 1 .or. g%sheet > size(d%sheets)) g%sheet = 1
        if (.not. allocated(g%edit)) g%edit = ""
        ! character cells on a terminal only (the headless backend draws
        ! pixels for tests)
        cells = trim(ui_get_backend()) == "tui"
        if (cells) then
            call ui_cell_metrics(10.0, SX, SY)
            SX = max(SX, 1.0e-3)
            SY = max(SY, 1.0e-3)
            HEAD_H = 1.0
            HEAD_W = 5.0
            BUTTON = 1.0
            ENTRY = 1.0
            g%view%zoom = 1.0
        else
            SX = 96.0 / 72.0
            SY = SX
            HEAD_H = 15.0
            HEAD_W = 34.0
            BUTTON = 11.0
            ENTRY = 15.0
            g%view%zoom = SX
        end if
        ! the keys go to the grid from the start (a terminal has no click to
        ! give it the focus first)
        if (.not. g%focused) then
            call ui_focus(id)
            g%focused = .true.
        end if
        call canvas_begin(id, g%view, ev, height=height, fill=ui_rgba(255, 255, 255, 255), keyboard=.true., &
            shortcuts=.true.)
        w = ev%width / SX
        h = ev%height / SY
        associate (s => d%sheets(g%sheet))
            g%freeze_rows = s%freeze_rows
            g%freeze_cols = s%freeze_cols
            call pointer(s)
            call keys(s)
            call draw(s)
        end associate
        call canvas_end()
    contains
        subroutine pointer(s)
            type(sheet_t), intent(in) :: s
            integer :: r, c
            if (ev%wheel /= 0.0) then
                if (iand(ev%mods, MOD_SHIFT) /= 0) then
                    g%left = max(1, g%left - nint(sign(3.0, ev%wheel)))
                else
                    g%top = max(1, g%top - nint(sign(3.0, ev%wheel)))
                end if
            end if
            if (ev%wheel_x /= 0.0) g%left = max(1, g%left + nint(sign(1.0, ev%wheel_x)))
            if (.not. (ev%pressed .or. ev%double_clicked .or. (g%selecting .and. (ev%dragging .or. ev%released)))) &
                return
            ! an open filter list takes the press: an entry filters, elsewhere closes it
            ! (a quick second press comes as a double click)
            if (g%drop_col > 0 .and. (ev%pressed .or. ev%double_clicked)) then
                call drop_press(ev%local_x / SX, ev%local_y / SY)
                return
            end if
            call cell_at(s, ev%local_x / SX, ev%local_y / SY, r, c)
            if ((ev%pressed .or. ev%double_clicked) .and. on_button(s, r, c, ev%local_x / SX)) then
                call open_drop(s, c)
                return
            end if
            if (r == 0 .or. c == 0) then
                if (ev%released) g%selecting = .false.
                return
            end if
            if (ev%double_clicked) then
                call go(r, c, .false.)
                g%editing = .true.
                g%edit = grid_cell_text(s, r, c)
                g%selecting = .false.
            else if (ev%pressed) then
                if (g%editing) call commit()
                call go(r, c, iand(ev%mods, MOD_SHIFT) /= 0)
                g%selecting = .true.
            else
                ! dragging: the range's other corner follows
                g%row0 = r
                g%col0 = c
                if (ev%released) g%selecting = .false.
            end if
        end subroutine pointer

        subroutine keys(s)
            type(sheet_t), intent(in) :: s
            type(key_press_t), allocatable :: p(:)
            integer :: n, k
            logical :: shift, word
            call canvas_keys(p, n)
            do k = 1, n
                shift = iand(p(k)%mods, MOD_SHIFT) /= 0
                word = iand(p(k)%mods, MOD_CTRL + MOD_META) /= 0
                if (g%editing) then
                    select case (p(k)%key)
                    case (KEY_NONE)
                        if (.not. word .and. p(k)%code >= 32) g%edit = g%edit // utf8(p(k)%code)
                    case (KEY_BACKSPACE)
                        g%edit = drop_last(g%edit)
                    case (KEY_ESCAPE)
                        g%editing = .false.
                    case (KEY_ENTER)
                        call commit()
                        call go(g%row + merge(-1, 1, shift), g%col, .false.)
                    case (KEY_TAB)
                        call commit()
                        call go(g%row, g%col + merge(-1, 1, shift), .false.)
                    case (KEY_ARROW_UP, KEY_ARROW_DOWN, KEY_ARROW_LEFT, KEY_ARROW_RIGHT)
                        ! Excel's entering: the arrows end the edit and move
                        call commit()
                        call step(p(k)%key, .false., .false.)
                    end select
                    cycle
                end if
                select case (p(k)%key)
                case (KEY_NONE)
                    if (word .or. iand(p(k)%mods, MOD_ALT) /= 0 .or. p(k)%code < 32) cycle
                    ! typing replaces the cell
                    g%editing = .true.
                    g%edit = utf8(p(k)%code)
                case (KEY_F1 + 1)
                    ! F2: the cell's content to edit
                    g%editing = .true.
                    g%edit = grid_cell_text(s, g%row, g%col)
                case (KEY_ENTER)
                    call go(g%row + merge(-1, 1, shift), g%col, .false.)
                case (KEY_TAB)
                    call go(g%row, g%col + merge(-1, 1, shift), .false.)
                case (KEY_DELETE)
                    action = GRID_CLEAR
                case (KEY_BACKSPACE)
                    ! the cell emptied and typed into
                    g%editing = .true.
                    g%edit = ""
                case (KEY_HOME)
                    if (word) then
                        call go(1, 1, shift)
                    else
                        call go(g%row, 1, shift)
                    end if
                case (KEY_PAGE_DOWN)
                    call go(g%row + max(1, g%rows_shown - 1), g%col, shift)
                case (KEY_PAGE_UP)
                    call go(g%row - max(1, g%rows_shown - 1), g%col, shift)
                case (KEY_ARROW_UP, KEY_ARROW_DOWN, KEY_ARROW_LEFT, KEY_ARROW_RIGHT)
                    call step(p(k)%key, shift, word)
                end select
            end do
        end subroutine keys

        subroutine step(key, shift, word)
            !! An arrow: one cell, or with Ctrl to the edge of the data.
            integer, intent(in) :: key
            logical, intent(in) :: shift, word
            integer :: r, c
            r = g%row
            c = g%col
            if (shift) then
                r = g%row0
                c = g%col0
            end if
            select case (key)
            case (KEY_ARROW_UP)
                r = merge(1, r - 1, word)
            case (KEY_ARROW_DOWN)
                r = merge(last_row(d%sheets(g%sheet)), r + 1, word)
            case (KEY_ARROW_LEFT)
                c = merge(1, c - 1, word)
            case (KEY_ARROW_RIGHT)
                c = merge(last_col(d%sheets(g%sheet)), c + 1, word)
            end select
            if (shift) then
                g%row0 = max(1, r)
                g%col0 = max(1, c)
                call reveal(g%row0, g%col0)
            else
                call go(r, c, .false.)
            end if
        end subroutine step

        subroutine commit()
            g%edit_row = g%row
            g%edit_col = g%col
            g%editing = .false.
            action = GRID_COMMIT
            text = g%edit
        end subroutine commit

        subroutine go(r, c, extend)
            !! The active cell to (r, c), or the range's corner with `extend`.
            integer, intent(in) :: r, c
            logical, intent(in) :: extend
            if (extend) then
                g%row0 = max(1, r)
                g%col0 = max(1, c)
            else
                g%row = max(1, r)
                g%col = max(1, c)
                g%row0 = g%row
                g%col0 = g%col
            end if
            call reveal(max(1, r), max(1, c))
        end subroutine go

        subroutine reveal(r, c)
            !! Scrolled so that cell (r, c) shows.
            integer, intent(in) :: r, c
            if (r > g%freeze_rows) then
                if (r < g%top) g%top = r
                if (r >= g%top + g%rows_shown) g%top = r - g%rows_shown + 1
            end if
            if (c > g%freeze_cols) then
                if (c < g%left) g%left = c
                if (c >= g%left + g%cols_shown) g%left = c - g%cols_shown + 1
            end if
            g%top = max(g%top, g%freeze_rows + 1)
            g%left = max(g%left, g%freeze_cols + 1)
        end subroutine reveal

        subroutine cell_at(s, x, y, r, c)
            !! The cell at (x, y) points in the canvas, 0 in the headers.
            type(sheet_t), intent(in) :: s
            real, intent(in) :: x, y
            integer, intent(out) :: r, c
            real :: pos
            integer :: k
            r = 0
            c = 0
            if (x < HEAD_W .or. y < HEAD_H) return
            pos = HEAD_H
            do k = 1, g%freeze_rows
                pos = pos + row_h(s, k)
                if (y < pos) then
                    r = k
                    exit
                end if
            end do
            if (r == 0) then
                k = max(g%top, g%freeze_rows + 1)
                do while (pos < h + 1000.0)
                    pos = pos + row_h(s, k)
                    if (y < pos) then
                        r = k
                        exit
                    end if
                    k = k + 1
                end do
            end if
            pos = HEAD_W
            do k = 1, g%freeze_cols
                pos = pos + col_w(s, k)
                if (x < pos) then
                    c = k
                    exit
                end if
            end do
            if (c == 0) then
                k = max(g%left, g%freeze_cols + 1)
                do while (pos < w + 1000.0)
                    pos = pos + col_w(s, k)
                    if (x < pos) then
                        c = k
                        exit
                    end if
                    k = k + 1
                end do
            end if
        end subroutine cell_at

        subroutine draw(s)
            type(sheet_t), intent(in) :: s
            real :: fx, fy
            integer :: k
            if (cells) then
                call draw_cells(s)
                return
            end if
            g%top = max(g%top, g%freeze_rows + 1)
            g%left = max(g%left, g%freeze_cols + 1)
            ! the frozen rows' and columns' extent
            fy = HEAD_H
            do k = 1, g%freeze_rows
                fy = fy + row_h(s, k)
            end do
            fx = HEAD_W
            do k = 1, g%freeze_cols
                fx = fx + col_w(s, k)
            end do
            call paint(s, g%top, g%left, fx, fy, w, h)
            if (g%freeze_rows > 0) call paint(s, 1, g%left, fx, HEAD_H, w, fy)
            if (g%freeze_cols > 0) call paint(s, g%top, 1, HEAD_W, fy, fx, h)
            if (g%freeze_rows > 0 .and. g%freeze_cols > 0) call paint(s, 1, 1, HEAD_W, HEAD_H, fx, fy)
            call headers(s, fx, fy)
            call buttons(s, fx, fy)
            if (g%drop_col > 0) call draw_drop()
            if (g%freeze_rows > 0) call canvas_rect(0.0, fy - 0.75, w, 1.5, ui_rgba(140, 140, 140, 255))
            if (g%freeze_cols > 0) call canvas_rect(fx - 0.75, 0.0, 1.5, h, ui_rgba(140, 140, 140, 255))
            call count_shown(s, fx, fy)
        end subroutine draw

        subroutine paint(s, r1, c1, x0, y0, x1, y1)
            !! Cells from (r1, c1) on, drawn from (x0, y0) up to (x1, y1).
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r1, c1
            real, intent(in) :: x0, y0, x1, y1
            real :: x, y, cw, rh
            integer :: r, c, j, last_r, last_c
            call canvas_clip(x0, y0, x1 - x0, y1 - y0)
            ! gridlines and the chosen range first, the cells over them
            y = y0
            r = r1
            do while (y < y1 .and. r <= 1048576)
                rh = row_h(s, r)
                x = x0
                c = c1
                do while (x < x1 .and. c <= 16384)
                    cw = col_w(s, c)
                    if (cw > 0.0 .and. rh > 0.0) then
                        if (chosen(r, c)) call canvas_rect(x, y, cw, rh, ui_rgba(204, 225, 245, 255))
                        call canvas_rect(x + cw - 0.5, y, 0.5, rh, ui_rgba(218, 218, 218, 255))
                        call canvas_rect(x, y + rh - 0.5, cw, 0.5, ui_rgba(218, 218, 218, 255))
                    end if
                    last_c = c
                    x = x + cw
                    c = c + 1
                end do
                last_r = r
                y = y + rh
                r = r + 1
            end do
            do j = 1, s%n_cells
                associate (cell => s%cells(j))
                    if (cell%row < r1 .or. cell%row > last_r .or. cell%col < c1 .or. cell%col > last_c) cycle
                    call draw_cell(s, cell, x0 + span_w(s, c1, cell%col - 1), y0 + span_h(s, r1, cell%row - 1))
                end associate
            end do
            ! the active cell's frame, and its edit
            if (g%row >= r1 .and. g%row <= last_r .and. g%col >= c1 .and. g%col <= last_c) then
                x = x0 + span_w(s, c1, g%col - 1)
                y = y0 + span_h(s, r1, g%row - 1)
                cw = col_w(s, g%col)
                rh = row_h(s, g%row)
                if (g%editing) then
                    call canvas_rect(x, y, max(cw, text_w(g%edit, 11.0) + 6.0), rh, ui_rgba(255, 255, 255, 255))
                    call canvas_run(x + 2.0, y + rh - 4.0, g%edit, 11.0, "Calibri", rgba=ui_rgba(0, 0, 0, 255))
                    call canvas_rect(x + 2.5 + text_w(g%edit, 11.0), y + 2.0, 0.75, rh - 4.0, ui_rgba(0, 0, 0, 255))
                end if
                call frame(x, y, cw, rh, 2.0, ui_rgba(16, 124, 65, 255))
            end if
            call canvas_unclip()
        end subroutine paint

        subroutine draw_cell(s, cell, x, y)
            !! A cell's fill and text, its text aligned as its style asks.
            type(sheet_t), intent(in) :: s
            type(sheet_cell_t), intent(in) :: cell
            real, intent(in) :: x, y
            real :: cw, rh, tw, pt, tx
            integer :: align, colour
            character(len=:), allocatable :: family
            logical :: bold, italic
            type(cell_look_t) :: look
            cw = col_w(s, cell%col)
            rh = row_h(s, cell%row)
            if (cw <= 0.0 .or. rh <= 0.0) return
            pt = 11.0
            family = "Calibri"
            bold = .false.
            italic = .false.
            colour = 0
            align = HALIGN_GENERAL
            if (allocated(d%cell_styles)) then
                if (cell%style >= 1 .and. cell%style <= size(d%cell_styles)) then
                    associate (st => d%cell_styles(cell%style))
                        if (st%fill >= 0 .and. .not. chosen(cell%row, cell%col)) &
                            call canvas_rect(x, y, cw - 0.5, rh - 0.5, rgb(st%fill))
                        if (st%font%size /= UNSET .and. st%font%size > 0) pt = st%font%size / 2.0
                        if (len_trim(st%font%font) > 0) family = trim(st%font%font)
                        bold = st%font%bold == 1
                        italic = st%font%italic == 1
                        if (st%font%color /= UNSET .and. st%font%color >= 0) colour = st%font%color
                        align = st%h_align
                    end associate
                end if
            end if
            ! a conditional format's look over the style's
            look = cell_look(s, cell%row, cell%col)
            if (look%fill >= 0 .and. .not. chosen(cell%row, cell%col)) &
                call canvas_rect(x, y, cw - 0.5, rh - 0.5, rgb(look%fill))
            if (look%colour >= 0) colour = look%colour
            if (look%bold >= 0) bold = look%bold == 1
            if (look%italic >= 0) italic = look%italic == 1
            if (.not. allocated(cell%text)) return
            if (len(cell%text) == 0) return
            if (align == HALIGN_GENERAL) then
                align = HALIGN_LEFT
                if (cell%kind == CELL_NUMBER) align = HALIGN_RIGHT
                if (cell%kind == CELL_BOOL .or. cell%kind == CELL_ERROR) align = HALIGN_CENTER
            end if
            tw = ui_text_advance(family, bold, italic, pt, cell%text)
            select case (align)
            case (HALIGN_RIGHT)
                tx = x + cw - 2.5 - tw
            case (HALIGN_CENTER)
                tx = x + (cw - tw) / 2.0
            case default
                tx = x + 2.5
            end select
            call canvas_clip(x, y, cw, rh)
            call canvas_run(tx, y + rh - 0.25 * pt - 1.0, cell%text, pt, family, rgba=rgb(colour), bold=bold, &
                italic=italic)
            call canvas_unclip()
        end subroutine draw_cell

        function filter_range(s) result(f)
            !! The sheet's filter range, else the one switched on in the grid.
            type(sheet_t), intent(in) :: s
            integer :: f(4)
            f = s%filter
            if (f(1) == 0) f = g%filter
        end function filter_range

        logical function on_button(s, r, c, x) result(yes)
            !! Whether x lies on the filter button of cell (r, c).
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r, c
            real, intent(in) :: x
            integer :: f(4)
            real :: right
            yes = .false.
            f = filter_range(s)
            if (f(1) == 0 .or. r /= f(1) .or. c < f(2) .or. c > f(4)) return
            right = cell_left(s, c) + col_w(s, c)
            yes = x >= right - BUTTON - 1.0 .and. x <= right
        end function on_button

        real function cell_left(s, c) result(x)
            !! Column c's left edge in the canvas, in points.
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: c
            if (c <= g%freeze_cols) then
                x = HEAD_W + span_w(s, 1, c - 1)
            else
                x = HEAD_W + span_w(s, 1, g%freeze_cols) + span_w(s, g%left, c - 1)
            end if
        end function cell_left

        real function cell_top(s, r) result(y)
            !! Row r's top edge in the canvas, in points.
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r
            if (r <= g%freeze_rows) then
                y = HEAD_H + span_h(s, 1, r - 1)
            else
                y = HEAD_H + span_h(s, 1, g%freeze_rows) + span_h(s, g%top, r - 1)
            end if
        end function cell_top

        subroutine buttons(s, fx, fy)
            !! A filter button at the right of each cell of the filter range's
            !! first row that shows.
            type(sheet_t), intent(in) :: s
            real, intent(in) :: fx, fy
            integer :: f(4), c
            real :: x, y
            f = filter_range(s)
            if (f(1) == 0) return
            if (f(1) > g%freeze_rows .and. f(1) < g%top) return
            y = cell_top(s, f(1))
            if (y > h) return
            do c = f(2), f(4)
                if (c > g%freeze_cols .and. c < g%left) cycle
                x = cell_left(s, c) + col_w(s, c) - BUTTON - 1.0
                if (x > w .or. x < HEAD_W) cycle
                if (c > g%freeze_cols .and. x < fx) cycle
                if (f(1) > g%freeze_rows .and. y < fy) cycle
                call canvas_rect(x, y + (row_h(s, f(1)) - BUTTON) / 2, BUTTON, BUTTON, ui_rgba(160, 160, 160, 255))
                call canvas_rect(x + 0.75, y + (row_h(s, f(1)) - BUTTON) / 2 + 0.75, BUTTON - 1.5, BUTTON - 1.5, &
                    ui_rgba(245, 245, 245, 255))
                call canvas_run(x + 2.0, y + (row_h(s, f(1)) + BUTTON) / 2 - 2.5, achar(226) // achar(150) // &
                    achar(190), 8.0, "DejaVu Sans", rgba=ui_rgba(60, 60, 60, 255))
            end do
        end subroutine buttons

        subroutine open_drop(s, c)
            !! Column c's filter list: "(Show all)" and the column's values
            !! below the range's first row, each once, in order.
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: c
            integer :: f(4), j, n
            character(len=64), allocatable :: items(:)
            f = filter_range(s)
            allocate (items(1))
            items(1) = SHOW_ALL
            n = 1
            do j = 1, s%n_cells
                associate (cell => s%cells(j))
                    if (cell%col /= c .or. cell%row <= f(1) .or. cell%row > f(3)) cycle
                    if (.not. allocated(cell%text)) cycle
                    if (len(cell%text) == 0) cycle
                    if (any(items(1:n) == cell%text)) cycle
                    items = [character(len=64) :: items, cell%text]
                    n = n + 1
                end associate
            end do
            call sort_items(items(2:n))
            call move_alloc(items, g%drop_items)
            g%drop_col = c
            g%drop_x = cell_left(s, c)
            g%drop_y = cell_top(s, f(1)) + row_h(s, f(1))
            g%drop_w = max(col_w(s, c), merge(16.0, 90.0, cells))
        end subroutine open_drop

        subroutine drop_press(x, y)
            !! A press with the filter list open: an entry filters its column.
            real, intent(in) :: x, y
            integer :: k
            k = 0
            if (x >= g%drop_x .and. x <= g%drop_x + g%drop_w .and. y >= g%drop_y) &
                k = int((y - g%drop_y) / ENTRY) + 1
            if (k >= 1 .and. k <= size(g%drop_items)) then
                action = GRID_FILTER
                text = trim(g%drop_items(k))
                if (k == 1) text = ""
            end if
            if (action /= GRID_FILTER) g%drop_col = 0
        end subroutine drop_press

        subroutine draw_drop()
            !! The open filter list, over the cells.
            integer :: k
            real :: lh
            lh = ENTRY * size(g%drop_items)
            call canvas_rect(g%drop_x - 0.5, g%drop_y - 0.5, g%drop_w + 1.0, lh + 1.0, ui_rgba(120, 120, 120, 255))
            call canvas_rect(g%drop_x, g%drop_y, g%drop_w, lh, ui_rgba(255, 255, 255, 255))
            do k = 1, size(g%drop_items)
                call canvas_run(g%drop_x + 4.0, g%drop_y + ENTRY * k - 4.0, trim(g%drop_items(k)), 10.0, "Calibri", &
                    rgba=ui_rgba(0, 0, 0, 255))
            end do
        end subroutine draw_drop

        subroutine draw_cells(s)
            !! The grid as character cells: letters and numbers in grey bars,
            !! each column as wide as its width in characters, the range
            !! shaded and the active cell reversed.
            type(sheet_t), intent(in) :: s
            integer, allocatable :: xs(:), ws(:), cs(:), ys(:), rs(:), rows_of(:)
            integer :: k, j, x, y, r, c, f(4), width, n
            integer :: grey, ink, white, band, mark
            character(len=:), allocatable :: t
            nc = max(1, int(w))
            nr = max(1, int(h))
            if (allocated(cp)) deallocate (cp, fg, bg, at)
            allocate (cp(nc * nr), fg(nc * nr), bg(nc * nr), at(nc * nr))
            grey = ui_rgba(224, 224, 224, 255)
            ink = ui_rgba(0, 0, 0, 255)
            white = ui_rgba(255, 255, 255, 255)
            band = ui_rgba(204, 225, 245, 255)
            mark = ui_rgba(16, 124, 65, 255)
            cp = 32
            fg = ink
            bg = white
            at = 0
            ! the columns and rows that show: the frozen ones, then from the
            ! first scrolled one on
            call shown(s, .true., nc, nr, xs, ws, cs)
            call shown(s, .false., nc, nr, ys, rows_of, rs)
            do k = 1, nc
                call put(k - 1, 0, " ", ink, grey, 0)
            end do
            do j = 1, size(ys)
                do k = 0, int(HEAD_W) - 1
                    call put(k, ys(j), " ", ink, grey, 0)
                end do
                t = itoa(rs(j))
                call put(int(HEAD_W) - 1 - len(t), ys(j), t, ink, grey, 0)
            end do
            do k = 1, size(xs)
                t = column_name(cs(k))
                call put(xs(k) + max(0, (ws(k) - len(t)) / 2), 0, t, ink, grey, 0)
            end do
            f = filter_range(s)
            do j = 1, size(ys)
                r = rs(j)
                y = ys(j)
                do k = 1, size(xs)
                    c = cs(k)
                    x = xs(k)
                    width = ws(k)
                    call fill(x, y, width, cell_bg(s, r, c))
                    t = shown_text(s, r, c)
                    if (r == g%row .and. c == g%col .and. g%editing) t = g%edit // "_"
                    n = len_chars(t)
                    if (n > width - 1) t = first_chars(t, max(0, width - 1))
                    if (right_aligned(s, r, c) .and. .not. (r == g%row .and. c == g%col .and. g%editing)) then
                        call put(x + max(0, width - 1 - len_chars(t)), y, t, ink, -1, 0)
                    else
                        call put(x, y, t, ink, -1, 0)
                    end if
                    if (r == g%row .and. c == g%col) call style(x, y, width, white, mark)
                    if (f(1) > 0 .and. r == f(1) .and. c >= f(2) .and. c <= f(4)) &
                        call put(x + width - 1, y, achar(226) // achar(150) // achar(190), ink, grey, 0)
                end do
            end do
            if (g%drop_col > 0) then
                do k = 1, size(g%drop_items)
                    call fill(int(g%drop_x), int(g%drop_y) + k - 1, int(g%drop_w), white)
                    call put(int(g%drop_x), int(g%drop_y) + k - 1, trim(g%drop_items(k)), ink, white, 0)
                    call style(int(g%drop_x), int(g%drop_y) + k - 1, int(g%drop_w), ink, ui_rgba(240, 240, 240, 255))
                end do
            end if
            generation = generation + 1
            call canvas_cells("grid-cells", generation, nc, nr, cp, fg, bg, at, 0.0, 0.0, ev%width, ev%height, 10.0)
            call count_shown(s, HEAD_W + span_w(s, 1, g%freeze_cols), HEAD_H + span_h(s, 1, g%freeze_rows))
        end subroutine draw_cells

        subroutine shown(s, across, ncols, nrows, pos, size_of, index_of)
            !! The columns (across) or rows that show: the frozen ones, then
            !! from the first scrolled one on, with their place and extent.
            type(sheet_t), intent(in) :: s
            logical, intent(in) :: across
            integer, intent(in) :: ncols, nrows
            integer, allocatable, intent(out) :: pos(:), size_of(:), index_of(:)
            integer :: p, i, frozen, first, limit, extent
            allocate (pos(0), size_of(0), index_of(0))
            if (across) then
                p = int(HEAD_W)
                frozen = g%freeze_cols
                first = g%left
                limit = ncols
            else
                p = int(HEAD_H)
                frozen = g%freeze_rows
                first = g%top
                limit = nrows
            end if
            i = 1
            do while (p < limit .and. i <= 1048576)
                if (i > frozen .and. i < first) i = first
                if (across) then
                    extent = nint(col_w(s, i))
                else
                    extent = nint(row_h(s, i))
                end if
                if (extent > 0) then
                    pos = [pos, p]
                    size_of = [size_of, extent]
                    index_of = [index_of, i]
                end if
                p = p + extent
                i = i + 1
            end do
        end subroutine shown

        integer function cell_bg(s, r, c) result(back)
            !! A cell's background: the range's shade, else its fill.
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r, c
            integer :: j
            type(cell_look_t) :: look
            back = ui_rgba(255, 255, 255, 255)
            if (chosen(r, c)) then
                back = ui_rgba(204, 225, 245, 255)
                return
            end if
            look = cell_look(s, r, c)
            if (look%fill >= 0) then
                back = rgb(look%fill)
                return
            end if
            j = find_cell(s, r, c)
            if (j == 0 .or. .not. allocated(d%cell_styles)) return
            if (s%cells(j)%style < 1 .or. s%cells(j)%style > size(d%cell_styles)) return
            if (d%cell_styles(s%cells(j)%style)%fill >= 0) back = rgb(d%cell_styles(s%cells(j)%style)%fill)
        end function cell_bg

        function shown_text(s, r, c) result(t)
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r, c
            character(len=:), allocatable :: t
            integer :: j
            t = ""
            j = find_cell(s, r, c)
            if (j == 0) return
            if (allocated(s%cells(j)%text)) t = s%cells(j)%text
        end function shown_text

        logical function right_aligned(s, r, c)
            type(sheet_t), intent(in) :: s
            integer, intent(in) :: r, c
            integer :: j, align
            right_aligned = .false.
            j = find_cell(s, r, c)
            if (j == 0) return
            align = HALIGN_GENERAL
            if (allocated(d%cell_styles)) then
                if (s%cells(j)%style >= 1 .and. s%cells(j)%style <= size(d%cell_styles)) &
                    align = d%cell_styles(s%cells(j)%style)%h_align
            end if
            right_aligned = align == HALIGN_RIGHT .or. (align == HALIGN_GENERAL .and. s%cells(j)%kind == CELL_NUMBER)
        end function right_aligned

        subroutine headers(s, fx, fy)
            !! Column letters and row numbers, the active ones shaded.
            type(sheet_t), intent(in) :: s
            real, intent(in) :: fx, fy
            real :: x, y, cw, rh
            integer :: c, r, k
            integer(int32) :: grey, dark
            grey = ui_rgba(240, 240, 240, 255)
            dark = ui_rgba(212, 212, 212, 255)
            call canvas_rect(0.0, 0.0, w, HEAD_H, grey)
            call canvas_rect(0.0, 0.0, HEAD_W, h, grey)
            ! frozen columns, then the scrolled ones
            do k = 1, 2
                if (k == 1) then
                    x = HEAD_W
                    c = 1
                else
                    x = fx
                    c = g%left
                end if
                do while (x < w .and. c <= 16384)
                    if (k == 1 .and. c > g%freeze_cols) exit
                    cw = col_w(s, c)
                    if (cw > 0.0) then
                        if (c >= min(g%col, g%col0) .and. c <= max(g%col, g%col0)) &
                            call canvas_rect(x, 0.0, cw, HEAD_H, dark)
                        call canvas_rect(x + cw - 0.5, 0.0, 0.5, HEAD_H, ui_rgba(190, 190, 190, 255))
                        call centred(x, cw, HEAD_H - 4.0, column_name(c))
                    end if
                    x = x + cw
                    c = c + 1
                end do
            end do
            do k = 1, 2
                if (k == 1) then
                    y = HEAD_H
                    r = 1
                else
                    y = fy
                    r = g%top
                end if
                do while (y < h .and. r <= 1048576)
                    if (k == 1 .and. r > g%freeze_rows) exit
                    rh = row_h(s, r)
                    if (rh > 0.0) then
                        if (r >= min(g%row, g%row0) .and. r <= max(g%row, g%row0)) &
                            call canvas_rect(0.0, y, HEAD_W, rh, dark)
                        call canvas_rect(0.0, y + rh - 0.5, HEAD_W, 0.5, ui_rgba(190, 190, 190, 255))
                        call centred(0.0, HEAD_W, y + rh - 4.0, itoa(r))
                    end if
                    y = y + rh
                    r = r + 1
                end do
            end do
            call canvas_rect(0.0, HEAD_H - 0.5, w, 0.5, ui_rgba(170, 170, 170, 255))
            call canvas_rect(HEAD_W - 0.5, 0.0, 0.5, h, ui_rgba(170, 170, 170, 255))
        end subroutine headers

        subroutine centred(x, width, base, label)
            real, intent(in) :: x, width, base
            character(*), intent(in) :: label
            real :: tw
            tw = text_w(label, 9.0)
            call canvas_run(x + (width - tw) / 2.0, base, label, 9.0, "Calibri", rgba=ui_rgba(64, 64, 64, 255))
        end subroutine centred

        subroutine count_shown(s, fx, fy)
            !! How many scrolled rows and columns fit, for paging and scrolling.
            type(sheet_t), intent(in) :: s
            real, intent(in) :: fx, fy
            real :: pos
            integer :: k
            g%rows_shown = 0
            pos = fy
            k = g%top
            do while (pos + row_h(s, k) <= h .and. g%rows_shown < 2000)
                pos = pos + row_h(s, k)
                g%rows_shown = g%rows_shown + 1
                k = k + 1
            end do
            g%rows_shown = max(1, g%rows_shown)
            g%cols_shown = 0
            pos = fx
            k = g%left
            do while (pos + col_w(s, k) <= w .and. g%cols_shown < 500)
                pos = pos + col_w(s, k)
                g%cols_shown = g%cols_shown + 1
                k = k + 1
            end do
            g%cols_shown = max(1, g%cols_shown)
        end subroutine count_shown

        logical function chosen(r, c)
            integer, intent(in) :: r, c
            chosen = r >= min(g%row, g%row0) .and. r <= max(g%row, g%row0) .and. &
                c >= min(g%col, g%col0) .and. c <= max(g%col, g%col0) .and. &
                .not. (g%row == g%row0 .and. g%col == g%col0)
        end function chosen

        subroutine frame(x, y, fw, fh, t, colour)
            real, intent(in) :: x, y, fw, fh, t
            integer(int32), intent(in) :: colour
            call canvas_rect(x - t / 2, y - t / 2, fw + t, t, colour)
            call canvas_rect(x - t / 2, y + fh - t / 2, fw + t, t, colour)
            call canvas_rect(x - t / 2, y - t / 2, t, fh + t, colour)
            call canvas_rect(x + fw - t / 2, y - t / 2, t, fh + t, colour)
        end subroutine frame
    end subroutine grid_view

    subroutine sort_items(a)
        !! Texts in order, numbers by value before other texts.
        character(len=64), intent(inout) :: a(:)
        character(len=64) :: t
        integer :: i, j
        do i = 2, size(a)
            t = a(i)
            j = i - 1
            do while (j >= 1)
                if (.not. before(t, a(j))) exit
                a(j + 1) = a(j)
                j = j - 1
            end do
            a(j + 1) = t
        end do
    contains
        logical function before(x, y)
            character(*), intent(in) :: x, y
            real(8) :: vx, vy
            integer :: ex, ey
            read (x, *, iostat=ex) vx
            read (y, *, iostat=ey) vy
            if (ex == 0 .and. ey == 0) then
                before = vx < vy
            else if (ex == 0 .neqv. ey == 0) then
                before = ex == 0
            else
                before = llt(x, y)
            end if
        end function before
    end subroutine sort_items

    function grid_cell_text(s, r, c) result(t)
        !! Cell (r, c) as typed: its formula with "=", else its text.
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: r, c
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, s%n_cells
            if (s%cells(j)%row /= r .or. s%cells(j)%col /= c) cycle
            if (allocated(s%cells(j)%text)) t = s%cells(j)%text
            if (allocated(s%cells(j)%formula)) then
                if (len(s%cells(j)%formula) > 0) t = "=" // s%cells(j)%formula
            end if
            return
        end do
    end function grid_cell_text

    subroutine grid_range(g, r1, c1, r2, c2)
        !! The chosen range, top left to bottom right.
        type(grid_t), intent(in) :: g
        integer, intent(out) :: r1, c1, r2, c2
        r1 = min(g%row, g%row0)
        r2 = max(g%row, g%row0)
        c1 = min(g%col, g%col0)
        c2 = max(g%col, g%col0)
    end subroutine grid_range

    subroutine put(x0, y0, text, colour, back, attr)
        !! UTF-8 `text` from cell (x0, y0) on, within the grid; a
        !! negative `back` keeps the background there.
        integer, intent(in) :: x0, y0, colour, back, attr
        character(*), intent(in) :: text
        integer :: i, k2, code, nb
        if (y0 < 0 .or. y0 >= nr) return
        i = 1
        k2 = x0
        do while (i <= len(text) .and. k2 < nc)
            call decode(text, i, code, nb)
            if (k2 >= 0) then
                cp(y0 * nc + k2 + 1) = code
                fg(y0 * nc + k2 + 1) = colour
                if (back >= 0 .or. back < -1) bg(y0 * nc + k2 + 1) = back
                at(y0 * nc + k2 + 1) = attr
            end if
            i = i + nb
            k2 = k2 + 1
        end do
    end subroutine put

    subroutine fill(x0, y0, n0, back)
        integer, intent(in) :: x0, y0, n0, back
        integer :: i
        if (y0 < 0 .or. y0 >= nr) return
        do i = max(0, x0), min(nc - 1, x0 + n0 - 1)
            bg(y0 * nc + i + 1) = back
        end do
    end subroutine fill

    subroutine style(x0, y0, n0, colour, back)
        integer, intent(in) :: x0, y0, n0, colour, back
        integer :: i
        if (y0 < 0 .or. y0 >= nr) return
        do i = max(0, x0), min(nc - 1, x0 + n0 - 1)
            fg(y0 * nc + i + 1) = colour
            bg(y0 * nc + i + 1) = back
        end do
    end subroutine style

    integer function find_cell(s, r, c) result(j)
        !! The index of cell (r, c) of s, 0 for none.
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: r, c
        do j = 1, s%n_cells
            if (s%cells(j)%row == r .and. s%cells(j)%col == c) return
        end do
        j = 0
    end function find_cell

    subroutine decode(t, i, code, n)
        !! The code point of the UTF-8 character at byte i of t, n its bytes.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        integer, intent(out) :: code, n
        integer :: b
        b = iachar(t(i:i))
        n = 1
        code = b
        if (b >= 240 .and. i + 3 <= len(t)) then
            n = 4
            code = iand(b, 7) * 262144 + iand(iachar(t(i + 1:i + 1)), 63) * 4096 + &
                iand(iachar(t(i + 2:i + 2)), 63) * 64 + iand(iachar(t(i + 3:i + 3)), 63)
        else if (b >= 224 .and. i + 2 <= len(t)) then
            n = 3
            code = iand(b, 15) * 4096 + iand(iachar(t(i + 1:i + 1)), 63) * 64 + iand(iachar(t(i + 2:i + 2)), 63)
        else if (b >= 192 .and. i + 1 <= len(t)) then
            n = 2
            code = iand(b, 31) * 64 + iand(iachar(t(i + 1:i + 1)), 63)
        end if
    end subroutine decode

    integer function len_chars(t) result(n)
        !! The characters of UTF-8 text t.
        character(*), intent(in) :: t
        integer :: i
        n = 0
        do i = 1, len(t)
            if (iand(iachar(t(i:i)), 192) /= 128) n = n + 1
        end do
    end function len_chars

    function first_chars(t, n) result(u)
        !! The first n characters of UTF-8 text t.
        character(*), intent(in) :: t
        integer, intent(in) :: n
        character(len=:), allocatable :: u
        integer :: i, k
        k = 0
        u = ""
        do i = 1, len(t)
            if (iand(iachar(t(i:i)), 192) /= 128) then
                k = k + 1
                if (k > n) return
            end if
            u = u // t(i:i)
        end do
    end function first_chars

    real function col_w(s, c) result(w)
        !! Column c's width in points, or in characters on a terminal (0
        !! hidden).
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: c
        w = s%default_width
        if (allocated(s%col_width)) then
            if (c <= size(s%col_width)) then
                if (s%col_width(c) > 0.0) w = s%col_width(c)
            end if
        end if
        ! Excel's character is 7 pixels wide, 5.25 pt
        if (cells) w = real(max(1, nint(w / 5.25)))
        if (allocated(s%col_hidden)) then
            if (c <= size(s%col_hidden)) then
                if (s%col_hidden(c)) w = 0.0
            end if
        end if
    end function col_w

    real function row_h(s, r) result(h)
        !! Row r's height in points, or one line on a terminal (0 hidden).
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: r
        h = s%default_height
        if (allocated(s%row_height)) then
            if (r <= size(s%row_height)) then
                if (s%row_height(r) > 0.0) h = s%row_height(r)
            end if
        end if
        if (cells) h = 1.0
        if (allocated(s%row_hidden)) then
            if (r <= size(s%row_hidden)) then
                if (s%row_hidden(r)) h = 0.0
            end if
        end if
    end function row_h

    real function span_w(s, c1, c2) result(w)
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: c1, c2
        integer :: c
        w = 0.0
        do c = c1, c2
            w = w + col_w(s, c)
        end do
    end function span_w

    real function span_h(s, r1, r2) result(h)
        type(sheet_t), intent(in) :: s
        integer, intent(in) :: r1, r2
        integer :: r
        h = 0.0
        do r = r1, r2
            h = h + row_h(s, r)
        end do
    end function span_h

    integer function last_row(s) result(r)
        type(sheet_t), intent(in) :: s
        integer :: j
        r = 1
        do j = 1, s%n_cells
            r = max(r, s%cells(j)%row)
        end do
    end function last_row

    integer function last_col(s) result(c)
        type(sheet_t), intent(in) :: s
        integer :: j
        c = 1
        do j = 1, s%n_cells
            c = max(c, s%cells(j)%col)
        end do
    end function last_col

    real function text_w(t, size) result(w)
        character(*), intent(in) :: t
        real, intent(in) :: size
        w = ui_text_advance("Calibri", .false., .false., size, t)
    end function text_w

    integer(int32) function rgb(c) result(rgba)
        !! A 0xRRGGBB colour, opaque.
        integer, intent(in) :: c
        rgba = ui_rgba(iand(ishft(c, -16), 255), iand(ishft(c, -8), 255), iand(c, 255), 255)
    end function rgb

    function column_name(c) result(s)
        integer, intent(in) :: c
        character(len=:), allocatable :: s
        integer :: n
        s = ""
        n = c
        do while (n > 0)
            s = achar(iachar("A") + modulo(n - 1, 26)) // s
            n = (n - 1) / 26
        end do
    end function column_name

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=12) :: b
        write (b, '(i0)') i
        s = trim(b)
    end function itoa

    function utf8(cp) result(s)
        !! Code point cp as UTF-8.
        integer, intent(in) :: cp
        character(len=:), allocatable :: s
        if (cp < 128) then
            s = achar(cp)
        else if (cp < 2048) then
            s = achar(192 + cp / 64) // achar(128 + iand(cp, 63))
        else if (cp < 65536) then
            s = achar(224 + cp / 4096) // achar(128 + iand(cp / 64, 63)) // achar(128 + iand(cp, 63))
        else
            s = achar(240 + cp / 262144) // achar(128 + iand(cp / 4096, 63)) // achar(128 + iand(cp / 64, 63)) // &
                achar(128 + iand(cp, 63))
        end if
    end function utf8

    function drop_last(t) result(u)
        !! t without its last character.
        character(*), intent(in) :: t
        character(len=:), allocatable :: u
        integer :: k
        u = t
        if (len(t) == 0) return
        k = len(t)
        do while (k > 1)
            if (iand(iachar(t(k:k)), 192) /= 128) exit
            k = k - 1
        end do
        u = t(1:k - 1)
    end function drop_last

end module office_grid
