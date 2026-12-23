module office_docx
    !! The page kind: a Word or OpenDocument text (read by fortooxml or
    !! fortodf), a presentation or a workbook, laid out into pages and shown
    !! in FortUI's page view. It offers view and navigation commands, and
    !! for texts typing and formatting through fortdoc's format-independent
    !! editing interface, after each of which the text is laid out again.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, str_to_bytes, utf8_encode, read_file, write_file
    use forthost, only: kind_t, command_t
    use office_blank, only: open_docx_file, open_odt_file
    use fortodf, only: odt_t, odt_open_file, odt_write, ods_set_cell, ods_insert
    use fortooxml, only: pptx_t, pptx_open_file, xlsx_t, xlsx_open_file, excel_locale, xlsx_set_cell, xlsx_save, &
        xlsx_insert, xlsx_filter, xlsx_freeze, pptx_slide_new, pptx_slide_duplicate, pptx_slide_delete, pptx_slide_move
    use fortooxml, only: shape_spec_t, pptx_table_add, pptx_picture_add, docx_t, docx_next_style, docx_open_file, docx_write, RUN_TEXT, rprops_t, ALIGN_CENTER, ALIGN_RIGHT, ALIGN_BOTH, UNSET
    use fortdoc, only: editable_t, edit_place_t, doc_place_at, doc_place_index, doc_para_text, doc_body_paras, &
        doc_next_cell, PROP_BOLD, PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, PROP_COLOR, PROP_HIGHLIGHT, &
        PROP_FONT, P_ALIGN => PARA_ALIGN, P_INDENT_LEFT => PARA_INDENT_LEFT, document_t
    use fortimg, only: image_t, image_decode, image_convert
    use office_metatext, only: metatext_install
    use office_picture, only: picture_decode, picture_part, picture_effects, picture_raster, &
        picture_pixels, picture_work_t, picture_work
    use fortui, only: job_t, job_start, job_done, job_wait, ui_waker
    use iso_c_binding, only: c_loc, c_funloc
    use office_layout, only: picture_size
    use fortui, only: button, UI_EMPHASIS_PRIMARY, UI_EMPHASIS_QUIET, page_view_t, page_view_begin, page_view_end, page_view_origin, page_view_go, &
        page_view_zoom, canvas_run, canvas_rect, canvas_clip, canvas_unclip, canvas_image, canvas_texture, canvas_sprites, canvas_path, canvas_keys, ui_rgba, ui_clipboard_set, &
        ui_clipboard_text, ui_clipboard_html, ui_time, ui_request_frame, key_press_t, MOD_SHIFT, MOD_CTRL, MOD_META, KEY_SPACE, &
        KEY_TAB, KEY_ENTER, KEY_BACKSPACE, KEY_DELETE, KEY_ARROW_LEFT, KEY_ARROW_RIGHT, KEY_ARROW_UP, &
        KEY_ARROW_DOWN, KEY_HOME, KEY_END, context_menu_begin, context_menu_end, menu_item, &
        menu_separator, canvas_begin, canvas_end, canvas_view_t, canvas_events_t, ui_key_pressed, KEY_ESCAPE, &
        KEY_PAGE_UP, KEY_PAGE_DOWN, ui_shortcut, row_begin, row_end, text_input, ui_text => text, &
        column_begin, column_end, split_begin, split_next, split_end, scroll_text, ui_open_url, &
        ui_get_backend, ui_cell_metrics, canvas_cells, ui_focus
    use fortui_input, only: KEY_NONE, MOD_ALT
    use fortui_layout, only: layout_available
    use fortui_file_dialog, only: file_dialog_t, file_dialog_open, file_dialog_show, file_dialog_poll, &
        FILE_IDLE, FILE_ACCEPTED
    use office_grid, only: grid_t, grid_view, grid_cell_text, grid_range, GRID_COMMIT, GRID_CLEAR, GRID_FILTER
    use office_layout, only: layout_t, layout_document, layout_slides, layout_sheets, layout_builds, ITEM_TEXT, ITEM_CELL, &
        ITEM_RECT, ITEM_IMAGE, ITEM_PATH, item_t
    use office_anim, only: look_t, effect_look, effect_end, filter_rects, recolour
    use office_measure, only: ui_measurer_t, in_cells, CELL_W, CELL_H
    use fortmsbin, only: cfb_is, doc_to_docx, xls_to_xlsx, ppt_to_pptx
    use office_cells, only: cell_map_t, cell_map, cell_paint, cell_mark
    use office_pdf, only: export_pdf
    use office_media, only: player_t, media_start, media_tick, media_stop
    use office_calc, only: calculate_xlsx, calculate_ods
    use office_looks, only: condition_looks
    use fortdoc, only: BLOCK_PARA, BLOCK_TABLE, sheet_t, CELL_EMPTY, sheet_cell_t, CELL_NUMBER, CELL_STRING, CELL_BOOL, CELL_ERROR, offset_formula
    use fortsheet, only: value_t, empty_value, number_value, bool_value, text_value, criterion_meets
    use office_html, only: html_piece_t, html_pieces, HTML_BOLD, HTML_ITALIC, HTML_UNDERLINE, HTML_STRIKE
    use office_spell, only: spell_ok, spell_suggest
    use office_select, only: place_t, box_t, hit_place, word_range, paragraph_range, &
        document_range, selection_text, selection_boxes, find_next, holds_caret, place_before, &
        selection_html
    implicit none
    private

    type :: picture_t
        integer(int32), allocatable :: rgba(:, :)
        logical :: tried = .false., ok = .false.
        ! the part a crop leaves (crop_of), made again only when it changes
        integer(int32), allocatable :: part(:, :)
        real :: crop_of(4) = -1.0
        integer :: part_gen = 0
        ! a raster picture being decoded on a thread
        type(job_t) :: job
        type(picture_work_t), pointer :: work => null()
    end type picture_t

    type, public :: undo_t
        !! A part's text before an edit and the caret then (paragraph, index);
        !! the parts of one edit share a group (0 none), undone together.
        character(len=:), allocatable :: part, text
        integer :: para = 0, index = 0, group = 0
    end type undo_t

    type :: ink_t
        !! A stroke of the pen drawn on a slide in a show: its slide and its
        !! points in points on the slide.
        integer :: slide = 0
        real, allocatable :: pts(:, :)
    end type ink_t

    type, extends(kind_t), public :: docx_kind_t
        character(len=:), allocatable :: path
        ! a text document, Word or OpenDocument, edited through fortdoc's
        ! format-independent interface
        class(editable_t), allocatable :: doc
        ! an OpenDocument spreadsheet, its sheets printed as pages
        type(odt_t) :: odt
        logical :: odf = .false.
        ! a PowerPoint presentation (held in `doc`), its slides shown and
        ! printed as pages
        logical :: slides = .false.
        ! an Excel workbook, its sheets printed as pages
        type(xlsx_t) :: xlsx
        logical :: book = .false.
        type(layout_t) :: lay
        type(page_view_t) :: pv
        ! the slide show: on, its pages (a slide per click of its builds)
        ! and the one shown
        logical :: showing = .false.
        ! an Impress presentation, held in `doc` and laid out as slides
        logical :: odp = .false.
        type(layout_t) :: show
        integer :: show_page = 1
        ! a workbook: the chosen cell (sheet, row, column; sheet 0 none), the
        ! text being typed for it, and the workbooks before each edit
        integer :: cell(3) = 0
        character(len=:), allocatable :: cell_text
        ! the range copied last: its cells as typed, its top left cell and the
        ! text the clipboard got, to know a paste of it again
        character(len=1024), allocatable :: clip(:, :)
        integer :: clip_row = 0, clip_col = 0
        ! formats chosen with no text selected, for the next text typed at
        ! that place: their names and values
        integer :: n_pending = 0, pending_para = 0, pending_index = -1
        character(len=16) :: pending_name(8) = ""
        character(len=64) :: pending_value(8) = ""
        character(len=:), allocatable :: clip_text
        type(xlsx_t), allocatable :: book_undo(:), book_redo(:)
        type(odt_t), allocatable :: sheet_undo(:), sheet_redo(:)
        ! the video or sound playing, and the show page it belongs to
        type(player_t) :: player
        integer :: player_page = 0
        ! a transition under way: the page it leaves and when it began
        integer :: show_from = 0
        double precision :: show_since = 0.0d0
        ! when the shown page's animation effects began (after its
        ! transition); negative: they show as they end
        double precision :: show_start = -1.0d0
        ! the presenter's view (the slide, the next one, the notes, the
        ! time), when the show began, a black (1) or white (2) screen
        ! instead of the slide, and a slide number being typed
        logical :: presenting = .false.
        ! pictures decoded on threads, drawn when done (a window, not a render)
        logical :: async_pictures = .false.
        double precision :: show_began = 0.0d0
        integer :: show_blank = 0
        character(len=8) :: show_typed = ""
        ! the pointer in a show: an arrow (0), a pen (1) or a laser (2), and
        ! the pen's strokes (the last one being drawn while `inking`)
        integer :: show_tool = 0
        type(ink_t), allocatable :: ink(:)
        logical :: inking = .false.
        type(picture_t), allocatable :: pictures(:)
        ! The selection from `anchor` to `focus`; a drag that started on a page
        ! moves the focus, a double click selects a word, a third a paragraph.
        type(place_t) :: anchor, focus
        logical :: dragging = .false.
        ! a workbook shown as a grid of cells (else as its printed pages)
        type(grid_t) :: grid
        logical :: pages = .false.
        ! a shape chosen on a slide (its index, 0 none) and its slide; the
        ! grip held (-1 none, 0 the shape to move, 1 to 8 a handle from the
        ! top left clockwise), where it was taken, and the frame (x, y, w, h
        ! in points) before and during the drag
        integer :: shape_sel = 0, shape_slide = 0, shape_grip = -1
        real :: grip_x = 0.0, grip_y = 0.0, frame(4) = 0.0, frame0(4) = 0.0
        real :: double_time = -10.0
        type(ui_measurer_t) :: m
        ! on a terminal: the pages as character cells, the first row and
        ! column shown, and the caret last brought into view; whether the
        ! pages have taken the keyboard once
        type(cell_map_t) :: cm
        integer :: cm_top = 0, cm_left = 0
        type(canvas_view_t) :: cm_view
        type(place_t) :: cm_seen = place_t(-1, -1)
        logical :: keys_taken = .false.
        ! pages drawn to be printed or rendered: no editing bars over them
        logical :: printing = .false.
        logical :: markup = .false.     ! tracked changes and comments shown
        ! Items in page order: order(start(p):start(p + 1) - 1) are on page p.
        integer, allocatable :: order(:), start(:)
        ! Edits to undo and undone ones to redo, the newest last.
        type(undo_t), allocatable :: undo(:), redo(:)
        integer :: n_undo = 0, n_redo = 0
        ! where the last typed character left the caret: typing on from there
        ! joins that undo step, as Word takes back a run of typing at once
        integer :: typed_para = 0, typed_index = -1, typed_undo = 0
        logical :: modified = .false.
        character(len=:), allocatable :: message
        ! The selection in the document's terms, paragraph and byte index,
        ! for the places `synced_anchor` and `synced_focus`: places cannot
        ! stand where the layout has no item (before a leading space).
        integer :: anchor_para = 0, anchor_index = 0, focus_para = 0, focus_index = 0
        ! Edits recorded as tracked changes by `author`.
        logical :: tracking = .false.
        character(len=:), allocatable :: author
        type(file_dialog_t) :: picker     ! a picture to insert
        logical :: picking = .false.      ! the picker was open last frame
        type(place_t) :: synced_anchor, synced_focus
        ! the words of the document's main text, counted at each layout
        integer :: words = 0
        ! the height the shell leaves for the pages (negative: all there is)
        real :: view_height = -1.0
        ! words not in the dictionary of their language, marked by page
        logical :: spelling = .true.
        logical, allocatable :: wrong(:), spelled(:)
        ! the suggestions for the misspelled word at the caret (its item)
        integer :: suggested_item = 0
        character(len=64) :: suggestions(5) = ""
        integer :: n_suggestions = 0
    contains
        procedure :: open => docx_kind_open
        procedure :: view => docx_kind_view
        procedure :: commands => docx_kind_commands
        procedure :: run => docx_kind_run
        procedure :: find => docx_kind_find
        procedure :: replace => docx_kind_replace
        procedure :: save => docx_kind_save
    end type docx_kind_t

    public :: docx_kind_sheet_status, sheet_set_cell, sheet_insert, sheet_sort, sheet_filter, sheet_freeze, make_docx_kind, docx_kind_edit, docx_kind_caret, docx_kind_move, docx_kind_where, docx_kind_spell, &
        docx_kind_rp, docx_kind_styles, docx_kind_show_status, docx_kind_suggestions, docx_kind_caret_x, docx_kind_headings, docx_kind_go_para, &
        docx_kind_selection, docx_kind_undo_group, docx_kind_begin, docx_kind_commit

contains

    subroutine make_docx_kind(k)
        class(kind_t), allocatable, intent(out) :: k
        allocate (docx_kind_t :: k)
    end subroutine make_docx_kind

    recursive subroutine docx_kind_open(self, path, st)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        type(docx_t) :: word
        type(odt_t) :: odt
        type(pptx_t) :: deck
        if (ends_with(path, ".doc") .or. ends_with(path, ".xls") .or. ends_with(path, ".ppt")) then
            call open_legacy(self, path, st)
            return
        end if
        self%path = path
        self%odf = .false.
        ! a deck or workbook has no text model; one of an earlier file goes
        if (allocated(self%doc)) deallocate (self%doc)
        self%slides = ends_with(path, ".pptx")
        ! an Impress presentation: a text document laid out as slides
        self%odp = ends_with(path, ".odp")
        self%book = ends_with(path, ".xlsx") .or. ends_with(path, ".ods")
        if (ends_with(path, ".ods")) then
            self%odf = .true.
            call odt_open_file(path, self%odt, st)
            if (.not. st%ok()) return
            ! formulas saved without their results (by a program that does not
            ! calculate) calculated, as Excel and Calc do on opening
            if (uncalculated(self%odt%sheets)) call calculate_ods(self%odt, st)
            if (.not. st%ok()) return
            call layout_sheets(self%odt, m, self%lay)
            self%words = 0
        else if (self%book) then
            call locale_separators()
            call xlsx_open_file(path, self%xlsx, st)
            if (.not. st%ok()) return
            if (uncalculated(self%xlsx%sheets)) call calculate_xlsx(self%xlsx, st)
            if (.not. st%ok()) return
            call condition_looks(self%xlsx)
            call layout_sheets(self%xlsx, m, self%lay)
            self%words = 0
        else if (self%slides) then
            call pptx_open_file(path, deck, st)
            if (.not. st%ok()) return
            ! held where the editor works, as every editable document is
            if (allocated(self%doc)) deallocate (self%doc)
            allocate (self%doc, source=deck)
            call layout_slides(self%doc, m, self%lay)
            self%words = 0
        else
            if (allocated(self%doc)) deallocate (self%doc)
            if (ends_with(path, ".odt") .or. self%odp) then
                call open_odt_file(path, odt, st)
                if (.not. st%ok()) return
                allocate (self%doc, source=odt)
            else
                call open_docx_file(path, word, st)
                if (.not. st%ok()) return
                allocate (self%doc, source=word)
            end if
            if (self%odp) then
                call layout_slides(self%doc, m, self%lay)
            else
                call layout_document(self%doc, m, self%lay)
            end if
            self%words = word_count(self%doc)
        end if
        ! spelling is checked in texts only
        if (.not. allocated(self%doc)) self%spelling = .false.
        ! a kind opened again starts afresh
        if (allocated(self%order)) deallocate (self%order, self%start)
        if (allocated(self%wrong)) deallocate (self%wrong, self%spelled)
        self%n_undo = 0
        self%n_redo = 0
        self%modified = .false.
        self%anchor = place_t()
        self%focus = place_t()
        self%anchor_para = 0
        self%anchor_index = 0
        self%focus_para = 0
        self%focus_index = 0
        call sort_items(self)
        call drop_pictures(self)
        allocate (self%pictures(self%lay%n_images))
        self%pv = page_view_t()
    end subroutine docx_kind_open

    recursive subroutine open_legacy(self, path, st)
        !! An Office 97-2003 file opened as its Office Open XML counterpart
        !! (fortmsbin), which saving writes next to it: report.doc as
        !! report.docx, or report (converted).docx where that exists.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        integer(int8), allocatable :: bytes(:), out(:)
        character(len=:), allocatable :: ext, tmp, target
        character(len=512) :: dir
        integer :: n, u, ios
        logical :: there
        call read_file(path, bytes, st)
        if (.not. st%ok()) return
        if (.not. cfb_is(bytes)) then
            st = status_fail(STD_ERR_FORMAT, path // " is not an Office 97-2003 file")
            return
        end if
        ext = path(len(path) - 2:)
        if (ends_with(path, ".doc")) then
            call doc_to_docx(bytes, out, st)
        else if (ends_with(path, ".xls")) then
            call xls_to_xlsx(bytes, out, st)
        else
            call ppt_to_pptx(bytes, out, st)
        end if
        if (.not. st%ok()) return
        ! the converted file in the temporary folder, opened as usual
        call get_environment_variable("TMPDIR", dir, n)
        if (n == 0) call get_environment_variable("TEMP", dir, n)
        if (n == 0) dir = "/tmp"
        tmp = trim(dir) // "/fortoffice-" // path(index(path, "/", back=.true.) + 1:) // "x"
        call write_file(tmp, out, st)
        if (.not. st%ok()) return
        call docx_kind_open(self, tmp, st)
        open (newunit=u, file=tmp, status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
        if (.not. st%ok()) return
        target = path // "x"
        inquire (file=target, exist=there)
        if (there) target = path(1:len(path) - 4) // " (converted)." // ext // "x"
        self%path = target
        self%modified = .true.
        self%message = "An Office 97-2003 file: saving writes " // target
    end subroutine open_legacy

    subroutine sort_items(self)
        !! Items grouped by page, in their order within a page (counting sort).
        class(docx_kind_t), intent(inout) :: self
        integer :: np, i, p
        integer, allocatable :: next(:)
        np = size(self%lay%pages)
        allocate (self%start(np + 1), next(np + 1))
        self%start = 0
        do i = 1, self%lay%n_items
            p = min(max(self%lay%items(i)%page, 1), np)
            self%start(p + 1) = self%start(p + 1) + 1
        end do
        self%start(1) = 1
        do p = 1, np
            self%start(p + 1) = self%start(p + 1) + self%start(p)
        end do
        next = self%start
        allocate (self%order(self%lay%n_items))
        do i = 1, self%lay%n_items
            p = min(max(self%lay%items(i)%page, 1), np)
            self%order(next(p)) = i
            next(p) = next(p) + 1
        end do
    end subroutine sort_items

    subroutine docx_kind_view(self, id)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        integer :: p, j, i, nb
        real :: x0, y0
        character(len=16) :: key
        type(box_t), allocatable :: boxes(:)
        call file_dialog_poll(self%picker)
        if (self%picker%active) call file_dialog_show(self%picker)
        ! the keys back to the pages once the picker is closed
        if (self%picking .and. .not. self%picker%active) call ui_focus(id)
        self%picking = self%picker%active
        if (self%picker%status == FILE_ACCEPTED) then
            self%picker%status = FILE_IDLE
            call insert_picture(self)
        end if
        if (self%showing) then
            call show_view(self, id == "audience")
            return
        end if
        if (self%book .and. .not. self%printing) call cell_bar(self)
        if (self%book .and. .not. self%pages) then
            call sheet_grid(self, id)
            call page_menu(self)
            return
        end if
        if (trim(ui_get_backend()) == "tui") then
            call cells_view(self, id)
            call page_menu(self)
            return
        end if
        ! the keys go to the pages from the start, typing at the text's start
        if (.not. self%keys_taken) then
            call ui_focus(id)
            self%keys_taken = .true.
            if (self%focus%item == 0 .and. .not. (self%slides .or. self%odp .or. self%book)) &
                call doc_end(self, -1, .false.)
        end if
        if (self%view_height > 0.0) then
            call page_view_begin(id, self%pv, self%lay%pages(:)%w, self%lay%pages(:)%h, &
                height=self%view_height, keyboard=.true.)
        else
            call page_view_begin(id, self%pv, self%lay%pages(:)%w, self%lay%pages(:)%h, keyboard=.true.)
        end if
        if (self%book) then
            call pick_cell(self)
        else
            call track_pointer(self)
            call take_keys(self)
        end if
        do p = self%pv%first, self%pv%last
            call page_view_origin(self%pv, p, x0, y0)
            if (self%book) call mark_cell(self, p, x0, y0)
            do j = self%start(p), self%start(p + 1) - 1
                i = self%order(j)
                write (key, '(a, i0)') "img", i
                call draw_item(self, self%lay%items(i), x0, y0, trim(key), .true.)
            end do
            if (self%spelling) call mark_spelling(self, p, x0, y0)
            call selection_boxes(self%lay, self%m, self%anchor, self%focus, p, boxes, nb)
            do j = 1, nb
                call canvas_rect(x0 + boxes(j)%x, y0 + boxes(j)%y, boxes(j)%w, boxes(j)%h, &
                    ui_rgba(51, 136, 255, 90))
            end do
            call draw_caret(self, p, x0, y0)
            if (self%shape_sel > 0 .and. self%shape_slide == p) call draw_shape_frame(self, x0, y0)
        end do
        call page_view_end(self%pv)
        call page_menu(self)
    end subroutine docx_kind_view

    subroutine cells_view(self, id)
        !! The pages on a terminal, in character cells (office_cells): the
        !! text where its lines break, the selection and the caret; the keys
        !! and the pointer edit as on the pages.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        type(canvas_events_t) :: ev
        integer(int32), allocatable :: cp(:), fg(:), bg(:), at(:)
        type(box_t), allocatable :: boxes(:)
        integer :: nc, nr, p, j, nb, r, c, row, col, np
        real :: sx, sy
        type(place_t) :: was
        type(key_press_t), allocatable :: presses(:)
        integer, save :: generation = 0
        if (.not. in_cells) then
            ! measured anew: a character a cell
            in_cells = .true.
            call relayout(self)
        end if
        if (.not. self%keys_taken) then
            call ui_focus(id)
            self%keys_taken = .true.
        end if
        call ui_cell_metrics(10.0, sx, sy)
        sx = max(sx, 1.0e-3)
        sy = max(sy, 1.0e-3)
        if (self%view_height > 0.0) then
            call canvas_begin(id, self%cm_view, ev, height=self%view_height, fill=ui_rgba(255, 255, 255, 255), &
                keyboard=.true., shortcuts=.true.)
        else
            call canvas_begin(id, self%cm_view, ev, fill=ui_rgba(255, 255, 255, 255), keyboard=.true., &
                shortcuts=.true.)
        end if
        nc = max(1, int(ev%width / sx))
        nr = max(1, int(ev%height / sy))
        call cell_map(self%lay, self%cm)
        ! the pointer, as on the pages: the line of its row, the place of its column
        self%pv%events = ev
        self%pv%pointer_page = 0
        if (ev%wheel /= 0.0) self%cm_top = self%cm_top - nint(sign(3.0, ev%wheel))
        if (ev%pressed .or. ev%dragging .or. ev%released .or. ev%double_clicked) then
            r = self%cm_top + int(ev%local_y / sy) + 1
            r = max(1, min(self%cm%rows, r))
            if (self%cm%row_page(r) <= 0 .and. r < self%cm%rows) r = r + 1
            p = self%cm%row_page(r)
            if (p > 0) then
                self%pv%pointer_page = p
                self%pv%pointer_y = self%cm%row_y(r) - 0.3 * CELL_H
                self%pv%pointer_x = self%cm%x0 + (real(self%cm_left + int(ev%local_x / sx)) + 0.5) * CELL_W
            end if
        end if
        call track_pointer(self)
        ! a terminal starts typing at the top, with no click first
        if (self%focus%item == 0) call doc_end(self, -1, .false.)
        if (self%focus%item == 0) then
            ! a deck: its first text
            do j = 1, self%lay%n_items
                if (.not. holds_caret(self%lay, j)) cycle
                call move_caret(self, place_t(j, 0), .false.)
                exit
            end do
        end if
        was = self%focus
        call canvas_keys(presses, np)
        call take_keys(self)
        call cell_map(self%lay, self%cm)
        ! Up and Down where the lines of a text box end: on to the next text
        ! above or below, on this slide or the next
        if (np > 0 .and. self%focus%item == was%item .and. self%focus%byte == was%byte .and. &
            self%focus%item > 0 .and. self%focus%item <= size(self%cm%row)) then
            if (presses(np)%mods == 0 .and. (presses(np)%key == KEY_ARROW_DOWN .or. &
                presses(np)%key == KEY_ARROW_UP)) call row_step(merge(1, -1, presses(np)%key == KEY_ARROW_DOWN))
        end if
        ! the caret in view when it moved
        call caret_cell(row, col)
        if (row > 0 .and. (self%focus%item /= self%cm_seen%item .or. self%focus%byte /= self%cm_seen%byte)) then
            if (row <= self%cm_top) self%cm_top = row - 1
            if (row > self%cm_top + nr) self%cm_top = row - nr
            if (col < self%cm_left) self%cm_left = max(0, col - nc / 2)
            if (col >= self%cm_left + nc) self%cm_left = col - nc + 1
            self%cm_seen = self%focus
        end if
        self%cm_top = max(0, min(self%cm_top, self%cm%rows - nr))
        ! a page narrower than the terminal stands in its middle
        if (self%cm%cols < nc) self%cm_left = -(nc - self%cm%cols) / 2
        allocate (cp(nc * nr), fg(nc * nr), bg(nc * nr), at(nc * nr))
        call cell_paint(self%lay, self%cm, self%cm_top, self%cm_left, nc, nr, cp, fg, bg, at)
        do p = 1, size(self%lay%pages)
            if (self%cm%final(p) <= self%cm_top .or. self%cm%first(p) > self%cm_top + nr) cycle
            call selection_boxes(self%lay, self%m, self%anchor, self%focus, p, boxes, nb)
            do j = 1, nb
                call cell_mark(self%cm, p, boxes(j)%x, boxes(j)%y, boxes(j)%w, boxes(j)%h, self%cm_left, &
                    self%cm_top, nc, nr, 0, ui_rgba(170, 200, 250, 255), .true., fg, bg)
            end do
        end do
        if (row > self%cm_top .and. row <= self%cm_top + nr .and. col >= self%cm_left .and. &
            col < self%cm_left + nc) then
            j = (row - self%cm_top - 1) * nc + col - self%cm_left + 1
            fg(j) = ui_rgba(255, 255, 255, 255)
            bg(j) = ui_rgba(0, 0, 0, 255)
        end if
        ! the page in the middle of the view, for the status bar
        r = min(self%cm%rows, self%cm_top + nr / 2 + 1)
        if (r >= 1) then
            if (self%cm%row_page(r) > 0) self%pv%page = self%cm%row_page(r)
        end if
        self%pv%count = size(self%lay%pages)
        generation = generation + 1
        call canvas_cells(id // "-cells", generation, nc, nr, cp, fg, bg, at, 0.0, 0.0, ev%width, ev%height, 10.0)
        call canvas_end()
    contains
        subroutine row_step(dir)
            !! The caret to the start of the nearest text in the next row
            !! with text after (dir 1) or before (-1) the caret's.
            integer, intent(in) :: dir
            integer :: i, best, r0, c0, d, dbest
            r0 = self%cm%row(self%focus%item)
            c0 = self%cm%col(self%focus%item)
            best = 0
            dbest = huge(1)
            do i = 1, self%lay%n_items
                if (self%cm%row(i) == 0 .or. (self%cm%row(i) - r0) * dir <= 0) cycle
                if (.not. holds_caret(self%lay, i)) cycle
                ! nearer rows first, then nearer columns
                d = abs(self%cm%row(i) - r0) * 10000 + abs(self%cm%col(i) - c0)
                if (d < dbest) then
                    dbest = d
                    best = i
                end if
            end do
            if (best > 0) call move_caret(self, place_t(best, 0), .false.)
        end subroutine row_step

        subroutine caret_cell(rr, cc)
            !! The caret's row and column (row 0: none).
            integer, intent(out) :: rr, cc
            rr = 0
            cc = 0
            if (self%focus%item < 1 .or. self%focus%item > self%lay%n_items) return
            if (self%focus%item > size(self%cm%row)) return
            rr = self%cm%row(self%focus%item)
            cc = self%cm%col(self%focus%item) + nint(caret_dx(self, self%focus) / CELL_W)
        end subroutine caret_cell
    end subroutine cells_view

    subroutine cell_bar(self)
        !! Above a workbook: the chosen cell's address and its text or
        !! formula, which Enter writes into the cell.
        class(docx_kind_t), intent(inout) :: self
        logical :: submitted
        type(status_t) :: st
        if (.not. allocated(self%cell_text)) self%cell_text = ""
        call row_begin(6.0)
        if (self%cell(1) > 0) then
            call ui_text(cell_name(self%cell(2), self%cell(3)))
        else
            call ui_text("Click a cell")
        end if
        if (text_input("cell-text", self%cell_text, placeholder="text, number or =formula", &
            submitted=submitted)) continue
        if (submitted .and. self%cell(1) > 0) then
            call sheet_set_cell(self, self%cell(1), self%cell(2), self%cell(3), self%cell_text, st)
            if (.not. st%ok()) self%message = st%message
        end if
        call row_end()
    end subroutine cell_bar

    subroutine pick_cell(self)
        !! A press on a workbook's page chooses the cell under it.
        class(docx_kind_t), intent(inout) :: self
        integer :: i, p
        associate (ev => self%pv%events)
            if (self%pv%pointer_page == 0 .or. .not. ev%pressed) return
            p = self%pv%pointer_page
            do i = 1, self%lay%n_items
                associate (it => self%lay%items(i))
                    if (it%kind /= ITEM_CELL .or. it%page /= p) cycle
                    if (self%pv%pointer_x < it%x .or. self%pv%pointer_x > it%x + it%w) cycle
                    if (self%pv%pointer_y < it%y .or. self%pv%pointer_y > it%y + it%h) cycle
                    self%cell = [self%lay%pages(p)%sheet, it%run, it%offset]
                    self%cell_text = cell_content(self)
                    return
                end associate
            end do
        end associate
    end subroutine pick_cell

    subroutine mark_cell(self, p, x0, y0)
        !! The chosen cell's outline on page p.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: p
        real, intent(in) :: x0, y0
        integer :: i
        integer(int32) :: c
        if (self%cell(1) == 0 .or. self%lay%pages(p)%sheet /= self%cell(1)) return
        c = ui_rgba(33, 115, 70)
        do i = self%start(p), self%start(p + 1) - 1
            associate (it => self%lay%items(self%order(i)))
                if (it%kind /= ITEM_CELL .or. it%run /= self%cell(2) .or. it%offset /= self%cell(3)) cycle
                call canvas_rect(x0 + it%x - 1.0, y0 + it%y - 1.0, it%w + 2.0, 2.0, c)
                call canvas_rect(x0 + it%x - 1.0, y0 + it%y + it%h - 1.0, it%w + 2.0, 2.0, c)
                call canvas_rect(x0 + it%x - 1.0, y0 + it%y - 1.0, 2.0, it%h + 2.0, c)
                call canvas_rect(x0 + it%x + it%w - 1.0, y0 + it%y - 1.0, 2.0, it%h + 2.0, c)
            end associate
        end do
    end subroutine mark_cell

    function cell_content(self) result(t)
        !! The chosen cell as typed: its formula with "=", else its text.
        class(docx_kind_t), intent(in) :: self
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        if (self%odf) then
            call find(self%odt%sheets)
        else
            call find(self%xlsx%sheets)
        end if
    contains
        subroutine find(sheets)
            use fortdoc, only: sheet_t
            type(sheet_t), intent(in) :: sheets(:)
            if (self%cell(1) < 1 .or. self%cell(1) > size(sheets)) return
            associate (sh => sheets(self%cell(1)))
                do j = 1, sh%n_cells
                    if (sh%cells(j)%row /= self%cell(2) .or. sh%cells(j)%col /= self%cell(3)) cycle
                    t = sh%cells(j)%text
                    if (allocated(sh%cells(j)%formula)) then
                        if (len(sh%cells(j)%formula) > 0) then
                            t = sh%cells(j)%formula
                            if (index(t, "of:") == 1) t = t(4:)
                            if (t(1:1) /= "=") t = "=" // t
                        end if
                    end if
                end do
            end associate
        end subroutine find
    end function cell_content

    subroutine sheet_set_cell(self, sheet, row, col, text, st)
        !! Cell (row, col) of sheet `sheet` set to `text` as one undo step,
        !! the pages laid out again.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, row, col
        character(*), intent(in) :: text
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        if (self%odf) then
            call push_book(self%sheet_undo, self%odt)
            call ods_set_cell(self%odt, sheet, row, col, text, st)
            if (st%ok()) call calculate_ods(self%odt, st)
            if (allocated(self%sheet_redo)) deallocate (self%sheet_redo)
            call layout_sheets(self%odt, m, self%lay)
        else
            call push_xlsx(self%book_undo, self%xlsx)
            call xlsx_set_cell(self%xlsx, sheet, row, col, text, st)
            if (st%ok()) call calculate_xlsx(self%xlsx, st)
            if (allocated(self%book_redo)) deallocate (self%book_redo)
            call condition_looks(self%xlsx)
            call layout_sheets(self%xlsx, m, self%lay)
        end if
        self%modified = .true.
        call book_laid_out(self)
    end subroutine sheet_set_cell

    subroutine sheet_sort(self, sheet, r1, c1, r2, c2, key, descending, st)
        !! The rows r1..r2 of columns c1..c2 of sheet `sheet` sorted by
        !! column `key`, as one undo step: numbers before texts, texts
        !! without regard to case, empty cells last; rows with equal keys
        !! keep their order. Formulas move with their rows, their relative
        !! references with them, and are calculated again.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, r1, c1, r2, c2, key
        logical, intent(in) :: descending
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        integer, allocatable :: order(:)
        character(len=:), allocatable :: entry
        integer :: i, j, r, c, t
        st = status_t()
        if (r2 <= r1 .or. c2 < c1 .or. key < c1 .or. key > c2) return
        ! the new order of the rows
        order = [(r, r = r1, r2)]
        do i = 2, size(order)
            t = order(i)
            j = i - 1
            do while (j >= 1)
                if (.not. before(t, order(j))) exit
                order(j + 1) = order(j)
                j = j - 1
            end do
            order(j + 1) = t
        end do
        if (all(order == [(r, r = r1, r2)])) return
        if (self%odf) then
            call push_book(self%sheet_undo, self%odt)
        else
            call push_xlsx(self%book_undo, self%xlsx)
        end if
        ! every cell of a moved row, from the rows as they were
        block
            character(len=1024), allocatable :: entries(:, :)
            allocate (entries(r2 - r1 + 1, c2 - c1 + 1))
            do i = 1, size(order)
                do c = c1, c2
                    entries(i, c - c1 + 1) = entry_of(order(i), c, r1 + i - 1 - order(i))
                end do
            end do
            do i = 1, size(order)
                if (order(i) == r1 + i - 1) cycle
                do c = c1, c2
                    entry = trim(entries(i, c - c1 + 1))
                    if (self%odf) then
                        call ods_set_cell(self%odt, sheet, r1 + i - 1, c, entry, st)
                    else
                        call xlsx_set_cell(self%xlsx, sheet, r1 + i - 1, c, entry, st)
                    end if
                    if (.not. st%ok()) exit
                end do
                if (.not. st%ok()) exit
            end do
        end block
        if (self%odf) then
            if (st%ok()) call calculate_ods(self%odt, st)
            if (allocated(self%sheet_redo)) deallocate (self%sheet_redo)
            call layout_sheets(self%odt, m, self%lay)
        else
            if (st%ok()) call calculate_xlsx(self%xlsx, st)
            if (allocated(self%book_redo)) deallocate (self%book_redo)
            call condition_looks(self%xlsx)
            call layout_sheets(self%xlsx, m, self%lay)
        end if
        self%modified = .true.
        call book_laid_out(self)
    contains
        logical function before(a, b)
            !! Whether row a's key comes before row b's.
            integer, intent(in) :: a, b
            integer :: ka, kb, cmp
            real(8) :: va, vb
            character(len=:), allocatable :: ta, tb
            call key_of(a, ka, va, ta)
            call key_of(b, kb, vb, tb)
            before = .false.
            ! empty cells last, whichever way
            if (ka == 0 .or. kb == 0) then
                before = ka /= 0 .and. kb == 0
                return
            end if
            if (ka /= kb) then
                cmp = merge(-1, 1, ka < kb)
            else if (ka == 1) then
                cmp = 0
                if (va < vb) cmp = -1
                if (va > vb) cmp = 1
            else
                cmp = 0
                if (folded(ta) < folded(tb)) cmp = -1
                if (folded(ta) > folded(tb)) cmp = 1
            end if
            before = merge(cmp > 0, cmp < 0, descending)
        end function before

        subroutine key_of(r, kind, v, txt)
            !! Row r's key: 0 empty, 1 a number (v), 2 a text (txt).
            integer, intent(in) :: r
            integer, intent(out) :: kind
            real(8), intent(out) :: v
            character(len=:), allocatable, intent(out) :: txt
            integer :: q
            kind = 0
            v = 0
            txt = ""
            q = cell_at(r, key)
            if (q == 0) return
            associate (cl => sheets_of(q))
                select case (cl%kind)
                case (CELL_NUMBER, CELL_BOOL)
                    kind = 1
                    v = cl%value
                case (CELL_STRING, CELL_ERROR)
                    kind = 2
                    if (allocated(cl%text)) txt = cl%text
                    if (len(txt) == 0) kind = 0
                end select
            end associate
        end subroutine key_of

        function sheets_of(q) result(cl)
            integer, intent(in) :: q
            type(sheet_cell_t) :: cl
            if (self%odf) then
                cl = self%odt%sheets(sheet)%cells(q)
            else
                cl = self%xlsx%sheets(sheet)%cells(q)
            end if
        end function sheets_of

        integer function cell_at(r, c) result(q)
            integer, intent(in) :: r, c
            integer :: j0, n0
            q = 0
            if (self%odf) then
                n0 = self%odt%sheets(sheet)%n_cells
            else
                n0 = self%xlsx%sheets(sheet)%n_cells
            end if
            do j0 = 1, n0
                associate (cl => sheets_of(j0))
                    if (cl%row == r .and. cl%col == c) then
                        q = j0
                        return
                    end if
                end associate
            end do
        end function cell_at

        function entry_of(r, c, dr) result(e)
            !! Cell (r, c) as typed, a formula moved dr rows.
            integer, intent(in) :: r, c, dr
            character(len=:), allocatable :: e
            character(len=40) :: num
            integer :: q
            e = ""
            q = cell_at(r, c)
            if (q == 0) return
            associate (cl => sheets_of(q))
                if (allocated(cl%formula)) then
                    if (len(cl%formula) > 0) then
                        e = "=" // offset_formula(cl%formula, dr, 0)
                        return
                    end if
                end if
                select case (cl%kind)
                case (CELL_NUMBER)
                    write (num, '(es24.16e3)') cl%value
                    if (cl%value == aint(cl%value) .and. abs(cl%value) < 1d15) write (num, '(i0)') nint(cl%value, 8)
                    e = trim(adjustl(num))
                case (CELL_BOOL)
                    e = merge("TRUE ", "FALSE", cl%value /= 0)
                    e = trim(e)
                case default
                    if (allocated(cl%text)) e = cl%text
                end select
            end associate
        end function entry_of
    end subroutine sheet_sort

    pure function folded(t) result(u)
        !! t in lower case (ASCII), to compare without regard to case.
        character(*), intent(in) :: t
        character(len=len(t)) :: u
        integer :: k
        u = t
        do k = 1, len(t)
            if (t(k:k) >= "A" .and. t(k:k) <= "Z") u(k:k) = achar(iachar(t(k:k)) + 32)
        end do
    end function folded

    subroutine sheet_filter(self, sheet, r1, c1, r2, c2, key, criterion, st)
        !! The rows below header row r1 of the range r1..r2, c1..c2 of sheet
        !! `sheet` whose cell in column `key` does not meet `criterion` (as
        !! COUNTIF takes it) hidden, as one undo step; an empty criterion
        !! shows them all and takes the filter away.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, r1, c1, r2, c2, key
        character(*), intent(in) :: criterion
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        logical, allocatable :: hide(:)
        type(value_t) :: v
        integer :: r, j
        if (self%odf) then
            st = status_fail(STD_ERR_FORMAT, "OpenDocument spreadsheets cannot be filtered yet")
            return
        end if
        allocate (hide(max(0, r2 - r1)))
        hide = .false.
        if (len_trim(criterion) > 0) then
            do r = r1 + 1, r2
                v = empty_value()
                do j = 1, self%xlsx%sheets(sheet)%n_cells
                    associate (cl => self%xlsx%sheets(sheet)%cells(j))
                        if (cl%row /= r .or. cl%col /= key) cycle
                        select case (cl%kind)
                        case (CELL_NUMBER)
                            v = number_value(cl%value)
                        case (CELL_BOOL)
                            v = bool_value(cl%value /= 0)
                        case (CELL_STRING, CELL_ERROR)
                            if (allocated(cl%text)) v = text_value(cl%text)
                        end select
                    end associate
                end do
                hide(r - r1) = .not. criterion_meets(v, criterion)
            end do
        end if
        call push_xlsx(self%book_undo, self%xlsx)
        call xlsx_filter(self%xlsx, sheet, r1, c1, r2, c2, hide, st)
        if (allocated(self%book_redo)) deallocate (self%book_redo)
        call condition_looks(self%xlsx)
        call layout_sheets(self%xlsx, m, self%lay)
        self%modified = .true.
        call book_laid_out(self)
    end subroutine sheet_filter

    subroutine sheet_freeze(self, sheet, row, col, st)
        !! The rows above `row` and the columns left of `col` frozen when the
        !! sheet scrolls in spreadsheet programs, as one undo step.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, row, col
        type(status_t), intent(out) :: st
        if (self%odf) then
            st = status_fail(STD_ERR_FORMAT, "OpenDocument spreadsheets cannot freeze panes yet")
            return
        end if
        call push_xlsx(self%book_undo, self%xlsx)
        call xlsx_freeze(self%xlsx, sheet, row, col, st)
        if (allocated(self%book_redo)) deallocate (self%book_redo)
        self%modified = .true.
    end subroutine sheet_freeze

    subroutine sheet_insert(self, sheet, rows, at, n, st)
        !! n rows (rows true) or columns inserted before row or column `at`
        !! of sheet `sheet` (n < 0: -n of them deleted from `at` on) as one
        !! undo step; formulas follow and are calculated again.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, at, n
        logical, intent(in) :: rows
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        if (self%odf) then
            call push_book(self%sheet_undo, self%odt)
            call ods_insert(self%odt, sheet, rows, at, n, st)
            if (st%ok()) call calculate_ods(self%odt, st)
            if (allocated(self%sheet_redo)) deallocate (self%sheet_redo)
            call layout_sheets(self%odt, m, self%lay)
            self%modified = .true.
            call book_laid_out(self)
            return
        end if
        call push_xlsx(self%book_undo, self%xlsx)
        call xlsx_insert(self%xlsx, sheet, rows, at, n, st)
        if (st%ok()) call calculate_xlsx(self%xlsx, st)
        if (allocated(self%book_redo)) deallocate (self%book_redo)
        call condition_looks(self%xlsx)
        call layout_sheets(self%xlsx, m, self%lay)
        self%modified = .true.
        call book_laid_out(self)
    end subroutine sheet_insert

    integer function book_steps(self, back) result(n)
        !! How many workbook edits can be undone (back) or redone.
        class(docx_kind_t), intent(in) :: self
        logical, intent(in) :: back
        n = 0
        if (self%odf) then
            if (back .and. allocated(self%sheet_undo)) n = size(self%sheet_undo)
            if (.not. back .and. allocated(self%sheet_redo)) n = size(self%sheet_redo)
        else
            if (back .and. allocated(self%book_undo)) n = size(self%book_undo)
            if (.not. back .and. allocated(self%book_redo)) n = size(self%book_redo)
        end if
    end function book_steps

    subroutine book_undo_step(self, back)
        !! The workbook as before its last edit (back) or after its last undo.
        class(docx_kind_t), intent(inout) :: self
        logical, intent(in) :: back
        type(ui_measurer_t) :: m
        if (self%odf) then
            if (back) then
                call swap_odt(self%sheet_undo, self%sheet_redo, self%odt)
            else
                call swap_odt(self%sheet_redo, self%sheet_undo, self%odt)
            end if
            call layout_sheets(self%odt, m, self%lay)
        else
            if (back) then
                call swap_xlsx(self%book_undo, self%book_redo, self%xlsx)
            else
                call swap_xlsx(self%book_redo, self%book_undo, self%xlsx)
            end if
            call condition_looks(self%xlsx)
            call layout_sheets(self%xlsx, m, self%lay)
        end if
        self%modified = .true.
        call book_laid_out(self)
    contains
        subroutine swap_xlsx(from, to, now)
            type(xlsx_t), allocatable, intent(inout) :: from(:), to(:)
            type(xlsx_t), intent(inout) :: now
            type(xlsx_t), allocatable :: rest(:)
            if (.not. allocated(from)) return
            if (size(from) == 0) return
            call push_xlsx(to, now)
            now = from(size(from))
            rest = from(:size(from) - 1)
            call move_alloc(rest, from)
        end subroutine swap_xlsx
        subroutine swap_odt(from, to, now)
            type(odt_t), allocatable, intent(inout) :: from(:), to(:)
            type(odt_t), intent(inout) :: now
            type(odt_t), allocatable :: rest(:)
            if (.not. allocated(from)) return
            if (size(from) == 0) return
            call push_book(to, now)
            now = from(size(from))
            rest = from(:size(from) - 1)
            call move_alloc(rest, from)
        end subroutine swap_odt
    end subroutine book_undo_step

    subroutine push_xlsx(stack, d)
        !! d on top of the stack, the oldest of 20 dropped.
        type(xlsx_t), allocatable, intent(inout) :: stack(:)
        type(xlsx_t), intent(in) :: d
        type(xlsx_t), allocatable :: grown(:)
        integer :: n
        if (.not. allocated(stack)) allocate (stack(0))
        n = min(size(stack), 19)
        allocate (grown(n + 1))
        grown(1:n) = stack(size(stack) - n + 1:)
        grown(n + 1) = d
        call move_alloc(grown, stack)
    end subroutine push_xlsx

    subroutine push_book(stack, d)
        type(odt_t), allocatable, intent(inout) :: stack(:)
        type(odt_t), intent(in) :: d
        type(odt_t), allocatable :: grown(:)
        integer :: n
        if (.not. allocated(stack)) allocate (stack(0))
        n = min(size(stack), 19)
        allocate (grown(n + 1))
        grown(1:n) = stack(size(stack) - n + 1:)
        grown(n + 1) = d
        call move_alloc(grown, stack)
    end subroutine push_book

    subroutine book_laid_out(self)
        !! A workbook's pages again: items sorted, pictures to decode anew.
        class(docx_kind_t), intent(inout) :: self
        if (allocated(self%order)) deallocate (self%order, self%start)
        call sort_items(self)
        call drop_pictures(self)
        allocate (self%pictures(self%lay%n_images))
    end subroutine book_laid_out

    function cell_name(row, col) result(s)
        !! Row 3, column 28 as "AB3".
        integer, intent(in) :: row, col
        character(len=:), allocatable :: s
        character(len=16) :: t
        integer :: n
        s = ""
        n = col
        do while (n > 0)
            s = achar(iachar("A") + mod(n - 1, 26)) // s
            n = (n - 1) / 26
        end do
        write (t, '(i0)') row
        s = s // trim(t)
    end function cell_name

    subroutine draw_item(self, it, x0, y0, key, editing, fade)
        !! One laid-out item with its page's corner at (x0, y0); `key` names
        !! a picture's texture. In the editor (`editing`) text carries its
        !! place for the pointer and a picture not yet decoded shows grey.
        !! `fade` (default 1) makes it that opaque.
        class(docx_kind_t), intent(inout) :: self
        type(item_t), intent(in) :: it
        real, intent(in) :: x0, y0
        character(*), intent(in) :: key
        logical, intent(in) :: editing
        real, intent(in), optional :: fade
        real :: box(4), crop(4), share(2), a
        a = 1.0
        if (present(fade)) a = max(0.0, min(1.0, fade))
        if (a < 1.0) then
            call draw_faded()
            return
        end if
        select case (it%kind)
        case (ITEM_TEXT)
            if (editing) then
                call canvas_run(x0 + it%x, y0 + it%y, it%text, it%size, it%family, rgba=colour(it%color, it%opacity), &
                    bold=it%bold, italic=it%italic, underline=it%underline, strike=it%strike, kern=it%kern, &
                    scale=it%scale, anchor=int(it%para, int64) * 1048576_int64 + it%run, glyph=it%glyph, turn=it%turn)
            else
                call canvas_run(x0 + it%x, y0 + it%y, it%text, it%size, it%family, rgba=colour(it%color, it%opacity), &
                    bold=it%bold, italic=it%italic, underline=it%underline, strike=it%strike, kern=it%kern, &
                    scale=it%scale, glyph=it%glyph, turn=it%turn)
            end if
        case (ITEM_RECT)
            call canvas_rect(x0 + it%x, y0 + it%y, it%w, it%h, colour(it%color, it%opacity))
        case (ITEM_PATH)
            call draw_path(it, x0, y0)
        case (ITEM_IMAGE)
            call ensure_picture(self, it%image)
            ! the part on its page: the editor's pages lie next to each other
            box = [it%x, it%y, it%x + it%w, it%y + it%h]
            crop = it%crop
            if (editing .and. it%page >= 1 .and. it%page <= size(self%lay%pages) .and. it%w > 0 .and. it%h > 0) then
                box = [max(0.0, it%x), max(0.0, it%y), min(self%lay%pages(it%page)%w, it%x + it%w), &
                    min(self%lay%pages(it%page)%h, it%y + it%h)]
                if (box(3) <= box(1) .or. box(4) <= box(2)) return
                share = [1.0 - it%crop(1) - it%crop(3), 1.0 - it%crop(2) - it%crop(4)]
                crop = it%crop + [share(1) * (box(1) - it%x) / it%w, share(2) * (box(2) - it%y) / it%h, &
                    share(1) * (it%x + it%w - box(3)) / it%w, share(2) * (it%y + it%h - box(4)) / it%h]
            end if
            if (self%pictures(it%image)%ok .and. it%turn /= 0) then
                ! a turned picture: its texture on a quad turned about its centre
                call canvas_texture(key, 1, self%pictures(it%image)%rgba)
                call canvas_sprites(key // "-turned", key, turned_quad(x0 + it%x, y0 + it%y, it%w, it%h, &
                    real(it%turn)), reshape([0.0, 0.0, 1.0, 0.0, 1.0, 1.0, 0.0, 1.0], [2, 4, 1]))
            else if (self%pictures(it%image)%ok) then
                if (any(crop > 0.0)) then
                    associate (p => self%pictures(it%image))
                        if (any(crop /= p%crop_of)) then
                            p%part = cropped(p%rgba, crop)
                            p%crop_of = crop
                            p%part_gen = p%part_gen + 1
                        end if
                        call canvas_image(key, p%part_gen, p%part, x0 + box(1), y0 + box(2), &
                            box(3) - box(1), box(4) - box(2))
                    end associate
                else
                    call canvas_image(key, 1, self%pictures(it%image)%rgba, x0 + it%x, y0 + it%y, it%w, it%h)
                end if
            else if (editing) then
                call canvas_rect(x0 + box(1), y0 + box(2), box(3) - box(1), box(4) - box(2), ui_rgba(220, 220, 220))
            end if
        end select
    contains
        subroutine draw_faded()
            !! The item a times as opaque (a picture as a faded sprite).
            real :: uv(2, 4, 1)
            select case (it%kind)
            case (ITEM_TEXT)
                call canvas_run(x0 + it%x, y0 + it%y, it%text, it%size, it%family, rgba=colour(it%color, it%opacity * a), &
                    bold=it%bold, italic=it%italic, underline=it%underline, strike=it%strike, kern=it%kern, &
                    scale=it%scale, glyph=it%glyph, turn=it%turn)
            case (ITEM_RECT)
                call canvas_rect(x0 + it%x, y0 + it%y, it%w, it%h, colour(it%color, it%opacity * a))
            case (ITEM_PATH)
                call draw_path(it, x0, y0, a)
            case (ITEM_IMAGE)
                call ensure_picture(self, it%image)
                if (.not. self%pictures(it%image)%ok) return
                uv(:, :, 1) = reshape([it%crop(1), it%crop(2), 1.0 - it%crop(3), it%crop(2), 1.0 - it%crop(3), &
                    1.0 - it%crop(4), it%crop(1), 1.0 - it%crop(4)], [2, 4])
                call canvas_texture(key, 1, self%pictures(it%image)%rgba)
                call canvas_sprites(key // "-faded", key, turned_quad(x0 + it%x, y0 + it%y, it%w, it%h, &
                    real(it%turn)), uv, alpha=[a])
            end select
        end subroutine draw_faded
    end subroutine draw_item

    function turned_quad(x, y, w, h, degrees) result(q)
        !! The corners of the box (x, y, w, h) turned clockwise about its
        !! centre, clockwise from the top left, as one sprite's.
        real, intent(in) :: x, y, w, h, degrees
        real :: q(2, 4, 1), c, s, dx(4), dy(4)
        integer :: k
        c = cos(degrees * acos(-1.0) / 180.0)
        s = sin(degrees * acos(-1.0) / 180.0)
        dx = [-0.5, 0.5, 0.5, -0.5] * w
        dy = [-0.5, -0.5, 0.5, 0.5] * h
        do k = 1, 4
            q(:, k, 1) = [x + 0.5 * w + c * dx(k) - s * dy(k), y + 0.5 * h + s * dx(k) + c * dy(k)]
        end do
    end function turned_quad

    subroutine add_stroke(ink, slide)
        !! A new, empty stroke on `slide` after the others.
        type(ink_t), allocatable, intent(inout) :: ink(:)
        integer, intent(in) :: slide
        type(ink_t) :: stroke
        stroke%slide = slide
        allocate (stroke%pts(2, 0))
        call keep(ink, stroke)
    end subroutine add_stroke

    subroutine keep(ink, stroke)
        !! stroke after the strokes of ink.
        type(ink_t), allocatable, intent(inout) :: ink(:)
        type(ink_t), intent(in) :: stroke
        type(ink_t), allocatable :: grown(:)
        integer :: k
        allocate (grown(size(ink) + 1))
        do k = 1, size(ink)
            grown(k) = ink(k)
        end do
        grown(size(grown)) = stroke
        call move_alloc(grown, ink)
    end subroutine keep

    function notes_text(d, k) result(text)
        !! The speaker's notes of slide k of d, a paragraph a line.
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        character(len=:), allocatable :: text
        integer :: b
        text = ""
        if (.not. allocated(d%slides)) return
        if (k > size(d%slides)) return
        if (.not. allocated(d%slides(k)%notes)) return
        do b = 1, size(d%slides(k)%notes)
            text = text // doc_para_text(d, d%blocks(d%slides(k)%notes(b))%index) // new_line("a")
        end do
    end function notes_text

    function page_item(look, it, c) result(r)
        !! Item it as `look` changes it: scaled and turned about c, then
        !! moved. A turned rectangle becomes a path.
        type(look_t), intent(in) :: look
        type(item_t), intent(in) :: it
        real, intent(in) :: c(2)
        type(item_t) :: r
        real :: ca, sa, q(2), corners(2, 4)
        integer :: k
        r = it
        ! colour changes: text, fill, outline
        if (it%kind == ITEM_TEXT) then
            r%color = recolour(it%color, look, 1)
        else if (it%kind == ITEM_RECT .or. it%kind == ITEM_PATH) then
            r%color = recolour(it%color, look, 2)
            r%line = recolour(it%line, look, 3)
        end if
        if (look%dx == 0.0 .and. look%dy == 0.0 .and. look%sx == 1.0 .and. look%sy == 1.0 .and. &
            look%turn == 0.0) return
        ca = cos(look%turn * acos(-1.0) / 180.0)
        sa = sin(look%turn * acos(-1.0) / 180.0)
        select case (it%kind)
        case (ITEM_TEXT)
            q = place([it%x, it%y])
            r%x = q(1)
            r%y = q(2)
            r%size = it%size * look%sy
            if (look%sy > 0.0) r%scale = it%scale * look%sx / look%sy
            r%turn = modulo(it%turn + nint(look%turn), 360)
        case (ITEM_RECT)
            if (look%turn == 0.0) then
                q = place([it%x, it%y])
                r%x = q(1)
                r%y = q(2)
                r%w = it%w * look%sx
                r%h = it%h * look%sy
            else
                corners = reshape([it%x, it%y, it%x + it%w, it%y, it%x + it%w, it%y + it%h, it%x, it%y + it%h], [2, 4])
                do k = 1, 4
                    corners(:, k) = place(corners(:, k))
                end do
                r%kind = ITEM_PATH
                r%pts = corners
                r%starts = [1]
                r%shut = [.true.]
                r%line = -1
            end if
        case (ITEM_PATH)
            if (allocated(r%pts)) then
                do k = 1, size(r%pts, 2)
                    r%pts(:, k) = place(it%pts(:, k))
                end do
                r%line_w = it%line_w * sqrt(abs(look%sx * look%sy))
            end if
        case (ITEM_IMAGE)
            q = place([it%x + 0.5 * it%w, it%y + 0.5 * it%h])
            r%w = it%w * abs(look%sx)
            r%h = it%h * abs(look%sy)
            r%x = q(1) - 0.5 * r%w
            r%y = q(2) - 0.5 * r%h
            r%turn = modulo(it%turn + nint(look%turn), 360)
        end select
    contains
        function place(xy) result(z)
            real, intent(in) :: xy(2)
            real :: z(2), u, v
            u = (xy(1) - c(1)) * look%sx
            v = (xy(2) - c(2)) * look%sy
            z = [c(1) + ca * u - sa * v + look%dx, c(2) + sa * u + ca * v + look%dy]
        end function place
    end function page_item

    subroutine draw_path(it, x0, y0, fade)
        !! A path item: its subpaths filled together (even-odd, each joined
        !! back to the first point so holes stay holes), then each stroked;
        !! `fade` times as opaque.
        type(item_t), intent(in) :: it
        real, intent(in) :: x0, y0
        real, intent(in), optional :: fade
        real, allocatable :: ring(:, :)
        integer :: j, a, b
        real :: f
        integer(int32), parameter :: NONE = 0
        f = 1.0
        if (present(fade)) f = fade
        if (.not. allocated(it%pts)) return
        if (it%color >= 0) then
            allocate (ring(2, 0))
            do j = 1, size(it%starts)
                a = it%starts(j)
                b = size(it%pts, 2)
                if (j < size(it%starts)) b = it%starts(j + 1) - 1
                ring = reshape([ring, it%pts(:, a:b), it%pts(:, a)], [2, size(ring, 2) + b - a + 2])
                if (j > 1) ring = reshape([ring, it%pts(:, 1)], [2, size(ring, 2) + 1])
            end do
            ring(1, :) = ring(1, :) + x0
            ring(2, :) = ring(2, :) + y0
            call canvas_path(ring, colour(it%color, it%opacity * f), NONE)
        end if
        if (it%line < 0) return
        do j = 1, size(it%starts)
            a = it%starts(j)
            b = size(it%pts, 2)
            if (j < size(it%starts)) b = it%starts(j + 1) - 1
            if (b <= a) cycle
            ring = it%pts(:, a:b)
            ring(1, :) = ring(1, :) + x0
            ring(2, :) = ring(2, :) + y0
            call canvas_path(ring, NONE, colour(it%line, f), width=max(0.5, it%line_w), closed=it%shut(j))
        end do
    end subroutine draw_path

    subroutine show_view(self, stage)
        !! The slide show over the whole view, each page on black as large as
        !! it fits, as in PowerPoint: a click, Space, Enter, N, Right, Down,
        !! Page Down or the wheel shows the next, P, Left, Up, Page Up,
        !! Backspace or the wheel back the one before, Home the first, End
        !! the last, Escape ends. After the last a black page says so, and
        !! the next step ends the show.
        class(docx_kind_t), intent(inout) :: self
        ! the audience's window of the presenter's view: the slide alone
        logical, intent(in) :: stage
        type(canvas_view_t) :: view
        type(canvas_events_t) :: ev
        real :: aw, ah, pw, ph
        integer :: i, n
        character(len=32) :: key
        type(status_t) :: st
        ! a morph's shapes paired across its pages
        integer, allocatable :: to_new(:), to_old(:)
        logical, allocatable :: alike(:)
        ! Escape puts a pen or laser away first, then ends the show
        if (ui_key_pressed(KEY_ESCAPE)) then
            if (self%show_tool /= 0) then
                self%show_tool = 0
            else
                call self%run("show.end", st)
            end if
        end if
        if (ui_shortcut("mod+p")) self%show_tool = merge(0, 1, self%show_tool == 1)
        if (ui_shortcut("mod+l")) self%show_tool = merge(0, 2, self%show_tool == 2)
        if (ui_shortcut("mod+a")) self%show_tool = 0
        if (ui_shortcut("e")) call erase_ink()
        call screens()
        if (ui_key_pressed(KEY_SPACE) .or. ui_key_pressed(KEY_ENTER) .or. ui_key_pressed(KEY_ARROW_RIGHT) .or. &
            ui_key_pressed(KEY_ARROW_DOWN) .or. ui_key_pressed(KEY_PAGE_DOWN) .or. ui_shortcut("n")) &
            call self%run("show.next", st)
        if (ui_key_pressed(KEY_ARROW_LEFT) .or. ui_key_pressed(KEY_ARROW_UP) .or. ui_key_pressed(KEY_PAGE_UP) .or. &
            ui_key_pressed(KEY_BACKSPACE) .or. ui_shortcut("p")) call self%run("show.previous", st)
        if (ui_key_pressed(KEY_HOME)) call self%run("show.first", st)
        if (ui_key_pressed(KEY_END)) call self%run("show.last", st)
        if (.not. self%showing) return
        n = size(self%show%pages)
        pw = self%show%pages(min(self%show_page, n))%w
        ph = self%show%pages(min(self%show_page, n))%h
        if (self%presenting .and. .not. stage) then
            call presenter()
        else
            call audience()
        end if
        call advance()
        call prefetch()
        ! a click on a video or sound plays it, one on a link or an action
        ! button does what it says; any other click goes on
        if (ev%clicked .and. self%show_page <= n) then
            if (media_hit(ev%x, ev%y) > 0) then
                call play(media_hit(ev%x, ev%y))
                ev%clicked = .false.
            else if (len(action_at(ev%x, ev%y)) > 0) then
                call act(action_at(ev%x, ev%y))
                ev%clicked = .false.
            end if
        end if
        ! with a pen or laser, a click draws or points instead of going on
        if (self%show_tool /= 0) ev%clicked = .false.
        if (ev%clicked .or. ev%wheel < 0.0) call self%run("show.next", st)
        if (ev%wheel > 0.0) call self%run("show.previous", st)
        call follow_media()
    contains
        subroutine prefetch()
            !! The pictures of the pages around the shown one decoded on
            !! threads meanwhile, so that going on or back shows them at once.
            integer :: j
            do j = 1, self%show%n_items
                associate (it => self%show%items(j))
                    if (it%kind /= ITEM_IMAGE) cycle
                    if (it%page < self%show_page - 1 .or. it%page > self%show_page + 2) cycle
                    if (it%image < 1 .or. it%image > size(self%pictures)) cycle
                    if (.not. self%pictures(it%image)%tried) call ensure_picture(self, it%image)
                end associate
            end do
        end subroutine prefetch

        subroutine audience()
            !! The show as the audience sees it, as large as it fits: the
            !! page, a black or white screen, or the end page.
            real :: aw, ah
            call layout_available(aw, ah)
            aw = max(100.0, aw)
            ah = max(100.0, ah)
            view%zoom = min(aw / pw, ah / ph)
            view%pan_x = (aw - pw * view%zoom) / 2
            view%pan_y = (ah - ph * view%zoom) / 2
            call canvas_begin("slide-show", view, ev, width=aw, height=ah, keyboard=.true.)
            call typed()
            call canvas_rect(-view%pan_x / view%zoom, -view%pan_y / view%zoom, aw / view%zoom, ah / view%zoom, &
                ui_rgba(0, 0, 0))
            if (self%show_page > n) then
                call canvas_run(pw * 0.02, ph * 0.05, "End of slide show, click to exit.", ph * 0.035, "Calibri", &
                    rgba=ui_rgba(255, 255, 255))
            else if (self%show_blank == 2) then
                call canvas_rect(0.0, 0.0, pw, ph, ui_rgba(255, 255, 255))
            else if (self%show_blank == 0) then
                call draw_transition()
                if (self%show_from == 0) then
                    call pen()
                    call draw_ink()
                    call pointer()
                end if
            end if
            call canvas_end(view)
        end subroutine audience

        subroutine pen()
            !! With the pen, a press starts a stroke on the shown slide and
            !! a drag draws it through every sample since the last frame.
            integer :: k, m
            real :: p(2)
            if (self%show_tool /= 1) then
                self%inking = .false.
                return
            end if
            if (.not. allocated(self%ink)) allocate (self%ink(0))
            if (ev%pressed) then
                call add_stroke(self%ink, self%show%pages(self%show_page)%slide)
                self%inking = .true.
            end if
            if (.not. self%inking) return
            m = size(self%ink)
            if (allocated(ev%samples)) then
                do k = 1, size(ev%samples, 2)
                    p = [(ev%samples(1, k) - view%pan_x) / view%zoom, (ev%samples(2, k) - view%pan_y) / view%zoom]
                    self%ink(m)%pts = reshape([self%ink(m)%pts, p], [2, size(self%ink(m)%pts, 2) + 1])
                end do
            end if
            if (ev%dragging .or. ev%pressed) then
                self%ink(m)%pts = reshape([self%ink(m)%pts, ev%x, ev%y], [2, size(self%ink(m)%pts, 2) + 1])
                call ui_request_frame()
            end if
            if (ev%released .or. ev%drag_ended) self%inking = .false.
        end subroutine pen

        subroutine draw_ink()
            !! The pen's strokes on the shown slide, red as PowerPoint's.
            integer :: k
            if (.not. allocated(self%ink)) return
            do k = 1, size(self%ink)
                if (self%ink(k)%slide /= self%show%pages(self%show_page)%slide) cycle
                if (size(self%ink(k)%pts, 2) < 2) cycle
                call canvas_path(self%ink(k)%pts, 0_int32, ui_rgba(230, 0, 0), width=0.004 * ph, closed=.false.)
            end do
        end subroutine draw_ink

        subroutine pointer()
            !! The laser pointer: a red dot with a glow where the pointer is,
            !! with the laser or while Ctrl is held down on the slide.
            real :: c(2, 24), r
            integer :: k, ring
            if (.not. ev%hovered) return
            if (self%show_tool /= 2 .and. .not. (iand(ev%mods, MOD_CTRL) /= 0 .and. (ev%pressed .or. ev%dragging))) &
                return
            do ring = 3, 1, -1
                r = 0.006 * ph * ring
                do k = 1, 24
                    c(:, k) = [ev%x + r * cos(k * acos(-1.0) / 12.0), ev%y + r * sin(k * acos(-1.0) / 12.0)]
                end do
                call canvas_path(c, ui_rgba(255, 0, 0, merge(255, 70, ring == 1)), 0_int32)
            end do
            call ui_request_frame()
        end subroutine pointer

        subroutine erase_ink()
            !! E: the pen's strokes on the shown slide wiped out.
            type(ink_t), allocatable :: kept(:)
            integer :: k
            if (.not. allocated(self%ink) .or. self%show_page > size(self%show%pages)) return
            allocate (kept(0))
            do k = 1, size(self%ink)
                if (self%ink(k)%slide /= self%show%pages(self%show_page)%slide) call keep(kept, self%ink(k))
            end do
            call move_alloc(kept, self%ink)
        end subroutine erase_ink

        subroutine presenter()
            !! The presenter's view: the slide number and the time above,
            !! the slide as the audience sees it, and beside it the next
            !! page and the speaker's notes.
            real :: aw, ah, w
            type(canvas_view_t) :: next_view
            type(canvas_events_t) :: next_ev
            integer :: elapsed, clock(8)
            character(len=80) :: line
            call layout_available(aw, ah)
            call column_begin(gap=8.0, id="presenter")
            elapsed = int(ui_time() - self%show_began)
            call date_and_time(values=clock)
            if (self%show_page <= n) then
                write (line, '("Slide ", i0, " of ", i0, "     ", i2.2, ":", i2.2, ":", i2.2, "     ", i2.2, ":", &
                    &i2.2)') self%show%pages(self%show_page)%slide, maxval(self%show%pages(:)%slide), &
                    elapsed / 3600, mod(elapsed / 60, 60), mod(elapsed, 60), clock(5), clock(6)
            else
                write (line, '("End of slide show     ", i2.2, ":", i2.2, ":", i2.2)') elapsed / 3600, &
                    mod(elapsed / 60, 60), mod(elapsed, 60)
            end if
            call ui_text(trim(line))
            w = max(200.0, 0.34 * aw)
            call split_begin("presenter-panes", last=w, gap=12.0)
            call audience()
            call split_next()
            call column_begin(gap=6.0, id="presenter-side")
            call ui_text("Next")
            next_view%zoom = w / pw
            call canvas_begin("presenter-next", next_view, next_ev, width=w, height=w * ph / pw)
            call canvas_rect(0.0, 0.0, pw, ph, ui_rgba(0, 0, 0))
            if (self%show_page + 1 <= n) then
                call draw_page(self%show_page + 1, look_t())
            else
                call canvas_run(pw * 0.02, ph * 0.08, "End of slide show", ph * 0.06, "Calibri", &
                    rgba=ui_rgba(255, 255, 255))
            end if
            call canvas_end(next_view)
            call scroll_text("presenter-notes", notes_of_page(min(self%show_page, n)), size=18.0)
            call column_end()
            call split_end()
            call column_end()
            ! the time goes on by the second
            call ui_request_frame()
        end subroutine presenter

        function notes_of_page(p) result(text)
            !! The speaker's notes of show page p's slide, a paragraph a line.
            integer, intent(in) :: p
            character(len=:), allocatable :: text
            integer :: k
            text = ""
            k = self%show%pages(p)%slide
            if (k < 1) return
            if (self%slides) then
                text = notes_text(self%doc, k)
            else if (self%odp) then
                text = notes_text(self%doc, k)
            end if
        end function notes_of_page

        subroutine screens()
            !! B or . a black screen, W or , a white one (again: back to
            !! the slide); digits and Enter the slide of that number.
            integer :: j, target
            if (.not. self%showing) return
            if (ui_shortcut("b") .or. ui_shortcut(".")) self%show_blank = merge(0, 1, self%show_blank == 1)
            if (ui_shortcut("w") .or. ui_shortcut(",")) self%show_blank = merge(0, 2, self%show_blank == 2)
            if (len_trim(self%show_typed) > 0 .and. ui_key_pressed(KEY_ENTER)) then
                read (self%show_typed, *) target
                self%show_typed = ""
                do j = 1, size(self%show%pages)
                    if (self%show%pages(j)%slide == target .and. self%show%pages(j)%step == 0) then
                        ! the page before, so that Enter's step lands on it
                        self%show_page = j - 1
                        exit
                    end if
                end do
            end if
        end subroutine screens

        subroutine typed()
            !! Digits typed in the show, for a slide number and Enter.
            type(key_press_t), allocatable :: presses(:)
            integer :: m, j
            call canvas_keys(presses, m)
            do j = 1, m
                if (presses(j)%code >= 48 .and. presses(j)%code <= 57 .and. len_trim(self%show_typed) < 4) then
                    self%show_typed = trim(self%show_typed) // achar(presses(j)%code)
                else if (presses(j)%key /= KEY_NONE .or. presses(j)%code > 0) then
                    if (presses(j)%key /= KEY_ENTER) self%show_typed = ""
                end if
            end do
        end subroutine typed

        subroutine advance()
            !! A slide timed to go on does so once its time has passed and
            !! its effects have ended; its earlier clicks go on as their
            !! effects end.
            integer :: e, ends, p
            double precision :: now
            p = self%show_page
            if (.not. self%showing .or. p > n .or. self%show_start < 0.0d0) return
            if (self%show%pages(p)%advance_ms < 0) return
            ends = 0
            if (allocated(self%show%pages(p)%effects)) then
                do e = 1, size(self%show%pages(p)%effects)
                    if (self%show%pages(p)%effects(e)%step == self%show%pages(p)%step) &
                        ends = max(ends, effect_end(self%show%pages(p)%effects(e)))
                end do
            end if
            ! the slide's own time counts after its last click
            if (p == n) then
                ends = max(ends, self%show%pages(p)%advance_ms)
            else if (self%show%pages(p + 1)%slide /= self%show%pages(p)%slide) then
                ends = max(ends, self%show%pages(p)%advance_ms)
            end if
            now = ui_time()
            if ((now - self%show_start) * 1000.0d0 >= ends) then
                call self%run("show.next", st)
            else
                call ui_request_frame()
            end if
        end subroutine advance

        function action_at(x, y) result(a)
            !! What a click at (x, y) on the shown page does: the action of
            !! the topmost shape there, or of a linked word; "" for none.
            real, intent(in) :: x, y
            character(len=:), allocatable :: a
            integer :: k, sh
            a = ""
            do k = self%show%n_items, 1, -1
                associate (it => self%show%items(k))
                    if (it%page /= self%show_page) cycle
                    if (it%kind == ITEM_TEXT .and. it%run > 0) then
                        if (x >= it%x .and. x <= it%x + it%w .and. y >= it%y - it%size .and. y <= it%y + 0.25 * it%size) then
                            a = run_link(it%run)
                            if (len(a) > 0) return
                        end if
                    end if
                    sh = it%shape
                    if (sh < 1 .or. .not. allocated(self%show%boxes)) cycle
                    if (sh > size(self%show%boxes, 2)) cycle
                    associate (b => self%show%boxes(:, sh))
                        if (x < b(1) .or. x > b(1) + b(3) .or. y < b(2) .or. y > b(2) + b(4)) cycle
                    end associate
                    a = shape_action(sh)
                    if (len(a) > 0) return
                end associate
            end do
        end function action_at

        function shape_action(sh) result(a)
            integer, intent(in) :: sh
            character(len=:), allocatable :: a
            a = ""
            if (self%slides) then
                if (sh <= self%doc%n_shapes) a = trim(self%doc%shapes(sh)%action)
            else if (self%odp) then
                if (sh <= self%doc%n_shapes) a = trim(self%doc%shapes(sh)%action)
            end if
        end function shape_action

        function run_link(r) result(a)
            integer, intent(in) :: r
            character(len=:), allocatable :: a
            a = ""
            if (self%slides) then
                if (r <= self%doc%n_runs) then
                    if (allocated(self%doc%runs(r)%link)) a = self%doc%runs(r)%link
                end if
            end if
        end function run_link

        subroutine act(a)
            !! A link's or action button's action.
            character(*), intent(in) :: a
            integer :: j, target
            select case (a)
            case ("next"); call self%run("show.next", st)
            case ("previous"); call self%run("show.previous", st)
            case ("first"); call self%run("show.first", st)
            case ("last"); call self%run("show.last", st)
            case ("end"); call self%run("show.end", st)
            case default
                if (index(a, "slide:") == 1) then
                    read (a(7:), *, iostat=j) target
                    if (j /= 0) return
                    do j = 1, n
                        if (self%show%pages(j)%slide == target .and. self%show%pages(j)%step == 0) then
                            self%show_page = j - 1
                            call self%run("show.next", st)
                            exit
                        end if
                    end do
                else if (index(a, "url:") == 1) then
                    call ui_open_url(a(5:))
                end if
            end select
        end subroutine act

        integer function media_hit(x, y) result(j)
            !! The media item on the shown page under (x, y), 0 for none.
            real, intent(in) :: x, y
            integer :: k
            j = 0
            do k = 1, self%show%n_items
                associate (it => self%show%items(k))
                    if (it%page /= self%show_page .or. .not. allocated(it%media)) cycle
                    if (x >= it%x .and. x <= it%x + it%w .and. y >= it%y .and. y <= it%y + it%h) j = k
                end associate
            end do
        end function media_hit

        subroutine play(k)
            !! Item k's video or sound from its start.
            integer, intent(in) :: k
            character(len=:), allocatable :: data
            type(status_t) :: rst
            call self%doc%image(self%show%items(k)%media, data, rst)
            if (.not. rst%ok()) return
            call media_start(self%player, k, self%show%items(k)%media, data, self%show%items(k)%video, &
                nint(self%show%items(k)%w * view%zoom), nint(self%show%items(k)%h * view%zoom), ui_time())
            self%player_page = self%show_page
        end subroutine play

        subroutine follow_media()
            !! A new page stops what played and starts what plays by itself;
            !! what plays moves on, asking for frames while it does.
            logical :: changed
            integer :: k
            if (.not. self%showing .or. self%show_page /= self%player_page) then
                if (self%player%on) call media_stop(self%player)
                self%player_page = 0
            end if
            if (self%showing .and. self%player_page == 0 .and. self%show_page <= n) then
                self%player_page = self%show_page
                do k = 1, self%show%n_items
                    if (self%show%items(k)%page /= self%show_page) cycle
                    if (.not. allocated(self%show%items(k)%media)) cycle
                    if (self%show%items(k)%autoplay) then
                        call play(k)
                        exit
                    end if
                end do
            end if
            call media_tick(self%player, ui_time(), changed)
            if (self%player%on) call ui_request_frame()
        end subroutine follow_media

        subroutine draw_transition()
            !! The shown page, coming on by its transition while that runs,
            !! as presentation programs draw them: moving in or out (push,
            !! cover, pull), revealed (wipe, split, blinds, box), zooming,
            !! or fading, through black where the slide says so.
            real :: t, e
            integer :: from
            character(len=16) :: kind, dir
            type(look_t) :: old, new
            from = self%show_from
            kind = self%show%pages(self%show_page)%transition
            dir = self%show%pages(self%show_page)%transition_dir
            t = 1.0
            if (from >= 1 .and. from <= n .and. kind /= "" .and. self%show%pages(self%show_page)%transition_ms > 0) &
                t = real((ui_time() - self%show_since) * 1000.0d0 / self%show%pages(self%show_page)%transition_ms)
            if (t >= 1.0) then
                self%show_from = 0
                call draw_page(self%show_page, look_t())
                return
            end if
            call ui_request_frame()
            t = max(0.0, t)
            ! moving pages start and stop gently
            e = t * t * (3.0 - 2.0 * t)
            if (self%show%pages(self%show_page)%through_black .or. kind == "reveal") then
                call through(ui_rgba(0, 0, 0), t, from)
                return
            end if
            select case (kind)
            case ("cut")
                call draw_page(self%show_page, look_t())
            case ("push", "ferris", "gallery", "conveyor", "pan", "switch", "flip", "prism", "vortex")
                call along(dir, e, old%dx, old%dy, new%dx, new%dy)
                call draw_page(from, old)
                call draw_page(self%show_page, new)
            case ("cover")
                call along(dir, e, old%dx, old%dy, new%dx, new%dy)
                call draw_page(from, look_t())
                call draw_page(self%show_page, new)
            case ("pull")
                call along(dir, e, old%dx, old%dy, new%dx, new%dy)
                call draw_page(self%show_page, look_t())
                call draw_page(from, old)
            case ("wipe")
                call draw_page(from, look_t())
                new%filter = "wipe(" // trim(side(dir, "left")) // ")"
                new%progress = t
                call draw_page(self%show_page, new)
            case ("split", "doors", "window")
                call draw_page(from, look_t())
                if (kind /= "split") dir = "vert-out"
                select case (dir)
                case ("vert-in"); new%filter = "barn(inVertical)"
                case ("vert-out", "vert-"); new%filter = "barn(outVertical)"
                case ("horz-in", "-in"); new%filter = "barn(inHorizontal)"
                case default; new%filter = "barn(outHorizontal)"
                end select
                new%progress = t
                call draw_page(self%show_page, new)
            case ("blinds", "checker", "comb")
                call draw_page(from, look_t())
                new%filter = merge("blinds(vertical)  ", "blinds(horizontal)", dir == "vert")
                new%progress = t
                call draw_page(self%show_page, new)
            case ("circle", "diamond", "plus", "zoom", "flythrough", "warp", "newsflash")
                call draw_page(from, look_t())
                if (kind == "circle" .or. kind == "diamond" .or. kind == "plus") then
                    new%filter = "box(out)"
                    new%progress = t
                else
                    new%sx = 0.3 + 0.7 * e
                    new%sy = new%sx
                    new%alpha = t
                    if (kind == "newsflash") new%turn = 720.0 * (1.0 - e)
                end if
                call draw_page(self%show_page, new)
            case ("flash")
                call through(ui_rgba(255, 255, 255), t, from)
            case ("morph")
                call morph(from, e)
            case default
                ! fade and the rest: the new slide fading in over the old
                call draw_page(from, look_t())
                new%alpha = t
                call draw_page(self%show_page, new)
            end select
        end subroutine draw_transition

        subroutine morph(from, e)
            !! Page `from` turning into the shown page at e: a shape of the
            !! same name on both moves and resizes from its old frame to its
            !! new one, the others fade out and in.
            integer, intent(in) :: from
            real, intent(in) :: e
            integer :: j, a, b
            type(look_t) :: look, own
            type(item_t) :: it
            real :: old(4), new(4), now(4), t
            logical :: running
            running = .false.
            t = real((ui_time() - self%show_start) * 1000.0d0)
            call pair_shapes(from)
            call draw_item(self, item_t(kind=ITEM_RECT, w=pw, h=ph, color=int(z'FFFFFF')), 0.0, 0.0, "", .false.)
            ! the old page's shapes fade out, those with a partner of other
            ! content moving with it
            do j = 1, self%show%n_items
                if (self%show%items(j)%page /= from) cycle
                a = self%show%items(j)%shape
                b = 0
                if (a > 0) b = to_new(a)
                write (key, '(a, i0, a)') "show", j, "-m"
                if (b == 0) then
                    call draw_item(self, self%show%items(j), 0.0, 0.0, trim(key), .false., fade=1.0 - e)
                else if (.not. alike(a)) then
                    old = self%show%boxes(:, a)
                    new = self%show%boxes(:, b)
                    now = old + (new - old) * e
                    look = toward(old, now)
                    it = page_item(look, self%show%items(j), [old(1) + 0.5 * old(3), old(2) + 0.5 * old(4)])
                    call draw_item(self, it, 0.0, 0.0, trim(key), .false., fade=1.0 - e)
                end if
            end do
            do j = 1, self%show%n_items
                if (self%show%items(j)%page /= self%show_page) cycle
                own = shape_look(self%show_page, j, t, running)
                if (.not. own%shown) cycle
                write (key, '(a, i0, a)') "show", j, "-m"
                b = self%show%items(j)%shape
                a = 0
                if (b > 0) a = to_old(b)
                if (a == 0) then
                    call draw_item(self, self%show%items(j), 0.0, 0.0, trim(key), .false., fade=e * own%alpha)
                    cycle
                end if
                old = self%show%boxes(:, a)
                new = self%show%boxes(:, b)
                now = old + (new - old) * e
                look = toward(new, now)
                it = page_item(look, self%show%items(j), [new(1) + 0.5 * new(3), new(2) + 0.5 * new(4)])
                if (alike(a)) then
                    call draw_item(self, it, 0.0, 0.0, trim(key), .false., fade=own%alpha)
                else
                    call draw_item(self, it, 0.0, 0.0, trim(key), .false., fade=e * own%alpha)
                end if
            end do
            if (running) call ui_request_frame()
        end subroutine morph

        function toward(frame, now) result(look)
            !! The look that puts what lies in `frame` into `now`.
            real, intent(in) :: frame(4), now(4)
            type(look_t) :: look
            look = look_t()
            if (frame(3) > 0.0) look%sx = now(3) / frame(3)
            if (frame(4) > 0.0) look%sy = now(4) / frame(4)
            look%dx = now(1) + 0.5 * now(3) - frame(1) - 0.5 * frame(3)
            look%dy = now(2) + 0.5 * now(4) - frame(2) - 0.5 * frame(4)
        end function toward

        logical function same(a, pa, b, pb)
            !! Whether shape a on page pa shows what shape b on page pb does:
            !! the same texts and pictures in the same order.
            integer, intent(in) :: a, pa, b, pb
            character(len=:), allocatable :: x, y
            x = content(a, pa)
            y = content(b, pb)
            same = x == y
        end function same

        function content(shape, p) result(c)
            integer, intent(in) :: shape, p
            character(len=:), allocatable :: c
            character(len=12) :: num
            integer :: j
            c = ""
            do j = 1, self%show%n_items
                associate (it => self%show%items(j))
                    if (it%page /= p .or. it%shape /= shape) cycle
                    if (it%kind == ITEM_TEXT .and. allocated(it%text)) c = c // it%text // char(0)
                    if (it%kind == ITEM_IMAGE) then
                        write (num, '(i0)') it%image
                        c = c // "#" // trim(num)
                    end if
                end associate
            end do
        end function content

        subroutine pair_shapes(from)
            !! The shapes of page `from` and of the shown page that share a
            !! name (to_new, to_old), and whether each pair shows the same.
            integer, intent(in) :: from
            integer :: j, a, b, m
            logical, allocatable :: on_old(:), on_new(:)
            m = 0
            if (allocated(self%show%names)) m = size(self%show%names)
            if (allocated(to_new)) deallocate (to_new, to_old, alike)
            allocate (to_new(max(1, m)), to_old(max(1, m)), alike(max(1, m)), on_old(max(1, m)), on_new(max(1, m)))
            to_new = 0
            to_old = 0
            alike = .false.
            on_old = .false.
            on_new = .false.
            do j = 1, self%show%n_items
                a = self%show%items(j)%shape
                if (a < 1 .or. a > m) cycle
                if (self%show%items(j)%page == from) on_old(a) = .true.
                if (self%show%items(j)%page == self%show_page) on_new(a) = .true.
            end do
            do a = 1, m
                if (.not. on_old(a) .or. len_trim(self%show%names(a)) == 0) cycle
                do b = 1, m
                    if (.not. on_new(b) .or. to_old(b) > 0) cycle
                    if (self%show%names(b) /= self%show%names(a)) cycle
                    to_new(a) = b
                    to_old(b) = a
                    alike(a) = same(a, from, b, self%show_page)
                    exit
                end do
            end do
        end subroutine pair_shapes

        subroutine through(c, t, from)
            !! The old page `from` fading into colour c, then the new
            !! out of it, at t of the transition.
            integer(int32), intent(in) :: c
            real, intent(in) :: t
            integer, intent(in) :: from
            integer(int32) :: veil
            if (t < 0.5) then
                call draw_page(from, look_t())
                veil = ior(iand(c, int(z'00FFFFFF', int32)), ishft(int(nint(255 * 2 * t), int32), 24))
            else
                call draw_page(self%show_page, look_t())
                veil = ior(iand(c, int(z'00FFFFFF', int32)), ishft(int(nint(255 * 2 * (1.0 - t)), int32), 24))
            end if
            call canvas_rect(0.0, 0.0, pw, ph, veil)
        end subroutine through

        subroutine along(dir, e, ox, oy, nx, ny)
            !! Where the old and new pages are at e of a move towards
            !! `dir` (l, r, u, d and the corners lu, ru, ld, rd; l
            !! by default): the new comes in from the other side.
            character(*), intent(in) :: dir
            real, intent(in) :: e
            real, intent(out) :: ox, oy, nx, ny
            real :: ux, uy
            ux = -1.0
            uy = 0.0
            if (index(dir, "r") > 0) ux = 1.0
            if (index(dir, "u") > 0 .or. index(dir, "d") > 0) then
                if (index(dir, "l") == 0 .and. index(dir, "r") == 0) ux = 0.0
                uy = merge(-1.0, 1.0, index(dir, "u") > 0)
            end if
            ox = ux * e * pw
            oy = uy * e * ph
            nx = -ux * (1.0 - e) * pw
            ny = -uy * (1.0 - e) * ph
        end subroutine along

        function side(dir, default) result(w)
            !! A wipe's filter direction for a transition's: l moves
            !! left (from the right), r right, u up, d down.
            character(*), intent(in) :: dir, default
            character(len=:), allocatable :: w
            select case (dir)
            case ("r"); w = "right"
            case ("u"); w = "up"
            case ("d"); w = "down"
            case ("l"); w = "left"
            case default; w = default
            end select
        end function side

        recursive subroutine draw_page(p, whole, pass)
            !! Show page p, as a whole changed by `whole` (moved, scaled
            !! and turned about its centre, faded, revealed by a filter), its
            !! shapes as their animation effects have them now. `pass`
            !! tells apart the drawings of one page in a frame.
            integer, intent(in) :: p
            type(look_t), intent(in) :: whole
            integer, intent(in), optional :: pass
            integer :: again
            real :: rects(4, 6), t
            integer :: j, k, nr
            type(look_t) :: look
            type(item_t) :: it
            logical :: running
            again = 0
            if (present(pass)) again = pass
            if (whole%filter /= "") then
                call filter_rects(trim(whole%filter), whole%progress, [0.0, 0.0, pw, ph], rects, nr)
                do k = 1, nr
                    if (rects(3, k) <= 0.0 .or. rects(4, k) <= 0.0) cycle
                    call canvas_clip(rects(1, k), rects(2, k), rects(3, k), rects(4, k))
                    call draw_page(p, look_t(alpha=whole%alpha), k)
                    call canvas_unclip()
                end do
                return
            end if
            t = huge(1.0)
            if (self%show_start >= 0.0d0 .and. p == self%show_page) &
                t = real((ui_time() - self%show_start) * 1000.0d0)
            running = .false.
            it = page_item(whole, item_t(kind=ITEM_RECT, x=0.0, y=0.0, w=pw, h=ph, color=int(z'FFFFFF')), &
                [0.5 * pw, 0.5 * ph])
            call draw_item(self, it, 0.0, 0.0, "", .false., fade=whole%alpha)
            do j = 1, self%show%n_items
                if (self%show%items(j)%page /= p) cycle
                write (key, '(a, i0, a, i0)') "show", j, "-", again
                look = shape_look(p, j, t, running)
                if (.not. look%shown .or. look%alpha <= 0.0) cycle
                ! a playing video's current picture over its poster
                if (self%player%on .and. self%player%video .and. self%player%item == j .and. &
                    self%player%frame > 0) then
                    associate (v => self%show%items(j))
                        call canvas_image("show-video", nint(self%player%shown_at * 1000.0) + self%player%frame, &
                            self%player%shown(:, :, self%player%frame), whole%dx + v%x, whole%dy + v%y, v%w, v%h)
                    end associate
                    cycle
                end if
                it = page_item(look, self%show%items(j), pivot(p, j))
                it = page_item(whole, it, [0.5 * pw, 0.5 * ph])
                if (look%filter /= "") then
                    call filter_rects(trim(look%filter), look%progress, frame_of(p, j) + &
                        [look%dx, look%dy, 0.0, 0.0], rects, nr)
                    do k = 1, nr
                        if (rects(3, k) <= 0.0 .or. rects(4, k) <= 0.0) cycle
                        call canvas_clip(whole%dx + rects(1, k), whole%dy + rects(2, k), rects(3, k), rects(4, k))
                        write (key, '(a, i0, a, i0, a, i0)') "show", j, "-", again, "-", k
                        call draw_item(self, it, 0.0, 0.0, trim(key), .false., fade=look%alpha * whole%alpha)
                        call canvas_unclip()
                    end do
                else
                    call draw_item(self, it, 0.0, 0.0, trim(key), .false., fade=look%alpha * whole%alpha)
                end if
            end do
            if (running) call ui_request_frame()
        end subroutine draw_page

        function shape_look(p, j, t, running) result(look)
            !! How show item j on page p looks t ms after the page's effects
            !! began: the effects of earlier clicks as they ended (emphasis
            !! and motion held), those of this click as they run. An item a
            !! click removes shows only while its exit plays.
            integer, intent(in) :: p, j
            real, intent(in) :: t
            logical, intent(inout) :: running
            type(look_t) :: look
            integer :: e
            logical :: leaving, exits
            look = look_t()
            associate (pg => self%show%pages(p), it => self%show%items(j))
                leaving = it%leave > 0 .and. it%leave == pg%step .and. pg%step > 0
                exits = .false.
                if (it%shape > 0 .and. allocated(pg%effects)) then
                    do e = 1, size(pg%effects)
                        associate (fx => pg%effects(e))
                            if (fx%shape /= it%shape .or. fx%step > pg%step) cycle
                            if (fx%para_first > 0 .and. (it%para < fx%para_first .or. it%para > fx%para_last)) cycle
                            if (fx%step < pg%step) then
                                if (fx%class == "emph" .or. fx%class == "path") &
                                    call effect_look(fx, huge(1.0), frame_of(p, j), pw, ph, look)
                                cycle
                            end if
                            if (fx%class == "exit") exits = .true.
                            call effect_look(fx, t, frame_of(p, j), pw, ph, look)
                            if (t < real(effect_end(fx))) running = .true.
                        end associate
                    end do
                end if
                if (leaving .and. .not. exits) look%shown = .false.
            end associate
        end function shape_look

        function frame_of(p, j) result(box)
            !! The frame an effect moves item j of page p in: its shape's,
            !! or for text built by paragraph the box of those paragraphs.
            integer, intent(in) :: p, j
            real :: box(4), lo(2), hi(2)
            integer :: k
            associate (it => self%show%items(j))
                box = [it%x, it%y - it%size, max(it%w, 1.0), max(it%h, it%size)]
                if (it%shape < 1 .or. .not. allocated(self%show%boxes)) return
                if (it%shape > size(self%show%boxes, 2)) return
                box = self%show%boxes(:, it%shape)
                if (it%para <= 0 .or. .not. by_paragraph(p, it%shape, it%para)) return
                lo = huge(1.0)
                hi = -huge(1.0)
                do k = 1, self%show%n_items
                    associate (o => self%show%items(k))
                        if (o%page /= p .or. o%shape /= it%shape .or. o%para /= it%para .or. o%kind /= ITEM_TEXT) cycle
                        lo = min(lo, [o%x, o%y - 0.8 * o%size])
                        hi = max(hi, [o%x + o%w, o%y + 0.25 * o%size])
                    end associate
                end do
                if (hi(1) > lo(1)) box = [lo(1), lo(2), hi(1) - lo(1), hi(2) - lo(2)]
            end associate
        end function frame_of

        logical function by_paragraph(p, shape, para)
            !! Whether an effect of page p builds paragraph `para` of `shape`.
            integer, intent(in) :: p, shape, para
            integer :: e
            by_paragraph = .false.
            if (.not. allocated(self%show%pages(p)%effects)) return
            do e = 1, size(self%show%pages(p)%effects)
                associate (fx => self%show%pages(p)%effects(e))
                    if (fx%shape == shape .and. fx%para_first > 0 .and. para >= fx%para_first .and. &
                        para <= fx%para_last) by_paragraph = .true.
                end associate
            end do
        end function by_paragraph

        function pivot(p, j) result(c)
            integer, intent(in) :: p, j
            real :: c(2), box(4)
            box = frame_of(p, j)
            c = [box(1) + 0.5 * box(3), box(2) + 0.5 * box(4)]
        end function pivot
    end subroutine show_view

    subroutine page_menu(self)
        !! The menu of a right click on the pages: the spelling's suggestions
        !! for a misspelled word, then cut, copy, paste and select all. The
        !! click puts the caret where it is, unless it falls on the selection.
        class(docx_kind_t), intent(inout) :: self
        type(place_t) :: at, lo, hi
        type(status_t) :: st
        character(len=64) :: words(5)
        integer :: n, k
        logical :: just, some
        if (.not. context_menu_begin("page-menu", opened=just)) return
        if (just .and. self%pv%pointer_page > 0) then
            at = hit_place(self%lay, self%m, self%pv%pointer_page, self%pv%pointer_x, self%pv%pointer_y)
            if (at%item > 0) then
                lo = self%anchor
                hi = self%focus
                if (place_before(hi, lo)) then
                    lo = self%focus
                    hi = self%anchor
                end if
                if (place_before(at, lo) .or. place_before(hi, at) .or. &
                    (.not. place_before(lo, hi) .and. .not. place_before(hi, lo))) then
                    self%anchor = at
                    self%focus = at
                    call sync(self)
                end if
            end if
        end if
        call docx_kind_suggestions(self, words, n)
        do k = 1, n
            if (menu_item(trim(words(k)))) call self%run("spell.replace:" // trim(words(k)), st)
        end do
        if (n > 0) call menu_separator()
        some = place_before(self%anchor, self%focus) .or. place_before(self%focus, self%anchor)
        if (self%book .and. .not. self%pages) some = .true.
        if (menu_item("Cu&t", shortcut="mod+x", icon="edit-cut", enabled=some)) call self%run("edit.cut", st)
        if (menu_item("&Copy", shortcut="mod+c", icon="edit-copy", enabled=some)) call self%run("edit.copy", st)
        if (menu_item("&Paste", shortcut="mod+v", icon="edit-paste")) call self%run("edit.paste", st)
        call menu_separator()
        if (menu_item("Select &all", shortcut="mod+a")) call self%run("edit.select_all", st)
        call context_menu_end()
    end subroutine page_menu

    subroutine track_pointer(self)
        !! Press, drag, double and triple click on the pages into the selection;
        !! Shift with a press extends it.
        class(docx_kind_t), intent(inout) :: self
        type(place_t) :: at
        associate (ev => self%pv%events)
            if (self%pv%pointer_page == 0) return
            ! a slide's shapes: chosen, moved and resized with the pointer
            if (self%slides .and. self%shape_grip >= 0 .and. (ev%dragging .or. ev%released)) then
                call shape_drag(self, ev%released)
                return
            end if
            if (self%slides .and. ev%pressed .and. .not. ev%double_clicked) then
                if (shape_press(self)) return
            end if
            if (.not. (ev%pressed .or. ev%double_clicked .or. (self%dragging .and. &
                (ev%dragging .or. ev%released)))) return
            at = hit_place(self%lay, self%m, self%pv%pointer_page, self%pv%pointer_x, &
                self%pv%pointer_y)
            if (at%item == 0) return
            if (ev%double_clicked) then
                call word_range(self%lay, at, self%anchor, self%focus)
                self%double_time = ui_time()
                self%dragging = .false.
            else if (ev%pressed) then
                if (ui_time() - self%double_time < 0.5) then
                    call paragraph_range(self%lay, at, self%anchor, self%focus)
                    self%dragging = .false.
                else
                    if (iand(ev%mods, MOD_SHIFT) == 0) self%anchor = at
                    self%focus = at
                    self%dragging = .true.
                end if
            else if (self%dragging) then
                self%focus = at
                if (ev%released) self%dragging = .false.
            end if
            call sync(self)
        end associate
    end subroutine track_pointer

    subroutine ensure_picture(self, k)
        !! Image k decoded once (PNG or JPEG through fortimg). In a window
        !! (async_pictures) a PNG or JPEG is decoded on a thread and drawn
        !! from the frame after it is done.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: k
        character(len=:), allocatable :: data
        type(status_t) :: st
        type(image_t) :: img
        integer :: status
        real :: w, h
        if (self%pictures(k)%tried) then
            call take_picture(self, k, .not. self%async_pictures)
            return
        end if
        self%pictures(k)%tried = .true.
        if (self%odf) then
            call self%odt%image(picture_part(self%lay%images(k)), data, st)
        else if (self%book) then
            call self%xlsx%image(picture_part(self%lay%images(k)), data, st)
        else
            call self%doc%image(picture_part(self%lay%images(k)), data, st)
        end if
        if (.not. st%ok()) return
        if (self%async_pictures .and. picture_raster(data)) then
            allocate (self%pictures(k)%work)
            call move_alloc(data, self%pictures(k)%work%data)
            self%pictures(k)%work%key = self%lay%images(k)
            call job_start(self%pictures(k)%job, c_funloc(picture_work), c_loc(self%pictures(k)%work), &
                ui_waker())
            return
        end if
        call picture_size(self%lay, k, w, h)
        if (self%odf) then
            call picture_decode(self%odt, data, w, h, img, status)
        else if (self%book) then
            call picture_decode(self%xlsx, data, w, h, img, status)
        else
            call picture_decode(self%doc, data, w, h, img, status)
        end if
        if (status /= 0) return
        call picture_pixels(img, self%lay%images(k), self%pictures(k)%rgba)
        self%pictures(k)%ok = .true.
    end subroutine ensure_picture

    subroutine take_picture(self, k, wait)
        !! Picture k from its thread once decoded (or waited for).
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: k
        logical, intent(in) :: wait
        associate (p => self%pictures(k))
            if (.not. associated(p%work)) return
            if (.not. wait .and. .not. job_done(p%job)) return
            call job_wait(p%job)
            if (p%work%ok) then
                call move_alloc(p%work%rgba, p%rgba)
                p%ok = .true.
            end if
            deallocate (p%work)
            nullify (p%work)
        end associate
    end subroutine take_picture

    subroutine drop_pictures(self)
        !! The pictures forgotten, after their threads are done.
        class(docx_kind_t), intent(inout) :: self
        integer :: k
        if (.not. allocated(self%pictures)) return
        do k = 1, size(self%pictures)
            call take_picture(self, k, .true.)
        end do
        deallocate (self%pictures)
    end subroutine drop_pictures

    function cropped(rgba, crop) result(part)
        !! The pixels left after cropping each edge by its share.
        integer(int32), intent(in) :: rgba(:, :)
        real, intent(in) :: crop(4)
        integer(int32), allocatable :: part(:, :)
        integer :: x0, y0, x1, y1
        x0 = 1 + nint(crop(1) * size(rgba, 1))
        y0 = 1 + nint(crop(2) * size(rgba, 2))
        x1 = size(rgba, 1) - nint(crop(3) * size(rgba, 1))
        y1 = size(rgba, 2) - nint(crop(4) * size(rgba, 2))
        x0 = max(1, min(x0, size(rgba, 1)))
        y0 = max(1, min(y0, size(rgba, 2)))
        x1 = max(x0, min(x1, size(rgba, 1)))
        y1 = max(y0, min(y1, size(rgba, 2)))
        part = rgba(x0:x1, y0:y1)
    end function cropped

    elemental integer function b(v)
        integer(int8), intent(in) :: v
        b = iand(int(v), 255)
    end function b

    integer(int32) function colour(rgb, opacity) result(c)
        !! 0xRRGGBB as FortUI's colour, with an opacity (0 to 1) if given.
        integer, intent(in) :: rgb
        real, intent(in), optional :: opacity
        integer :: a
        a = 255
        if (present(opacity)) a = max(0, min(255, nint(255 * opacity)))
        c = ui_rgba(iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255), a)
    end function colour

    function docx_kind_commands(self) result(cmds)
        class(docx_kind_t), intent(in) :: self
        type(command_t), allocatable :: cmds(:)
        type(rprops_t) :: rp
        integer :: align
        allocate (cmds(76))
        cmds(1) = command_t(id="view.zoom_in", label="Zoom in", icon="zoom-in", shortcut="mod+=")
        cmds(2) = command_t(id="view.zoom_out", label="Zoom out", icon="zoom-out", shortcut="mod+-")
        cmds(3) = command_t(id="view.fit_width", label="Fit width", icon="zoom-fit-best", &
            shortcut="mod+0")
        cmds(4) = command_t(id="go.previous_page", label="Previous page", icon="go-up", &
            shortcut="PageUp")
        cmds(5) = command_t(id="go.next_page", label="Next page", icon="go-down", shortcut="PageDown")
        cmds(6) = command_t(id="go.first_page", label="First page", icon="go-top")
        cmds(7) = command_t(id="edit.copy", label="Copy", icon="edit-copy", shortcut="mod+c")
        cmds(8) = command_t(id="edit.select_all", label="Select all", icon="edit-select-all", &
            shortcut="mod+a")
        cmds(7)%enabled = self%anchor%item /= self%focus%item .or. self%anchor%byte /= self%focus%byte
        cmds(9) = command_t(id="view.markup", label="Show changes", icon="document-edit")
        cmds(9)%checked = self%markup
        cmds(10) = command_t(id="edit.undo", label="Undo", icon="edit-undo", shortcut="mod+z")
        cmds(10)%enabled = self%n_undo > 0
        ! a workbook keeps whole books to go back to
        if (self%book) cmds(10)%enabled = book_steps(self, .true.) > 0
        cmds(11) = command_t(id="edit.redo", label="Redo", icon="edit-redo", shortcut="mod+shift+z")
        cmds(11)%enabled = self%n_redo > 0
        if (self%book) cmds(11)%enabled = book_steps(self, .false.) > 0
        cmds(12) = command_t(id="file.save", label="Save", icon="document-save", shortcut="mod+s")
        cmds(12)%enabled = self%modified
        cmds(13) = command_t(id="edit.paste", label="Paste", icon="edit-paste", shortcut="mod+v")
        cmds(14) = command_t(id="format.bold", label="Bold", icon="format-text-bold", shortcut="mod+b")
        cmds(15) = command_t(id="format.italic", label="Italic", icon="format-text-italic", shortcut="mod+i")
        cmds(16) = command_t(id="format.underline", label="Underline", icon="format-text-underline", &
            shortcut="mod+u")
        cmds(17) = command_t(id="format.style.normal", label="Normal", shortcut="mod+shift+n")
        cmds(18) = command_t(id="format.style.heading1", label="Heading 1", shortcut="mod+alt+1")
        cmds(19) = command_t(id="format.style.heading2", label="Heading 2", shortcut="mod+alt+2")
        cmds(20) = command_t(id="format.style.heading3", label="Heading 3", shortcut="mod+alt+3")
        cmds(21) = command_t(id="review.track", label="Track changes", icon="document-edit", &
            shortcut="mod+shift+e")
        cmds(21)%checked = self%tracking
        cmds(22) = command_t(id="review.accept", label="Accept changes in the selection", icon="dialog-ok")
        cmds(23) = command_t(id="review.reject", label="Reject changes in the selection", icon="dialog-cancel")
        cmds(24) = command_t(id="review.accept_all", label="Accept all changes")
        cmds(25) = command_t(id="review.reject_all", label="Reject all changes")
        cmds(26) = command_t(id="table.insert_row_above", label="Insert row above")
        cmds(27) = command_t(id="table.insert_row_below", label="Insert row below")
        cmds(28) = command_t(id="table.delete_row", label="Delete row")
        cmds(26:28)%enabled = in_table(self)
        cmds(29) = command_t(id="insert.picture", label="Insert picture", icon="insert-image")
        ! on a slide a picture or table goes on the slide in view, caret or not
        cmds(29)%enabled = self%focus_para > 0 .or. self%slides
        cmds(30) = command_t(id="file.export_pdf", label="Export PDF", icon="document-export")
        cmds(31) = command_t(id="edit.cut", label="Cut", icon="edit-cut", shortcut="mod+x")
        ! a workbook's grid always has a range chosen
        if (self%book .and. .not. self%pages) cmds(7)%enabled = .true.
        cmds(31)%enabled = cmds(7)%enabled
        cmds(32) = command_t(id="format.align_left", label="Align left", icon="format-justify-left", shortcut="mod+l")
        cmds(33) = command_t(id="format.align_center", label="Centre", icon="format-justify-center", shortcut="mod+e")
        cmds(34) = command_t(id="format.align_right", label="Align right", icon="format-justify-right", shortcut="mod+r")
        cmds(35) = command_t(id="format.justify", label="Justify", icon="format-justify-fill", shortcut="mod+j")
        align = para_align(self)
        cmds(32)%checked = align == 0
        cmds(33)%checked = align == ALIGN_CENTER
        cmds(34)%checked = align == ALIGN_RIGHT
        cmds(35)%checked = align == ALIGN_BOTH
        cmds(36) = command_t(id="format.indent", label="Increase indent", icon="format-indent-more", shortcut="mod+m")
        cmds(37) = command_t(id="format.outdent", label="Decrease indent", icon="format-indent-less", &
            shortcut="mod+shift+m")
        cmds(38) = command_t(id="format.grow", label="Larger text", icon="add")
        cmds(39) = command_t(id="format.shrink", label="Smaller text", icon="remove")
        cmds(38:39)%enabled = cmds(14)%enabled
        cmds(40) = command_t(id="insert.page_break", label="Page break")
        cmds(41) = command_t(id="go.last_page", label="Last page", icon="go-bottom")
        cmds(42) = command_t(id="view.actual_size", label="Actual size", shortcut="mod+1")
        cmds(43) = command_t(id="format.strike", label="Strikethrough")
        cmds(43)%enabled = cmds(14)%enabled
        cmds(44) = command_t(id="review.spelling", label="Check spelling", shortcut="F7")
        cmds(44)%checked = self%spelling
        cmds(45) = command_t(id="format.bullets", label="Bullets", icon="format-list-unordered", shortcut="mod+shift+l")
        cmds(46) = command_t(id="format.numbering", label="Numbering", icon="format-list-ordered")
        cmds(45)%checked = list_kind(self) == 1
        cmds(46)%checked = list_kind(self) == 2
        cmds(45:46)%enabled = self%focus_para > 0
        cmds(47) = command_t(id="insert.table", label="Table", icon="insert-table")
        cmds(48) = command_t(id="view.slideshow", label="Slide show", icon="media-playback-start", shortcut="F5")
        cmds(48)%enabled = self%slides .or. self%odp
        cmds(49) = command_t(id="show.next", label="Next step")
        cmds(50) = command_t(id="show.previous", label="Previous step")
        cmds(51) = command_t(id="show.end", label="End show")
        cmds(52) = command_t(id="show.first", label="First slide")
        cmds(53) = command_t(id="show.last", label="Last slide")
        cmds(54) = command_t(id="view.slideshow_here", label="Slide show from this slide", shortcut="shift+F5")
        cmds(54)%enabled = self%slides .or. self%odp
        cmds(55) = command_t(id="view.presenter", label="Presenter view", shortcut="alt+F5")
        cmds(55)%enabled = self%slides .or. self%odp
        cmds(56) = command_t(id="insert.row_above", label="Row above")
        cmds(57) = command_t(id="insert.column_left", label="Column to the left")
        cmds(58) = command_t(id="edit.delete_row", label="Delete row")
        cmds(59) = command_t(id="edit.delete_column", label="Delete column")
        cmds(56:59)%enabled = self%book .and. self%cell(1) > 0
        cmds(60) = command_t(id="edit.sort_ascending", label="Sort ascending")
        cmds(61) = command_t(id="edit.sort_descending", label="Sort descending")
        cmds(60:61)%enabled = self%book .and. self%cell(1) > 0
        cmds(62) = command_t(id="insert.new_slide", label="New slide", shortcut="mod+m")
        cmds(63) = command_t(id="edit.duplicate_slide", label="Duplicate slide")
        cmds(64) = command_t(id="edit.delete_slide", label="Delete slide")
        cmds(65) = command_t(id="edit.slide_up", label="Move slide up")
        cmds(66) = command_t(id="edit.slide_down", label="Move slide down")
        ! a workbook's grid: panes frozen at the active cell, filter buttons on
        ! the data around it, and the printed pages instead of the grid
        cmds(67) = command_t(id="view.freeze_panes", label="Freeze panes")
        cmds(67)%enabled = self%book .and. .not. self%odf .and. .not. self%pages
        cmds(68) = command_t(id="edit.filter", label="Filter")
        cmds(68)%enabled = self%book .and. .not. self%odf .and. .not. self%pages
        cmds(69) = command_t(id="view.page_layout", label="Page layout")
        cmds(69)%enabled = self%book
        ! a Word document's pages
        cmds(70) = command_t(id="layout.portrait", label="Portrait")
        cmds(71) = command_t(id="layout.landscape", label="Landscape")
        cmds(72) = command_t(id="layout.a4", label="A4")
        cmds(73) = command_t(id="layout.letter", label="Letter")
        cmds(74) = command_t(id="layout.margins_normal", label="Normal margins (2.54 cm)")
        cmds(75) = command_t(id="layout.margins_narrow", label="Narrow margins (1.27 cm)")
        cmds(76) = command_t(id="layout.margins_wide", label="Wide margins (5.08 cm at the sides)")
        cmds(70:76)%enabled = allocated(self%doc) .and. .not. (self%slides .or. self%odp .or. self%book .or. self%odf)
        if (cmds(70)%enabled) then
            if (size(self%doc%sections) > 0) then
                associate (sec => self%doc%sections(size(self%doc%sections)))
                    cmds(71)%checked = sec%page_w > sec%page_h
                    cmds(70)%checked = .not. cmds(71)%checked
                    cmds(72)%checked = abs(min(sec%page_w, sec%page_h) - 11906) < 20
                    cmds(73)%checked = abs(min(sec%page_w, sec%page_h) - 12240) < 20
                end associate
            end if
        end if
        cmds(62:66)%enabled = self%slides .and. .not. self%showing
        cmds(49:53)%enabled = self%showing
        cmds(47)%enabled = self%focus_para > 0 .or. self%slides
        cmds(32:37)%enabled = self%focus_para > 0
        cmds(40)%enabled = self%focus_para > 0
        ! with nothing selected, for the text typed next
        cmds(14:16)%enabled = self%focus_para > 0
        rp = start_rp(self)
        cmds(14)%checked = rp%bold == 1
        cmds(15)%checked = rp%italic == 1
        cmds(16)%checked = rp%underline > 0
        cmds(3)%checked = self%pv%fit_width
        cmds(4)%enabled = self%pv%page > 1
        cmds(5)%enabled = self%pv%page < self%pv%count
    end function docx_kind_commands

    subroutine docx_kind_run(self, id, st)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        type(status_t), intent(out) :: st
        type(rprops_t) :: rp
        character(len=:), allocatable :: out
        integer :: k, i, j, ios
        select case (id)
        case ("view.zoom_in")
            call page_view_zoom(self%pv, min(8.0, self%pv%zoom * 1.25))
        case ("view.zoom_out")
            call page_view_zoom(self%pv, max(0.1, self%pv%zoom / 1.25))
        case ("view.fit_width")
            call page_view_zoom(self%pv, 0.0)
        case ("go.previous_page")
            call page_view_go(self%pv, max(1, self%pv%page - 1))
        case ("go.next_page")
            call page_view_go(self%pv, min(self%pv%count, self%pv%page + 1))
        case ("go.first_page")
            call page_view_go(self%pv, 1)
        case ("go.last_page")
            call page_view_go(self%pv, self%pv%count)
        case ("insert.new_slide", "edit.duplicate_slide", "edit.delete_slide", "edit.slide_up", "edit.slide_down")
            if (self%slides) call slide_command(id)
        case ("edit.sort_ascending", "edit.sort_descending")
            ! the sheet's rows by the chosen cell's column, a header kept
            if (self%book .and. self%cell(1) > 0) call sort_used(id == "edit.sort_descending")
        case ("insert.row_above", "insert.column_left", "edit.delete_row", "edit.delete_column")
            ! rows and columns at the chosen cell
            if (self%book .and. self%cell(1) > 0) then
                select case (id)
                case ("insert.row_above"); call sheet_insert(self, self%cell(1), .true., self%cell(2), 1, st)
                case ("insert.column_left"); call sheet_insert(self, self%cell(1), .false., self%cell(3), 1, st)
                case ("edit.delete_row"); call sheet_insert(self, self%cell(1), .true., self%cell(2), -1, st)
                case default; call sheet_insert(self, self%cell(1), .false., self%cell(3), -1, st)
                end select
            end if
        case ("view.slideshow", "view.slideshow_here", "view.presenter")
            ! from the first slide or the one in view, each click of its
            ! builds a page; the presenter's view from the slide in view
            self%presenting = id == "view.presenter"
            self%show_blank = 0
            self%show_tool = 0
            if (allocated(self%ink)) deallocate (self%ink)
            allocate (self%ink(0))
            self%show_typed = ""
            self%show_began = ui_time()
            self%show = layout_builds(self%lay, leaving=.true.)
            self%show_from = 0
            self%show_since = ui_time()
            self%show_start = self%show_since
            self%show_page = 1
            if (id /= "view.slideshow") self%show_page = 1 + &
                sum(self%lay%pages(:min(self%pv%page, size(self%lay%pages)) - 1)%steps + 1, &
                .not. self%lay%pages(:min(self%pv%page, size(self%lay%pages)) - 1)%hidden)
            self%showing = size(self%show%pages) > 0
        case ("show.next")
            ! past the last page the black end page (or the first again in
            ! a show that loops), then the end; the page's effects start
            ! once its transition is over
            self%show_from = self%show_page
            self%show_since = ui_time()
            self%show_page = self%show_page + 1
            if (self%show_page > size(self%show%pages) .and. self%show%loop) self%show_page = 1
            if (self%show_page > size(self%show%pages) + 1) self%showing = .false.
            self%show_start = self%show_since
            if (self%show_page <= size(self%show%pages)) then
                if (self%show%pages(self%show_page)%transition /= "") self%show_start = self%show_since + &
                    self%show%pages(self%show_page)%transition_ms / 1000.0d0
            end if
        case ("show.previous")
            ! back a click: the page as its effects left it
            self%show_from = 0
            self%show_page = max(1, min(self%show_page, size(self%show%pages) + 1) - 1)
            self%show_start = -1.0d0
        case ("show.first")
            self%show_from = 0
            self%show_page = 1
            self%show_since = ui_time()
            self%show_start = self%show_since
        case ("show.last")
            self%show_from = 0
            self%show_page = size(self%show%pages)
            self%show_start = -1.0d0
        case ("view.freeze_panes")
            ! again where the panes are frozen: unfrozen
            call book_freeze(self)
        case ("edit.filter")
            call book_filter(self)
        case ("view.page_layout")
            self%pages = .not. self%pages
        case ("layout.portrait", "layout.landscape", "layout.a4", "layout.letter", "layout.margins_normal", &
            "layout.margins_narrow", "layout.margins_wide")
            call page_setup(self, id)
        case ("show.end")
            self%showing = .false.
            ! the editor at the slide the show ended on, as PowerPoint
            if (allocated(self%show%pages)) then
                if (self%show_page >= 1 .and. self%show_page <= size(self%show%pages)) then
                    if (self%show%pages(self%show_page)%slide > 0) &
                        call page_view_go(self%pv, self%show%pages(self%show_page)%slide)
                end if
            end if
        case ("view.actual_size")
            ! Word's 100 %: a point as 96/72 pixels
            call page_view_zoom(self%pv, 96.0 / 72.0)
        case ("edit.cut", "edit.copy", "edit.paste")
            if (self%book .and. .not. self%pages) then
                call range_clipboard(self, id)
                return
            end if
            select case (id)
            case ("edit.cut")
                call ui_clipboard_set(selection_text(self%doc, self%lay, self%anchor, self%focus), &
                    html=selection_html(self%doc, self%lay, self%anchor, self%focus))
                call edit(self, "back", "")
            case ("edit.copy")
                call ui_clipboard_set(selection_text(self%doc, self%lay, self%anchor, self%focus), &
                    html=selection_html(self%doc, self%lay, self%anchor, self%focus))
            case default
                call paste(self)
            end select
        case ("format.align_left")
            call format(self, "align", "left")
        case ("format.align_center")
            call format(self, "align", "center")
        case ("format.align_right")
            call format(self, "align", "right")
        case ("format.justify")
            call format(self, "align", "justify")
        case ("format.indent")
            call format(self, "indent", "36")
        case ("format.outdent")
            call format(self, "indent", "-36")
        case ("format.grow", "format.shrink")
            rp = start_rp(self)
            call format(self, "size", points(next_size(rp%size, merge(1, -1, id == "format.grow")) / 2.0))
        case ("format.strike")
            rp = start_rp(self)
            call format(self, "strike", merge("off", "on ", rp%strike == 1))
        case ("insert.page_break")
            call edit(self, "type", achar(12))
        case ("review.spelling")
            self%spelling = .not. self%spelling
        case ("format.bullets")
            call format(self, "list", merge("      ", "bullet", list_kind(self) == 1))
        case ("format.numbering")
            call format(self, "list", merge("      ", "number", list_kind(self) == 2))
        case ("insert.table")
            call sync(self)
            if (self%slides .and. self%focus_para == 0) then
                call slide_insert(self, "table")
            else
                call format(self, "table", "3x3")
            end if
        case ("view.markup")
            self%markup = .not. self%markup
            call relayout(self)
        case ("edit.select_all")
            call document_range(self%lay, self%anchor, self%focus)
            call sync(self)
        case ("edit.undo")
            if (self%book .and. self%grid%editing .and. .not. self%pages) then
                ! while a cell is edited: the typing taken back, the cell as it was
                self%grid%editing = .false.
            else if (self%book) then
                call book_undo_step(self, .true.)
            else
                call undo_step(self, self%undo, self%n_undo, self%redo, self%n_redo)
            end if
        case ("edit.redo")
            if (self%book) then
                call book_undo_step(self, .false.)
            else
                call undo_step(self, self%redo, self%n_redo, self%undo, self%n_undo)
            end if
        case ("file.save")
            call self%save(self%path, st)
        case ("file.export_pdf")
            ! next to the document, as FILE.pdf
            out = self%path
            k = index(out, ".", back=.true.)
            if (k > index(out, "/", back=.true.)) out = out(1:k - 1)
            if (in_cells) then
                ! the pages as printed, not as the terminal's cells
                in_cells = .false.
                call relayout(self)
                call export_pdf(self%doc, self%lay, out // ".pdf", st)
                in_cells = .true.
                call relayout(self)
            else
                call export_pdf(self%doc, self%lay, out // ".pdf", st)
            end if
            self%message = merge("exported " // out // ".pdf", "export failed: " // st%message, st%ok())
        case ("review.track")
            self%tracking = .not. self%tracking
            ! tracked changes show while they are made
            if (self%tracking .and. .not. self%markup) then
                self%markup = .true.
                call relayout_kept(self)
            end if
        case ("review.accept", "review.reject", "review.accept_all", "review.reject_all")
            call review(self, index(id, "accept") > 0, index(id, "_all") > 0)
        case ("table.insert_row_above", "table.insert_row_below", "table.delete_row")
            call table_edit(self, id)
        case ("insert.picture")
            call file_dialog_open(self%picker, "Insert picture", extensions=".png,.jpg,.jpeg,.gif,.bmp")
        case ("format.bold")
            rp = start_rp(self)
            call format(self, "bold", merge("off", "on ", rp%bold == 1))
        case ("format.italic")
            rp = start_rp(self)
            call format(self, "italic", merge("off", "on ", rp%italic == 1))
        case ("format.underline")
            rp = start_rp(self)
            call format(self, "underline", merge("off", "on ", rp%underline > 0))
        case ("format.style.normal")
            call format(self, "style", "")
        case ("format.style.heading1", "format.style.heading2", "format.style.heading3")
            call format(self, "style", "Heading " // id(len(id):len(id)))
        case default
            ! parametrised: format.font:FAMILY, format.size:POINTS,
            ! format.color:RRGGBB ("" automatic), format.highlight:RRGGBB
            ! ("" none)
            k = index(id, ":")
            if (k > 0) then
                select case (id(1:k - 1))
                case ("format.font")
                    call format(self, "font", id(k + 1:))
                case ("format.size")
                    call format(self, "size", id(k + 1:))
                case ("format.color")
                    call format(self, "color", id(k + 1:))
                case ("format.highlight")
                    call format(self, "highlight", id(k + 1:))
                case ("format.style")
                    ! a paragraph style by the name Word shows; Normal is the default
                    if (id(k + 1:) == "Normal") then
                        call format(self, "style", "")
                    else
                        call format(self, "style", id(k + 1:))
                    end if
                case ("show.goto")
                    ! the show at the first click of a slide
                    read (id(k + 1:), *, iostat=ios) j
                    if (ios == 0 .and. self%showing) then
                        do i = 1, size(self%show%pages)
                            if (self%show%pages(i)%slide /= j) cycle
                            self%show_from = self%show_page
                            self%show_since = ui_time()
                            self%show_page = i
                            exit
                        end do
                    end if
                case ("spell.replace")
                    call replace_caret_word(self, id(k + 1:))
                case default
                    st = status_fail(STD_ERR_FORMAT, "unknown command " // id)
                end select
            else
                st = status_fail(STD_ERR_FORMAT, "unknown command " // id)
            end if
        end select
    contains
        subroutine slide_command(cmd)
            !! A slide added after, copied, deleted or moved: the slide in
            !! view, as one undo step, the view following it.
            character(*), intent(in) :: cmd
            type(undo_t), allocatable :: old(:)
            integer :: k
            k = max(1, min(self%pv%page, size(self%doc%slides)))
            call docx_kind_begin(self, old)
            select type (deck => self%doc)
            type is (pptx_t)
                select case (cmd)
                case ("insert.new_slide"); call pptx_slide_new(deck, k, st)
                case ("edit.duplicate_slide"); call pptx_slide_duplicate(deck, k, st)
                case ("edit.delete_slide"); call pptx_slide_delete(deck, k, st)
                case ("edit.slide_up"); if (k > 1) call pptx_slide_move(deck, k, k - 1, st)
                case default; if (k < size(deck%slides)) call pptx_slide_move(deck, k, k + 1, st)
                end select
            end select
            if (st%ok()) call docx_kind_commit(self, old)
            select case (cmd)
            case ("insert.new_slide", "edit.duplicate_slide"); call page_view_go(self%pv, k + 1)
            case ("edit.slide_up"); call page_view_go(self%pv, max(1, k - 1))
            case ("edit.slide_down"); call page_view_go(self%pv, min(size(self%doc%slides), k + 1))
            case default; call page_view_go(self%pv, min(k, size(self%doc%slides)))
            end select
        end subroutine slide_command

        subroutine sort_used(descending)
            !! The chosen sheet's used rows sorted by the chosen column; a
            !! first row of texts above numbers in that column stays on top.
            logical, intent(in) :: descending
            integer :: sh, j, rows, cols, top
            logical :: header, numbers_below
            type(sheet_cell_t), allocatable :: cells(:)
            sh = self%cell(1)
            rows = 0
            cols = 0
            header = .true.
            numbers_below = .false.
            cells = sheet_cells()
            do j = 1, size(cells)
                rows = max(rows, cells(j)%row)
                cols = max(cols, cells(j)%col)
                if (cells(j)%row == 1 .and. cells(j)%kind /= CELL_STRING) header = .false.
                if (cells(j)%row > 1 .and. cells(j)%col == self%cell(3) .and. cells(j)%kind == CELL_NUMBER) &
                    numbers_below = .true.
            end do
            top = merge(2, 1, header .and. numbers_below)
            call sheet_sort(self, sh, top, 1, rows, cols, self%cell(3), descending, st)
        end subroutine sort_used

        function sheet_cells() result(cells)
            type(sheet_cell_t), allocatable :: cells(:)
            if (self%odf) then
                cells = self%odt%sheets(self%cell(1))%cells(:self%odt%sheets(self%cell(1))%n_cells)
            else
                cells = self%xlsx%sheets(self%cell(1))%cells(:self%xlsx%sheets(self%cell(1))%n_cells)
            end if
        end function sheet_cells
    end subroutine docx_kind_run

    subroutine docx_kind_suggestions(self, out, n)
        !! Words for the misspelled word at the caret, found once per word.
        type(docx_kind_t), intent(inout) :: self
        character(len=64), intent(out) :: out(5)
        integer, intent(out) :: n
        integer :: i, lo, hi
        character(len=:), allocatable :: w
        out = ""
        n = 0
        if (.not. self%spelling .or. self%focus%item == 0) return
        if (.not. allocated(self%wrong)) return
        i = self%focus%item
        if (i > size(self%wrong)) return
        if (.not. self%wrong(i)) return
        if (i /= self%suggested_item) then
            self%suggested_item = i
            w = self%lay%items(i)%text
            lo = 1
            hi = len(w)
            do while (lo <= hi)
                if (is_word_char(w(lo:lo))) exit
                lo = lo + 1
            end do
            do while (hi >= lo)
                if (is_word_char(w(hi:hi))) exit
                hi = hi - 1
            end do
            call spell_suggest(trim(self%doc%runs(self%lay%items(i)%run)%rp%lang), w(lo:hi), &
                self%suggestions, self%n_suggestions)
        end if
        out = self%suggestions
        n = self%n_suggestions
    contains
        logical function is_word_char(c)
            character, intent(in) :: c
            is_word_char = (c >= "a" .and. c <= "z") .or. (c >= "A" .and. c <= "Z") .or. iachar(c) >= 128
        end function is_word_char
    end subroutine docx_kind_suggestions

    subroutine replace_caret_word(self, with)
        !! The letters of the word at the caret replaced by `with`.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: with
        integer :: i, lo, hi
        character(len=:), allocatable :: w
        i = self%focus%item
        if (i == 0) return
        w = self%lay%items(i)%text
        lo = 1
        hi = len(w)
        do while (lo <= hi)
            if ((w(lo:lo) >= "a" .and. w(lo:lo) <= "z") .or. (w(lo:lo) >= "A" .and. w(lo:lo) <= "Z") .or. &
                iachar(w(lo:lo)) >= 128) exit
            lo = lo + 1
        end do
        do while (hi >= lo)
            if ((w(hi:hi) >= "a" .and. w(hi:hi) <= "z") .or. (w(hi:hi) >= "A" .and. w(hi:hi) <= "Z") .or. &
                iachar(w(hi:hi)) >= 128) exit
            hi = hi - 1
        end do
        if (hi < lo) return
        self%anchor = place_t(i, lo - 1)
        self%focus = place_t(i, hi)
        self%suggested_item = 0
        call edit(self, "type", with)
    end subroutine replace_caret_word

    type(rprops_t) function docx_kind_rp(self) result(rp)
        !! The run properties where the selection starts, for pickers.
        type(docx_kind_t), intent(in) :: self
        rp = start_rp(self)
        ! a slide's text takes its size and font from its placeholder and
        ! master: as laid out
        if ((self%slides .or. self%odp) .and. self%focus%item > 0) then
            associate (it => self%lay%items(self%focus%item))
                if (rp%size == UNSET .or. rp%size <= 0) rp%size = nint(2.0 * it%size)
                if (len_trim(rp%font) == 0) rp%font = trim(it%family)
            end associate
        end if
    end function docx_kind_rp

    subroutine relayout(self)
        !! The pages again after a change of view or text; the selection is cleared.
        class(docx_kind_t), intent(inout) :: self
        type(ui_measurer_t) :: m
        if (self%slides) then
            call layout_slides(self%doc, m, self%lay)
        else if (self%odp) then
            call layout_slides(self%doc, m, self%lay)
        else
            call layout_document(self%doc, m, self%lay, self%markup)
        end if
        if (allocated(self%order)) deallocate (self%order, self%start)
        call sort_items(self)
        if (size(self%pictures) /= self%lay%n_images) then
            call drop_pictures(self)
            allocate (self%pictures(self%lay%n_images))
        end if
        ! a chosen shape's frame is the old layout's: chosen anew where needed
        self%shape_sel = 0
        self%shape_grip = -1
        ! a running show shows the edit at once
        if ((self%slides .or. self%odp) .and. self%showing) then
            self%show = layout_builds(self%lay, leaving=.true.)
            self%show_page = min(self%show_page, size(self%show%pages) + 1)
        end if
        self%anchor = place_t()
        self%focus = place_t()
        call sync(self)
        self%words = word_count(self%doc)
        if (allocated(self%wrong)) deallocate (self%wrong, self%spelled)
        self%suggested_item = 0
    end subroutine relayout

    logical function docx_kind_find(self, needle) result(found)
        !! Selects the next match of `needle` after the selection and shows its page.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: needle
        type(place_t) :: a, b, from
        from = self%focus
        if (from%item > 0 .and. from%byte == 0 .and. from%item == self%anchor%item .and. &
            self%anchor%byte == 0) from%byte = 1
        found = find_next(self%doc, self%lay, from, needle, a, b)
        if (.not. found) return
        self%anchor = a
        self%focus = b
        call sync(self)
        call page_view_go(self%pv, self%lay%items(a%item)%page)
    end function docx_kind_find

    subroutine paste(self)
        !! The clipboard at the caret: its HTML where it holds some, with
        !! paragraphs and bold, italic, underline and strikethrough kept, else
        !! its text; one undo step.
        class(docx_kind_t), intent(inout) :: self
        character(len=:), allocatable :: html
        type(html_piece_t), allocatable :: pieces(:)
        integer :: n, k, n0, pa, ia, pb, ib
        type(rprops_t) :: rp
        html = ui_clipboard_html()
        n = 0
        if (len(html) > 0) call html_pieces(html, pieces, n)
        ! a long paste in pieces would lay the document out once per piece
        if (n == 0 .or. n > 400) then
            call edit(self, "type", ui_clipboard_text())
            return
        end if
        n0 = self%n_undo
        if (self%anchor_para /= self%focus_para .or. self%anchor_index /= self%focus_index) &
            call edit(self, "back", "")
        do k = 1, n
            if (pieces(k)%para) then
                call edit(self, "split", "")
                cycle
            end if
            call sync(self)
            pa = self%focus_para
            ia = self%focus_index
            call edit(self, "type", pieces(k)%text)
            call sync(self)
            pb = self%focus_para
            ib = self%focus_index
            ! typed text takes the emphasis of the text before it: each mark
            ! set as the piece has it
            call move_to(self, pa, ia, .false.)
            call move_to(self, pb, ib, .true.)
            rp = start_rp(self)
            if ((iand(pieces(k)%marks, HTML_BOLD) /= 0) .neqv. rp%bold == 1) &
                call format(self, "bold", merge("on ", "off", iand(pieces(k)%marks, HTML_BOLD) /= 0))
            if ((iand(pieces(k)%marks, HTML_ITALIC) /= 0) .neqv. rp%italic == 1) &
                call format(self, "italic", merge("on ", "off", iand(pieces(k)%marks, HTML_ITALIC) /= 0))
            if ((iand(pieces(k)%marks, HTML_UNDERLINE) /= 0) .neqv. rp%underline > 0) &
                call format(self, "underline", merge("on ", "off", iand(pieces(k)%marks, HTML_UNDERLINE) /= 0))
            if ((iand(pieces(k)%marks, HTML_STRIKE) /= 0) .neqv. rp%strike == 1) &
                call format(self, "strike", merge("on ", "off", iand(pieces(k)%marks, HTML_STRIKE) /= 0))
            call move_to(self, pb, ib, .false.)
        end do
        ! the paste is undone at once: the steps after the first one go
        if (self%n_undo > n0 + 1) self%n_undo = n0 + 1
    end subroutine paste

    function docx_kind_selection(self) result(text)
        !! The selected text, "" with none.
        type(docx_kind_t), intent(in) :: self
        character(len=:), allocatable :: text
        text = ""
        if (.not. selected(self)) return
        text = selection_text(self%doc, self%lay, self%anchor, self%focus)
    end function docx_kind_selection

    subroutine docx_kind_undo_group(self, mark)
        !! The edits since the undo stack held `mark` entries undone at once,
        !! as one step (the first holds the text before them all).
        type(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: mark
        if (self%n_undo > mark + 1) self%n_undo = mark + 1
    end subroutine docx_kind_undo_group

    subroutine docx_kind_headings(self, labels, levels, paras, n)
        !! The document's headings: their text, outline level (1 at the top)
        !! and paragraph.
        type(docx_kind_t), intent(in) :: self
        character(len=120), allocatable, intent(out) :: labels(:)
        integer, allocatable, intent(out) :: levels(:), paras(:)
        integer, intent(out) :: n
        integer :: k
        allocate (labels(max(1, self%doc%n_paras)), levels(max(1, self%doc%n_paras)), &
            paras(max(1, self%doc%n_paras)))
        n = 0
        do k = 1, self%doc%n_paras
            if (self%doc%paras(k)%level < 0 .or. self%doc%paras(k)%part /= 1) cycle
            n = n + 1
            labels(n) = doc_para_text(self%doc, k)
            levels(n) = self%doc%paras(k)%level + 1
            paras(n) = k
        end do
    end subroutine docx_kind_headings

    subroutine docx_kind_go_para(self, para)
        !! The caret to the start of paragraph `para`, its page into view.
        type(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: para
        type(place_t) :: at
        at = place_of(self, para, 0)
        if (at%item == 0) return
        self%anchor = at
        self%focus = at
        call sync(self)
        call page_view_go(self%pv, self%lay%items(at%item)%page)
    end subroutine docx_kind_go_para

    subroutine docx_kind_replace(self, needle, with, all, n)
        !! The selected match of `needle` replaced by `with` and the next one
        !! selected; with `all`, every match from the document's start. `n`
        !! counts the replacements.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: needle, with
        logical, intent(in) :: all
        integer, intent(out) :: n
        integer :: guard
        n = 0
        if (len(needle) == 0) return
        if (all) then
            call doc_end(self, -1, .false.)
            do guard = 1, 100000
                if (.not. self%find(needle)) exit
                call edit(self, "type", with)
                n = n + 1
            end do
            return
        end if
        if (selection_text(self%doc, self%lay, self%anchor, self%focus) == needle) then
            call edit(self, "type", with)
            n = 1
        end if
        if (self%find(needle)) continue
    end subroutine docx_kind_replace

    ! --- editing -----------------------------------------------------------------

    subroutine docx_kind_save(self, path, st)
        !! The text saved as `path`: in its own format by patching the file it
        !! was read from, in the other one (by the extension) written anew
        !! from the model and opened from there, so that later edits patch
        !! the new file.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(docx_t) :: word
        type(odt_t) :: odt
        type(ui_measurer_t) :: m
        logical :: as_odt
        if (self%book) then
            if (self%odf .and. ends_with(path, ".ods")) then
                call self%odt%save(path, st)
            else if (.not. self%odf .and. ends_with(path, ".xlsx")) then
                call xlsx_save(self%xlsx, path, st)
            else
                st = status_fail(STD_ERR_FORMAT, "A workbook is saved in its own format (.xlsx or .ods).")
            end if
            if (.not. st%ok()) return
            self%modified = .false.
            self%path = path
            return
        end if
        if (self%slides) then
            if (.not. ends_with(path, ".pptx")) then
                st = status_fail(STD_ERR_FORMAT, "A presentation is saved as .pptx.")
                return
            end if
            call self%doc%save(path, st)
            if (.not. st%ok()) return
            self%modified = .false.
            self%path = path
            return
        end if
        if (self%odp) then
            if (.not. ends_with(path, ".odp")) then
                st = status_fail(STD_ERR_FORMAT, "An Impress presentation is saved as .odp.")
                return
            end if
            call self%doc%save(path, st)
            if (.not. st%ok()) return
            self%modified = .false.
            self%path = path
            return
        end if
        as_odt = ends_with(path, ".odt")
        select type (doc => self%doc)
        type is (odt_t)
            if (as_odt) then
                call doc%save(path, st)
            else
                call docx_write(doc, path, st)
            end if
        type is (docx_t)
            if (as_odt) then
                call odt_write(doc, path, st)
            else
                call doc%save(path, st)
            end if
        class default
            call self%doc%save(path, st)
        end select
        if (.not. st%ok()) return
        self%modified = .false.
        select type (doc => self%doc)
        type is (odt_t)
            if (as_odt) return
            call docx_open_file(path, word, st)
            if (.not. st%ok()) return
            deallocate (self%doc)
            allocate (self%doc, source=word)
        type is (docx_t)
            if (.not. as_odt) return
            call odt_open_file(path, odt, st)
            if (.not. st%ok()) return
            deallocate (self%doc)
            allocate (self%doc, source=odt)
        end select
        self%path = path
        self%n_undo = 0
        self%n_redo = 0
        call layout_document(self%doc, m, self%lay)
    end subroutine docx_kind_save

    subroutine take_keys(self)
        !! This frame's keys at the caret: typing, Tab, Enter (Shift for a line
        !! break, Ctrl for a page break), Backspace and Delete (Ctrl: a word),
        !! arrows (Ctrl or Option: by word and paragraph), Home and End (Ctrl:
        !! the document's); Shift extends the selection.
        class(docx_kind_t), intent(inout) :: self
        type(key_press_t), allocatable :: presses(:)
        integer :: n, k
        logical :: shift, word_mod
        call canvas_keys(presses, n)
        if (self%shape_sel > 0) then
            call shape_keys(self, presses, n)
            return
        end if
        do k = 1, n
            associate (p => presses(k))
                shift = iand(p%mods, MOD_SHIFT) /= 0
                ! words and paragraphs: Ctrl with the arrows, Option on macOS
                word_mod = iand(p%mods, MOD_CTRL + MOD_ALT) /= 0
                select case (p%key)
                case (KEY_NONE)
                    if (iand(p%mods, MOD_CTRL + MOD_META) == 0 .and. p%code >= 32 .and. p%code /= 127) &
                        call edit(self, "type", utf8_encode(p%code))
                case (KEY_SPACE)
                    call edit(self, "type", " ")
                case (KEY_TAB)
                    if (.not. to_cell(self, merge(-1, 1, shift))) call edit(self, "type", achar(9))
                case (KEY_ENTER)
                    if (word_mod) then
                        call edit(self, "type", achar(12))
                    else if (shift) then
                        call edit(self, "type", achar(10))
                    else
                        call edit(self, "split", "")
                    end if
                case (KEY_BACKSPACE)
                    if (word_mod .and. .not. selected(self)) call word_step(self, -1, .true.)
                    call edit(self, "back", "")
                case (KEY_DELETE)
                    if (word_mod .and. .not. selected(self)) call word_step(self, 1, .true.)
                    call edit(self, "forward", "")
                case (KEY_ARROW_LEFT)
                    if (word_mod) then
                        call word_step(self, -1, shift)
                    else
                        call step(self, -1, shift)
                    end if
                case (KEY_ARROW_RIGHT)
                    if (word_mod) then
                        call word_step(self, 1, shift)
                    else
                        call step(self, 1, shift)
                    end if
                case (KEY_ARROW_UP)
                    if (word_mod) then
                        call para_step(self, -1, shift)
                    else
                        call move_caret(self, line_place(self, self%focus, -1), shift)
                    end if
                case (KEY_ARROW_DOWN)
                    if (word_mod) then
                        call para_step(self, 1, shift)
                    else
                        call move_caret(self, line_place(self, self%focus, 1), shift)
                    end if
                case (KEY_PAGE_UP, KEY_PAGE_DOWN)
                    call page_step(self, merge(1, -1, p%key == KEY_PAGE_DOWN), shift)
                case (KEY_HOME)
                    if (iand(p%mods, MOD_CTRL + MOD_META) /= 0) then
                        call doc_end(self, -1, shift)
                    else
                        call move_caret(self, line_end(self, self%focus, -1), shift)
                    end if
                case (KEY_END)
                    if (iand(p%mods, MOD_CTRL + MOD_META) /= 0) then
                        call doc_end(self, 1, shift)
                    else
                        call move_caret(self, line_end(self, self%focus, 1), shift)
                    end if
                end select
                call show_caret(self)
            end associate
        end do
    end subroutine take_keys

    subroutine docx_kind_edit(self, what, text)
        !! An edit at the caret as a key would make it (see `edit`; also
        !! "next_cell", "previous_cell" and "picture" from file `text`), for
        !! hosts and tests without a keyboard.
        type(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: what, text
        logical :: moved
        select case (what)
        case ("next_cell", "previous_cell")
            ! Tab and Shift+Tab
            moved = to_cell(self, merge(1, -1, what == "next_cell"))
        case ("picture")
            ! the picture in file `text`, as Insert picture would
            self%picker%path = text
            call insert_picture(self)
        case default
            call edit(self, what, text)
        end select
    end subroutine docx_kind_edit

    subroutine docx_kind_caret(self, para, index, extend)
        !! The caret at byte `index` of paragraph `para`; with `extend` the
        !! selection reaches there from its anchor.
        type(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: para, index
        logical, intent(in), optional :: extend
        logical :: more
        more = .false.
        if (present(extend)) more = extend
        call move_to(self, para, index, more)
    end subroutine docx_kind_caret

    subroutine docx_kind_move(self, how, extend)
        !! The caret moved as the keys move it, for hosts and tests: "word"
        !! and "word_back" (Ctrl+Right, Ctrl+Left), "paragraph" and
        !! "paragraph_back" (Ctrl+Down, Ctrl+Up), "start" and "end" of the
        !! document (Ctrl+Home, Ctrl+End).
        type(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: how
        logical, intent(in), optional :: extend
        logical :: more
        more = .false.
        if (present(extend)) more = extend
        select case (how)
        case ("word")
            call word_step(self, 1, more)
        case ("word_back")
            call word_step(self, -1, more)
        case ("paragraph")
            call para_step(self, 1, more)
        case ("paragraph_back")
            call para_step(self, -1, more)
        case ("start")
            call doc_end(self, -1, more)
        case ("end")
            call doc_end(self, 1, more)
        end select
    end subroutine docx_kind_move

    subroutine docx_kind_where(self, para, index)
        !! The caret's paragraph and byte index.
        type(docx_kind_t), intent(inout) :: self
        integer, intent(out) :: para, index
        call sync(self)
        para = self%focus_para
        index = self%focus_index
    end subroutine docx_kind_where

    subroutine move_caret(self, at, extend)
        class(docx_kind_t), intent(inout) :: self
        type(place_t), intent(in) :: at
        logical, intent(in) :: extend
        if (at%item == 0) return
        call move_to(self, edit_of_para(self, at), edit_of_index(self, at), extend)
    end subroutine move_caret

    subroutine edit(self, what, text)
        !! An edit at the caret: "type" replaces the selection by `text`, "split"
        !! breaks the paragraph there, "back" and "forward" delete the
        !! selection or the character before or after the caret (joining
        !! paragraphs at their ends). The part's text before goes on the undo
        !! stack and the caret follows the edit.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: what, text
        type(edit_place_t) :: a, b
        type(status_t) :: st
        integer :: para, index, part, para_b, index_b, k
        character(len=:), allocatable :: before, next
        logical :: joins
        call sync(self)
        if (self%focus_para == 0) return
        if (.not. allocated(self%author)) self%author = author_name()
        a = doc_place_at(self%doc, self%anchor_para, self%anchor_index)
        b = doc_place_at(self%doc, self%focus_para, self%focus_index)
        if (self%focus_para < self%anchor_para .or. (self%focus_para == self%anchor_para .and. &
            self%focus_index < self%anchor_index)) then
            a = doc_place_at(self%doc, self%focus_para, self%focus_index)
            b = doc_place_at(self%doc, self%anchor_para, self%anchor_index)
        end if
        if (a%para == 0) a = b
        part = self%doc%paras(a%para)%part
        before = part_xml(self, part)
        para = a%para
        index = doc_place_index(self%doc, a)
        if (same_place(self, a, b)) then
            ! no selection: Backspace and Delete take one character
            if (what == "back") then
                if (index > 0) then
                    a = doc_place_at(self%doc, para, prior(self, para, index))
                else if (para > 1) then
                    a = doc_place_at(self%doc, para - 1, para_length(self, para - 1))
                else
                    return
                end if
                para = a%para
                index = doc_place_index(self%doc, a)
            else if (what == "forward") then
                if (index < para_length(self, para)) then
                    b = doc_place_at(self%doc, para, following(self, para, index))
                else if (para < self%doc%n_paras) then
                    b = edit_place_t(para + 1, 0, 0)
                else
                    return
                end if
            end if
        end if
        if (.not. same_place(self, a, b)) then
            para_b = b%para
            index_b = doc_place_index(self%doc, b)
            if (self%tracking) then
                call self%doc%delete(a, b, st, author=self%author)
            else
                call self%doc%delete(a, b, st)
            end if
            if (.not. st%ok()) then
                self%message = st%message
                return
            end if
            ! tracked, the deleted text stays: what follows goes after it
            if (self%tracking .and. what /= "back") then
                para = para_b
                index = index_b
            end if
            a = doc_place_at(self%doc, para, index)
        end if
        ! a character typed where the last one left the caret, with no
        ! selection replaced and nothing undone since, joins its undo step
        joins = what == "type" .and. same_place(self, a, b) .and. len(text) > 0 .and. len(text) <= 4 .and. &
            para == self%typed_para .and. index == self%typed_index .and. self%n_undo == self%typed_undo .and. &
            self%n_redo == 0
        select case (what)
        case ("type")
            if (len(text) > 0) then
                if (self%tracking) then
                    call self%doc%insert(a, text, st, author=self%author)
                else
                    call self%doc%insert(a, text, st)
                end if
                ! the formats chosen here with nothing selected, on the text typed
                if (st%ok() .and. self%n_pending > 0 .and. para == self%pending_para .and. &
                    index == self%pending_index) then
                    do k = 1, self%n_pending
                        call self%doc%format(doc_place_at(self%doc, para, index), &
                            doc_place_at(self%doc, para, index + len(text)), run_prop(trim(self%pending_name(k))), &
                            trim(self%pending_value(k)), st)
                        if (.not. st%ok()) exit
                    end do
                    self%n_pending = 0
                end if
                index = index + len(text)
            end if
        case ("split")
            ! Enter at a paragraph's end begins one of the style's next style
            next = ""
            if (index == para_length(self, para)) then
                select type (doc => self%doc)
                type is (docx_t)
                    next = docx_next_style(doc, trim(doc%paras(para)%pp%style))
                    if (next == trim(doc%paras(para)%pp%style)) next = ""
                end select
            end if
            if (self%tracking) then
                call self%doc%split(a, st, author=self%author)
            else
                call self%doc%split(a, st)
            end if
            para = para + 1
            index = 0
            if (st%ok() .and. len(next) > 0) call self%doc%para_style(para, next, st)
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        if (.not. joins) call push_undo(self%undo, self%n_undo, part_name(self, part), before, &
            self%anchor_para, self%anchor_index)
        self%n_redo = 0
        self%modified = .true.
        call relayout(self)
        call set_caret(self, para, index)
        self%typed_para = 0
        self%typed_index = -1
        if (what == "type" .and. text /= " " .and. len(text) <= 4) then
            self%typed_para = para
            self%typed_index = index
            self%typed_undo = self%n_undo
        end if
    end subroutine edit

    subroutine undo_step(self, from, n_from, to, n_to)
        !! The newest state on `from` restored; the current one goes on `to`.
        class(docx_kind_t), intent(inout) :: self
        type(undo_t), allocatable, intent(inout) :: from(:), to(:)
        integer, intent(inout) :: n_from, n_to
        type(undo_t) :: u
        type(status_t) :: st
        integer :: part
        if (n_from == 0) return
        do
            u = from(n_from)
            n_from = n_from - 1
            do part = 1, part_count(self)
                if (part_name(self, part) == u%part) exit
            end do
            if (part <= part_count(self)) then
                call sync(self)
                call push_undo(to, n_to, u%part, part_xml(self, part), self%focus_para, self%focus_index, u%group)
                call self%doc%restore(u%part, u%text, st)
            end if
            ! the other parts of the same edit
            if (u%group == 0 .or. n_from == 0) exit
            if (from(n_from)%group /= u%group) exit
        end do
        self%modified = .true.
        call relayout(self)
        call set_caret(self, u%para, u%index)
    end subroutine undo_step

    subroutine push_undo(stack, n, part, text, para, index, group)
        type(undo_t), allocatable, intent(inout) :: stack(:)
        integer, intent(inout) :: n
        character(*), intent(in) :: part, text
        integer, intent(in) :: para, index
        integer, intent(in), optional :: group
        type(undo_t), allocatable :: grown(:)
        integer :: k
        if (.not. allocated(stack)) allocate (stack(16))
        if (n == size(stack)) then
            allocate (grown(2 * n))
            do k = 1, n
                call move_alloc(stack(k)%part, grown(k)%part)
                call move_alloc(stack(k)%text, grown(k)%text)
                grown(k)%para = stack(k)%para
                grown(k)%index = stack(k)%index
                grown(k)%group = stack(k)%group
            end do
            call move_alloc(grown, stack)
        end if
        n = n + 1
        stack(n)%part = part
        stack(n)%text = text
        stack(n)%para = para
        stack(n)%index = index
        stack(n)%group = 0
        if (present(group)) stack(n)%group = group
    end subroutine push_undo

    subroutine set_caret(self, para, index)
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: para, index
        call move_to(self, para, index, .false.)
        if (self%focus%item > 0) call page_view_go(self%pv, self%lay%items(self%focus%item)%page)
    end subroutine set_caret

    subroutine move_to(self, para, index, extend)
        !! The caret at byte `index` of paragraph `para`, the anchor too unless
        !! the selection is extended.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: para, index
        logical, intent(in) :: extend
        call sync(self)
        self%focus_para = para
        self%focus_index = index
        self%focus = place_of(self, para, index)
        if (.not. extend) then
            self%anchor_para = para
            self%anchor_index = index
            self%anchor = self%focus
        end if
        self%synced_anchor = self%anchor
        self%synced_focus = self%focus
    end subroutine move_to

    subroutine sync(self)
        !! The document places of anchor and focus after the pointer, a find
        !! or select all moved them.
        class(docx_kind_t), intent(inout) :: self
        if (.not. same(self%anchor, self%synced_anchor)) then
            self%anchor_para = edit_of_para(self, self%anchor)
            self%anchor_index = edit_of_index(self, self%anchor)
        end if
        if (.not. same(self%focus, self%synced_focus)) then
            self%focus_para = edit_of_para(self, self%focus)
            self%focus_index = edit_of_index(self, self%focus)
        end if
        self%synced_anchor = self%anchor
        self%synced_focus = self%focus
    contains
        logical function same(a, b)
            type(place_t), intent(in) :: a, b
            same = a%item == b%item .and. a%byte == b%byte
        end function same
    end subroutine sync

    type(edit_place_t) function edit_of(self, at) result(e)
        !! The document place of a layout place.
        class(docx_kind_t), intent(in) :: self
        type(place_t), intent(in) :: at
        e = edit_place_t()
        if (at%item < 1 .or. at%item > self%lay%n_items) return
        associate (it => self%lay%items(at%item))
            if (it%run == 0) then
                e = edit_place_t(it%para, 0, 0)
            else
                e = edit_place_t(it%para, it%run, it%offset + at%byte)
            end if
        end associate
    end function edit_of

    integer function edit_of_para(self, at) result(k)
        class(docx_kind_t), intent(in) :: self
        type(place_t), intent(in) :: at
        type(edit_place_t) :: e
        e = edit_of(self, at)
        k = e%para
    end function edit_of_para

    integer function edit_of_index(self, at) result(k)
        class(docx_kind_t), intent(in) :: self
        type(place_t), intent(in) :: at
        k = doc_place_index(self%doc, edit_of(self, at))
    end function edit_of_index

    logical function same_place(self, a, b)
        class(docx_kind_t), intent(in) :: self
        type(edit_place_t), intent(in) :: a, b
        same_place = a%para == b%para .and. doc_place_index(self%doc, a) == doc_place_index(self%doc, b)
    end function same_place

    type(place_t) function place_of(self, para, index) result(at)
        !! The layout place of byte `index` of a paragraph's text: the first
        !! item that holds it, else the end of the last item before it.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para, index
        integer :: i, lo
        at = place_t()
        do i = 1, self%lay%n_items
            if (.not. holds_caret(self%lay, i)) cycle
            if (self%lay%items(i)%para /= para) cycle
            if (self%lay%items(i)%run == 0) then
                lo = 0
            else
                lo = doc_place_index(self%doc, edit_place_t(para, self%lay%items(i)%run, &
                    self%lay%items(i)%offset))
            end if
            if (lo > index .and. at%item > 0) return
            at = place_t(i, max(0, min(index - lo, len(self%lay%items(i)%text))))
            if (index - lo <= len(self%lay%items(i)%text)) return
        end do
    end function place_of

    function para_flat(self, para) result(s)
        !! A paragraph's text as its places count it (doc_para_text): one
        !! byte for each tab or break, none for pictures, shapes, equations
        !! and deleted text.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para
        character(len=:), allocatable :: s
        s = doc_para_text(self%doc, para)
    end function para_flat

    integer function para_length(self, para) result(n)
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para
        n = len(para_flat(self, para))
    end function para_length

    integer function prior(self, para, index) result(k)
        !! The character boundary before `index` in a paragraph.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para, index
        character(len=:), allocatable :: s
        s = para_flat(self, para)
        k = max(0, index - 1)
        do while (k > 0)
            if (iand(iachar(s(k + 1:k + 1)), 192) /= 128) exit
            k = k - 1
        end do
    end function prior

    integer function following(self, para, index) result(k)
        !! The character boundary after `index` in a paragraph.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para, index
        character(len=:), allocatable :: s
        s = para_flat(self, para)
        k = min(len(s), index + 1)
        do while (k < len(s))
            if (iand(iachar(s(k + 1:k + 1)), 192) /= 128) exit
            k = k + 1
        end do
    end function following

    subroutine step(self, dir, extend)
        !! The caret one character back (dir -1) or on (+1), across paragraphs.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        logical, intent(in) :: extend
        integer :: para, index
        call sync(self)
        para = self%focus_para
        index = self%focus_index
        if (para == 0) return
        if (dir < 0) then
            if (index > 0) then
                index = prior(self, para, index)
            else if (para > 1) then
                para = para - 1
                index = para_length(self, para)
            end if
        else
            if (index < para_length(self, para)) then
                index = following(self, para, index)
            else if (para < self%doc%n_paras) then
                para = para + 1
                index = 0
            end if
        end if
        call move_to(self, para, index, extend)
    end subroutine step

    type(place_t) function line_place(self, at, dir) result(to)
        !! The place on the line above (dir -1) or below (+1) at the same x.
        class(docx_kind_t), intent(inout) :: self
        type(place_t), intent(in) :: at
        integer, intent(in) :: dir
        real :: x, y
        to = at
        if (at%item == 0) return
        associate (it => self%lay%items(at%item))
            x = it%x + caret_dx(self, at)
            y = it%y - 0.35 * it%size + real(dir) * 1.2 * it%size
            to = hit_place(self%lay, self%m, it%page, x, y)
        end associate
        if (to%item == 0) to = at
    end function line_place

    subroutine page_step(self, dir, shift)
        !! Page Down (dir 1) or Page Up (-1): the caret at the same place on
        !! the next or previous page (a deck's slide), else at that page's
        !! first text, and the view at that page.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        logical, intent(in) :: shift
        type(place_t) :: to
        integer :: page, target, i
        real :: x, y
        page = self%pv%page
        x = 0.0
        y = 0.0
        if (self%focus%item > 0) then
            associate (it => self%lay%items(self%focus%item))
                page = it%page
                x = it%x + caret_dx(self, self%focus)
                y = it%y - 0.35 * it%size
            end associate
        end if
        target = max(1, min(size(self%lay%pages), page + dir))
        call page_view_go(self%pv, target)
        if (target == page .or. self%focus%item == 0) return
        to = hit_place(self%lay, self%m, target, x, y)
        if (to%item == 0) then
            do i = 1, self%lay%n_items
                if (self%lay%items(i)%page == target .and. holds_caret(self%lay, i)) then
                    to = place_t(i, 0)
                    exit
                end if
            end do
        end if
        if (to%item > 0) call move_caret(self, to, shift)
    end subroutine page_step

    type(place_t) function line_end(self, at, dir) result(to)
        !! The start (dir -1) or end (+1) of the line of a place.
        class(docx_kind_t), intent(in) :: self
        type(place_t), intent(in) :: at
        integer, intent(in) :: dir
        integer :: i
        to = at
        if (at%item == 0) return
        associate (it => self%lay%items(at%item))
            do i = 1, self%lay%n_items
                if (.not. holds_caret(self%lay, i)) cycle
                if (self%lay%items(i)%page /= it%page .or. abs(self%lay%items(i)%y - it%y) > 0.5) cycle
                if (dir < 0 .and. self%lay%items(i)%x < self%lay%items(to%item)%x) to = place_t(i, 0)
                if (dir > 0 .and. self%lay%items(i)%x >= self%lay%items(to%item)%x) &
                    to = place_t(i, len(self%lay%items(i)%text))
            end do
        end associate
        if (dir < 0) to%byte = 0
        if (dir > 0) to%byte = len(self%lay%items(to%item)%text)
    end function line_end

    real function docx_kind_caret_x(self) result(x)
        !! The caret's horizontal position on its page in points, or -1 when there is none.
        type(docx_kind_t), intent(inout) :: self
        x = -1.0
        if (self%focus%item < 1 .or. self%focus%item > self%lay%n_items) return
        associate (it => self%lay%items(self%focus%item))
            x = it%x + caret_dx(self, self%focus)
        end associate
    end function docx_kind_caret_x

    real function caret_dx(self, at) result(dx)
        !! The caret's distance from the start of its item, including spaces
        !! before or after the item when `focus_index` stands in them.
        class(docx_kind_t), intent(inout) :: self
        type(place_t), intent(in) :: at
        integer :: base, lo, hi, k
        character(len=:), allocatable :: flat, span
        logical :: all_spaces
        dx = 0.0
        if (at%item < 1 .or. at%item > self%lay%n_items) return
        associate (it => self%lay%items(at%item))
            if (at%byte > 0) &
                dx = self%m%advance(trim(it%family), it%bold, it%italic, it%size, &
                    it%text(1:min(at%byte, len(it%text))), it%kern) &
                        * it%scale / self%m%stretch(trim(it%family), it%bold)
            if (at%item == self%focus%item .and. at%byte == self%focus%byte .and. &
                self%focus_para == it%para .and. self%focus_para > 0) then
                base = edit_of_index(self, at)
                if (self%focus_index /= base) then
                    flat = para_flat(self, self%focus_para)
                    lo = min(base, self%focus_index) + 1
                    hi = max(base, self%focus_index)
                    if (lo >= 1 .and. hi <= len(flat)) then
                        span = flat(lo:hi)
                        all_spaces = .true.
                        do k = 1, len(span)
                            if (span(k:k) /= " ") then
                                all_spaces = .false.
                                exit
                            end if
                        end do
                        if (all_spaces) then
                            if (self%focus_index > base) then
                                dx = dx + self%m%advance(trim(it%family), it%bold, it%italic, it%size, span) &
                                    * it%scale / self%m%stretch(trim(it%family), it%bold)
                            else
                                dx = dx - self%m%advance(trim(it%family), it%bold, it%italic, it%size, span) &
                                    * it%scale / self%m%stretch(trim(it%family), it%bold)
                            end if
                        end if
                    end if
                end if
            end if
        end associate
    end function caret_dx

    subroutine docx_kind_spell(self, page)
        !! The words of `page` that their language's dictionary does not know
        !! marked in `wrong`; words split over runs are checked whole.
        type(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: page
        integer :: j, i, a, q
        logical :: dot
        character(len=:), allocatable :: word, lang
        if (.not. allocated(self%wrong)) then
            allocate (self%wrong(self%lay%n_items), self%spelled(size(self%lay%pages)))
            self%wrong = .false.
            self%spelled = .false.
        end if
        if (page < 1 .or. page > size(self%spelled)) return
        if (.not. self%spelled(page)) then
            self%spelled(page) = .true.
            j = self%start(page)
            do while (j < self%start(page + 1))
                i = self%order(j)
                ! the items that make one word: each starts where the one before ends
                q = j
                do while (q + 1 < self%start(page + 1))
                    ! a word hyphenated at the line's end goes on after the hyphen
                    if (q + 2 < self%start(page + 1)) then
                        if (hyphen_break(self%order(q), self%order(q + 1), self%order(q + 2))) then
                            q = q + 2
                            cycle
                        end if
                    end if
                    if (.not. glued(self%order(q), self%order(q + 1))) exit
                    q = q + 1
                end do
                if (checkable(i)) then
                    word = ""
                    do a = j, q
                        if (self%lay%items(self%order(a))%run > 0) word = word // self%lay%items(self%order(a))%text
                    end do
                    lang = trim(self%doc%runs(self%lay%items(i)%run)%rp%lang)
                    dot = len(word) > 1
                    if (dot) dot = word(len(word):len(word)) == "."
                    call trim_word(word)
                    if (len(word) > 1 .and. scan(word, "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz" // &
                        achar(195)) > 0) then
                        ! abbreviations keep their full stop: "Dr.", "z.B."
                        if (.not. spell_ok(lang, word)) then
                            if (.not. dot) then
                                self%wrong(self%order(j:q)) = .true.
                            else if (.not. spell_ok(lang, word // ".")) then
                                self%wrong(self%order(j:q)) = .true.
                            end if
                        end if
                    end if
                end if
                j = q + 1
            end do
        end if
    contains
        logical function checkable(k)
            integer, intent(in) :: k
            checkable = .false.
            if (self%lay%items(k)%kind /= ITEM_TEXT .or. self%lay%items(k)%run < 1) return
            if (self%lay%items(k)%run > self%doc%n_runs) return
            checkable = len(self%lay%items(k)%text) > 0
        end function checkable

        logical function hyphen_break(k, h, l)
            !! Item h is the hyphen layout put after item k at a line's end,
            !! and item l starts the next line in the same paragraph.
            integer, intent(in) :: k, h, l
            associate (u => self%lay%items(k), m => self%lay%items(h), v => self%lay%items(l))
                hyphen_break = m%run == 0 .and. m%text == "-" .and. u%run > 0 .and. v%run > 0 .and. &
                    m%para == u%para .and. v%para == u%para .and. abs(u%x + u%w - m%x) < 0.05 .and. &
                    v%y > u%y + 0.01
            end associate
        end function hyphen_break

        logical function glued(k, l)
            integer, intent(in) :: k, l
            associate (u => self%lay%items(k), v => self%lay%items(l))
                glued = u%kind == ITEM_TEXT .and. v%kind == ITEM_TEXT .and. v%run > 0 .and. u%run > 0 .and. &
                    u%para == v%para .and. abs(u%y - v%y) < 0.01 .and. abs(u%x + u%w - v%x) < 0.05
            end associate
        end function glued

        subroutine trim_word(w)
            !! Without punctuation before and after the letters (also quotes,
            !! dashes and guillemets), with typographic apostrophes as '.
            character(len=:), allocatable, intent(inout) :: w
            integer :: lo, hi, k
            lo = 1
            hi = len(w)
            do while (lo <= hi)
                k = mark_len(w, lo)
                if (k > 0) then
                    lo = lo + k
                else if (letter(w(lo:lo))) then
                    exit
                else
                    lo = lo + 1
                end if
            end do
            do while (hi >= lo)
                if (hi - 2 >= lo) then
                    if (mark_len(w, hi - 2) == 3) then
                        hi = hi - 3
                        cycle
                    end if
                end if
                if (hi - 1 >= lo) then
                    if (mark_len(w, hi - 1) == 2) then
                        hi = hi - 2
                        cycle
                    end if
                end if
                if (letter(w(hi:hi))) exit
                hi = hi - 1
            end do
            w = w(lo:hi)
            k = index(w, achar(226) // achar(128) // achar(153))
            do while (k > 0)
                w = w(1:k - 1) // "'" // w(k + 3:)
                k = index(w, achar(226) // achar(128) // achar(153))
            end do
        end subroutine trim_word

        integer function mark_len(w, at) result(k)
            !! Bytes of a typographic mark at `at` (U+2000 to U+206F, «, », no-break space).
            character(*), intent(in) :: w
            integer, intent(in) :: at
            k = 0
            if (at + 2 <= len(w)) then
                if (iachar(w(at:at)) == 226 .and. iachar(w(at + 1:at + 1)) == 128) k = 3
                if (iachar(w(at:at)) == 226 .and. iachar(w(at + 1:at + 1)) == 129) k = 3
            end if
            if (k == 0 .and. at + 1 <= len(w)) then
                if (iachar(w(at:at)) == 194 .and. (iachar(w(at + 1:at + 1)) == 160 .or. &
                    iachar(w(at + 1:at + 1)) == 171 .or. iachar(w(at + 1:at + 1)) == 187)) k = 2
            end if
        end function mark_len

        logical function letter(c)
            character, intent(in) :: c
            letter = (c >= "a" .and. c <= "z") .or. (c >= "A" .and. c <= "Z") .or. iachar(c) >= 128
        end function letter
    end subroutine docx_kind_spell

    subroutine mark_spelling(self, page, x0, y0)
        !! A red wave under each word of the page that its language's
        !! dictionary does not know.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: page
        real, intent(in) :: x0, y0
        integer :: j, i, b
        real :: x, x1, y
        select type (self)
        type is (docx_kind_t)
            call docx_kind_spell(self, page)
        end select
        if (.not. allocated(self%wrong)) return
        do j = self%start(page), self%start(page + 1) - 1
            i = self%order(j)
            if (.not. self%wrong(i)) cycle
            associate (it => self%lay%items(i))
                x = x0 + it%x
                x1 = x + it%w
                y = y0 + it%y + 0.15 * it%size
                b = 0
                do while (x < x1)
                    call canvas_rect(x, y + merge(0.0, 0.8, mod(b, 2) == 0), min(1.2, x1 - x), 0.6, &
                        ui_rgba(220, 30, 30))
                    x = x + 1.2
                    b = b + 1
                end do
            end associate
        end do
    end subroutine mark_spelling

    subroutine draw_caret(self, page, x0, y0)
        !! The caret as a thin bar where nothing is selected.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: page
        real, intent(in) :: x0, y0
        real :: cx
        if (self%focus%item == 0) return
        ! the caret shows where the keys go: not in pages without the focus
        if (.not. self%pv%events%focused) return
        if (self%focus%item /= self%anchor%item .or. self%focus%byte /= self%anchor%byte) return
        if (self%focus_para /= self%anchor_para .or. self%focus_index /= self%anchor_index) return
        associate (it => self%lay%items(self%focus%item))
            if (it%page /= page) return
            cx = min(max(it%x + caret_dx(self, self%focus), 0.0), self%lay%pages(page)%w - 2.0)
            call canvas_rect(x0 + cx, y0 + it%y - 0.95 * it%size, &
                max(0.6, 1.0 / self%pv%zoom), 1.2 * it%size, ui_rgba(0, 0, 0))
        end associate
    end subroutine draw_caret

    type(rprops_t) function start_rp(self) result(rp)
        !! The properties of the run where the selection starts.
        class(docx_kind_t), intent(in) :: self
        type(edit_place_t) :: a
        integer :: k
        rp = rprops_t()
        if (.not. allocated(self%doc)) return
        if (self%focus_para == 0) return
        if (self%anchor_para < self%focus_para .or. (self%anchor_para == self%focus_para .and. &
            self%anchor_index <= self%focus_index)) then
            a = doc_place_at(self%doc, self%anchor_para, self%anchor_index + 1)
        else
            a = doc_place_at(self%doc, self%focus_para, self%focus_index + 1)
        end if
        if (a%run > 0) rp = self%doc%runs(a%run)%rp
        ! formats waiting at the caret for the text typed there
        if (self%n_pending > 0 .and. self%focus_para == self%pending_para .and. &
            self%focus_index == self%pending_index .and. self%anchor_para == self%focus_para .and. &
            self%anchor_index == self%focus_index) then
            do k = 1, self%n_pending
                select case (trim(self%pending_name(k)))
                case ("bold"); rp%bold = merge(1, 0, self%pending_value(k) == "on")
                case ("italic"); rp%italic = merge(1, 0, self%pending_value(k) == "on")
                case ("underline"); rp%underline = merge(1, 0, self%pending_value(k) == "on")
                case ("strike"); rp%strike = merge(1, 0, self%pending_value(k) == "on")
                end select
            end do
        end if
    end function start_rp

    subroutine format(self, name, value)
        !! Run property `name` (bold, italic, underline, strike, size,
        !! color, highlight, font) set to `value` (on, off, points, RRGGBB,
        !! a family) on the selection; with "style" the paragraph style
        !! shown as `value`, with "align" the alignment, with "indent" the
        !! left indent moved by `value` points, with "list" and "table" a
        !! list or table, on the paragraphs of the selection; one undo step.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: name, value
        type(status_t) :: st
        integer :: pa, pb, ia, ib, k, part
        character(len=:), allocatable :: before
        call sync(self)
        if (self%focus_para == 0) return
        pa = self%anchor_para
        ia = self%anchor_index
        pb = self%focus_para
        ib = self%focus_index
        if (pb < pa .or. (pb == pa .and. ib < ia)) then
            pa = self%focus_para
            ia = self%focus_index
            pb = self%anchor_para
            ib = self%anchor_index
        end if
        ! a run format with nothing selected waits for the text typed here
        if (pa == pb .and. ia == ib .and. any(name == [character(len=9) :: "bold", "italic", "underline", &
            "strike", "size", "color", "highlight", "font"])) then
            if (self%pending_para /= pb .or. self%pending_index /= ib) self%n_pending = 0
            self%pending_para = pb
            self%pending_index = ib
            k = findloc(self%pending_name(1:self%n_pending), name, 1)
            if (k == 0 .and. self%n_pending < size(self%pending_name)) then
                self%n_pending = self%n_pending + 1
                k = self%n_pending
            end if
            if (k > 0) then
                self%pending_name(k) = name
                self%pending_value(k) = value
            end if
            return
        end if
        part = self%doc%paras(pa)%part
        before = part_xml(self, part)
        select case (name)
        case ("style")
            do k = pa, pb
                if (self%doc%paras(k)%part == part) call self%doc%para_style(k, value, st)
                if (.not. st%ok()) exit
            end do
        case ("indent")
            ! the left indent of each paragraph moved by `value` points, not
            ! below 0, its first line or hanging indent kept
            do k = pa, pb
                if (self%doc%paras(k)%part /= part) cycle
                call self%doc%para_prop(k, P_INDENT_LEFT, points(max(0.0, &
                    real(max(0, self%doc%paras(k)%pp%ind_left)) / 20 + real_of(value))), st)
                if (.not. st%ok()) exit
            end do
        case ("align")
            do k = pa, pb
                if (self%doc%paras(k)%part == part) call self%doc%para_prop(k, P_ALIGN, value, st)
                if (.not. st%ok()) exit
            end do
        case ("list")
            call self%doc%list(pa, pb, trim(value), st)
        case ("table")
            call self%doc%insert_table(pb, 3, 3, st)
        case default
            call self%doc%format(doc_place_at(self%doc, pa, ia), doc_place_at(self%doc, pb, ib), &
                run_prop(name), trim(value), st)
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        if (part_xml(self, part) == before) return
        call push_undo(self%undo, self%n_undo, part_name(self, part), before, self%anchor_para, &
            self%anchor_index)
        self%n_redo = 0
        self%modified = .true.
        ia = self%anchor_index
        ib = self%focus_index
        pa = self%anchor_para
        pb = self%focus_para
        call relayout(self)
        if (name == "table") then
            ! typing goes on in the new table's first cell, the paragraph after pb
            call move_to(self, pb + 1, 0, .false.)
            return
        end if
        call move_to(self, pa, ia, .false.)
        call move_to(self, pb, ib, .true.)
    end subroutine format

    subroutine page_setup(self, id)
        !! The pages of a Word document turned, sized or given margins as the
        !! Layout menu's `id` says, as one undo step: the size of the last
        !! section's pages kept when turning, the orientation when sizing.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        type(status_t) :: st
        integer, allocatable :: body(:)
        real :: w, h, m(4)
        integer :: n, part
        character(len=:), allocatable :: before
        if (.not. allocated(self%doc)) return
        body = doc_body_paras(self%doc)
        if (size(body) == 0) return
        n = size(self%doc%sections)
        w = 612.0
        h = 792.0
        if (n > 0) then
            w = self%doc%sections(n)%page_w / 20.0
            h = self%doc%sections(n)%page_h / 20.0
        end if
        m = -1.0
        select case (id)
        case ("layout.portrait")
            call sized(min(w, h), max(w, h))
        case ("layout.landscape")
            call sized(max(w, h), min(w, h))
        case ("layout.a4")
            call sized(595.3, 841.9)
        case ("layout.letter")
            call sized(612.0, 792.0)
        case ("layout.margins_normal")
            w = -1.0
            h = -1.0
            m = 72.0
        case ("layout.margins_narrow")
            w = -1.0
            h = -1.0
            m = 36.0
        case ("layout.margins_wide")
            w = -1.0
            h = -1.0
            m = [72.0, 144.0, 72.0, 144.0]
        end select
        part = self%doc%paras(body(1))%part
        before = part_xml(self, part)
        call self%doc%page_setup(w, h, m, st)
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        if (part_xml(self, part) == before) return
        call push_undo(self%undo, self%n_undo, part_name(self, part), before, self%focus_para, self%focus_index)
        self%n_redo = 0
        self%modified = .true.
        call relayout_kept(self)
    contains
        subroutine sized(across, down)
            !! A portrait size `across` by `down`, turned for sizes when the
            !! pages are wider than high now.
            real, intent(in) :: across, down
            if (id == "layout.a4" .or. id == "layout.letter") then
                if (w > h) then
                    w = down
                    h = across
                    return
                end if
            end if
            w = across
            h = down
        end subroutine sized
    end subroutine page_setup

    subroutine review(self, accept, all)
        !! Tracked changes accepted or rejected in the paragraphs of the
        !! selection or everywhere, as one undo step.
        class(docx_kind_t), intent(inout) :: self
        logical, intent(in) :: accept, all
        type(status_t) :: st
        type(undo_t), allocatable :: old(:)
        integer :: pa, pb, k
        call sync(self)
        pa = min(self%anchor_para, self%focus_para)
        pb = max(self%anchor_para, self%focus_para)
        if (.not. all .and. pa == 0) return
        call docx_kind_begin(self, old)
        if (all) then
            call self%doc%review(accept, 0, 0, st)
        else
            call self%doc%review(accept, pa, pb, st)
        end if
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call docx_kind_commit(self, old)
    end subroutine review

    subroutine docx_kind_begin(self, old)
        !! The parts' text before edits made through the document's
        !! interface; docx_kind_commit makes them undoable.
        class(docx_kind_t), intent(inout) :: self
        type(undo_t), allocatable, intent(out) :: old(:)
        integer :: k
        allocate (old(part_count(self)))
        do k = 1, size(old)
            old(k)%part = part_name(self, k)
            old(k)%text = part_xml(self, k)
        end do
    end subroutine docx_kind_begin

    subroutine docx_kind_commit(self, old)
        !! The edits since docx_kind_begin as undo entries, one per changed
        !! part, which undo restores in turn; the pages laid out again.
        class(docx_kind_t), intent(inout) :: self
        type(undo_t), intent(in) :: old(:)
        integer :: k, group
        logical :: changed
        changed = .false.
        group = 0
        if (self%n_undo > 0) group = self%undo(self%n_undo)%group
        group = group + 1
        do k = 1, size(old)
            if (k > part_count(self)) exit
            if (old(k)%text == part_xml(self, k)) cycle
            call push_undo(self%undo, self%n_undo, old(k)%part, old(k)%text, self%focus_para, self%focus_index, group)
            changed = .true.
        end do
        if (.not. changed) return
        self%n_redo = 0
        self%modified = .true.
        call relayout_kept(self)
    end subroutine docx_kind_commit

    subroutine relayout_kept(self)
        !! The pages again with the caret kept where it was in the document.
        class(docx_kind_t), intent(inout) :: self
        integer :: para, index
        if (self%slides) then
            call relayout(self)
            return
        end if
        call sync(self)
        para = min(self%focus_para, self%doc%n_paras)
        index = self%focus_index
        call relayout(self)
        if (para > 0) call move_to(self, para, min(index, para_length(self, para)), .false.)
    end subroutine relayout_kept

    function author_name() result(s)
        !! The author of tracked changes: FORTOFFICE_AUTHOR, else the login name.
        character(len=:), allocatable :: s
        character(len=128) :: v
        integer :: n
        call get_environment_variable("FORTOFFICE_AUTHOR", v, n)
        if (n == 0) call get_environment_variable("USER", v, n)
        if (n == 0) call get_environment_variable("USERNAME", v, n)
        s = trim(v)
        if (n == 0) s = "fortoffice"
    end function author_name

    logical function selected(self)
        class(docx_kind_t), intent(in) :: self
        selected = self%anchor%item /= self%focus%item .or. self%anchor%byte /= self%focus%byte
    end function selected

    subroutine word_step(self, dir, extend)
        !! The caret to the start of the word before (dir -1) or of the next
        !! word (+1), past the paragraph's end to the next paragraph.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        logical, intent(in) :: extend
        character(len=:), allocatable :: s
        integer :: para, i
        call sync(self)
        para = self%focus_para
        i = self%focus_index
        if (para == 0) return
        s = para_flat(self, para)
        if (dir > 0) then
            if (i >= len(s)) then
                if (para < self%doc%n_paras) call move_to(self, para + 1, 0, extend)
                return
            end if
            do while (i < len(s))
                if (is_space(s(i + 1:i + 1))) exit
                i = i + 1
            end do
            do while (i < len(s))
                if (.not. is_space(s(i + 1:i + 1))) exit
                i = i + 1
            end do
        else
            if (i <= 0) then
                if (para > 1) call move_to(self, para - 1, para_length(self, para - 1), extend)
                return
            end if
            do while (i > 0)
                if (.not. is_space(s(i:i))) exit
                i = i - 1
            end do
            do while (i > 0)
                if (is_space(s(i:i))) exit
                i = i - 1
            end do
        end if
        call move_to(self, para, i, extend)
    contains
        logical function is_space(c)
            character, intent(in) :: c
            is_space = c == " " .or. c == achar(9) .or. c == achar(10)
        end function is_space
    end subroutine word_step

    subroutine para_step(self, dir, extend)
        !! The caret to the start of its paragraph or the one before (dir -1),
        !! or to the start of the next paragraph (+1).
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        logical, intent(in) :: extend
        integer :: para
        call sync(self)
        para = self%focus_para
        if (para == 0) return
        if (dir < 0) then
            if (self%focus_index == 0 .and. para > 1) para = prev_shown(self, para)
        else if (para < self%doc%n_paras) then
            para = next_shown(self, para)
        end if
        call move_to(self, para, 0, extend)
    end subroutine para_step

    integer function next_shown(self, para) result(k)
        !! The next paragraph of the same part, else `para`.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para
        do k = para + 1, self%doc%n_paras
            if (self%doc%paras(k)%part == self%doc%paras(para)%part) return
        end do
        k = para
    end function next_shown

    integer function prev_shown(self, para) result(k)
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para
        do k = para - 1, 1, -1
            if (self%doc%paras(k)%part == self%doc%paras(para)%part) return
        end do
        k = para
    end function prev_shown

    subroutine doc_end(self, dir, extend)
        !! The caret to the start (dir -1) or end (+1) of the main text.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        logical, intent(in) :: extend
        integer, allocatable :: body(:)
        integer :: k
        body = doc_body_paras(self%doc)
        if (size(body) == 0) return
        if (dir < 0) then
            call move_to(self, body(1), 0, extend)
        else
            k = body(size(body))
            call move_to(self, k, para_length(self, k), extend)
        end if
    end subroutine doc_end

    subroutine show_caret(self)
        !! The caret's page in view when the caret left the pages shown.
        class(docx_kind_t), intent(inout) :: self
        integer :: p
        if (self%focus%item == 0) return
        p = self%lay%items(self%focus%item)%page
        if (p < self%pv%first .or. p > self%pv%last) call page_view_go(self%pv, p)
    end subroutine show_caret

    integer function list_kind(self) result(k)
        !! The caret's paragraph in a bulleted list (1), a numbered one (2)
        !! or none (0), by its label.
        class(docx_kind_t), intent(in) :: self
        k = 0
        if (.not. allocated(self%doc)) return
        if (self%focus_para < 1 .or. self%focus_para > self%doc%n_paras) return
        associate (lb => self%doc%paras(self%focus_para)%label)
            if (len(lb) == 0) return
            k = 1
            if (scan(lb, "0123456789") > 0) k = 2
            if (len(lb) >= 2) then
                if (lb(len(lb):len(lb)) == "." .or. lb(len(lb):len(lb)) == ")") k = 2
            end if
        end associate
    end function list_kind

    integer function para_align(self) result(a)
        !! The alignment of the caret's paragraph (0 left, ALIGN_*).
        class(docx_kind_t), intent(in) :: self
        a = 0
        if (.not. allocated(self%doc)) return
        if (self%focus_para < 1 .or. self%focus_para > self%doc%n_paras) return
        a = self%doc%paras(self%focus_para)%pp%align
        if (a == UNSET) a = 0
    end function para_align

    integer function run_prop(name) result(prop)
        !! The run property a format command names.
        character(*), intent(in) :: name
        select case (name)
        case ("bold"); prop = PROP_BOLD
        case ("italic"); prop = PROP_ITALIC
        case ("underline"); prop = PROP_UNDERLINE
        case ("strike"); prop = PROP_STRIKE
        case ("size"); prop = PROP_SIZE
        case ("color"); prop = PROP_COLOR
        case ("highlight"); prop = PROP_HIGHLIGHT
        case default; prop = PROP_FONT
        end select
    end function run_prop

    function points(v) result(s)
        !! A length in points as text: 36, 10.5.
        real, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=24) :: buf
        write (buf, '(f0.2)') v
        s = trim(buf)
        if (s(1:1) == ".") s = "0" // s
    end function points

    real function real_of(s)
        character(*), intent(in) :: s
        integer :: ios
        read (s, *, iostat=ios) real_of
        if (ios /= 0) real_of = 0
    end function real_of

    function part_xml(self, part) result(text)
        !! The current text of one of the document's parts, for undo.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: part
        character(len=:), allocatable :: text, name
        call self%doc%part_text(part, name, text)
    end function part_xml

    function part_name(self, part) result(name)
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: part
        character(len=:), allocatable :: text, name
        call self%doc%part_text(part, name, text)
    end function part_name

    integer function part_count(self) result(n)
        class(docx_kind_t), intent(in) :: self
        n = self%doc%part_count()
    end function part_count


    integer function next_size(sz, dir) result(v)
        !! Word's next font size up (dir 1) or down (-1), in half points.
        integer, intent(in) :: sz, dir
        integer, parameter :: STEPS(16) = [16, 18, 20, 22, 24, 28, 32, 36, 40, 44, 48, 52, 56, 72, 96, 144]
        integer :: cur, k
        cur = 22
        if (sz /= UNSET .and. sz > 0) cur = sz
        v = cur
        if (dir > 0) then
            do k = 1, size(STEPS)
                if (STEPS(k) > cur) then
                    v = STEPS(k)
                    return
                end if
            end do
            v = cur + 24
        else
            do k = size(STEPS), 1, -1
                if (STEPS(k) < cur) then
                    v = STEPS(k)
                    return
                end if
            end do
            v = max(2, cur - 2)
        end if
    end function next_size

    integer function word_count(d) result(n)
        !! Words of the main text, its tables included, as Word counts them:
        !! stretches without spaces.
        class(document_t), intent(in) :: d
        integer, allocatable :: body(:)
        character(len=:), allocatable :: t
        integer :: k, i, main
        logical :: inside
        n = 0
        body = doc_body_paras(d)
        if (size(body) == 0) return
        main = d%paras(body(1))%part
        do k = 1, d%n_paras
            if (d%paras(k)%part /= main) cycle
            t = doc_para_text(d, k)
            inside = .false.
            do i = 1, len(t)
                if (t(i:i) == " " .or. t(i:i) == achar(9) .or. t(i:i) == achar(10)) then
                    inside = .false.
                else if (.not. inside) then
                    inside = .true.
                    n = n + 1
                end if
            end do
        end do
    end function word_count

    subroutine locale_separators()
        !! Numbers in workbooks with the separators of the user's locale
        !! (LC_ALL, LC_NUMERIC, LANG), as Excel takes them from Windows'.
        character(len=64) :: v
        integer :: k
        character(*), parameter :: NBSP = achar(194) // achar(160)
        v = ""
        do k = 1, 3
            call get_environment_variable(trim(merge("LC_ALL    ", "LC_NUMERIC", k == 1)), v)
            if (k == 3) call get_environment_variable("LANG", v)
            if (len_trim(v) > 0 .and. v /= "C" .and. v /= "POSIX") exit
        end do
        select case (v(1:min(5, len_trim(v))))
        case ("de_AT", "fr_FR", "fr_BE", "cs_CZ", "pl_PL", "sv_SE", "nb_NO", "fi_FI", "ru_RU")
            call excel_locale(",", NBSP)
        case ("de_CH")
            call excel_locale(".", "'")
        case ("de_DE", "de_LU", "it_IT", "es_ES", "nl_NL", "pt_BR", "da_DK", "nl_BE")
            call excel_locale(",", ".")
        case default
            call excel_locale(".", ",")
        end select
    end subroutine locale_separators

    logical function ends_with(s, tail)
        !! s ends with `tail`, letters in any case.
        character(*), intent(in) :: s, tail
        integer :: j, a, b
        ends_with = .false.
        if (len(s) < len(tail)) return
        do j = 1, len(tail)
            a = iachar(s(len(s) - len(tail) + j:len(s) - len(tail) + j))
            b = iachar(tail(j:j))
            if (a >= 65 .and. a <= 90) a = a + 32
            if (a /= b) return
        end do
        ends_with = .true.
    end function ends_with

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

    logical function in_table(self)
        class(docx_kind_t), intent(in) :: self
        in_table = .false.
        if (.not. allocated(self%doc)) return
        if (self%focus_para < 1 .or. self%focus_para > self%doc%n_paras) return
        in_table = doc_next_cell(self%doc, self%focus_para, 1) > 0 .or. &
            doc_next_cell(self%doc, self%focus_para, -1) > 0
    end function in_table

    logical function to_cell(self, dir) result(moved)
        !! Tab in a table: the next (dir 1) or previous (-1) cell's text
        !! selected; Tab in the last cell adds a row, as in Word.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        integer :: k
        moved = .false.
        call sync(self)
        if (.not. in_table(self)) return
        moved = .true.
        k = doc_next_cell(self%doc, self%focus_para, dir)
        if (k == 0 .and. dir > 0) then
            call table_edit(self, "table.insert_row_below")
            k = doc_next_cell(self%doc, self%focus_para, dir)
        end if
        ! the cell's text selected, so that typing replaces it (Word and
        ! PowerPoint)
        if (k > 0) then
            call set_caret(self, k, 0)
            call move_to(self, k, para_length(self, k), .true.)
        end if
    end function to_cell

    subroutine table_edit(self, id)
        !! A row inserted above or below the caret's row, or that row deleted,
        !! as one undo step.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        type(status_t) :: st
        integer :: para, index, part, prev
        character(len=:), allocatable :: before
        call sync(self)
        para = self%focus_para
        index = self%focus_index
        if (para == 0) return
        part = self%doc%paras(para)%part
        before = part_xml(self, part)
        ! after a deleted row the caret goes to the cell before it
        prev = doc_next_cell(self%doc, para, -1)
        select case (id)
        case ("table.insert_row_above")
            call self%doc%insert_row(para, .false., st)
        case ("table.insert_row_below")
            call self%doc%insert_row(para, .true., st)
        case ("table.delete_row")
            call self%doc%delete_row(para, st)
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, part_name(self, part), before, para, index)
        self%n_redo = 0
        self%modified = .true.
        ! a row above moves the caret's paragraph down by the new row's
        if (id == "table.insert_row_above") para = para + count_new(self, before, part)
        call relayout(self)
        if (id == "table.delete_row") then
            if (prev > 0) para = prev
            index = 0
        end if
        call set_caret(self, min(para, self%doc%n_paras), index)
    end subroutine table_edit

    integer function count_new(self, before, part) result(n)
        !! Paragraphs a part gained since it was `before`.
        class(docx_kind_t), intent(in) :: self
        character(*), intent(in) :: before
        integer, intent(in) :: part
        n = count_of(part_xml(self, part)) - count_of(before)
    contains
        integer function count_of(s) result(c)
            character(*), intent(in) :: s
            integer :: k, at
            c = 0
            k = 1
            do
                at = index(s(k:), ":p>")
                if (at == 0) exit
                if (k + at - 3 >= 1) then
                    if (s(k + at - 3:k + at - 3) /= "/") c = c + 1
                end if
                k = k + at + 2
            end do
        end function count_of
    end function count_new

    subroutine insert_picture(self)
        !! The picture the picker chose, inline at the caret at 96 pixels per
        !! inch, scaled down to the text width.
        class(docx_kind_t), intent(inout) :: self
        integer(int8), allocatable :: bytes(:)
        type(image_t) :: img
        type(status_t) :: st
        integer :: status, para, offset, part, s, dot
        integer(int64) :: cx, cy, room
        character(len=:), allocatable :: before, ext
        call sync(self)
        if (self%focus_para == 0 .and. .not. self%slides) return
        if (allocated(self%picker%bytes)) then
            bytes = self%picker%bytes
        else
            call read_file(self%picker%path, bytes, st)
            if (.not. st%ok()) then
                self%message = st%message
                return
            end if
        end if
        dot = index(self%picker%path, ".", back=.true.)
        ext = lower(self%picker%path(dot + 1:))
        call metatext_install()
        call image_decode(bytes, img, status)
        if (status /= 0 .or. img%width <= 0) then
            self%message = "the picture cannot be read"
            return
        end if
        cx = int(img%width, int64) * 9525_int64
        cy = int(img%height, int64) * 9525_int64
        s = max(1, size(self%doc%sections))
        if (size(self%doc%sections) > 0) then
            room = int(self%doc%sections(s)%page_w - self%doc%sections(s)%left - self%doc%sections(s)%right, &
                int64) * 635_int64
            if (cx > room .and. room > 0) then
                cy = cy * room / cx
                cx = room
            end if
        end if
        ! on a slide without a caret: a shape on the slide in view
        if (self%focus_para == 0) then
            call slide_insert(self, "picture", bytes, ext, cx, cy)
            return
        end if
        para = self%focus_para
        offset = self%focus_index
        part = self%doc%paras(para)%part
        before = part_xml(self, part)
        call self%doc%insert_picture(doc_place_at(self%doc, para, offset), bytes, ext, cx, cy, st)
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, part_name(self, part), before, para, offset)
        self%n_redo = 0
        self%modified = .true.
        call relayout(self)
        ! a picture takes no place in the paragraph's text: the caret stays
        call set_caret(self, para, offset)
    contains
        pure function lower(t) result(u)
            character(*), intent(in) :: t
            character(len=len(t)) :: u
            integer :: k
            u = t
            do k = 1, len(t)
                if (t(k:k) >= "A" .and. t(k:k) <= "Z") u(k:k) = achar(iachar(t(k:k)) + 32)
            end do
        end function lower
    end subroutine insert_picture

    subroutine slide_insert(self, what, bytes, ext, cx, cy)
        !! A 3 by 3 table or a picture on the slide in view, as one undo step.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: what
        integer(int8), intent(in), optional :: bytes(:)
        character(*), intent(in), optional :: ext
        integer(int64), intent(in), optional :: cx, cy
        type(status_t) :: st
        character(len=:), allocatable :: before
        integer :: slide, part, id
        select type (deck => self%doc)
        type is (pptx_t)
            slide = max(1, min(size(deck%slides), self%pv%page))
            part = deck%slide_part(slide)
            before = part_xml(self, part)
            if (what == "table") then
                call pptx_table_add(deck, slide, 3, 3, id, st)
            else
                call pptx_picture_add(deck, slide, bytes, ext, cx, cy, id, st)
            end if
        class default
            return
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, part_name(self, part), before, 0, 0)
        self%n_redo = 0
        self%modified = .true.
        call relayout(self)
    end subroutine slide_insert

    logical function shape_press(self) result(taken)
        !! A press on a slide: on a handle or the inside of the chosen shape
        !! it takes that grip; on a shape without text, or on the edge of one
        !! with text, it chooses that shape (the topmost); elsewhere it lets
        !! the text take the press and nothing is chosen.
        class(docx_kind_t), intent(inout) :: self
        real :: x, y, tol
        integer :: k, g
        logical :: texty, edge
        taken = .false.
        x = self%pv%pointer_x
        y = self%pv%pointer_y
        tol = 4.0 / max(0.1, self%pv%zoom)
        if (self%shape_sel > 0 .and. self%shape_slide == self%pv%pointer_page) then
            g = grip_at(self%frame, x, y, tol)
            if (g >= 0) then
                call take_grip(g)
                taken = .true.
                return
            end if
        end if
        self%shape_sel = 0
        k = shape_at(self, self%pv%pointer_page, x, y, tol)
        if (k == 0) return
        texty = shape_has_text(self, k)
        edge = near_edge(frame_of(self, k), x, y, tol)
        if (texty .and. .not. edge) return
        self%shape_sel = k
        self%shape_slide = self%pv%pointer_page
        self%frame = frame_of(self, k)
        self%frame0 = self%frame
        ! no text caret while a shape is chosen
        self%anchor = place_t()
        self%focus = place_t()
        call sync(self)
        call take_grip(0)
        taken = .true.
    contains
        subroutine take_grip(grip)
            integer, intent(in) :: grip
            self%shape_grip = grip
            self%grip_x = x
            self%grip_y = y
            self%frame0 = self%frame
        end subroutine take_grip
    end function shape_press

    subroutine shape_drag(self, released)
        !! The chosen shape moved or resized with the pointer; on release the
        !! new frame is kept, as one undo step.
        class(docx_kind_t), intent(inout) :: self
        logical, intent(in) :: released
        real :: dx, dy, f(4), minimum
        dx = self%pv%pointer_x - self%grip_x
        dy = self%pv%pointer_y - self%grip_y
        f = self%frame0
        minimum = 2.0
        select case (self%shape_grip)
        case (0)
            f(1) = f(1) + dx
            f(2) = f(2) + dy
        case default
            ! the handle's sides follow the pointer: left 1 7 8, top 1 2 3,
            ! right 3 4 5, bottom 5 6 7
            if (any(self%shape_grip == [1, 7, 8])) then
                f(1) = min(f(1) + dx, f(1) + f(3) - minimum)
                f(3) = self%frame0(1) + self%frame0(3) - f(1)
            end if
            if (any(self%shape_grip == [1, 2, 3])) then
                f(2) = min(f(2) + dy, f(2) + f(4) - minimum)
                f(4) = self%frame0(2) + self%frame0(4) - f(2)
            end if
            if (any(self%shape_grip == [3, 4, 5])) f(3) = max(minimum, f(3) + dx)
            if (any(self%shape_grip == [5, 6, 7])) f(4) = max(minimum, f(4) + dy)
        end select
        self%frame = f
        if (.not. released) return
        self%shape_grip = -1
        if (maxval(abs(self%frame - self%frame0)) > 0.1) call shape_commit(self)
    end subroutine shape_drag

    subroutine shape_keys(self, presses, n)
        !! Keys while a shape is chosen: Delete or Backspace deletes it, the
        !! arrows move it (6 pt, 1 pt with Ctrl or Alt), Escape lets it go.
        class(docx_kind_t), intent(inout) :: self
        type(key_press_t), intent(in) :: presses(:)
        integer, intent(in) :: n
        type(status_t) :: st
        character(len=:), allocatable :: before
        integer :: k, part, id
        real :: step
        do k = 1, n
            step = 6.0
            if (iand(presses(k)%mods, MOD_CTRL + MOD_ALT) /= 0) step = 1.0
            select case (presses(k)%key)
            case (KEY_ESCAPE)
                self%shape_sel = 0
            case (KEY_DELETE, KEY_BACKSPACE)
                select type (deck => self%doc)
                type is (pptx_t)
                    part = deck%slide_part(self%shape_slide)
                    before = part_xml(self, part)
                    id = deck%shapes(self%shape_sel)%id
                    call deck%shape_delete(self%shape_slide, id, st)
                end select
                self%shape_sel = 0
                if (.not. st%ok()) then
                    self%message = st%message
                    return
                end if
                call push_undo(self%undo, self%n_undo, part_name(self, part), before, 0, 0)
                self%n_redo = 0
                self%modified = .true.
                call relayout(self)
                return
            case (KEY_ARROW_LEFT)
                self%frame(1) = self%frame(1) - step
            case (KEY_ARROW_RIGHT)
                self%frame(1) = self%frame(1) + step
            case (KEY_ARROW_UP)
                self%frame(2) = self%frame(2) - step
            case (KEY_ARROW_DOWN)
                self%frame(2) = self%frame(2) + step
            case default
                cycle
            end select
            if (self%shape_sel == 0) return
            if (maxval(abs(self%frame - self%frame0)) > 0.1) call shape_commit(self)
        end do
    end subroutine shape_keys

    subroutine shape_commit(self)
        !! The chosen shape's frame written to its slide, as one undo step;
        !! the shape stays chosen.
        class(docx_kind_t), intent(inout) :: self
        type(shape_spec_t) :: spec
        type(status_t) :: st
        character(len=:), allocatable :: before
        integer :: part, id, j, slide
        slide = self%shape_slide
        select type (deck => self%doc)
        type is (pptx_t)
            part = deck%slide_part(slide)
            before = part_xml(self, part)
            id = deck%shapes(self%shape_sel)%id
            spec = shape_spec_t()
            spec%x = nint(self%frame(1) * 12700.0, int64)
            spec%y = nint(self%frame(2) * 12700.0, int64)
            spec%cx = nint(self%frame(3) * 12700.0, int64)
            spec%cy = nint(self%frame(4) * 12700.0, int64)
            call deck%shape_set(slide, id, spec, st)
            if (.not. st%ok()) then
                self%message = st%message
                self%frame = self%frame0
                return
            end if
            call push_undo(self%undo, self%n_undo, part_name(self, part), before, 0, 0)
            self%n_redo = 0
            self%modified = .true.
            call relayout(self)
            ! the deck read again: the same shape by its id
            self%shape_sel = 0
            do j = 1, size(deck%slides(slide)%shapes)
                if (deck%shapes(deck%slides(slide)%shapes(j))%id == id) self%shape_sel = deck%slides(slide)%shapes(j)
            end do
            self%shape_slide = slide
            if (self%shape_sel > 0) self%frame = frame_of(self, self%shape_sel)
            self%frame0 = self%frame
        end select
    end subroutine shape_commit

    integer function shape_at(self, slide, x, y, tol) result(k)
        !! The topmost shape of `slide` whose frame holds (x, y) within tol.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: slide
        real, intent(in) :: x, y, tol
        integer :: j
        real :: f(4)
        k = 0
        if (slide < 1 .or. slide > size(self%doc%slides)) return
        do j = size(self%doc%slides(slide)%shapes), 1, -1
            f = frame_of(self, self%doc%slides(slide)%shapes(j))
            if (f(3) <= 0.0 .and. f(4) <= 0.0) cycle
            if (x >= f(1) - tol .and. x <= f(1) + f(3) + tol .and. y >= f(2) - tol .and. y <= f(2) + f(4) + tol) then
                k = self%doc%slides(slide)%shapes(j)
                return
            end if
        end do
    end function shape_at

    function frame_of(self, k) result(f)
        !! Shape k's frame in points: x, y, width, height.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: k
        real :: f(4)
        associate (sh => self%doc%shapes(k))
            f = [real(sh%x), real(sh%y), real(sh%cx), real(sh%cy)] / 12700.0
        end associate
    end function frame_of

    logical function shape_has_text(self, k) result(yes)
        !! Whether shape k holds paragraphs or a table to type in.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: k
        integer :: b
        yes = .false.
        associate (sh => self%doc%shapes(k))
            if (.not. allocated(sh%blocks)) return
            do b = 1, size(sh%blocks)
                if (self%doc%blocks(sh%blocks(b))%kind == BLOCK_TABLE) yes = .true.
                if (self%doc%blocks(sh%blocks(b))%kind == BLOCK_PARA) then
                    if (len(doc_para_text(self%doc, self%doc%blocks(sh%blocks(b))%index)) > 0) yes = .true.
                end if
            end do
        end associate
    end function shape_has_text

    pure logical function near_edge(f, x, y, tol) result(yes)
        real, intent(in) :: f(4), x, y, tol
        yes = abs(x - f(1)) <= tol .or. abs(x - f(1) - f(3)) <= tol .or. abs(y - f(2)) <= tol .or. &
            abs(y - f(2) - f(4)) <= tol
    end function near_edge

    pure integer function grip_at(f, x, y, tol) result(g)
        !! The handle of frame f at (x, y): 1 to 8 from the top left
        !! clockwise, 0 inside the frame, -1 outside.
        real, intent(in) :: f(4), x, y, tol
        real :: hx(8), hy(8)
        integer :: j
        hx = [f(1), f(1) + f(3) / 2, f(1) + f(3), f(1) + f(3), f(1) + f(3), f(1) + f(3) / 2, f(1), f(1)]
        hy = [f(2), f(2), f(2), f(2) + f(4) / 2, f(2) + f(4), f(2) + f(4), f(2) + f(4), f(2) + f(4) / 2]
        do j = 1, 8
            if (abs(x - hx(j)) <= 1.5 * tol .and. abs(y - hy(j)) <= 1.5 * tol) then
                g = j
                return
            end if
        end do
        g = -1
        if (x >= f(1) .and. x <= f(1) + f(3) .and. y >= f(2) .and. y <= f(2) + f(4)) g = 0
    end function grip_at

    subroutine draw_shape_frame(self, x0, y0)
        !! The chosen shape's frame and its eight handles.
        class(docx_kind_t), intent(in) :: self
        real, intent(in) :: x0, y0
        real :: f(4), w, h, line
        integer :: j
        real :: hx(8), hy(8)
        f = self%frame
        line = 1.0 / max(0.1, self%pv%zoom)
        h = 3.0 / max(0.1, self%pv%zoom)
        call canvas_rect(x0 + f(1), y0 + f(2), f(3), line, ui_rgba(0, 120, 212, 255))
        call canvas_rect(x0 + f(1), y0 + f(2) + f(4) - line, f(3), line, ui_rgba(0, 120, 212, 255))
        call canvas_rect(x0 + f(1), y0 + f(2), line, f(4), ui_rgba(0, 120, 212, 255))
        call canvas_rect(x0 + f(1) + f(3) - line, y0 + f(2), line, f(4), ui_rgba(0, 120, 212, 255))
        hx = [f(1), f(1) + f(3) / 2, f(1) + f(3), f(1) + f(3), f(1) + f(3), f(1) + f(3) / 2, f(1), f(1)]
        hy = [f(2), f(2), f(2), f(2) + f(4) / 2, f(2) + f(4), f(2) + f(4), f(2) + f(4), f(2) + f(4) / 2]
        w = 2.0 * h
        do j = 1, 8
            call canvas_rect(x0 + hx(j) - h, y0 + hy(j) - h, w, w, ui_rgba(0, 120, 212, 255))
            call canvas_rect(x0 + hx(j) - h + line, y0 + hy(j) - h + line, w - 2 * line, w - 2 * line, &
                ui_rgba(255, 255, 255, 255))
        end do
    end subroutine draw_shape_frame

    logical function uncalculated(sheets) result(yes)
        !! Whether a formula cell of the sheets has no result.
        type(sheet_t), intent(in), allocatable :: sheets(:)
        integer :: k, j
        yes = .false.
        if (.not. allocated(sheets)) return
        do k = 1, size(sheets)
            if (.not. allocated(sheets(k)%cells)) cycle
            do j = 1, sheets(k)%n_cells
                associate (c => sheets(k)%cells(j))
                    if (.not. allocated(c%formula)) cycle
                    if (len(c%formula) == 0) cycle
                    ! no result, or the formula shown as its own text (fortooxml)
                    yes = c%kind == CELL_EMPTY
                    if (.not. yes .and. allocated(c%text)) yes = c%text == "=" // c%formula
                    if (yes) return
                end associate
            end do
        end do
    end function uncalculated

    subroutine sheet_grid(self, id)
        !! A workbook's sheet as a grid of cells with the sheets' tabs below;
        !! the grid's edits written into the cells, each one undo step.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        integer :: action, r1, c1, r2, c2, r, c, k, before(3), f(4)
        character(len=:), allocatable :: text
        type(status_t) :: st
        real :: h
        before = self%cell
        ! room below for the sheets' tabs (and above for the cell bar)
        h = -1.0
        if (self%view_height > 0.0) h = max(60.0, self%view_height - 64.0)
        if (self%odf) then
            if (h > 0.0) then
                call grid_view(self%grid, self%odt, id, action, text, height=h)
            else
                call grid_view(self%grid, self%odt, id, action, text)
            end if
        else
            if (h > 0.0) then
                call grid_view(self%grid, self%xlsx, id, action, text, height=h)
            else
                call grid_view(self%grid, self%xlsx, id, action, text)
            end if
        end if
        select case (action)
        case (GRID_COMMIT)
            call sheet_set_cell(self, self%grid%sheet, self%grid%edit_row, self%grid%edit_col, text, st)
            if (.not. st%ok()) self%message = st%message
        case (GRID_FILTER)
            ! the filter range: the sheet's, else the one switched on
            if (self%odf) then
                f = self%odt%sheets(self%grid%sheet)%filter
            else
                f = self%xlsx%sheets(self%grid%sheet)%filter
            end if
            if (f(1) == 0) f = self%grid%filter
            ! the buttons stay while the filter is on, also when it hides nothing
            self%grid%filter = f
            call sheet_filter(self, self%grid%sheet, f(1), f(2), f(3), f(4), self%grid%drop_col, text, st)
            if (.not. st%ok()) self%message = st%message
            self%grid%drop_col = 0
        case (GRID_CLEAR)
            call grid_range(self%grid, r1, c1, r2, c2)
            do r = r1, r2
                do c = c1, c2
                    if (len(grid_text_at(self, r, c)) == 0) cycle
                    call sheet_set_cell(self, self%grid%sheet, r, c, "", st)
                    if (.not. st%ok()) self%message = st%message
                end do
            end do
        end select
        self%cell = [self%grid%sheet, self%grid%row, self%grid%col]
        if (any(self%cell /= before)) self%cell_text = cell_content(self)
        ! the sheets' tabs
        call row_begin(4.0, id="sheet-tabs")
        do k = 1, n_sheets(self)
            if (button("sheet-" // itoa(k), sheet_label(self, k), &
                emphasis=merge(UI_EMPHASIS_PRIMARY, UI_EMPHASIS_QUIET, k == self%grid%sheet))) then
                self%grid%sheet = k
                self%grid%row = 1
                self%grid%col = 1
                self%grid%row0 = 1
                self%grid%col0 = 1
                self%grid%top = 1
                self%grid%left = 1
            end if
        end do
        call row_end()
    end subroutine sheet_grid

    function docx_kind_sheet_status(self) result(line)
        !! The sheet's name, and for a range of several cells the count, sum
        !! and average of its numbers, as a spreadsheet's status bar shows.
        type(docx_kind_t), intent(in) :: self
        character(len=:), allocatable :: line
        integer :: r1, c1, r2, c2, n
        real(8) :: total
        character(len=32) :: b
        line = sheet_label(self, self%grid%sheet)
        call grid_range(self%grid, r1, c1, r2, c2)
        if (r1 == r2 .and. c1 == c2) return
        if (self%odf) then
            call add(self%odt%sheets(self%grid%sheet))
        else
            call add(self%xlsx%sheets(self%grid%sheet))
        end if
        if (n == 0) return
        write (b, '(g0.12)') total
        line = line // "    Count " // itoa(n) // "    Sum " // trim(adjustl(clean(b)))
        write (b, '(g0.12)') total / n
        line = line // "    Average " // trim(adjustl(clean(b)))
    contains
        subroutine add(sh)
            type(sheet_t), intent(in) :: sh
            integer :: j
            n = 0
            total = 0
            do j = 1, sh%n_cells
                associate (c => sh%cells(j))
                    if (c%row < r1 .or. c%row > r2 .or. c%col < c1 .or. c%col > c2) cycle
                    if (c%kind /= CELL_NUMBER) cycle
                    n = n + 1
                    total = total + c%value
                end associate
            end do
        end subroutine add
        function clean(t) result(u)
            !! A number without trailing zeros of its fraction.
            character(*), intent(in) :: t
            character(len=:), allocatable :: u
            u = trim(adjustl(t))
            if (index(u, ".") > 0 .and. index(u, "E") == 0) then
                do while (u(len(u):len(u)) == "0")
                    u = u(1:len(u) - 1)
                end do
                if (u(len(u):len(u)) == ".") u = u(1:len(u) - 1)
            end if
        end function clean
    end function docx_kind_sheet_status

    subroutine book_freeze(self)
        !! The rows above and the columns left of the active cell frozen, or
        !! the panes unfrozen when they are frozen already.
        class(docx_kind_t), intent(inout) :: self
        type(status_t) :: st
        integer :: row, col
        row = self%grid%row
        col = self%grid%col
        associate (sh => self%xlsx%sheets(self%grid%sheet))
            if (sh%freeze_rows > 0 .or. sh%freeze_cols > 0) then
                row = 1
                col = 1
            end if
        end associate
        call sheet_freeze(self, self%grid%sheet, row, col, st)
        if (.not. st%ok()) self%message = st%message
    end subroutine book_freeze

    subroutine book_filter(self)
        !! Filter buttons on the block of data around the active cell, its
        !! first row as headings, or the filter taken away when there is one.
        class(docx_kind_t), intent(inout) :: self
        type(status_t) :: st
        integer :: f(4), r1, c1, r2, c2
        f = self%xlsx%sheets(self%grid%sheet)%filter
        if (f(1) > 0 .or. self%grid%filter(1) > 0) then
            if (f(1) == 0) f = self%grid%filter
            call sheet_filter(self, self%grid%sheet, f(1), f(2), f(3), f(4), f(2), "", st)
            self%grid%filter = 0
            return
        end if
        call data_block(self%xlsx%sheets(self%grid%sheet), self%grid%row, self%grid%col, r1, c1, r2, c2)
        self%grid%filter = [r1, c1, r2, c2]
    end subroutine book_filter

    subroutine data_block(sh, row, col, r1, c1, r2, c2)
        !! The block of filled cells around (row, col), grown while a row or
        !! column next to it (corners included) holds a cell: Excel's
        !! current region, bounded by empty rows and columns.
        type(sheet_t), intent(in) :: sh
        integer, intent(in) :: row, col
        integer, intent(out) :: r1, c1, r2, c2
        logical :: grew
        r1 = row
        r2 = row
        c1 = col
        c2 = col
        do
            grew = .false.
            ! a row or column next to the block, its corners included
            if (r1 > 1 .and. filled(r1 - 1, r1 - 1, max(1, c1 - 1), c2 + 1)) then
                r1 = r1 - 1
                grew = .true.
            end if
            if (filled(r2 + 1, r2 + 1, max(1, c1 - 1), c2 + 1)) then
                r2 = r2 + 1
                grew = .true.
            end if
            if (c1 > 1 .and. filled(max(1, r1 - 1), r2 + 1, c1 - 1, c1 - 1)) then
                c1 = c1 - 1
                grew = .true.
            end if
            if (filled(max(1, r1 - 1), r2 + 1, c2 + 1, c2 + 1)) then
                c2 = c2 + 1
                grew = .true.
            end if
            if (.not. grew) exit
        end do
    contains
        logical function filled(ra, rb, ca, cb)
            integer, intent(in) :: ra, rb, ca, cb
            integer :: j
            filled = .false.
            do j = 1, sh%n_cells
                associate (c => sh%cells(j))
                    if (c%row < ra .or. c%row > rb .or. c%col < ca .or. c%col > cb) cycle
                    if (.not. allocated(c%text)) cycle
                    if (len(c%text) > 0) then
                        filled = .true.
                        return
                    end if
                end associate
            end do
        end function filled
    end subroutine data_block

    integer function n_sheets(self) result(n)
        class(docx_kind_t), intent(in) :: self
        n = 0
        if (self%odf) then
            if (allocated(self%odt%sheets)) n = size(self%odt%sheets)
        else
            if (allocated(self%xlsx%sheets)) n = size(self%xlsx%sheets)
        end if
    end function n_sheets

    function sheet_label(self, k) result(name)
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: k
        character(len=:), allocatable :: name
        name = "Sheet " // itoa(k)
        if (self%odf) then
            if (allocated(self%odt%sheets(k)%name)) name = self%odt%sheets(k)%name
        else
            if (allocated(self%xlsx%sheets(k)%name)) name = self%xlsx%sheets(k)%name
        end if
    end function sheet_label

    subroutine range_clipboard(self, id)
        !! Cut, copy and paste of the grid's range: copied as the cells show,
        !! a row a line and tabs between cells, as spreadsheets exchange
        !! ranges; a paste of the range copied here keeps its formulas, their
        !! relative references moved with it, else it writes the clipboard's
        !! text, a line a row and a tab a cell. While a cell is edited, the
        !! clipboard holds its text.
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        integer :: r1, c1, r2, c2, r, c, nr, nc, k, a, b
        character(len=:), allocatable :: t, line
        character(len=1024), allocatable :: entries(:, :)
        type(status_t) :: st
        if (self%grid%editing) then
            select case (id)
            case ("edit.copy", "edit.cut")
                call ui_clipboard_set(self%grid%edit)
                if (id == "edit.cut") self%grid%edit = ""
            case default
                t = ui_clipboard_text()
                k = scan(t, achar(10) // achar(13) // achar(9))
                if (k > 0) t = t(1:k - 1)
                self%grid%edit = self%grid%edit // t
            end select
            return
        end if
        call grid_range(self%grid, r1, c1, r2, c2)
        if (id /= "edit.paste") then
            t = ""
            if (allocated(self%clip)) deallocate (self%clip)
            allocate (self%clip(r2 - r1 + 1, c2 - c1 + 1))
            do r = r1, r2
                do c = c1, c2
                    self%clip(r - r1 + 1, c - c1 + 1) = cell_entry(self, self%grid%sheet, r, c, 0, 0)
                    t = t // shown_at(r, c)
                    if (c < c2) t = t // achar(9)
                end do
                t = t // achar(10)
            end do
            self%clip_row = r1
            self%clip_col = c1
            self%clip_text = t
            call ui_clipboard_set(t)
            if (id == "edit.cut") then
                allocate (entries(r2 - r1 + 1, c2 - c1 + 1))
                entries = ""
                call sheet_set_range(self, self%grid%sheet, r1, c1, entries, st)
                if (.not. st%ok()) self%message = st%message
                self%cell_text = cell_content(self)
            end if
            return
        end if
        t = ui_clipboard_text()
        if (len(t) == 0) return
        if (allocated(self%clip_text) .and. allocated(self%clip)) then
            if (t == self%clip_text) then
                ! the range copied here: its formulas moved to the new place
                nr = size(self%clip, 1)
                nc = size(self%clip, 2)
                allocate (entries(nr, nc))
                do r = 1, nr
                    do c = 1, nc
                        entries(r, c) = self%clip(r, c)
                        if (entries(r, c)(1:1) == "=") entries(r, c) = "=" // offset_formula( &
                            trim(entries(r, c)(2:)), r1 - self%clip_row, c1 - self%clip_col)
                    end do
                end do
                call written(entries)
                return
            end if
        end if
        ! text from elsewhere: a line a row, a tab a cell
        if (t(len(t):len(t)) /= achar(10)) t = t // achar(10)
        nr = 0
        nc = 1
        a = 1
        do while (a <= len(t))
            b = index(t(a:), achar(10)) + a - 1
            nr = nr + 1
            nc = max(nc, count_tabs(t(a:b - 1)) + 1)
            a = b + 1
        end do
        allocate (entries(nr, nc))
        entries = ""
        a = 1
        r = 0
        do while (a <= len(t))
            b = index(t(a:), achar(10)) + a - 1
            r = r + 1
            line = t(a:b - 1)
            if (len(line) > 0) then
                if (line(len(line):len(line)) == achar(13)) line = line(1:len(line) - 1)
            end if
            c = 0
            do
                c = c + 1
                k = index(line, achar(9))
                if (k == 0) then
                    entries(r, c) = line
                    exit
                end if
                entries(r, c) = line(1:k - 1)
                line = line(k + 1:)
            end do
            a = b + 1
        end do
        call written(entries)
    contains
        subroutine written(e)
            !! e into the sheet from the active cell, the range it fills chosen.
            character(len=1024), intent(in) :: e(:, :)
            call sheet_set_range(self, self%grid%sheet, r1, c1, e, st)
            if (.not. st%ok()) self%message = st%message
            self%grid%row = r1
            self%grid%col = c1
            self%grid%row0 = r1 + size(e, 1) - 1
            self%grid%col0 = c1 + size(e, 2) - 1
            self%cell_text = cell_content(self)
        end subroutine written

        integer function count_tabs(u) result(n)
            character(*), intent(in) :: u
            integer :: q
            n = 0
            do q = 1, len(u)
                if (u(q:q) == achar(9)) n = n + 1
            end do
        end function count_tabs

        function shown_at(rr, cc) result(u)
            !! Cell (rr, cc) as it shows.
            integer, intent(in) :: rr, cc
            character(len=:), allocatable :: u
            integer :: q
            u = ""
            if (self%odf) then
                q = find_at(self%odt%sheets(self%grid%sheet), rr, cc)
                if (q > 0) then
                    if (allocated(self%odt%sheets(self%grid%sheet)%cells(q)%text)) &
                        u = self%odt%sheets(self%grid%sheet)%cells(q)%text
                end if
            else
                q = find_at(self%xlsx%sheets(self%grid%sheet), rr, cc)
                if (q > 0) then
                    if (allocated(self%xlsx%sheets(self%grid%sheet)%cells(q)%text)) &
                        u = self%xlsx%sheets(self%grid%sheet)%cells(q)%text
                end if
            end if
        end function shown_at

        integer function find_at(sh, rr, cc) result(j)
            type(sheet_t), intent(in) :: sh
            integer, intent(in) :: rr, cc
            do j = 1, sh%n_cells
                if (sh%cells(j)%row == rr .and. sh%cells(j)%col == cc) return
            end do
            j = 0
        end function find_at
    end subroutine range_clipboard

    function cell_entry(self, sheet, r, c, dr, dc) result(e)
        !! Cell (r, c) of `sheet` as it is typed, a formula with its relative
        !! references moved dr rows and dc columns, a number in full.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: sheet, r, c, dr, dc
        character(len=:), allocatable :: e
        e = ""
        if (self%odf) then
            call of(self%odt%sheets(sheet))
        else
            call of(self%xlsx%sheets(sheet))
        end if
    contains
        subroutine of(sh)
            type(sheet_t), intent(in) :: sh
            character(len=40) :: num
            integer :: j
            do j = 1, sh%n_cells
                if (sh%cells(j)%row /= r .or. sh%cells(j)%col /= c) cycle
                associate (cl => sh%cells(j))
                    if (allocated(cl%formula)) then
                        if (len(cl%formula) > 0) then
                            e = "=" // offset_formula(cl%formula, dr, dc)
                            return
                        end if
                    end if
                    select case (cl%kind)
                    case (CELL_NUMBER)
                        write (num, '(es24.16e3)') cl%value
                        if (cl%value == aint(cl%value) .and. abs(cl%value) < 1d15) write (num, '(i0)') nint(cl%value, 8)
                        e = trim(adjustl(num))
                    case (CELL_BOOL)
                        e = trim(merge("TRUE ", "FALSE", cl%value /= 0))
                    case default
                        if (allocated(cl%text)) e = cl%text
                    end select
                end associate
                return
            end do
        end subroutine of
    end function cell_entry

    subroutine sheet_set_range(self, sheet, r0, c0, entries, st)
        !! The cells from (r0, c0) on set to `entries` as one undo step,
        !! calculated and laid out once.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: sheet, r0, c0
        character(len=*), intent(in) :: entries(:, :)
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        integer :: r, c
        st = status_t()
        if (self%odf) then
            call push_book(self%sheet_undo, self%odt)
        else
            call push_xlsx(self%book_undo, self%xlsx)
        end if
        do r = 1, size(entries, 1)
            do c = 1, size(entries, 2)
                ! an empty entry over an empty cell leaves it alone
                if (len_trim(entries(r, c)) == 0 .and. len(cell_entry(self, sheet, r0 + r - 1, c0 + c - 1, 0, 0)) == 0) &
                    cycle
                if (self%odf) then
                    call ods_set_cell(self%odt, sheet, r0 + r - 1, c0 + c - 1, trim(entries(r, c)), st)
                else
                    call xlsx_set_cell(self%xlsx, sheet, r0 + r - 1, c0 + c - 1, trim(entries(r, c)), st)
                end if
                if (.not. st%ok()) exit
            end do
            if (.not. st%ok()) exit
        end do
        if (self%odf) then
            if (st%ok()) call calculate_ods(self%odt, st)
            if (allocated(self%sheet_redo)) deallocate (self%sheet_redo)
            call layout_sheets(self%odt, m, self%lay)
        else
            if (st%ok()) call calculate_xlsx(self%xlsx, st)
            if (allocated(self%book_redo)) deallocate (self%book_redo)
            call condition_looks(self%xlsx)
            call layout_sheets(self%xlsx, m, self%lay)
        end if
        self%modified = .true.
        call book_laid_out(self)
    end subroutine sheet_set_range

    function docx_kind_show_status(self) result(s)
        !! Where a deck's show stands: the slide and click the audience sees.
        type(docx_kind_t), intent(in) :: self
        character(len=:), allocatable :: s
        integer :: n, slide, first, k
        n = 0
        if (allocated(self%doc)) n = size(self%doc%slides)
        if (.not. self%showing) then
            s = "No show is running (" // itoa(n) // " slides)."
            return
        end if
        if (self%show_page > size(self%show%pages)) then
            s = "The show is at its black end page (" // itoa(n) // " slides)."
            return
        end if
        slide = self%show%pages(self%show_page)%slide
        first = self%show_page
        do k = self%show_page, 1, -1
            if (self%show%pages(k)%slide /= slide) exit
            first = k
        end do
        s = "Showing slide " // itoa(slide) // " of " // itoa(n) // ", click " // itoa(self%show_page - first) // &
            "."
    end function docx_kind_show_status

    subroutine docx_kind_styles(self, names, current)
        !! The paragraph styles to choose from by the names Word shows: Normal,
        !! Title, Subtitle and Heading 1 to 3, then the other styles the
        !! document's paragraphs use; `current` the caret paragraph's (0 for
        !! one not in the list).
        type(docx_kind_t), intent(in) :: self
        character(len=40), allocatable, intent(out) :: names(:)
        integer, intent(out) :: current
        character(len=40), parameter :: QUICK(6) = [character(len=40) :: "Normal", "Title", "Subtitle", &
            "Heading 1", "Heading 2", "Heading 3"]
        character(len=40) :: here
        integer :: j, k
        names = QUICK
        current = 1
        if (.not. allocated(self%doc)) return
        here = "Normal"
        select type (doc => self%doc)
        type is (docx_t)
            if (.not. allocated(doc%styles)) return
            do k = 1, size(doc%styles)
                if (doc%styles(k)%kind /= "paragraph" .or. doc%styles(k)%default) cycle
                if (any(names == shown(doc%styles(k)%name))) cycle
                do j = 1, doc%n_paras
                    if (trim(doc%paras(j)%pp%style) /= trim(doc%styles(k)%id)) cycle
                    names = [character(len=40) :: names, shown(doc%styles(k)%name)]
                    exit
                end do
            end do
            if (self%focus_para > 0 .and. self%focus_para <= doc%n_paras) then
                do k = 1, size(doc%styles)
                    if (trim(doc%styles(k)%id) /= trim(doc%paras(self%focus_para)%pp%style)) cycle
                    if (.not. doc%styles(k)%default) here = shown(doc%styles(k)%name)
                    exit
                end do
            end if
        class default
            ! OpenDocument: the headings by their outline level
            if (self%focus_para > 0 .and. self%focus_para <= self%doc%n_paras) then
                j = self%doc%paras(self%focus_para)%level
                if (j >= 0 .and. j <= 2) here = "Heading " // achar(iachar("1") + j)
            end if
        end select
        current = findloc(names, here, 1)
    contains
        pure function shown(name) result(t)
            !! A built-in style's name as Word shows it ("heading 1": Heading 1).
            character(*), intent(in) :: name
            character(len=40) :: t
            t = name
            if (t(1:1) >= "a" .and. t(1:1) <= "z") t(1:1) = achar(iachar(t(1:1)) - 32)
        end function shown
    end subroutine docx_kind_styles

    function grid_text_at(self, r, c) result(t)
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: r, c
        character(len=:), allocatable :: t
        if (self%odf) then
            t = grid_cell_text(self%odt%sheets(self%grid%sheet), r, c)
        else
            t = grid_cell_text(self%xlsx%sheets(self%grid%sheet), r, c)
        end if
    end function grid_text_at

end module office_docx
