module office_docx
    !! The Word document kind: a docx file read by fortooxml, laid out into
    !! pages and shown in FortUI's page view. It offers view and navigation
    !! commands, and typing at the caret with fortooxml's edits, each of
    !! which the document is laid out again after.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, str_to_bytes, utf8_encode, read_file
    use forthost, only: kind_t, command_t
    use fortooxml, only: docx_t, docx_open_file, package_part, edit_place_t, docx_insert, &
        docx_delete, docx_split, docx_restore, docx_save, docx_place_index, docx_place_at, RUN_TEXT, &
        docx_format, docx_para_style, docx_review, rprops_t, docx_insert_picture, docx_insert_row, &
        docx_delete_row, docx_next_cell
    use fortimg, only: image_t, image_decode, image_convert
    use fortui, only: page_view_t, page_view_begin, page_view_end, page_view_origin, page_view_go, &
        page_view_zoom, canvas_run, canvas_rect, canvas_image, canvas_keys, ui_rgba, ui_clipboard_set, &
        ui_clipboard_text, ui_time, key_press_t, MOD_SHIFT, MOD_CTRL, MOD_META, KEY_SPACE, &
        KEY_TAB, KEY_ENTER, KEY_BACKSPACE, KEY_DELETE, KEY_ARROW_LEFT, KEY_ARROW_RIGHT, KEY_ARROW_UP, &
        KEY_ARROW_DOWN, KEY_HOME, KEY_END
    use fortui_input, only: KEY_NONE
    use fortui_file_dialog, only: file_dialog_t, file_dialog_open, file_dialog_show, file_dialog_poll, &
        FILE_IDLE, FILE_ACCEPTED
    use office_layout, only: layout_t, layout_document, ITEM_TEXT, ITEM_RECT, ITEM_IMAGE
    use office_measure, only: ui_measurer_t
    use office_pdf, only: export_pdf
    use office_select, only: place_t, box_t, hit_place, word_range, paragraph_range, &
        document_range, selection_text, selection_boxes, find_next, holds_caret, place_before
    implicit none
    private

    type :: picture_t
        integer(int32), allocatable :: rgba(:, :)
        logical :: tried = .false., ok = .false.
    end type picture_t

    type :: undo_t
        !! A part's text before an edit and the caret then (paragraph, index).
        character(len=:), allocatable :: part, text
        integer :: para = 0, index = 0
    end type undo_t

    type, extends(kind_t), public :: docx_kind_t
        character(len=:), allocatable :: path
        type(docx_t) :: doc
        type(layout_t) :: lay
        type(page_view_t) :: pv
        type(picture_t), allocatable :: pictures(:)
        ! The selection from `anchor` to `focus`; a drag that started on a page
        ! moves the focus, a double click selects a word, a third a paragraph.
        type(place_t) :: anchor, focus
        logical :: dragging = .false.
        real :: double_time = -10.0
        type(ui_measurer_t) :: m
        logical :: markup = .false.     ! tracked changes and comments shown
        ! Items in page order: order(start(p):start(p + 1) - 1) are on page p.
        integer, allocatable :: order(:), start(:)
        ! Edits to undo and undone ones to redo, the newest last.
        type(undo_t), allocatable :: undo(:), redo(:)
        integer :: n_undo = 0, n_redo = 0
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
        type(place_t) :: synced_anchor, synced_focus
    contains
        procedure :: open => docx_kind_open
        procedure :: view => docx_kind_view
        procedure :: commands => docx_kind_commands
        procedure :: run => docx_kind_run
        procedure :: find => docx_kind_find
        procedure :: save => docx_kind_save
    end type docx_kind_t

    public :: make_docx_kind, docx_kind_edit, docx_kind_caret

contains

    subroutine make_docx_kind(k)
        class(kind_t), allocatable, intent(out) :: k
        allocate (docx_kind_t :: k)
    end subroutine make_docx_kind

    subroutine docx_kind_open(self, path, st)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        type(ui_measurer_t) :: m
        self%path = path
        call docx_open_file(path, self%doc, st)
        if (.not. st%ok()) return
        call layout_document(self%doc, m, self%lay)
        call sort_items(self)
        if (allocated(self%pictures)) deallocate (self%pictures)
        allocate (self%pictures(self%lay%n_images))
        self%pv = page_view_t()
    end subroutine docx_kind_open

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
        if (self%picker%status == FILE_ACCEPTED) then
            self%picker%status = FILE_IDLE
            call insert_picture(self)
        end if
        call page_view_begin(id, self%pv, self%lay%pages(:)%w, self%lay%pages(:)%h, keyboard=.true.)
        call track_pointer(self)
        call take_keys(self)
        do p = self%pv%first, self%pv%last
            call page_view_origin(self%pv, p, x0, y0)
            do j = self%start(p), self%start(p + 1) - 1
                i = self%order(j)
                associate (it => self%lay%items(i))
                    select case (it%kind)
                    case (ITEM_TEXT)
                        call canvas_run(x0 + it%x, y0 + it%y, it%text, it%size, it%family, &
                            rgba=colour(it%color), bold=it%bold, italic=it%italic, &
                            underline=it%underline, strike=it%strike, &
                            anchor=int(it%para, int64) * 1048576_int64 + it%run)
                    case (ITEM_RECT)
                        call canvas_rect(x0 + it%x, y0 + it%y, it%w, it%h, colour(it%color))
                    case (ITEM_IMAGE)
                        call ensure_picture(self, it%image)
                        if (self%pictures(it%image)%ok) then
                            write (key, '(a, i0)') "img", i
                            if (any(it%crop > 0.0)) then
                                call canvas_image(trim(key), 1, cropped(self%pictures(it%image)%rgba, &
                                    it%crop), x0 + it%x, y0 + it%y, it%w, it%h)
                            else
                                call canvas_image(trim(key), 1, self%pictures(it%image)%rgba, &
                                    x0 + it%x, y0 + it%y, it%w, it%h)
                            end if
                        else
                            call canvas_rect(x0 + it%x, y0 + it%y, it%w, it%h, ui_rgba(220, 220, 220))
                        end if
                    end select
                end associate
            end do
            call selection_boxes(self%lay, self%m, self%anchor, self%focus, p, boxes, nb)
            do j = 1, nb
                call canvas_rect(x0 + boxes(j)%x, y0 + boxes(j)%y, boxes(j)%w, boxes(j)%h, &
                    ui_rgba(51, 136, 255, 90))
            end do
            call draw_caret(self, p, x0, y0)
        end do
        call page_view_end(self%pv)
    end subroutine docx_kind_view

    subroutine track_pointer(self)
        !! Press, drag, double and triple click on the pages into the selection;
        !! Shift with a press extends it.
        class(docx_kind_t), intent(inout) :: self
        type(place_t) :: at
        associate (ev => self%pv%events)
            if (self%pv%pointer_page == 0) return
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
        end associate
    end subroutine track_pointer

    subroutine ensure_picture(self, k)
        !! Image k decoded once (PNG or JPEG through fortimg).
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: k
        character(len=:), allocatable :: data
        type(status_t) :: st
        type(image_t) :: img
        integer :: status, x, y
        if (self%pictures(k)%tried) return
        self%pictures(k)%tried = .true.
        call package_part(self%doc%pkg, trim(self%lay%images(k)), data, st)
        if (.not. st%ok()) return
        call image_decode(str_to_bytes(data), img, status, upright=.true.)
        if (status /= 0) return
        call image_convert(img, 4)
        allocate (self%pictures(k)%rgba(img%width, img%height))
        do y = 1, img%height
            do x = 1, img%width
                self%pictures(k)%rgba(x, y) = ui_rgba(b(img%pixels(1, x, y)), b(img%pixels(2, x, y)), &
                    b(img%pixels(3, x, y)), b(img%pixels(4, x, y)))
            end do
        end do
        self%pictures(k)%ok = .true.
    end subroutine ensure_picture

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

    integer(int32) function colour(rgb) result(c)
        integer, intent(in) :: rgb
        c = ui_rgba(iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255))
    end function colour

    function docx_kind_commands(self) result(cmds)
        class(docx_kind_t), intent(in) :: self
        type(command_t), allocatable :: cmds(:)
        type(rprops_t) :: rp
        allocate (cmds(30))
        cmds(1) = command_t(id="view.zoom_in", label="Zoom in", icon="zoom-in", shortcut="mod+=")
        cmds(2) = command_t(id="view.zoom_out", label="Zoom out", icon="zoom-out", shortcut="mod+-")
        cmds(3) = command_t(id="view.fit_width", label="Fit width", icon="zoom-fit-best", &
            shortcut="mod+0")
        cmds(4) = command_t(id="go.previous_page", label="Previous page", icon="go-up", &
            shortcut="PageUp")
        cmds(5) = command_t(id="go.next_page", label="Next page", icon="go-down", shortcut="PageDown")
        cmds(6) = command_t(id="go.first_page", label="First page", icon="go-top", shortcut="mod+Home")
        cmds(7) = command_t(id="edit.copy", label="Copy", icon="edit-copy", shortcut="mod+c")
        cmds(8) = command_t(id="edit.select_all", label="Select all", icon="edit-select-all", &
            shortcut="mod+a")
        cmds(7)%enabled = self%anchor%item /= self%focus%item .or. self%anchor%byte /= self%focus%byte
        cmds(9) = command_t(id="view.markup", label="Show changes", icon="document-edit")
        cmds(9)%checked = self%markup
        cmds(10) = command_t(id="edit.undo", label="Undo", icon="edit-undo", shortcut="mod+z")
        cmds(10)%enabled = self%n_undo > 0
        cmds(11) = command_t(id="edit.redo", label="Redo", icon="edit-redo", shortcut="mod+shift+z")
        cmds(11)%enabled = self%n_redo > 0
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
        cmds(29)%enabled = self%focus_para > 0
        cmds(30) = command_t(id="file.export_pdf", label="Export PDF", icon="document-export")
        cmds(14:16)%enabled = self%anchor_para /= self%focus_para .or. self%anchor_index /= self%focus_index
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
        integer :: k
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
        case ("edit.copy")
            call ui_clipboard_set(selection_text(self%doc, self%lay, self%anchor, self%focus))
        case ("view.markup")
            self%markup = .not. self%markup
            call relayout(self)
        case ("edit.select_all")
            call document_range(self%lay, self%anchor, self%focus)
        case ("edit.undo")
            call undo_step(self, self%undo, self%n_undo, self%redo, self%n_redo)
        case ("edit.redo")
            call undo_step(self, self%redo, self%n_redo, self%undo, self%n_undo)
        case ("edit.paste")
            call edit(self, "type", ui_clipboard_text())
        case ("file.save")
            call self%save(self%path, st)
        case ("file.export_pdf")
            ! next to the document, as FILE.pdf
            out = self%path
            k = index(out, ".", back=.true.)
            if (k > index(out, "/", back=.true.)) out = out(1:k - 1)
            call export_pdf(self%doc, self%lay, out // ".pdf", st)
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
            call format(self, "b", merge("0", " ", rp%bold == 1))
        case ("format.italic")
            rp = start_rp(self)
            call format(self, "i", merge("0", " ", rp%italic == 1))
        case ("format.underline")
            rp = start_rp(self)
            call format(self, "u", merge("none  ", "single", rp%underline > 0))
        case ("format.style.normal")
            call format(self, "pStyle", "")
        case ("format.style.heading1", "format.style.heading2", "format.style.heading3")
            call format(self, "pStyle", "Heading" // id(len(id):len(id)))
        case default
            st = status_fail(STD_ERR_FORMAT, "unknown command " // id)
        end select
    end subroutine docx_kind_run

    subroutine relayout(self)
        !! The pages again after a change of view or text; the selection is cleared.
        class(docx_kind_t), intent(inout) :: self
        type(ui_measurer_t) :: m
        call layout_document(self%doc, m, self%lay, self%markup)
        if (allocated(self%order)) deallocate (self%order, self%start)
        call sort_items(self)
        if (size(self%pictures) /= self%lay%n_images) then
            deallocate (self%pictures)
            allocate (self%pictures(self%lay%n_images))
        end if
        self%anchor = place_t()
        self%focus = place_t()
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
        call page_view_go(self%pv, self%lay%items(a%item)%page)
    end function docx_kind_find

    ! --- editing -----------------------------------------------------------------

    subroutine docx_kind_save(self, path, st)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: path
        type(status_t), intent(out) :: st
        call docx_save(self%doc, path, st)
        if (st%ok()) self%modified = .false.
    end subroutine docx_kind_save

    subroutine take_keys(self)
        !! This frame's keys at the caret: typing, Tab, Enter (Shift for a line
        !! break), Backspace, Delete, arrows, Home and End (Shift extends the
        !! selection).
        class(docx_kind_t), intent(inout) :: self
        type(key_press_t), allocatable :: presses(:)
        integer :: n, k
        logical :: shift
        call canvas_keys(presses, n)
        do k = 1, n
            associate (p => presses(k))
                shift = iand(p%mods, MOD_SHIFT) /= 0
                select case (p%key)
                case (KEY_NONE)
                    if (iand(p%mods, MOD_CTRL + MOD_META) == 0 .and. p%code >= 32 .and. p%code /= 127) &
                        call edit(self, "type", utf8_encode(p%code))
                case (KEY_SPACE)
                    call edit(self, "type", " ")
                case (KEY_TAB)
                    if (.not. to_cell(self, merge(-1, 1, shift))) call edit(self, "type", achar(9))
                case (KEY_ENTER)
                    if (shift) then
                        call edit(self, "type", achar(10))
                    else
                        call edit(self, "split", "")
                    end if
                case (KEY_BACKSPACE)
                    call edit(self, "back", "")
                case (KEY_DELETE)
                    call edit(self, "forward", "")
                case (KEY_ARROW_LEFT)
                    call step(self, -1, shift)
                case (KEY_ARROW_RIGHT)
                    call step(self, 1, shift)
                case (KEY_ARROW_UP)
                    call move_caret(self, line_place(self, self%focus, -1), shift)
                case (KEY_ARROW_DOWN)
                    call move_caret(self, line_place(self, self%focus, 1), shift)
                case (KEY_HOME)
                    call move_caret(self, line_end(self, self%focus, -1), shift)
                case (KEY_END)
                    call move_caret(self, line_end(self, self%focus, 1), shift)
                end select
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
        integer :: para, index, part, para_b, index_b
        character(len=:), allocatable :: before
        call sync(self)
        if (self%focus_para == 0) return
        if (.not. allocated(self%author)) self%author = author_name()
        a = docx_place_at(self%doc, self%anchor_para, self%anchor_index)
        b = docx_place_at(self%doc, self%focus_para, self%focus_index)
        if (self%focus_para < self%anchor_para .or. (self%focus_para == self%anchor_para .and. &
            self%focus_index < self%anchor_index)) then
            a = docx_place_at(self%doc, self%focus_para, self%focus_index)
            b = docx_place_at(self%doc, self%anchor_para, self%anchor_index)
        end if
        if (a%para == 0) a = b
        part = self%doc%paras(a%para)%part
        before = self%doc%parts(part)%xml%text
        para = a%para
        index = docx_place_index(self%doc, a)
        if (same_place(self, a, b)) then
            ! no selection: Backspace and Delete take one character
            if (what == "back") then
                if (index > 0) then
                    a = docx_place_at(self%doc, para, prior(self, para, index))
                else if (para > 1) then
                    a = docx_place_at(self%doc, para - 1, para_length(self, para - 1))
                else
                    return
                end if
                para = a%para
                index = docx_place_index(self%doc, a)
            else if (what == "forward") then
                if (index < para_length(self, para)) then
                    b = docx_place_at(self%doc, para, following(self, para, index))
                else if (para < self%doc%n_paras) then
                    b = edit_place_t(para + 1, 0, 0)
                else
                    return
                end if
            end if
        end if
        if (.not. same_place(self, a, b)) then
            para_b = b%para
            index_b = docx_place_index(self%doc, b)
            if (self%tracking) then
                call docx_delete(self%doc, a, b, st, author=self%author)
            else
                call docx_delete(self%doc, a, b, st)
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
            a = docx_place_at(self%doc, para, index)
        end if
        select case (what)
        case ("type")
            if (len(text) > 0) then
                if (self%tracking) then
                    call docx_insert(self%doc, a, text, st, author=self%author)
                else
                    call docx_insert(self%doc, a, text, st)
                end if
                index = index + len(text)
            end if
        case ("split")
            if (self%tracking) then
                call docx_split(self%doc, a, st, author=self%author)
            else
                call docx_split(self%doc, a, st)
            end if
            para = para + 1
            index = 0
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, self%doc%parts(part)%name, before, &
            self%anchor_para, self%anchor_index)
        self%n_redo = 0
        self%modified = .true.
        call relayout(self)
        call set_caret(self, para, index)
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
        u = from(n_from)
        n_from = n_from - 1
        do part = 1, self%doc%n_parts
            if (self%doc%parts(part)%name == u%part) exit
        end do
        if (part > self%doc%n_parts) return
        call sync(self)
        call push_undo(to, n_to, u%part, self%doc%parts(part)%xml%text, self%focus_para, self%focus_index)
        call docx_restore(self%doc, u%part, u%text, st)
        self%modified = .true.
        call relayout(self)
        call set_caret(self, u%para, u%index)
    end subroutine undo_step

    subroutine push_undo(stack, n, part, text, para, index)
        type(undo_t), allocatable, intent(inout) :: stack(:)
        integer, intent(inout) :: n
        character(*), intent(in) :: part, text
        integer, intent(in) :: para, index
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
            end do
            call move_alloc(grown, stack)
        end if
        n = n + 1
        stack(n)%part = part
        stack(n)%text = text
        stack(n)%para = para
        stack(n)%index = index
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
        k = docx_place_index(self%doc, edit_of(self, at))
    end function edit_of_index

    logical function same_place(self, a, b)
        class(docx_kind_t), intent(in) :: self
        type(edit_place_t), intent(in) :: a, b
        same_place = a%para == b%para .and. docx_place_index(self%doc, a) == docx_place_index(self%doc, b)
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
                lo = docx_place_index(self%doc, edit_place_t(para, self%lay%items(i)%run, &
                    self%lay%items(i)%offset))
            end if
            if (lo > index .and. at%item > 0) return
            at = place_t(i, max(0, min(index - lo, len(self%lay%items(i)%text))))
            if (index - lo <= len(self%lay%items(i)%text)) return
        end do
    end function place_of

    function para_flat(self, para) result(s)
        !! A paragraph's text with one byte for each tab, break or picture.
        class(docx_kind_t), intent(in) :: self
        integer, intent(in) :: para
        character(len=:), allocatable :: s
        integer :: j
        s = ""
        do j = self%doc%paras(para)%first_run, self%doc%paras(para)%first_run + self%doc%paras(para)%n_runs - 1
            if (self%doc%runs(j)%kind == RUN_TEXT) then
                s = s // self%doc%runs(j)%text
            else
                s = s // achar(9)
            end if
        end do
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

    real function caret_dx(self, at) result(dx)
        !! The caret's distance from the start of its item.
        class(docx_kind_t), intent(inout) :: self
        type(place_t), intent(in) :: at
        dx = 0.0
        if (at%byte <= 0) return
        associate (it => self%lay%items(at%item))
            dx = self%m%advance(trim(it%family), it%bold, it%italic, it%size, it%text(1:min(at%byte, len(it%text))))
        end associate
    end function caret_dx

    subroutine draw_caret(self, page, x0, y0)
        !! The caret as a thin bar where nothing is selected.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: page
        real, intent(in) :: x0, y0
        if (self%focus%item == 0) return
        if (self%focus%item /= self%anchor%item .or. self%focus%byte /= self%anchor%byte) return
        associate (it => self%lay%items(self%focus%item))
            if (it%page /= page) return
            call canvas_rect(x0 + it%x + caret_dx(self, self%focus), y0 + it%y - 0.95 * it%size, &
                max(0.6, 1.0 / self%pv%zoom), 1.2 * it%size, ui_rgba(0, 0, 0))
        end associate
    end subroutine draw_caret

    type(rprops_t) function start_rp(self) result(rp)
        !! The properties of the run where the selection starts.
        class(docx_kind_t), intent(in) :: self
        type(edit_place_t) :: a
        rp = rprops_t()
        if (self%focus_para == 0) return
        if (self%anchor_para < self%focus_para .or. (self%anchor_para == self%focus_para .and. &
            self%anchor_index <= self%focus_index)) then
            a = docx_place_at(self%doc, self%anchor_para, self%anchor_index + 1)
        else
            a = docx_place_at(self%doc, self%focus_para, self%focus_index + 1)
        end if
        if (a%run > 0) rp = self%doc%runs(a%run)%rp
    end function start_rp

    subroutine format(self, name, value)
        !! Run property `name` set to `value` ("" or blank for on) on the
        !! selection, or with name "pStyle" the paragraph style `value` on
        !! the paragraphs of the selection, as one undo step.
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
        part = self%doc%paras(pa)%part
        before = self%doc%parts(part)%xml%text
        if (name == "pStyle") then
            do k = pa, pb
                if (self%doc%paras(k)%part == part) call docx_para_style(self%doc, k, value, st)
                if (.not. st%ok()) exit
            end do
        else
            call docx_format(self%doc, docx_place_at(self%doc, pa, ia), docx_place_at(self%doc, pb, ib), &
                name, trim(value), st)
        end if
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        if (self%doc%parts(part)%xml%text == before) return
        call push_undo(self%undo, self%n_undo, self%doc%parts(part)%name, before, self%anchor_para, &
            self%anchor_index)
        self%n_redo = 0
        self%modified = .true.
        ia = self%anchor_index
        ib = self%focus_index
        pa = self%anchor_para
        pb = self%focus_para
        call relayout(self)
        call move_to(self, pa, ia, .false.)
        call move_to(self, pb, ib, .true.)
    end subroutine format

    subroutine review(self, accept, all)
        !! Tracked changes accepted or rejected in the paragraphs of the
        !! selection or everywhere, as one undo step.
        class(docx_kind_t), intent(inout) :: self
        logical, intent(in) :: accept, all
        type(status_t) :: st
        type(docx_t), allocatable :: old
        integer :: pa, pb, k
        call sync(self)
        pa = min(self%anchor_para, self%focus_para)
        pb = max(self%anchor_para, self%focus_para)
        if (.not. all .and. pa == 0) return
        allocate (old, source=self%doc)
        if (all) then
            call docx_review(self%doc, accept, 0, 0, st)
        else
            call docx_review(self%doc, accept, pa, pb, st)
        end if
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        ! every part that changed is one entry; undo restores them in turn
        do k = 1, old%n_parts
            if (k > self%doc%n_parts) exit
            if (old%parts(k)%xml%text == self%doc%parts(k)%xml%text) cycle
            call push_undo(self%undo, self%n_undo, old%parts(k)%name, old%parts(k)%xml%text, &
                self%focus_para, self%focus_index)
        end do
        self%n_redo = 0
        self%modified = .true.
        call relayout_kept(self)
    end subroutine review

    subroutine relayout_kept(self)
        !! The pages again with the caret kept where it was in the document.
        class(docx_kind_t), intent(inout) :: self
        integer :: para, index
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

    logical function in_table(self)
        class(docx_kind_t), intent(in) :: self
        in_table = .false.
        if (self%focus_para < 1 .or. self%focus_para > self%doc%n_paras) return
        in_table = docx_next_cell(self%doc, self%focus_para, 1) > 0 .or. &
            docx_next_cell(self%doc, self%focus_para, -1) > 0
    end function in_table

    logical function to_cell(self, dir) result(moved)
        !! Tab in a table: the caret to the next (dir 1) or previous (-1)
        !! cell; Tab in the last cell adds a row, as in Word.
        class(docx_kind_t), intent(inout) :: self
        integer, intent(in) :: dir
        integer :: k
        moved = .false.
        call sync(self)
        if (.not. in_table(self)) return
        moved = .true.
        k = docx_next_cell(self%doc, self%focus_para, dir)
        if (k == 0 .and. dir > 0) then
            call table_edit(self, "table.insert_row_below")
            k = docx_next_cell(self%doc, self%focus_para, dir)
        end if
        if (k > 0) call set_caret(self, k, 0)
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
        before = self%doc%parts(part)%xml%text
        ! after a deleted row the caret goes to the cell before it
        prev = docx_next_cell(self%doc, para, -1)
        select case (id)
        case ("table.insert_row_above")
            call docx_insert_row(self%doc, para, .false., st)
        case ("table.insert_row_below")
            call docx_insert_row(self%doc, para, .true., st)
        case ("table.delete_row")
            call docx_delete_row(self%doc, para, st)
        end select
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, self%doc%parts(part)%name, before, para, index)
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
        n = count_of(self%doc%parts(part)%xml%text) - count_of(before)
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
        if (self%focus_para == 0) return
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
        para = self%focus_para
        offset = self%focus_index
        part = self%doc%paras(para)%part
        before = self%doc%parts(part)%xml%text
        call docx_insert_picture(self%doc, docx_place_at(self%doc, para, offset), bytes, ext, cx, cy, st)
        if (.not. st%ok()) then
            self%message = st%message
            return
        end if
        call push_undo(self%undo, self%n_undo, self%doc%parts(part)%name, before, para, offset)
        self%n_redo = 0
        self%modified = .true.
        call relayout(self)
        call set_caret(self, para, offset + 1)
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

end module office_docx
