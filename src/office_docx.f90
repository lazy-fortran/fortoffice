module office_docx
    !! The Word document kind: a docx file read by fortooxml, laid out into
    !! pages and shown in FortUI's page view. It offers view and navigation
    !! commands; editing commands come with fortooxml's edits.
    use iso_fortran_env, only: int8, int32, int64
    use fortstd, only: status_t, status_fail, STD_ERR_FORMAT, str_to_bytes
    use forthost, only: kind_t, command_t
    use fortooxml, only: docx_t, docx_open_file, package_part
    use fortimg, only: image_t, image_decode, image_convert
    use fortui, only: page_view_t, page_view_begin, page_view_end, page_view_origin, page_view_go, &
        page_view_zoom, canvas_run, canvas_rect, canvas_image, ui_rgba, ui_clipboard_set, ui_time, &
        MOD_SHIFT
    use office_layout, only: layout_t, layout_document, ITEM_TEXT, ITEM_RECT, ITEM_IMAGE
    use office_measure, only: ui_measurer_t
    use office_select, only: place_t, box_t, hit_place, word_range, paragraph_range, &
        document_range, selection_text, selection_boxes, find_next
    implicit none
    private

    type :: picture_t
        integer(int32), allocatable :: rgba(:, :)
        logical :: tried = .false., ok = .false.
    end type picture_t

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
    contains
        procedure :: open => docx_kind_open
        procedure :: view => docx_kind_view
        procedure :: commands => docx_kind_commands
        procedure :: run => docx_kind_run
        procedure :: find => docx_kind_find
    end type docx_kind_t

    public :: make_docx_kind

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
        call page_view_begin(id, self%pv, self%lay%pages(:)%w, self%lay%pages(:)%h)
        call track_pointer(self)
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
        allocate (cmds(9))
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
        cmds(3)%checked = self%pv%fit_width
        cmds(4)%enabled = self%pv%page > 1
        cmds(5)%enabled = self%pv%page < self%pv%count
    end function docx_kind_commands

    subroutine docx_kind_run(self, id, st)
        class(docx_kind_t), intent(inout) :: self
        character(*), intent(in) :: id
        type(status_t), intent(out) :: st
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
        case default
            st = status_fail(STD_ERR_FORMAT, "unknown command " // id)
        end select
    end subroutine docx_kind_run

    subroutine relayout(self)
        !! The pages again after a change of view; the selection is cleared.
        class(docx_kind_t), intent(inout) :: self
        type(ui_measurer_t) :: m
        call layout_document(self%doc, m, self%lay, self%markup)
        if (allocated(self%order)) deallocate (self%order, self%start)
        call sort_items(self)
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

end module office_docx
