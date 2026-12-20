module office_layout
    !! Pages of a Word document laid out as Word does: lines filled greedily
    !! word by word, paragraph indents, spacing and line rules, list labels,
    !! tables with grid columns, shading and borders, inline images, headers
    !! and footers. Text is measured by a `measurer_t`, so the same layout
    !! serves the desktop (fortfont), a browser host and tests. Every text item
    !! is anchored to its paragraph, run and byte offset, the place an edit
    !! starts from. Units are points, y grows downwards from the page's top.
    use fortdoc, only: PATH_MOVE, PATH_LINE, PATH_CUBIC, PATH_CLOSE, PATH_FILL_NONE, PATH_FILL_DARKEN, &
        PATH_FILL_DARKEN_LESS, PATH_FILL_LIGHTEN, PATH_FILL_LIGHTEN_LESS
    use fortdoc, only: effect_t, cell_look_t
    use office_looks, only: cell_look
    use fortdoc, only: shape_t, gradient_t, slide_t, PATH_FILL_NORM, SHAPE_PICTURE, SHAPE_RECT, SHAPE_CHART, SHAPE_LINE, SHAPE_TABLE, SHAPE_GROUP, ANCHOR_MIDDLE, ANCHOR_BOTTOM, sheet_t, HALIGN_GENERAL, &
        HALIGN_LEFT, HALIGN_CENTER, HALIGN_RIGHT, CELL_NUMBER, CELL_STRING, CELL_BOOL, CELL_ERROR
    use fortooxml, only: document_t, section_t, rprops_t, table_t, row_t, border_t, UNSET, RUN_TEXT, &
        RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK, RUN_IMAGE, RUN_BOX, RUN_MATH, CHANGE_INSERT, &
        CHANGE_DELETE, BLOCK_PARA, BLOCK_TABLE, ALIGN_CENTER, &
        ALIGN_RIGHT, ALIGN_BOTH, LINE_EXACT, LINE_AT_LEAST, LINE_AUTO, VMERGE_CONTINUE, WIDTH_TWIPS, WIDTH_PCT, docx_font_alternative, &
        EDGE_TOP, EDGE_LEFT, EDGE_BOTTOM, EDGE_RIGHT, BORDER_NONE, BORDER_DOUBLE, BORDER_DOTTED, &
        BORDER_DASHED, CELL_TOP, CELL_CENTER, CELL_BOTTOM, border_weight, docx_font, docx_font_ea, docx_font_ea_default, docx_font_cs
    use office_measurer, only: measurer_t
    use fortfont_find, only: font_substitutes
    use office_bidi, only: is_rtl_char, is_strong_ltr, rtl_visual
    use office_math, only: mbox_t, math_equation, math_family, MOP_TEXT, MOP_RULE
    implicit none
    private

    public :: measurer_t

    integer, parameter, public :: ITEM_TEXT = 1, ITEM_RECT = 2, ITEM_IMAGE = 3, ITEM_PATH = 4
    ! a spreadsheet cell's area, drawn as nothing, for pointing at the cell
    ! (`run` its row, `offset` its column)
    integer, parameter, public :: ITEM_CELL = 5


    type, public :: item_t
        !! Text: baseline starts at (x, y), `w` its advance, `size` in points.
        !! Rectangles and images: top left (x, y), size w by h.
        integer :: kind = ITEM_TEXT, page = 0
        real :: x = 0.0, y = 0.0, w = 0.0, h = 0.0, size = 0.0
        character(len=64) :: family = ""
        logical :: bold = .false., italic = .false., underline = .false., strike = .false.
        logical :: kern = .false.     ! with the font's pair kerning
        real :: scale = 1.0           ! width of the characters, 1 as designed
        integer :: color = 0          ! 0xRRGGBB
        character(len=:), allocatable :: text
        integer :: para = 0, run = 0, offset = 0, image = 0
        ! images: the cropped share of each edge, left, top, right, bottom
        real :: crop(4) = 0.0
        ! drawn before the other items of its page (shading, pictures behind text)
        logical :: behind = .false.
        ! text: a glyph of the font by its index, drawn for `text` (math)
        integer :: glyph = 0
        ! on a slide: the click that shows it and the one that removes it
        ! (0: shown from the start, never removed)
        integer :: appear = 0, leave = 0
        ! on a slide: the shape it belongs to (the outermost group's), whose
        ! animation effects move it
        integer :: shape = 0
        ! a path: its points in points on the page, the first point of each
        ! of its subpaths and whether that one is closed; filled in `color`
        ! (-1 none), stroked in `line` (-1 none) `line_w` points wide
        real, allocatable :: pts(:, :)
        integer, allocatable :: starts(:)
        logical, allocatable :: shut(:)
        integer :: line = -1
        real :: line_w = 0.0
        ! the fill's opacity (rectangles and paths; 1 opaque)
        real :: opacity = 1.0
        ! turned clockwise by this many degrees: text about its start, a
        ! picture about its centre
        integer :: turn = 0
        ! a picture that plays a video or sound in slide shows: its part,
        ! whether it is a video and whether it starts by itself
        character(len=:), allocatable :: media
        logical :: video = .false., autoplay = .false.
    end type item_t

    type, public :: page_t
        real :: w = 595.3, h = 841.9
        integer :: section = 1          ! the section whose header and footer it shows
        logical :: first = .false.      ! the section's first page
        integer :: number = 0           ! its page number, as fields show it
        integer :: steps = 0            ! a slide's clicks of builds
        ! a hidden slide: shown in the editor, left out of slide shows and PDFs
        logical :: hidden = .false.
        ! the workbook sheet a page prints (0 for none)
        integer :: sheet = 0
        ! how a slide comes on in a show ("" or "cut": at once) and in how
        ! many milliseconds
        character(len=16) :: transition = ""
        integer :: transition_ms = 0
        ! a slide: its index, the click of its builds the page shows, the
        ! transition's direction and whether it goes through black, after
        ! how many ms a show goes on by itself (-1 on a click only) and the
        ! slide's animation effects
        integer :: slide = 0, step = 0, advance_ms = -1
        character(len=16) :: transition_dir = ""
        logical :: through_black = .false.
        type(effect_t), allocatable :: effects(:)
    end type page_t

    type, public :: layout_t
        type(page_t), allocatable :: pages(:)
        type(item_t), allocatable :: items(:)
        integer :: n_items = 0
        ! a presentation: each shape's frame (x, y, width, height in points)
        ! and whether its show starts again after the last slide
        real, allocatable :: boxes(:, :)
        logical :: loop = .false.
        ! each shape's name, which a morph transition matches across slides
        character(len=64), allocatable :: names(:)
        ! Image parts in order of first use; items refer to them by index.
        character(len=1024), allocatable :: images(:)
        integer :: n_images = 0
        ! Lines as laid out: first item, top and bottom in the flow's units;
        ! a table row splits across pages between them.
        ! the page each footnote is set on (0 for none), by note
        integer, allocatable :: note_page(:)
        integer, allocatable :: line_first(:), line_para(:)
        real, allocatable :: line_top(:), line_bottom(:)
        integer :: n_lines = 0
    end type layout_t

    type :: piece_t
        !! A word with its trailing spaces, a tab, a break or an image.
        integer :: kind = RUN_TEXT, run = 0, offset = 0
        ! the paragraph the run belongs to: a later one where paragraphs join
        integer :: para = 0
        ! width of the hyphen that ends a word broken at the line's end
        real :: hyphen_w = 0.0
        character(len=:), allocatable :: text
        real :: w = 0.0, space = 0.0
        ! width of closing punctuation that may stand past the right margin
        real :: hang = 0.0
        ! no line break before this piece: it goes on a word of the run before
        logical :: glued = .false.
        logical :: display = .false.        ! a display equation, a line of its own
        ! a line may break after this piece although no space follows (hyphen)
        logical :: opens = .false.
        integer :: spaces = 0
        real :: size = 0.0, shift = 0.0, ascent = 0.0, height = 0.0, img_h = 0.0
        logical :: label = .false.
        ! the family of Chinese, Japanese and Korean text, "" for the run's
        character(len=64) :: family = ""
        ! Arabic or Hebrew, its text shaped and in visual order
        logical :: rtl = .false.
    end type piece_t

    type :: lines_t
        !! Lines of one paragraph: pieces, start, ascent and height, and
        !! whether a line or page break ends them.
        integer :: n = 0
        integer, allocatable :: first(:), last(:)
        real, allocatable :: x(:), asc(:), h(:)
        ! the height that must fit on the page: a multiple's leading below
        ! the last line may reach past the margin
        real, allocatable :: fit(:)
        ! the line's right edge in the flow, and the space skipped above it
        ! to pass a picture that text wraps around
        real, allocatable :: right(:), dy(:)
        logical, allocatable :: hard(:), page(:), col(:)
    end type lines_t

    type :: flow_t
        !! Where a list of blocks is being laid out.
        real :: x0 = 0.0, width = 0.0, y = 0.0, top = 0.0, bottom = 1.0e9
        ! a table cell's left edge: Word does not draw a list label left of it
        real :: clip_left = -1.0e9
        integer :: page = 1
        logical :: paging = .true., at_top = .true.
        ! the page began at an automatic break: space before is dropped there
        logical :: soft_top = .false.
        real :: page_w = 595.3, page_h = 841.9
        ! the section's text area across the page, for anchored pictures
        real :: margin_l = 72.0, margin_r = 72.0
        ! paragraph borders of the last paragraph, its bottom line item and
        ! where its box ended, so that equal borders join into one box
        type(border_t) :: last_border(5)
        logical :: last_bordered = .false.
        integer :: last_bottom_item = 0, last_box_page = 0
        real :: last_box_end = 0.0
        ! columns: their number, the current one, width, gap, the first
        ! column's left edge and the top where columns start on this page
        integer :: ncol = 1, col = 1, section = 1
        ! body top and bottom of the pages after a section's first page
        real :: rest_top = 72.0, rest_bottom = 770.0
        ! height of the footnotes reserved on this page, with their separator
        real :: notes_h = 0.0
        real :: col_w = 468.0, col_gap = 36.0, col_left = 72.0, col_top = 72.0
        character(len=64) :: last_style = ""
        real :: last_after = 0.0
        logical :: last_contextual = .false.
        ! the abstract list of the last paragraph (-1 none) and whether its
        ! space after was HTML's automatic one
        integer :: last_list = -1
        logical :: last_auto_after = .false.
        logical :: cell = .false.          ! a table cell's
    end type flow_t

    ! What page fields show while a page's header and footer are laid out.
    integer, save :: field_page = 1, field_pages = 1, field_section_pages = 1
    character(len=16), save :: field_format = "decimal"
    ! vertical merges by grid column: the merged text's height, the top and
    ! page of its first row
    real, save :: merge_need(64) = 0.0, merge_top(64) = 0.0
    integer, save :: merge_page(64) = 0
    ! a vertical merge's items, placed at its top until its height is known,
    ! and its vertical alignment (0 top, 0.5 middle, 1 bottom)
    integer, save :: merge_items(2, 64) = 0
    real, save :: merge_align(64) = 0.0
    real, parameter :: NOTE_SEPARATOR = 12.0
    ! Floating pictures that text wraps around, in page coordinates with the
    ! space kept free: page, left, right, top, bottom and the side text takes
    ! ("bothSides", "left", "right", "largest", "none" for top and bottom).
    integer, parameter :: MAX_WRAPS = 512
    integer, save :: n_wraps = 0, wrap_page(MAX_WRAPS) = 0
    real, save :: wrap_box(4, MAX_WRAPS) = 0.0
    character(len=16), save :: wrap_side(MAX_WRAPS) = ""
    logical, save :: wrap_table(MAX_WRAPS) = .false.      ! a floating table's
    ! markup view: deletions shown struck, insertions underlined, comments marked
    logical, save :: markup = .false.     ! the footnote separator's paragraph

    public :: layout_document, layout_slides, layout_builds, layout_sheets, text_family, picture_size

    type :: header_part_t
        character(len=:), allocatable :: s
    end type header_part_t

contains

    subroutine layout_document(d, m, L, show_markup)
        !! The pages of a document, its final text, or with `show_markup` its
        !! tracked changes and comments marked as Word's markup view shows them.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(out) :: L
        logical, intent(in), optional :: show_markup
        type(flow_t) :: f
        integer :: s, first, last, shown, p, n
        markup = .false.
        if (present(show_markup)) markup = show_markup
        n_wraps = 0
        allocate (L%pages(1), L%items(1024), L%images(8))
        allocate (L%line_first(256), L%line_para(256), L%line_top(256), L%line_bottom(256))
        allocate (L%note_page(max(1, d%n_notes)))
        L%note_page = 0
        first = 1
        do s = 1, size(d%sections)
            if (s > 1 .and. trim(d%sections(s)%start) == "continuous") then
                ! the section goes on on the same page, its columns start here
                call section_flow(d%sections(s), f, continued=.true.)
                f%section = s
                call furniture_room(d, m, d%sections(s), f, .false.)
            else
                if (s > 1) call new_page(L, f, hard=.true.)
                call section_flow(d%sections(s), f)
                f%section = s
                call furniture_room(d, m, d%sections(s), f, .true.)
                L%pages(f%page) = page_t(w=f%page_w, h=f%page_h, section=s, first=.true.)
            end if
            last = min(d%sections(s)%last_block, size(d%body))
            if (s == size(d%sections)) last = size(d%body)
            shown = last
            ! an empty paragraph that only carries the break to a continuous
            ! section takes no room, its spacing neither
            if (s < size(d%sections) .and. last >= first) then
                if (trim(d%sections(s + 1)%start) == "continuous" .and. &
                    d%blocks(d%body(last))%kind == BLOCK_PARA) then
                    if (d%paras(d%blocks(d%body(last))%index)%n_runs == 0 .and. &
                        len(d%paras(d%blocks(d%body(last))%index)%label) == 0) shown = last - 1
                end if
            end if
            if (shown >= first) then
                if (f%ncol > 1 .and. s < size(d%sections)) then
                    if (trim(d%sections(s + 1)%start) == "continuous") then
                        call balanced_columns(d, m, L, f, d%body(first:shown))
                    else
                        call layout_blocks(d, m, L, f, d%body(first:shown))
                    end if
                else
                    call layout_blocks(d, m, L, f, d%body(first:shown))
                end if
            end if
            first = last + 1
        end do
        call endnotes(d, m, L, f)
        n = size(L%pages)
        call number_pages(d, L)
        call place_footnotes(d, m, L)
        do p = 1, n
            field_page = L%pages(p)%number
            field_pages = n
            field_section_pages = count(L%pages(:)%section == L%pages(p)%section)
            field_format = d%sections(L%pages(p)%section)%page_format
            call page_furniture(d, m, L, d%sections(L%pages(p)%section), p, L%pages(p)%first, &
                d%even_odd .and. mod(L%pages(p)%number, 2) == 0)
        end do
        field_format = "decimal"
        if (markup .and. d%n_comments > 0) call comment_balloons(d, m, L)
        call put_behind(L)
        call clip_to_pages(L)
    end subroutine layout_document

    recursive subroutine comment_balloons(d, m, L)
        !! The markup view's comments in a pane right of each page: each in a
        !! box at the height of the text it comments on (below the box before
        !! it), with its author, and a line from that text to the pane.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        real, parameter :: PANE = 200.0, PAD = 6.0
        integer, allocatable :: at(:)
        real, allocatable :: page_w(:)
        integer :: k, i, p, first
        real :: y, bottom, top, x_end
        type(flow_t) :: nf
        type(rprops_t) :: rp
        ! each comment's first item in the text
        allocate (at(d%n_comments))
        at = 0
        do i = 1, L%n_items
            if (L%items(i)%kind /= ITEM_TEXT .or. L%items(i)%run < 1) cycle
            if (L%items(i)%run > d%n_runs) cycle
            k = d%runs(L%items(i)%run)%comment
            if (k < 1 .or. k > d%n_comments) cycle
            if (at(k) == 0) at(k) = i
        end do
        if (all(at == 0)) return
        page_w = L%pages(:)%w
        do p = 1, size(L%pages)
            call add_rect(L, p, page_w(p), 0.0, PANE, L%pages(p)%h, int(z'F3F3F3'), behind=.true.)
            L%pages(p)%w = page_w(p) + PANE
        end do
        rp%size = 16
        rp%bold = 1
        rp%color = int(z'444444')
        do p = 1, size(L%pages)
            bottom = 0.0
            do k = 1, d%n_comments
                if (at(k) == 0) cycle
                if (L%items(at(k))%page /= p) cycle
                if (.not. allocated(d%comments(k)%blocks)) cycle
                associate (it => L%items(at(k)))
                    top = max(it%y - it%size, bottom + PAD)
                    first = L%n_items + 1
                    ! the author's name, then the comment's paragraphs
                    call add_text(L, p, page_w(p) + PAD + 4.0, top + 4.0 + 8.0, 0.0, 8.0, &
                        text_family(d, m, rp), rp, trim(d%comments(k)%author), 0, 0, 0, m=m)
                    nf = flow_t()
                    nf%paging = .false.
                    nf%page = p
                    nf%x0 = page_w(p) + PAD + 4.0
                    nf%width = PANE - 2.0 * PAD - 8.0
                    nf%y = top + 4.0 + 12.0
                    nf%at_top = .true.
                    call layout_blocks(d, m, L, nf, d%comments(k)%blocks)
                    y = nf%y + 4.0
                    call add_rect(L, p, page_w(p) + PAD, top, PANE - 2.0 * PAD, y - top, int(z'FFF2AB'), &
                        behind=.true.)
                    ! from the commented text to the box
                    x_end = it%x + it%w
                    call add_rect(L, p, x_end, it%y + 2.0, page_w(p) + PAD - x_end, 0.5, int(z'E0B000'))
                    bottom = y
                end associate
                if (first > 0) continue
            end do
        end do
    end subroutine comment_balloons

    subroutine clip_to_pages(L)
        !! Rectangles and pictures cut at their page's edges, as Word prints
        !! shapes that reach past the paper.
        type(layout_t), intent(inout) :: L
        integer :: i, p
        real :: x0, y0, x1, y1, fw, fh
        do i = 1, L%n_items
            associate (it => L%items(i))
                if (it%kind == ITEM_TEXT) cycle
                p = it%page
                if (p < 1 .or. p > size(L%pages)) cycle
                x0 = max(it%x, 0.0)
                y0 = max(it%y, 0.0)
                x1 = min(it%x + it%w, L%pages(p)%w)
                y1 = min(it%y + it%h, L%pages(p)%h)
                if (x0 <= it%x .and. y0 <= it%y .and. x1 >= it%x + it%w .and. y1 >= it%y + it%h) cycle
                if (x1 <= x0 .or. y1 <= y0) then
                    it%w = 0.0
                    it%h = 0.0
                    cycle
                end if
                if (it%kind == ITEM_IMAGE .and. it%w > 0.0 .and. it%h > 0.0) then
                    ! the shown share of the picture, cut on each side
                    fw = (1.0 - it%crop(1) - it%crop(3)) / it%w
                    fh = (1.0 - it%crop(2) - it%crop(4)) / it%h
                    it%crop(1) = it%crop(1) + (x0 - it%x) * fw
                    it%crop(3) = it%crop(3) + (it%x + it%w - x1) * fw
                    it%crop(2) = it%crop(2) + (y0 - it%y) * fh
                    it%crop(4) = it%crop(4) + (it%y + it%h - y1) * fh
                end if
                it%x = x0
                it%y = y0
                it%w = x1 - x0
                it%h = y1 - y0
            end associate
        end do
    end subroutine clip_to_pages

    real function note_height(d, m, f, k) result(h)
        !! Height of note k's blocks in the column of flow f.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(flow_t), intent(in) :: f
        integer, intent(in) :: k
        type(layout_t) :: scratch
        type(flow_t) :: nf
        h = 0.0
        if (.not. allocated(d%notes(k)%blocks)) return
        if (size(d%notes(k)%blocks) == 0) return
        call scratch_layout(scratch)
        allocate (scratch%note_page(1))
        nf = f
        nf%paging = .false.
        nf%y = 0.0
        nf%at_top = .true.
        nf%last_after = 0.0
        call layout_blocks(d, m, scratch, nf, d%notes(k)%blocks)
        h = nf%y
    end function note_height

    recursive subroutine reserve_notes(d, m, L, f, pieces, first, last, line_h)
        !! Footnotes referenced in a line take room at the bottom of its page;
        !! the line goes to the next page when it and its notes do not fit.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        type(piece_t), intent(in) :: pieces(:)
        integer, intent(in) :: first, last
        real, intent(in) :: line_h
        integer :: i, nt
        real :: h
        if (.not. f%paging .or. .not. allocated(L%note_page)) return
        h = 0.0
        do i = first, min(last, size(pieces))
            if (pieces(i)%run < 1) cycle
            nt = d%runs(pieces(i)%run)%note
            if (nt < 1 .or. nt > size(L%note_page)) cycle
            if (d%notes(nt)%endnote .or. L%note_page(nt) > 0) cycle
            h = h + note_height(d, m, f, nt)
        end do
        if (h <= 0.0) return
        if (f%notes_h <= 0.0) h = h + NOTE_SEPARATOR
        if (f%y + line_h > f%bottom - h + 0.01 .and. .not. f%at_top) then
            call new_page(L, f)
            if (f%notes_h <= 0.0 .and. h > 0.0) continue
        end if
        do i = first, min(last, size(pieces))
            if (pieces(i)%run < 1) cycle
            nt = d%runs(pieces(i)%run)%note
            if (nt < 1 .or. nt > size(L%note_page)) cycle
            if (d%notes(nt)%endnote .or. L%note_page(nt) > 0) cycle
            L%note_page(nt) = f%page
        end do
        f%notes_h = f%notes_h + h
        f%bottom = f%bottom - h
    end subroutine reserve_notes

    recursive subroutine place_footnotes(d, m, L)
        !! Each page's footnotes above its bottom margin, under a separator
        !! line, in order of reference.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t) :: nf
        integer :: p, k, first
        real :: total
        if (.not. allocated(L%note_page) .or. d%n_notes == 0) return
        do p = 1, size(L%pages)
            if (.not. any(L%note_page(1:d%n_notes) == p)) cycle
            associate (sec => d%sections(L%pages(p)%section))
                call section_flow(sec, nf)
            end associate
            nf%paging = .false.
            nf%width = nf%col_w
            total = NOTE_SEPARATOR
            do k = 1, d%n_notes
                if (L%note_page(k) == p) total = total + note_height(d, m, nf, k)
            end do
            nf%y = nf%bottom - total
            call add_rect(L, p, nf%x0, nf%y + 0.5 * NOTE_SEPARATOR, 144.0, 0.5, 0)
            nf%y = nf%y + NOTE_SEPARATOR
            nf%at_top = .true.
            nf%last_after = 0.0
            do k = 1, d%n_notes
                if (L%note_page(k) /= p) cycle
                first = L%n_items + 1
                call layout_blocks(d, m, L, nf, d%notes(k)%blocks)
                call move_items(L, first, 0.0, 0.0, p)
            end do
        end do
    end subroutine place_footnotes

    recursive subroutine endnotes(d, m, L, f)
        !! Endnotes after the document's text, under a separator line.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer :: k
        logical :: any_note
        any_note = .false.
        do k = 1, d%n_notes
            if (d%notes(k)%endnote .and. allocated(d%notes(k)%blocks)) then
                if (size(d%notes(k)%blocks) > 0) any_note = .true.
            end if
        end do
        if (.not. any_note) return
        if (f%y + NOTE_SEPARATOR > f%bottom) call new_page(L, f)
        call add_rect(L, f%page, f%x0, f%y + 0.5 * NOTE_SEPARATOR, 144.0, 0.5, 0)
        f%y = f%y + NOTE_SEPARATOR
        f%last_after = 0.0
        do k = 1, d%n_notes
            if (.not. d%notes(k)%endnote .or. .not. allocated(d%notes(k)%blocks)) cycle
            call layout_blocks(d, m, L, f, d%notes(k)%blocks)
        end do
    end subroutine endnotes

    subroutine number_pages(d, L)
        !! Page numbers go on from page to page; a section's first page starts
        !! again where the section asks for it.
        class(document_t), intent(in) :: d
        type(layout_t), intent(inout) :: L
        integer :: p
        do p = 1, size(L%pages)
            if (p == 1) then
                L%pages(p)%number = 1
            else
                L%pages(p)%number = L%pages(p - 1)%number + 1
            end if
            if (L%pages(p)%first .and. d%sections(L%pages(p)%section)%page_start /= UNSET) &
                L%pages(p)%number = d%sections(L%pages(p)%section)%page_start
        end do
    end subroutine number_pages

    function field_value(kind) result(s)
        !! The text of a page field: the page number in the section's format,
        !! the number of pages, or of the section's pages.
        character(*), intent(in) :: kind
        character(len=:), allocatable :: s
        character(len=16) :: buf
        integer :: v
        select case (trim(kind))
        case ("numpages")
            v = field_pages
        case ("sectionpages")
            v = field_section_pages
        case default
            v = field_page
        end select
        select case (trim(field_format))
        case ("lowerRoman", "upperRoman")
            s = roman(v)
            if (trim(field_format) == "lowerRoman") s = lower(s)
        case ("lowerLetter", "upperLetter")
            s = repeat(achar(iachar("A") + mod(v - 1, 26)), (v - 1) / 26 + 1)
            if (trim(field_format) == "lowerLetter") s = lower(s)
        case default
            write (buf, '(i0)') v
            s = trim(buf)
        end select
        if (trim(kind) /= "page") then
            write (buf, '(i0)') v
            s = trim(buf)
        end if
    contains
        function roman(n) result(r)
            integer, intent(in) :: n
            character(len=:), allocatable :: r
            integer, parameter :: VALS(13) = [1000, 900, 500, 400, 100, 90, 50, 40, 10, 9, 5, 4, 1]
            character(len=2), parameter :: SYMS(13) = ["M ", "CM", "D ", "CD", "C ", "XC", "L ", &
                "XL", "X ", "IX", "V ", "IV", "I "]
            integer :: k, rest
            r = ""
            rest = max(1, n)
            do k = 1, 13
                do while (rest >= VALS(k))
                    r = r // trim(SYMS(k))
                    rest = rest - VALS(k)
                end do
            end do
        end function roman
        function lower(t) result(u)
            character(*), intent(in) :: t
            character(len=len(t)) :: u
            integer :: k
            u = t
            do k = 1, len(t)
                if (t(k:k) >= "A" .and. t(k:k) <= "Z") u(k:k) = achar(iachar(t(k:k)) + 32)
            end do
        end function lower
    end function field_value



    recursive subroutine balanced_columns(d, m, L, f, blocks)
        !! Columns of a section that ends at a continuous section break, all
        !! of about the same height when the section fits on its page: the
        !! shortest column height that still holds the text, found by halving.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer, intent(in) :: blocks(:)
        type(flow_t) :: f0
        type(page_t), allocatable :: pages0(:)
        integer :: items0, lines0, images0, k
        real :: lo, hi, mid
        f0 = f
        items0 = L%n_items
        lines0 = L%n_lines
        images0 = L%n_images
        pages0 = L%pages
        call layout_blocks(d, m, L, f, blocks)
        if (size(L%pages) /= size(pages0)) return
        lo = 0.0
        hi = f0%bottom - f0%col_top
        do k = 1, 12
            mid = 0.5 * (lo + hi)
            call attempt(mid)
            if (size(L%pages) == size(pages0) .and. f%col <= f0%ncol) then
                hi = mid
            else
                lo = mid
            end if
        end do
        call attempt(hi)
        ! the next section starts below the longest column
        f%y = f0%col_top
        if (L%n_lines > lines0) f%y = maxval(L%line_bottom(lines0 + 1:L%n_lines))
        f%bottom = f0%bottom
    contains
        recursive subroutine attempt(height)
            real, intent(in) :: height
            L%n_items = items0
            L%n_lines = lines0
            L%n_images = images0
            L%pages = pages0
            f = f0
            f%bottom = f0%col_top + height
            f%rest_bottom = f0%rest_bottom
            call layout_blocks(d, m, L, f, blocks)
        end subroutine attempt
    end subroutine balanced_columns

    subroutine section_flow(sec, f, continued)
        !! The flow of a section's page; `continued` keeps the place on the
        !! current page for a continuous section break.
        type(section_t), intent(in) :: sec
        type(flow_t), intent(inout) :: f
        logical, intent(in), optional :: continued
        real :: y
        logical :: on
        integer :: page
        on = .false.
        if (present(continued)) on = continued
        y = f%y
        page = f%page
        f%page_w = sec%page_w / 20.0
        f%page_h = sec%page_h / 20.0
        f%x0 = sec%left / 20.0
        f%width = (sec%page_w - sec%left - sec%right) / 20.0
        f%margin_l = sec%left / 20.0
        f%margin_r = sec%right / 20.0
        f%top = sec%top / 20.0
        f%bottom = (sec%page_h - sec%bottom) / 20.0
        f%y = f%top
        f%paging = .true.
        f%at_top = .true.
        f%ncol = max(1, sec%columns)
        f%col = 1
        f%col_gap = sec%column_space / 20.0
        f%col_left = f%x0
        f%col_w = (f%width - f%col_gap * (f%ncol - 1)) / real(f%ncol)
        f%width = f%col_w
        f%col_top = f%top
        if (on) then
            f%y = y
            f%page = page
            f%col_top = y
            f%at_top = .false.
        end if
    end subroutine section_flow

    subroutine furniture_room(d, m, sec, f, starts_page)
        !! A header reaching below the top margin moves the body's top down to
        !! its end, as Word does: on the section's first page with its
        !! first-page header, and on the pages after it. Footers reaching above
        !! the bottom margin did not move Word's body in the compared documents.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(section_t), intent(in) :: sec
        type(flow_t), intent(inout) :: f
        logical, intent(in) :: starts_page
        real :: top, bottom, first_top, first_bottom
        top = f%top
        bottom = f%bottom
        f%rest_top = max(top, header_end(sec%header_blocks))
        if (d%even_odd) f%rest_top = max(f%rest_top, header_end(sec%even_header_blocks))
        f%rest_bottom = bottom
        if (sec%title_page) then
            first_top = max(top, header_end(sec%first_header_blocks))
            first_bottom = bottom
        else
            first_top = f%rest_top
            first_bottom = f%rest_bottom
        end if
        if (.not. starts_page) then
            f%top = f%rest_top
            f%bottom = f%rest_bottom
            return
        end if
        f%top = first_top
        f%bottom = first_bottom
        f%y = first_top
        f%col_top = first_top
    contains
        real function header_end(blocks) result(y)
            integer, intent(in) :: blocks(:)
            type(layout_t) :: scratch
            type(flow_t) :: hf
            y = 0.0
            if (size(blocks) == 0) return
            call scratch_layout(scratch)
            call section_flow(sec, hf)
            hf%paging = .false.
            hf%y = sec%header / 20.0
            call layout_blocks(d, m, scratch, hf, blocks)
            y = hf%y
        end function header_end

    end subroutine furniture_room

    subroutine scratch_layout(scratch)
        type(layout_t), intent(out) :: scratch
        allocate (scratch%pages(1), scratch%items(256), scratch%images(8))
        allocate (scratch%line_first(64), scratch%line_para(64), scratch%line_top(64), &
            scratch%line_bottom(64))
    end subroutine scratch_layout

    subroutine page_border(L, sec, p)
        !! The section's page borders, from the page's edge or around the text.
        type(layout_t), intent(inout) :: L
        type(section_t), intent(in) :: sec
        integer, intent(in) :: p
        real :: x0, y0, x1, y1
        if (all(sec%page_border(:)%style == UNSET)) return
        if (sec%border_from_text) then
            x0 = sec%left / 20.0 - sec%page_border(2)%space
            y0 = sec%top / 20.0 - sec%page_border(1)%space
            x1 = (sec%page_w - sec%right) / 20.0 + sec%page_border(4)%space
            y1 = (sec%page_h - sec%bottom) / 20.0 + sec%page_border(3)%space
        else
            x0 = real(sec%page_border(2)%space)
            y0 = real(sec%page_border(1)%space)
            x1 = sec%page_w / 20.0 - sec%page_border(4)%space
            y1 = sec%page_h / 20.0 - sec%page_border(3)%space
        end if
        call hline(L, p, x0, x1, y0, sec%page_border(1))
        call vline(L, p, x0, y0, y1, sec%page_border(2))
        call hline(L, p, x0, x1, y1, sec%page_border(3))
        call vline(L, p, x1, y0, y1, sec%page_border(4))
    end subroutine page_border

    subroutine page_furniture(d, m, L, sec, p, first_page, even)
        !! The section's header at its distance from the top of page p, and
        !! its footer ending at its distance from the bottom; on the section's
        !! first page those of the first page when it has a title page.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(section_t), intent(in) :: sec
        integer, intent(in) :: p
        logical, intent(in) :: first_page, even
        call page_border(L, sec, p)
        if (first_page .and. sec%title_page) then
            call furniture(sec%first_header_blocks, sec%first_footer_blocks)
        else if (even) then
            call furniture(sec%even_header_blocks, sec%even_footer_blocks)
        else
            call furniture(sec%header_blocks, sec%footer_blocks)
        end if
    contains
        subroutine furniture(header, footer)
        integer, intent(in) :: header(:), footer(:)
        type(flow_t) :: f
        integer :: first
        if (size(header) > 0) then
            f = flow_t()
            call section_flow(sec, f)
            f%paging = .false.
            f%y = sec%header / 20.0
            first = L%n_items + 1
            call layout_blocks(d, m, L, f, header)
            call move_items(L, first, 0.0, 0.0, p)
        end if
        if (size(footer) > 0) then
            f = flow_t()
            call section_flow(sec, f)
            f%paging = .false.
            f%y = 0.0
            first = L%n_items + 1
            call layout_blocks(d, m, L, f, footer)
            call move_items(L, first, 0.0, (sec%page_h - sec%footer) / 20.0 - f%y, p)
        end if
        end subroutine furniture
    end subroutine page_furniture

    recursive subroutine layout_blocks(d, m, L, f, blocks)
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer, intent(in) :: blocks(:)
        integer :: k
        do k = 1, size(blocks)
            select case (d%blocks(blocks(k))%kind)
            case (BLOCK_PARA)
                ! a paragraph with a hidden mark and nothing shown takes no room
                if (hidden_paragraph(d, d%blocks(blocks(k))%index)) cycle
                ! shown as part of the paragraph before, whose mark is deleted
                if (joins_next(d, d%blocks(blocks(k))%index - 1)) cycle
                ! keep with next: the paragraph moves to the next page unless it
                ! fits there together with the start of the paragraph after it
                if (d%paras(d%blocks(blocks(k))%index)%pp%keep_next == 1 .and. f%paging .and. &
                    .not. f%at_top) then
                    ! a chain of kept paragraphs taller than a page breaks
                    ! where pages end, also in the middle of the chain
                    if (kept_height(d, m, f, blocks, chain_start(k)) > 0.0) then
                        if (f%y + kept_height(d, m, f, blocks, k) > f%bottom + 0.01) call new_page(L, f)
                    end if
                end if
                call layout_paragraph(d, m, L, f, d%blocks(blocks(k))%index)
            case (BLOCK_TABLE)
                call layout_table(d, m, L, f, d%blocks(blocks(k))%index)
            end select
        end do
    contains
        integer function chain_start(j) result(c)
            !! The first paragraph of the kept chain that block j is in.
            integer, intent(in) :: j
            c = j
            do while (c > 1)
                if (d%blocks(blocks(c - 1))%kind /= BLOCK_PARA) exit
                if (d%paras(d%blocks(blocks(c - 1))%index)%pp%keep_next /= 1) exit
                c = c - 1
            end do
        end function chain_start
    end subroutine layout_blocks

    real function space_before(d, pp) result(sp)
        !! The space above a paragraph: HTML's automatic 14 pt where the
        !! paragraph asks for it and the settings allow it, else its own.
        use fortooxml, only: pprops_t
        class(document_t), intent(in) :: d
        type(pprops_t), intent(in) :: pp
        sp = tw(pp%space_before)
        if (pp%auto_before == 1 .and. .not. d%no_html_spacing) sp = 14.0
    end function space_before

    real function space_after(d, pp) result(sp)
        use fortooxml, only: pprops_t
        class(document_t), intent(in) :: d
        type(pprops_t), intent(in) :: pp
        sp = tw(pp%space_after)
        if (pp%auto_after == 1 .and. .not. d%no_html_spacing) sp = 14.0
    end function space_after

    logical function hidden_paragraph(d, k)
        !! An empty paragraph whose mark is hidden (w:vanish).
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        hidden_paragraph = d%paras(k)%mark%vanish == 1 .and. d%paras(k)%n_runs == 0 .and. &
            len(d%paras(k)%label) == 0
    end function hidden_paragraph

    real function kept_height(d, m, f, blocks, k) result(total)
        !! Height from paragraph blocks(k) through the paragraphs kept with
        !! it to the first lines of the one that ends the chain: two lines,
        !! or all of a paragraph of up to three lines, under widow control.
        !! A chain taller than a page cannot be kept and gives 0, as Word then
        !! breaks it where the page ends.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(flow_t), intent(in) :: f
        integer, intent(in) :: blocks(:), k
        type(lines_t) :: ln
        integer :: j, p, upto
        real :: prev_after
        total = 0.0
        prev_after = f%last_after
        do j = k, size(blocks)
            if (d%blocks(blocks(j))%kind /= BLOCK_PARA) exit
            p = d%blocks(blocks(j))%index
            call para_lines(d, m, f, p, ln)
            ! the space above each paragraph as layout_paragraph adds it: the
            ! space before, which Word adds to the space after the paragraph
            ! above, or only what exceeds it where the larger one counts
            if (d%para_space_max) then
                total = total + max(0.0, space_before(d, d%paras(p)%pp) - prev_after)
            else
                total = total + space_before(d, d%paras(p)%pp)
            end if
            upto = ln%n
            if (j > k .and. d%paras(p)%pp%keep_next /= 1) then
                upto = 1
                if (d%paras(p)%pp%widow_control /= 0) upto = merge(ln%n, min(ln%n, 2), ln%n <= 3)
            end if
            total = total + sum(ln%h(1:upto))
            if (total > f%bottom - f%top) then
                total = 0.0
                return
            end if
            if (j > k .and. d%paras(p)%pp%keep_next /= 1) exit
            prev_after = space_after(d, d%paras(p)%pp)
            total = total + prev_after
        end do
    end function kept_height

    subroutine para_lines(d, m, f, k, ln)
        !! The lines paragraph k would take in flow f.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(flow_t), intent(in) :: f
        integer, intent(in) :: k
        type(lines_t), intent(out) :: ln
        type(piece_t), allocatable :: pieces(:)
        integer :: n
        real :: left, right, firstln, text_x, label_w, label_x, asc, desc, h
        left = tw(d%paras(k)%pp%ind_left)
        right = tw(d%paras(k)%pp%ind_right)
        firstln = tw(d%paras(k)%pp%ind_first)
        call pieces_of(d, m, k, pieces, n)
        call m%metrics(text_family(d, m, d%paras(k)%mark), d%paras(k)%mark%bold == 1, &
            d%paras(k)%mark%italic == 1, font_size(d%paras(k)%mark), asc, desc, h)
        call label_place(d, m, k, label_w, label_x, text_x)
        call break_lines(d, m, f, k, pieces, n, text_x, left, right, asc, h, ln)
    end subroutine para_lines

    ! --- paragraphs ---------------------------------------------------------


    function piece_family(d, m, p, rp) result(family)
        !! The family a text piece is drawn in.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(piece_t), intent(in) :: p
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family
        family = trim(p%family)
        if (len(family) == 0) family = text_family(d, m, rp)
    end function piece_family

    function text_family(d, m, rp) result(family)
        !! The family a run is drawn in: theme fonts resolved, Calibri when
        !! none, and the document's alternative for a family not installed.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family, alt
        family = docx_font(d, rp)
        if (len(family) == 0) family = "Calibri"
        if (m%has_family(family)) return
        ! a theme's font that is missing: a substitute of its kind where
        ! there is one (a narrow sans for a condensed face), else Word's
        ! own theme font
        if (family == trim(d%minor_font) .or. family == trim(d%major_font)) then
            if (size(font_substitutes(family)) == 0) family = "Calibri"
            return
        end if
        alt = docx_font_alternative(d, family)
        if (len(alt) > 0) family = alt
    end function text_family

    function math_text_family(d) result(f)
        !! The family of normal text in equations: the theme's body font.
        class(document_t), intent(in) :: d
        character(len=:), allocatable :: f
        f = trim(d%minor_font)
        if (len(f) == 0) f = "Calibri"
    end function math_text_family

    real function font_size(rp)
        type(rprops_t), intent(in) :: rp
        font_size = 10.0      ! Word without any w:sz
        if (rp%size /= UNSET .and. rp%size > 0) font_size = rp%size / 2.0
    end function font_size

    subroutine pieces_of(d, m, k, pieces, n)
        !! Words, tabs, breaks and images of paragraph k, measured.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: k
        type(piece_t), allocatable, intent(out) :: pieces(:)
        integer, intent(out) :: n
        integer :: j, pos, start, e, tail
        real :: size, asc, desc, h, a2, d2, h2, cs_size
        character(len=:), allocatable :: family, s, fam
        integer :: kk, n0
        logical :: east, glue_next, rtl
        allocate (pieces(64))
        n = 0
        kk = k
        do
        n0 = n
        do j = d%paras(kk)%first_run, d%paras(kk)%first_run + d%paras(kk)%n_runs - 1
            if (d%runs(j)%change == CHANGE_DELETE .and. .not. markup) cycle
            associate (r => d%runs(j))
                size = font_size(r%rp)
                family = text_family(d, m, r%rp)
                call m%metrics(family, r%rp%bold == 1, r%rp%italic == 1, size, asc, desc, h)
                select case (r%kind)
                case (RUN_TEXT)
                    s = r%text
                    if (len_trim(r%field) > 0) s = field_value(r%field)
                    if (r%rp%caps == 1) s = upper(s)
                    pos = 1
                    glue_next = .false.
                    do while (pos <= len(s))
                        start = pos
                        east = is_cjk(cp_at(s, pos))
                        rtl = is_rtl_char(cp_at(s, pos))
                        do while (pos <= len(s))
                            if (s(pos:pos) == ' ') exit
                            pos = next_char(s, pos)
                            if (pos > len(s)) exit
                            if (breaks_after(s, start, pos)) exit
                            ! East Asian and right-to-left characters take their own font
                            if (is_cjk(cp_at(s, pos)) .neqv. east) exit
                            if (is_rtl_char(cp_at(s, pos)) .neqv. rtl) exit
                        end do
                        e = pos - 1
                        do while (pos <= len(s))
                            if (s(pos:pos) /= ' ') exit
                            pos = pos + 1
                        end do
                        call grow(pieces, n)
                        n = n + 1
                        pieces(n)%kind = RUN_TEXT
                        pieces(n)%run = j
                        pieces(n)%offset = start - 1
                        if (n > 1 .and. start == 1) then
                            ! the run starts inside a word the run before ended
                            pieces(n)%glued = pieces(n - 1)%kind == RUN_TEXT .and. &
                                pieces(n - 1)%spaces == 0 .and. .not. pieces(n - 1)%opens
                            ! unless the word may break there, as after a hyphen
                            if (pieces(n)%glued) pieces(n)%glued = .not. breaks_after(pieces(n - 1)%text // &
                                s, 1, len(pieces(n - 1)%text) + 1)
                        end if
                        if (start > 1) pieces(n)%glued = glue_next
                        ! a change of script with no line break allowed between
                        glue_next = pos == e + 1 .and. pos <= len(s)
                        if (glue_next) glue_next = .not. breaks_after(s, start, pos)
                        pieces(n)%opens = pos <= len(s) .and. pos - 1 == e .and. pos > start
                        pieces(n)%text = s(start:e)
                        pieces(n)%spaces = pos - 1 - e
                        fam = family
                        a2 = asc
                        h2 = h
                        cs_size = size
                        if (east) then
                            fam = east_family(d, m, r%rp, cp_at(s, start))
                            pieces(n)%family = fam
                            call m%metrics(fam, r%rp%bold == 1, r%rp%italic == 1, size, a2, d2, h2)
                        else if (rtl) then
                            ! Arabic and Hebrew: the complex-script font and size,
                            ! shaped and in visual order
                            fam = docx_font_cs(d, r%rp)
                            if (.not. m%covers(fam, cp_at(s, start))) fam = "Times New Roman"
                            pieces(n)%family = fam
                            pieces(n)%rtl = .true.
                            pieces(n)%text = rtl_visual(s(start:e))
                            cs_size = size
                            if (r%rp%size_cs /= UNSET .and. r%rp%size_cs > 0) cs_size = r%rp%size_cs / 2.0
                            call m%metrics(fam, r%rp%bold == 1, r%rp%italic == 1, cs_size, a2, d2, h2)
                        else if (lone_sign(s(start:e))) then
                            ! a sign its font lacks (a symbol font's arrow as
                            ! Unicode) measured in the font that draws it
                            if (.not. m%covers(fam, cp_at(s, start))) then
                                fam = sign_family(m, cp_at(s, start), fam)
                                pieces(n)%family = fam
                            end if
                        end if
                        call set_size(pieces(n), r%rp, merge(cs_size, size, rtl), a2, h2)
                        pieces(n)%w = m%advance(fam, r%rp%bold == 1, r%rp%italic == 1, &
                            pieces(n)%size, pieces(n)%text, kerned(r%rp, pieces(n)%size)) + typographic_spaces(m, fam, r%rp%bold == 1, &
                            r%rp%italic == 1, pieces(n)%size, pieces(n)%text)
                        ! fonts without their glyphs would draw boxes
                        call blank_typographic(pieces(n)%text)
                        pieces(n)%space = m%advance(fam, r%rp%bold == 1, r%rp%italic == 1, &
                            pieces(n)%size, s(e + 1:pos - 1))
                        tail = closing_tail(s(start:e))
                        if (r%rp%cjk_lang == 1 .and. r%rp%cjk_font == 1 .and. tail > 0) &
                            pieces(n)%hang = m%advance(fam, r%rp%bold == 1, r%rp%italic == 1, &
                            pieces(n)%size, s(e - tail + 1:e))
                        if (r%rp%small_caps == 1 .and. r%rp%caps /= 1) call small_caps(pieces, n, m, fam, r%rp)
                        pieces(n)%w = pieces(n)%w * char_scale(r%rp)
                        pieces(n)%space = pieces(n)%space * char_scale(r%rp)
                        pieces(n)%hang = pieces(n)%hang * char_scale(r%rp)
                        if (r%rp%spacing /= UNSET .and. r%rp%spacing /= 0) then
                            pieces(n)%w = pieces(n)%w + tw(r%rp%spacing) * code_points(pieces(n)%text)
                            pieces(n)%space = pieces(n)%space + tw(r%rp%spacing) * pieces(n)%spaces
                        end if
                    end do
                case (RUN_MATH)
                    block
                        type(mbox_t) :: mb
                        call math_equation(d%math, m, math_family(m), r%math, size, r%display, mb, &
                            math_text_family(d))
                        call grow(pieces, n)
                        n = n + 1
                        pieces(n)%kind = RUN_MATH
                        pieces(n)%run = j
                        pieces(n)%text = ""
                        pieces(n)%w = mb%w
                        pieces(n)%size = size
                        ! at least a line of Cambria, the math text font (Word 2024:
                        ! a display equation x = a + b at 11 pt is 12.8 pt high)
                        pieces(n)%ascent = mb%asc
                        pieces(n)%height = mb%asc + mb%desc + (h - asc - desc)
                        if (r%display) then
                            pieces(n)%ascent = max(mb%asc, 1946.0 / 2048.0 * size)
                            pieces(n)%height = pieces(n)%ascent + max(mb%desc, 455.0 / 2048.0 * size)
                        end if
                        pieces(n)%display = r%display
                    end block
                case (RUN_IMAGE, RUN_BOX)
                    ! anchored pictures and shapes lie outside the lines
                    if (r%floating) cycle
                    call grow(pieces, n)
                    n = n + 1
                    pieces(n)%kind = RUN_IMAGE
                    pieces(n)%run = j
                    pieces(n)%text = ""
                    pieces(n)%w = real(r%cx) / 12700.0
                    pieces(n)%img_h = real(r%cy) / 12700.0
                    pieces(n)%ascent = pieces(n)%img_h
                    pieces(n)%height = pieces(n)%img_h + (h - asc)
                    pieces(n)%size = size
                    if (r%rp%position /= UNSET .and. r%rp%position /= 0) then
                        ! the picture's bottom lies that far off the baseline
                        pieces(n)%ascent = pieces(n)%img_h + r%rp%position / 2.0
                        pieces(n)%height = pieces(n)%ascent + max(h - asc, -r%rp%position / 2.0)
                    end if
                case default
                    call grow(pieces, n)
                    n = n + 1
                    pieces(n)%kind = r%kind
                    pieces(n)%run = j
                    pieces(n)%text = ""
                    call set_size(pieces(n), r%rp, size, asc, h)
                end select
            end associate
        end do
        pieces(n0 + 1:n)%para = kk
        ! a deleted paragraph mark joins the next paragraph's text to this one
        if (.not. joins_next(d, kk)) exit
        kk = kk + 1
        end do
    end subroutine pieces_of

    logical function joins_next(d, k)
        !! Paragraph k's mark is deleted, so that the final text continues
        !! with the next paragraph of the same story and container.
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        joins_next = .false.
        if (markup .or. k < 1 .or. k >= d%n_paras) return
        joins_next = d%paras(k)%joins_next
    end function joins_next

    integer function owner(p, k)
        !! The paragraph whose run a piece of paragraph k's lines shows.
        type(piece_t), intent(in) :: p
        integer, intent(in) :: k
        owner = k
        if (p%para > 0) owner = p%para
    end function owner

    subroutine small_caps(pieces, n, m, family, rp)
        !! Piece n in small capitals: its lowercase stretches as capitals at
        !! 80 % size, each stretch a piece glued to the one before.
        type(piece_t), allocatable, intent(inout) :: pieces(:)
        integer, intent(inout) :: n
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: family
        type(rprops_t), intent(in) :: rp
        type(piece_t) :: whole
        integer :: pos, start, step
        logical :: low, seg_low
        whole = pieces(n)
        n = n - 1
        pos = 1
        do while (pos <= len(whole%text))
            start = pos
            seg_low = is_lower(whole%text, pos)
            do while (pos <= len(whole%text))
                low = is_lower(whole%text, pos)
                if (low .neqv. seg_low) exit
                step = 1
                if (iachar(whole%text(pos:pos)) >= 192) step = 2
                pos = pos + step
            end do
            call grow(pieces, n)
            n = n + 1
            pieces(n) = whole
            pieces(n)%text = upper(whole%text(start:pos - 1))
            pieces(n)%offset = whole%offset + start - 1
            if (seg_low) pieces(n)%size = 0.8 * whole%size
            pieces(n)%glued = whole%glued .or. start > 1
            pieces(n)%spaces = 0
            pieces(n)%space = 0.0
            pieces(n)%opens = .false.
            pieces(n)%w = m%advance(family, rp%bold == 1, rp%italic == 1, pieces(n)%size, pieces(n)%text, &
                kerned(rp, pieces(n)%size)) * char_scale(rp)
        end do
        pieces(n)%spaces = whole%spaces
        pieces(n)%space = whole%space
        pieces(n)%opens = whole%opens
    contains
        logical function is_lower(t, i)
            character(*), intent(in) :: t
            integer, intent(in) :: i
            integer :: c
            c = iachar(t(i:i))
            is_lower = c >= 97 .and. c <= 122
            if (c == 195 .and. i < len(t)) is_lower = iachar(t(i + 1:i + 1)) >= 160 .and. &
                iachar(t(i + 1:i + 1)) /= 159
        end function is_lower
    end subroutine small_caps

    pure integer function code_points(t) result(nc)
        character(*), intent(in) :: t
        integer :: i
        nc = 0
        do i = 1, len(t)
            if (iand(iachar(t(i:i)), 192) /= 128) nc = nc + 1
        end do
    end function code_points

    subroutine set_size(p, rp, size, asc, h)
        !! Super- and subscripts shrink and move off the baseline.
        type(piece_t), intent(inout) :: p
        type(rprops_t), intent(in) :: rp
        real, intent(in) :: size, asc, h
        p%size = size
        p%ascent = asc
        p%height = h
        if (rp%valign == 1) then
            p%size = 0.65 * size
            p%shift = -0.33 * size
        else if (rp%valign == 2) then
            p%size = 0.65 * size
            p%shift = 0.14 * size
        end if
        call raise(p, rp)
    end subroutine set_size

    subroutine raise(p, rp)
        !! w:position moves the piece up (down when negative). Word keeps the
        !! line's height for lowered text.
        type(piece_t), intent(inout) :: p
        type(rprops_t), intent(in) :: rp
        real :: up
        if (rp%position == UNSET .or. rp%position == 0) return
        up = rp%position / 2.0
        p%shift = p%shift - up
        if (up > 0.0) then
            p%ascent = p%ascent + up
            p%height = p%height + up
        end if
    end subroutine raise

    subroutine grow(pieces, n)
        type(piece_t), allocatable, intent(inout) :: pieces(:)
        integer, intent(in) :: n
        type(piece_t), allocatable :: bigger(:)
        if (n < size(pieces)) return
        allocate (bigger(2 * size(pieces)))
        bigger(1:n) = pieces(1:n)
        call move_alloc(bigger, pieces)
    end subroutine grow

    real function label_left(d, k, label_w) result(x)
        !! The label's left edge for its alignment at the number position.
        class(document_t), intent(in) :: d
        integer, intent(in) :: k
        real, intent(in) :: label_w
        x = tw(d%paras(k)%pp%ind_left) + tw(d%paras(k)%pp%ind_first)
        if (trim(d%paras(k)%label_jc) == "right") x = x - label_w
        if (trim(d%paras(k)%label_jc) == "center") x = x - 0.5 * label_w
    end function label_left

    subroutine label_place(d, m, k, label_w, label_x, text_x)
        !! A list label's width and left edge, aligned at the number position
        !! (the first line's indent), and where the text after it starts: at
        !! the next tab stop (the left indent of a hanging indent), after a
        !! space, or right after the label, by the level's suffix.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: k
        real, intent(out) :: label_w, label_x, text_x
        real :: at, end_x
        at = tw(d%paras(k)%pp%ind_left) + tw(d%paras(k)%pp%ind_first)
        label_w = 0.0
        label_x = at
        text_x = at
        if (len(d%paras(k)%label) == 0) return
        associate (lr => d%paras(k)%label_rp)
            label_w = m%advance(text_family(d, m, lr), lr%bold == 1, lr%italic == 1, font_size(lr), &
                d%paras(k)%label)
            select case (trim(d%paras(k)%label_jc))
            case ("right")
                label_x = at - label_w
            case ("center")
                label_x = at - 0.5 * label_w
            end select
            end_x = label_x + label_w
            select case (trim(d%paras(k)%label_suffix))
            case ("space")
                text_x = end_x + m%advance(text_family(d, m, lr), lr%bold == 1, lr%italic == 1, &
                    font_size(lr), " ")
            case ("nothing")
                text_x = end_x
            case ("margin")
                ! a slide's: at the left margin, or right after a label reaching past it
                text_x = max(end_x, tw(d%paras(k)%pp%ind_left))
            case default
                if (end_x < tw(d%paras(k)%pp%ind_left) - 0.01) then
                    text_x = tw(d%paras(k)%pp%ind_left)
                else
                    text_x = tab_stop(d, d%paras(k)%pp, end_x, 0.0)
                end if
            end select
        end associate
    end subroutine label_place

    recursive subroutine layout_paragraph(d, m, L, f, k)
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer, intent(in) :: k
        type(piece_t), allocatable :: pieces(:)
        integer :: n, align
        real :: left, right, firstln, before, after, label_w, text_x, label_x
        real :: desc, mark_asc, mark_h, size
        type(lines_t) :: ln
        character(len=:), allocatable :: family
        real :: box_top
        integer :: box_page
        logical :: joined, page_broke
        page_broke = .false.
        associate (pp => d%paras(k)%pp)
            left = tw(pp%ind_left)
            right = tw(pp%ind_right)
            firstln = tw(pp%ind_first)
            before = space_before(d, pp)
            after = space_after(d, pp)
            align = pp%align
            if (pp%page_break_before == 1 .and. f%paging .and. .not. f%at_top) then
                call new_page(L, f, hard=.true.)
                ! Word 2013 on drops the space before there
                if (d%compat >= 15) f%soft_top = .true.
            end if
            ! the gap between paragraphs is the larger of the space after and
            ! the space before, none between paragraphs of one contextual style
            if (pp%contextual == 1 .and. f%last_contextual .and. &
                trim(f%last_style) == trim(pp%style)) then
                f%y = f%y - f%last_after
                before = 0.0
            else if (.not. d%no_html_spacing .and. len(d%paras(k)%label) > 0 .and. &
                d%paras(k)%list >= 0 .and. d%paras(k)%list == f%last_list .and. &
                (pp%auto_before == 1 .or. f%last_auto_after)) then
                ! HTML's automatic spacing is not there between items of one
                ! list (Word 2024, measured)
                if (f%last_auto_after) f%y = f%y - f%last_after
                if (pp%auto_before == 1) then
                    before = 0.0
                else if (.not. f%last_auto_after .and. d%para_space_max) then
                    before = max(0.0, before - f%last_after)
                end if
            else if (d%para_space_max) then
                before = max(0.0, before - f%last_after)
            end if
        end associate
        ! HTML's automatic space before is not there at a page's or cell's top
        if (f%at_top .and. d%paras(k)%pp%auto_before == 1 .and. .not. d%no_html_spacing) before = 0.0
        ! nor contextual spacing at a cell's top
        if (f%cell .and. f%at_top .and. d%paras(k)%pp%contextual == 1) before = 0.0
        if (.not. (f%at_top .and. f%soft_top)) f%y = f%y + before
        call border_top(d%paras(k)%pp%border, f, L, box_top, box_page, joined)
        call anchored_pictures(d, m, L, f, k)
        call pieces_of(d, m, k, pieces, n)
        size = font_size(d%paras(k)%mark)
        family = text_family(d, m, d%paras(k)%mark)
        call m%metrics(family, d%paras(k)%mark%bold == 1, d%paras(k)%mark%italic == 1, size, &
            mark_asc, desc, mark_h)
        ! the list label hangs at the first line's indent, the text starts at
        ! the left indent if the label fits before it, else at the next tab stop
        call label_place(d, m, k, label_w, label_x, text_x)
        call break_lines(d, m, f, k, pieces, n, text_x, left, right, mark_asc, mark_h, ln, wrap=.true.)
        call place_lines()
        call border_bottom(d%paras(k)%pp%border, f, L, box_top, box_page, joined, &
            f%x0 + left - 0.0, f%x0 + f%width - right)
        if (f%at_top .and. page_broke) then
            ! the paragraph ended with a page break: its space after stays
            ! on the page before (Word)
            after = 0.0
        end if
        f%y = f%y + after
        f%last_after = after
        f%last_style = d%paras(k)%pp%style
        f%last_contextual = d%paras(k)%pp%contextual == 1
        f%last_list = -1
        if (len(d%paras(k)%label) > 0) f%last_list = d%paras(k)%list
        f%last_auto_after = d%paras(k)%pp%auto_after == 1
    contains
        recursive subroutine place_lines()
            !! The lines on pages: a paragraph kept together moves whole to the
            !! next page; with widow and orphan control (Word's default) no
            !! page holds only the first or only the last line.
            integer :: j, c, rest
            logical :: widow
            widow = d%paras(k)%pp%widow_control /= 0
            j = 1
            do while (j <= ln%n)
                if (f%paging .and. .not. (ln%page(j) .or. ln%col(j))) then
                    c = fitting(j)
                    rest = ln%n - j + 1
                    if (c < rest .and. .not. f%at_top) then
                        if (d%paras(k)%pp%keep_lines == 1 .and. j == 1) then
                            c = 0
                        else if (widow .and. rest >= 2) then
                            if (rest - c == 1) c = c - 1
                            if (j == 1 .and. c < 2) c = 0
                        end if
                        if (c <= 0) then
                            call new_page(L, f)
                            cycle
                        end if
                    end if
                    c = max(1, min(c, rest))
                else
                    c = 1
                end if
                call put(j, j + c - 1)
                j = j + c
                if (j <= ln%n .and. f%paging .and. .not. (ln%page(j - 1) .or. ln%col(j - 1))) &
                    call new_page(L, f)
            end do
        end subroutine place_lines

        recursive integer function fitting(j) result(c)
            !! Lines from j on that fit on the page, up to a hard page break.
            integer, intent(in) :: j
            real :: y
            y = f%y
            c = 0
            do while (j + c <= ln%n)
                if (y + ln%dy(j + c) + ln%fit(j + c) > f%bottom + 0.01) exit
                y = y + ln%dy(j + c) + ln%h(j + c)
                c = c + 1
                if (ln%page(j + c - 1) .or. ln%col(j + c - 1)) exit
            end do
        end function fitting

        recursive subroutine put(j0, j1)
            integer, intent(in) :: j0, j1
            integer :: j
            do j = j0, j1
                f%y = f%y + ln%dy(j)
                call reserve_notes(d, m, L, f, pieces, ln%first(j), ln%last(j), ln%h(j))
                call add_line(L, f%y, f%y + ln%h(j), k)
                call emit_line(d, m, L, f, k, pieces, ln%first(j), ln%last(j), ln%x(j), &
                    ln%right(j), align, ln%hard(j) .or. ln%last(j) >= n, f%y + ln%asc(j), &
                    ln%first(j) == 1, label_w)
                f%y = f%y + ln%h(j)
                f%at_top = .false.
                if (ln%page(j) .and. f%paging) then
                    ! after a page break character the next paragraph's space
                    ! before is dropped (Word 2024, all compatibility modes)
                    call new_page(L, f, hard=.true.)
                    f%soft_top = .true.
                    page_broke = .true.
                end if
                if (ln%col(j) .and. f%paging) call new_page(L, f)
            end do
        end subroutine put
    end subroutine layout_paragraph

    logical function boxed(bd)
        type(border_t), intent(in) :: bd(5)
        integer :: j
        boxed = .false.
        do j = 1, 4
            if (border_weight(bd(j)) > 0) boxed = .true.
        end do
    end function boxed

    logical function same_borders(a, b)
        type(border_t), intent(in) :: a(5), b(5)
        integer :: j
        same_borders = .true.
        do j = 1, 5
            if (a(j)%style /= b(j)%style .or. a(j)%size /= b(j)%size .or. a(j)%color /= b(j)%color &
                .or. a(j)%space /= b(j)%space) same_borders = .false.
        end do
    end function same_borders

    subroutine border_top(bd, f, L, box_top, box_page, joined)
        !! A bordered paragraph's box starts here; one with the borders of the
        !! paragraph before joins its box, which then loses its bottom line.
        type(border_t), intent(in) :: bd(5)
        type(flow_t), intent(inout) :: f
        type(layout_t), intent(inout) :: L
        real, intent(out) :: box_top
        integer, intent(out) :: box_page
        logical, intent(out) :: joined
        box_top = f%y
        box_page = f%page
        joined = .false.
        if (.not. boxed(bd)) return
        joined = f%last_bordered .and. same_borders(bd, f%last_border) .and. f%last_box_page == f%page
        if (joined) then
            if (f%last_bottom_item > 0) then
                L%items(f%last_bottom_item)%w = 0.0
                L%items(f%last_bottom_item)%h = 0.0
            end if
            box_top = f%last_box_end
            return
        end if
        if (border_weight(bd(1)) > 0) f%y = f%y + bd(1)%size / 8.0 + bd(1)%space
    end subroutine border_top

    subroutine border_bottom(bd, f, L, box_top, box_page, joined, x0, x1)
        !! The box's sides from its top to below this paragraph, and its
        !! bottom line, which the next paragraph removes when it joins.
        type(border_t), intent(in) :: bd(5)
        type(flow_t), intent(inout) :: f
        type(layout_t), intent(inout) :: L
        real, intent(in) :: box_top, x0, x1
        integer, intent(in) :: box_page
        logical, intent(in) :: joined
        real :: bottom, left, right
        f%last_bordered = .false.
        f%last_bottom_item = 0
        if (.not. boxed(bd)) return
        if (border_weight(bd(3)) > 0) f%y = f%y + bd(3)%space + bd(3)%size / 8.0
        bottom = f%y
        left = x0 - bd(2)%space - 0.5 * bd(2)%size / 8.0
        right = x1 + bd(4)%space + 0.5 * bd(4)%size / 8.0
        if (box_page == f%page) then
            if (.not. joined) call hline(L, f%page, left, right, box_top + 0.5 * bd(1)%size / 8.0, bd(1))
            call vline(L, f%page, left, box_top, bottom, bd(2))
            call vline(L, f%page, right, box_top, bottom, bd(4))
        end if
        f%last_bottom_item = 0
        if (border_weight(bd(3)) > 0) then
            call hline(L, f%page, left, right, bottom - 0.5 * bd(3)%size / 8.0, bd(3))
            f%last_bottom_item = L%n_items
        end if
        f%last_bordered = .true.
        f%last_border = bd
        f%last_box_end = bottom
        f%last_box_page = f%page
    end subroutine border_bottom

    subroutine picture_outline(L, page, r, x, y, w, h)
        !! A picture's outline around its frame.
        use fortooxml, only: run_t
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        type(run_t), intent(in) :: r
        real, intent(in) :: x, y, w, h
        type(border_t) :: edge
        if (r%line < 0 .or. r%line_w <= 0) return
        edge = border_t(style=1, size=max(1, nint(8.0 * real(r%line_w) / 12700.0)), color=r%line)
        call hline(L, page, x, x + w, y, edge)
        call hline(L, page, x, x + w, y + h, edge)
        call vline(L, page, x, y, y + h, edge)
        call vline(L, page, x + w, y, y + h, edge)
    end subroutine picture_outline

    subroutine layout_sheets(d, m, L)
        !! A workbook's sheets as Excel prints them: the print area (else the
        !! used range) at the sheet's scale (or fitted to the page), cut into
        !! pages down, then over; cells with their fills, borders and text,
        !! aligned as their style says (General: numbers right, text left),
        !! text spilling into empty cells to its right, merged cells as one.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(out) :: L
        integer :: k, j, first
        integer, allocatable :: owner(:)
        markup = .false.
        n_wraps = 0
        allocate (L%pages(0), L%items(1024), L%images(8))
        allocate (L%line_first(256), L%line_para(256), L%line_top(256), L%line_bottom(256))
        allocate (L%note_page(1))
        L%note_page = 0
        allocate (owner(0))
        if (allocated(d%sheets)) then
            do k = 1, size(d%sheets)
                if (d%sheets(k)%hidden) cycle
                first = size(L%pages) + 1
                call print_sheet(d, m, L, d%sheets(k))
                owner = [owner, (k, j = first, size(L%pages))]
            end do
            ! a workbook without cells prints one empty page of its first
            ! visible sheet, with its header and footer (LibreOffice)
            if (size(owner) == 0) then
                do k = 1, size(d%sheets)
                    if (d%sheets(k)%hidden) cycle
                    L%pages = [page_t(w=d%sheets(k)%page_w, h=d%sheets(k)%page_h, section=1, number=1)]
                    owner = [k]
                    exit
                end do
            end if
            ! headers and footers once the number of pages is known
            do j = 1, size(owner)
                call sheet_header(d, m, L, d%sheets(owner(j)), j, size(owner))
                L%pages(j)%sheet = owner(j)
            end do
        end if
        if (size(L%pages) == 0) L%pages = [page_t()]
        call put_behind(L)
    end subroutine layout_sheets

    subroutine print_sheet(d, m, L, sh)
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(sheet_t), intent(in) :: sh
        integer :: r0, c0, r1, c1, j, r, c, nr, nc, pc, pr, page, cr0, cr1, rr0, rr1
        integer, allocatable :: at(:, :), owner(:, :)
        real, allocatable :: cw(:), rh(:), cx(:), ry(:)
        real :: scale, availw, availh, totalw, totalh, x0, y0, used
        integer, allocatable :: col_start(:), row_start(:), page_of(:, :)
        real, allocatable :: origin(:, :, :)
        if (sh%n_cells == 0 .and. .not. allocated(sh%shapes)) return
        if (sh%n_cells == 0 .and. allocated(sh%shapes)) then
            if (size(sh%shapes) == 0) return
        end if
        ! the range: the print area, else the cells with content or format
        if (all(sh%area > 0)) then
            r0 = sh%area(1)
            c0 = sh%area(2)
            r1 = sh%area(3)
            c1 = sh%area(4)
        else
            r0 = huge(1)
            c0 = huge(1)
            r1 = 0
            c1 = 0
            do j = 1, sh%n_cells
                if (len(sh%cells(j)%text) == 0 .and. .not. formatted(sh%cells(j)%style)) cycle
                r0 = min(r0, sh%cells(j)%row)
                c0 = min(c0, sh%cells(j)%col)
                r1 = max(r1, sh%cells(j)%row)
                c1 = max(c1, sh%cells(j)%col)
            end do
            ! merged ranges reach as far as their last cell
            if (allocated(sh%merges)) then
                do j = 1, size(sh%merges, 2)
                    if (sh%merges(1, j) > r1 .or. sh%merges(2, j) > c1) cycle
                    r1 = max(r1, sh%merges(3, j))
                    c1 = max(c1, sh%merges(4, j))
                end do
            end if
            ! Excel prints from the first row and column
            r0 = 1
            c0 = 1
            ! and as far as text spills over empty cells to its right
            c1 = max(c1, spill_end())
            ! and as far as its charts and pictures reach
            if (allocated(sh%shapes)) then
                do j = 1, size(sh%shapes)
                    associate (s => d%shapes(sh%shapes(j)))
                        c1 = max(c1, track_at(sh%col_width, sh%col_hidden, sh%default_width, (s%x + s%cx) / 12700.0))
                        r1 = max(r1, track_at(sh%row_height, sh%row_hidden, sh%default_height, (s%y + s%cy) / 12700.0))
                    end associate
                end do
            end if
            if (r1 == 0) return
        end if
        nr = r1 - r0 + 1
        nc = c1 - c0 + 1
        if (nr <= 0 .or. nc <= 0 .or. real(nr) * real(nc) > 4.0e7) return
        allocate (cw(nc), rh(nr), cx(nc + 1), ry(nr + 1), at(nr, nc), owner(nr, nc))
        do c = 1, nc
            cw(c) = sh%default_width
            if (c0 + c - 1 <= size(sh%col_width)) then
                if (sh%col_width(c0 + c - 1) > 0) cw(c) = sh%col_width(c0 + c - 1)
                if (sh%col_hidden(c0 + c - 1)) cw(c) = 0
            end if
        end do
        do r = 1, nr
            rh(r) = sh%default_height
            if (r0 + r - 1 <= size(sh%row_height)) then
                if (sh%row_height(r0 + r - 1) > 0) rh(r) = sh%row_height(r0 + r - 1)
                if (sh%row_hidden(r0 + r - 1)) rh(r) = 0
            end if
        end do
        at = 0
        do j = 1, sh%n_cells
            r = sh%cells(j)%row - r0 + 1
            c = sh%cells(j)%col - c0 + 1
            if (r >= 1 .and. r <= nr .and. c >= 1 .and. c <= nc) at(r, c) = j
        end do
        ! merged ranges: the cells under a merge belong to its first cell
        owner = 0
        if (allocated(sh%merges)) then
            do j = 1, size(sh%merges, 2)
                do r = max(1, sh%merges(1, j) - r0 + 1), min(nr, sh%merges(3, j) - r0 + 1)
                    do c = max(1, sh%merges(2, j) - c0 + 1), min(nc, sh%merges(4, j) - c0 + 1)
                        owner(r, c) = j
                    end do
                end do
            end do
        end if
        availw = sh%page_w - sh%margins(1) - sh%margins(2)
        availh = sh%page_h - sh%margins(3) - sh%margins(4)
        totalw = sum(cw)
        totalh = sum(rh)
        scale = real(sh%scale) / 100.0
        if (sh%fit_width > 0 .or. sh%fit_height > 0) then
            scale = 1.0
            if (sh%fit_width > 0 .and. totalw > 0) scale = min(scale, availw * sh%fit_width / totalw)
            if (sh%fit_height > 0 .and. totalh > 0) scale = min(scale, availh * sh%fit_height / totalh)
            scale = max(0.1, scale)
        end if
        scale = max(0.1, min(4.0, scale))
        ! pages over the columns and down the rows
        allocate (col_start(1), row_start(1))
        col_start(1) = 1
        used = 0
        do c = 1, nc
            if (used + cw(c) * scale > availw + 0.01 .and. used > 0) then
                col_start = [col_start, c]
                used = 0
            end if
            used = used + cw(c) * scale
        end do
        col_start = [col_start, nc + 1]
        row_start = [1]
        used = 0
        do r = 1, nr
            if (used + rh(r) * scale > availh + 0.01 .and. used > 0) then
                row_start = [row_start, r]
                used = 0
            end if
            used = used + rh(r) * scale
        end do
        row_start = [row_start, nr + 1]
        allocate (page_of(size(col_start) - 1, size(row_start) - 1), origin(2, size(col_start) - 1, size(row_start) - 1))
        ! pages down, then over (Excel's default), or over, then down
        do j = 1, (size(col_start) - 1) * (size(row_start) - 1)
            if (sh%across) then
                pr = (j - 1) / (size(col_start) - 1) + 1
                pc = mod(j - 1, size(col_start) - 1) + 1
            else
                pc = (j - 1) / (size(row_start) - 1) + 1
                pr = mod(j - 1, size(row_start) - 1) + 1
            end if
                cr0 = col_start(pc)
                cr1 = col_start(pc + 1) - 1
                rr0 = row_start(pr)
                rr1 = row_start(pr + 1) - 1
                call push_page(L%pages, page_t(w=sh%page_w, h=sh%page_h, section=1, number=size(L%pages) + 1))
                page = size(L%pages)
                x0 = sh%margins(1)
                y0 = sh%margins(3)
                if (sh%center_h) x0 = x0 + (availw - sum(cw(cr0:cr1)) * scale) / 2
                if (sh%center_v) y0 = y0 + (availh - sum(rh(rr0:rr1)) * scale) / 2
                cx(cr0) = x0
                do c = cr0, cr1
                    cx(c + 1) = cx(c) + cw(c) * scale
                end do
                ry(rr0) = y0
                do r = rr0, rr1
                    ry(r + 1) = ry(r) + rh(r) * scale
                end do
                call sheet_page(d, m, L, sh, page, at, owner, r0, c0, rr0, rr1, cr0, cr1, cx, ry, scale)
                page_of(pc, pr) = page
                origin(:, pc, pr) = [cx(cr0), ry(rr0)]
        end do
        call sheet_shapes()
    contains
        integer function spill_end() result(last)
            !! The last column that left-aligned text of one line reaches.
            integer :: k, col, st2, j2, stop_col
            real :: tw, room, sz
            type(rprops_t) :: rp
            character(len=:), allocatable :: fam
            last = 0
            do k = 1, sh%n_cells
                if (sh%cells(k)%kind /= CELL_STRING .or. len(sh%cells(k)%text) == 0) cycle
                st2 = sh%cells(k)%style
                if (st2 < 1 .or. st2 > size(d%cell_styles)) cycle
                if (d%cell_styles(st2)%h_align /= HALIGN_GENERAL .and. d%cell_styles(st2)%h_align /= HALIGN_LEFT) cycle
                if (d%cell_styles(st2)%wrap .or. index(sh%cells(k)%text, achar(10)) > 0) cycle
                rp = d%cell_styles(st2)%font
                if (rp%size == UNSET .or. rp%size <= 0) rp%size = 22
                if (len_trim(rp%font) == 0) rp%font = "Calibri"
                sz = rp%size / 2.0
                fam = text_family(d, m, rp)
                tw = m%advance(fam, rp%bold == 1, rp%italic == 1, sz, sh%cells(k)%text) + 2.25
                ! the next cell with text in the row stops the text (cells
                ! come in reading order)
                stop_col = 16385
                do j2 = k + 1, sh%n_cells
                    if (sh%cells(j2)%row /= sh%cells(k)%row) exit
                    if (len(sh%cells(j2)%text) > 0) then
                        stop_col = sh%cells(j2)%col
                        exit
                    end if
                end do
                col = sh%cells(k)%col
                room = track(sh%col_width, sh%col_hidden, sh%default_width, col)
                do while (room < tw .and. col + 1 < stop_col)
                    col = col + 1
                    room = room + track(sh%col_width, sh%col_hidden, sh%default_width, col)
                end do
                last = max(last, col)
            end do
        end function spill_end


        subroutine sheet_shapes()
            !! Charts and pictures on every page they reach, each page showing
            !! its share of them.
            integer :: k, a, b
            real :: xs, ys, ws, hs, left, top, right, bottom, x0s, y0s, x1s, y1s
            if (.not. allocated(sh%shapes)) return
            do k = 1, size(sh%shapes)
                associate (s => d%shapes(sh%shapes(k)))
                    if (.not. allocated(s%image)) cycle
                    if (len(s%image) == 0) cycle
                    ! the shape's frame from the range's first cell, in points
                    xs = s%x / 12700.0 - sum([(track(sh%col_width, sh%col_hidden, sh%default_width, c), c = 1, c0 - 1)])
                    ys = s%y / 12700.0 - sum([(track(sh%row_height, sh%row_hidden, sh%default_height, r), r = 1, r0 - 1)])
                    ws = s%cx / 12700.0
                    hs = s%cy / 12700.0
                    if (ws <= 0 .or. hs <= 0) cycle
                    do a = 1, size(col_start) - 1
                        left = sum(cw(1:col_start(a) - 1))
                        right = left + sum(cw(col_start(a):col_start(a + 1) - 1))
                        x0s = max(xs, left)
                        x1s = min(xs + ws, right)
                        if (x1s <= x0s) cycle
                        do b = 1, size(row_start) - 1
                            top = sum(rh(1:row_start(b) - 1))
                            bottom = top + sum(rh(row_start(b):row_start(b + 1) - 1))
                            y0s = max(ys, top)
                            y1s = min(ys + hs, bottom)
                            if (y1s <= y0s) cycle
                            call add_image(L, page_of(a, b), origin(1, a, b) + (x0s - left) * scale, &
                                origin(2, a, b) + (y0s - top) * scale, (x1s - x0s) * scale, (y1s - y0s) * scale, &
                                s%image, 0, 0)
                            L%items(L%n_items)%crop = [(x0s - xs) / ws, (y0s - ys) / hs, &
                                (xs + ws - x1s) / ws, (ys + hs - y1s) / hs]
                        end do
                    end do
                end associate
            end do
        end subroutine sheet_shapes
        logical function formatted(style)
            integer, intent(in) :: style
            integer :: e
            formatted = .false.
            if (style < 1 .or. style > size(d%cell_styles)) return
            formatted = d%cell_styles(style)%fill >= 0
            do e = 1, 4
                if (d%cell_styles(style)%edge(e)%style > 0) formatted = .true.
            end do
        end function formatted
    end subroutine print_sheet

    subroutine sheet_header(d, m, L, sh, page, pages)
        !! The header and footer of a sheet's page from Excel's codes: &L, &C
        !! and &R sections, the fields &P, &N, &A, &D, &T and &F, && for an
        !! &; font codes are passed over. The header's first line stands at
        !! the header margin, the footer's last line at the footer margin.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(sheet_t), intent(in) :: sh
        integer, intent(in) :: page, pages
        type(rprops_t) :: rp
        character(len=:), allocatable :: family
        real :: pt, asc, desc, lh
        rp = rprops_t()
        if (allocated(d%cell_styles)) then
            if (size(d%cell_styles) > 0) rp = d%cell_styles(1)%font
        end if
        if (rp%size == UNSET .or. rp%size <= 0) rp%size = 22
        if (len_trim(rp%font) == 0) rp%font = "Calibri"
        rp%bold = 0
        rp%italic = 0
        pt = rp%size / 2.0
        family = text_family(d, m, rp)
        call m%metrics(family, .false., .false., pt, asc, desc, lh)
        if (allocated(sh%header)) call band(sh%header, .true.)
        if (allocated(sh%footer)) call band(sh%footer, .false.)
    contains
        subroutine band(codes, top)
            character(*), intent(in) :: codes
            logical, intent(in) :: top
            type(header_part_t) :: part(3)
            integer :: k, j, lines, a
            real :: base, w, x
            call header_sections(codes, page, pages, sh%name, part)
            do j = 1, 3
                if (len(part(j)%s) == 0) cycle
                lines = 1
                do k = 1, len(part(j)%s)
                    if (part(j)%s(k:k) == achar(10)) lines = lines + 1
                end do
                if (top) then
                    base = sh%margins(5) + asc
                else
                    base = sh%page_h - sh%margins(6) - desc - (lines - 1) * lh
                end if
                a = 1
                do k = 1, len(part(j)%s) + 1
                    if (k <= len(part(j)%s)) then
                        if (part(j)%s(k:k) /= achar(10)) cycle
                    end if
                    w = m%advance(family, .false., .false., pt, part(j)%s(a:k - 1))
                    select case (j)
                    case (1); x = sh%margins(1)
                    case (2); x = (sh%page_w - w) / 2
                    case default; x = sh%page_w - sh%margins(2) - w
                    end select
                    if (k > a) call add_text(L, page, x, base, w, pt, family, rp, part(j)%s(a:k - 1), 0, 0, 0, m=m)
                    base = base + lh
                    a = k + 1
                end do
            end do
        end subroutine band
    end subroutine sheet_header

    real function track(sizes, hidden, default, k)
        !! The width of column k (or the height of row k) in points.
        real, intent(in) :: sizes(:), default
        logical, intent(in) :: hidden(:)
        integer, intent(in) :: k
        track = default
        if (k > size(sizes)) return
        if (sizes(k) > 0) track = sizes(k)
        if (hidden(k)) track = 0
    end function track

    integer function track_at(sizes, hidden, default, at) result(k)
        !! The column (or row) holding the point `at` points from the first.
        real, intent(in) :: sizes(:), default, at
        logical, intent(in) :: hidden(:)
        real :: edge
        edge = 0.0
        k = 1
        do while (k < 1048576)
            edge = edge + track(sizes, hidden, default, k)
            if (edge > at) return
            k = k + 1
        end do
    end function track_at

    subroutine header_sections(codes, page, pages, name, part)
        !! Excel's header codes as the text of the left, centre and right
        !! sections.
        character(*), intent(in) :: codes
        integer, intent(in) :: page, pages
        character(len=:), allocatable, intent(in) :: name
        type(header_part_t), intent(out) :: part(3)
        integer :: k, j, which
        character(len=16) :: num
        do j = 1, 3
            part(j)%s = ""
        end do
        which = 2
        k = 1
        do while (k <= len(codes))
            if (codes(k:k) /= "&" .or. k == len(codes)) then
                part(which)%s = part(which)%s // codes(k:k)
                k = k + 1
                cycle
            end if
            k = k + 1
            select case (codes(k:k))
            case ("L"); which = 1
            case ("C"); which = 2
            case ("R"); which = 3
            case ("&"); part(which)%s = part(which)%s // "&"
            case ("P", "N")
                write (num, '(i0)') merge(page, pages, codes(k:k) == "P")
                part(which)%s = part(which)%s // trim(num)
            case ("A")
                if (allocated(name)) part(which)%s = part(which)%s // name
            case ('"')
                j = index(codes(k + 1:), '"')
                if (j > 0) k = k + j
            case ("K")
                k = k + 6
            case ("0":"9")
                do while (k < len(codes))
                    if (codes(k + 1:k + 1) < "0" .or. codes(k + 1:k + 1) > "9") exit
                    k = k + 1
                end do
            end select
            k = k + 1
        end do
    end subroutine header_sections

    subroutine sheet_page(d, m, L, sh, page, at, owner, r0, c0, rr0, rr1, cr0, cr1, cx, ry, scale)
        !! The cells of rows rr0..rr1 and columns cr0..cr1 on page `page`.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(sheet_t), intent(in) :: sh
        integer, intent(in) :: page, at(:, :), owner(:, :), r0, c0, rr0, rr1, cr0, cr1
        real, intent(in) :: cx(:), ry(:), scale
        integer :: r, c, j, mg, re, ce, st, fill
        real :: x, y, w, h
        type(border_t) :: grid
        type(cell_look_t) :: look
        integer :: q
        ! every cell's area, to point at it
        do r = rr0, rr1
            do c = cr0, cr1
                q = new_item(L)
                L%items(q) = item_t(kind=ITEM_CELL, page=page, x=cx(c), y=ry(r), w=cx(c + 1) - cx(c), &
                    h=ry(r + 1) - ry(r), run=r0 + r - 1, offset=c0 + c - 1)
            end do
        end do
        ! fills first, then borders, then text; a conditional format's fill
        ! over the style's, also on empty cells
        do r = rr0, rr1
            do c = cr0, cr1
                j = at(r, c)
                fill = -1
                if (j > 0) then
                    st = sh%cells(j)%style
                    if (st >= 1 .and. st <= size(d%cell_styles)) fill = d%cell_styles(st)%fill
                end if
                look = cell_look(sh, r0 + r - 1, c0 + c - 1)
                if (look%fill >= 0) fill = look%fill
                if (fill >= 0 .and. fill /= int(z'FFFFFF')) then
                    call extent(r, c, x, y, w, h)
                    call add_rect(L, page, x, y, w, h, fill)
                end if
            end do
        end do
        if (sh%gridlines) then
            grid = border_t(style=1, size=2, color=int(z'C0C0C0'))
            do r = rr0, rr1 + 1
                call hline(L, page, cx(cr0), cx(cr1 + 1), ry(r), grid)
            end do
            do c = cr0, cr1 + 1
                call vline(L, page, cx(c), ry(rr0), ry(rr1 + 1), grid)
            end do
        end if
        do r = rr0, rr1
            do c = cr0, cr1
                j = at(r, c)
                if (j == 0) cycle
                st = sh%cells(j)%style
                if (st < 1 .or. st > size(d%cell_styles)) cycle
                ! a cell inside a merged range draws only its edges on the
                ! range's outline
                mg = owner(r, c)
                x = cx(c)
                y = ry(r)
                w = cx(c + 1) - x
                h = ry(r + 1) - y
                associate (cs => d%cell_styles(st))
                    if (outline(mg, r, c, 1)) call hline(L, page, x, x + w, y, cs%edge(1))
                    if (outline(mg, r, c, 2)) call vline(L, page, x, y, y + h, cs%edge(2))
                    if (outline(mg, r, c, 3)) call hline(L, page, x, x + w, y + h, cs%edge(3))
                    if (outline(mg, r, c, 4)) call vline(L, page, x + w, y, y + h, cs%edge(4))
                end associate
            end do
        end do
        do r = rr0, rr1
            do c = cr0, cr1
                j = at(r, c)
                if (j == 0) cycle
                if (len(sh%cells(j)%text) == 0) cycle
                mg = owner(r, c)
                if (mg > 0) then
                    if (sh%merges(1, mg) - r0 + 1 /= r .or. sh%merges(2, mg) - c0 + 1 /= c) cycle
                end if
                call cell_text(j, r, c)
            end do
        end do
    contains
        logical function outline(mg, r, c, side)
            !! Whether edge `side` (top, left, bottom, right) of cell (r, c)
            !! lies on the outline of merged range mg (any edge without one).
            integer, intent(in) :: mg, r, c, side
            outline = .true.
            if (mg == 0) return
            select case (side)
            case (1); outline = r == sh%merges(1, mg) - r0 + 1
            case (2); outline = c == sh%merges(2, mg) - c0 + 1
            case (3); outline = r == sh%merges(3, mg) - r0 + 1
            case default; outline = c == sh%merges(4, mg) - c0 + 1
            end select
        end function outline

        subroutine extent(r, c, x, y, w, h, whole)
            !! A cell's rectangle, a merged range's when it starts one: the
            !! part on this page, or with `whole` all of it, as its text is
            !! placed in the whole range.
            integer, intent(in) :: r, c
            real, intent(out) :: x, y, w, h
            logical, intent(in), optional :: whole
            integer :: mg2, k
            x = cx(c)
            y = ry(r)
            re = r
            ce = c
            mg2 = owner(r, c)
            if (mg2 > 0) then
                re = min(rr1, sh%merges(3, mg2) - r0 + 1)
                ce = min(cr1, sh%merges(4, mg2) - c0 + 1)
            end if
            w = cx(ce + 1) - x
            h = ry(re + 1) - y
            if (.not. present(whole) .or. mg2 == 0) return
            do k = c0 + cr1, sh%merges(4, mg2)
                w = w + track(sh%col_width, sh%col_hidden, sh%default_width, k) * scale
            end do
            do k = r0 + rr1, sh%merges(3, mg2)
                h = h + track(sh%row_height, sh%row_hidden, sh%default_height, k) * scale
            end do
        end subroutine extent

        subroutine cell_text(j, r, c)
            integer, intent(in) :: j, r, c
            type(rprops_t) :: rp
            type(cell_look_t) :: look
            character(len=:), allocatable :: family, text
            real :: size, tw_, asc, desc, lh, base, x, y, w, h, room, pad
            integer :: align, cc, st2
            st2 = sh%cells(j)%style
            rp = d%cell_styles(st2)%font
            look = cell_look(sh, sh%cells(j)%row, sh%cells(j)%col)
            if (look%colour >= 0) rp%color = look%colour
            if (look%bold >= 0) rp%bold = look%bold
            if (look%italic >= 0) rp%italic = look%italic
            if (rp%size == UNSET .or. rp%size <= 0) rp%size = 22
            if (len_trim(rp%font) == 0) rp%font = "Calibri"
            size = rp%size / 2.0 * scale
            family = text_family(d, m, rp)
            call m%metrics(family, rp%bold == 1, rp%italic == 1, size, asc, desc, lh)
            call extent(r, c, x, y, w, h, .true.)
            pad = 2.25 * scale
            text = sh%cells(j)%text
            tw_ = m%advance(family, rp%bold == 1, rp%italic == 1, size, text)
            align = d%cell_styles(st2)%h_align
            if (align == HALIGN_GENERAL) then
                select case (sh%cells(j)%kind)
                case (CELL_NUMBER); align = HALIGN_RIGHT
                case (CELL_BOOL, CELL_ERROR); align = HALIGN_CENTER
                case default; align = HALIGN_LEFT
                end select
            end if
            ! a number in the General format that does not fit is shown with
            ! fewer decimals, then in scientific notation, as Excel does
            if (sh%cells(j)%kind == CELL_NUMBER .and. tw_ > w - 2 * pad .and. owner(r, c) == 0 .and. &
                lower_ascii(trim(d%cell_styles(st2)%num_fmt)) == "general") then
                text = general_fit(m, sh%cells(j)%value, sh%cells(j)%text, w - 2 * pad, family, rp%bold == 1, &
                    rp%italic == 1, size)
                tw_ = m%advance(family, rp%bold == 1, rp%italic == 1, size, text)
            end if
            ! a number that does not fit shows ###
            if (sh%cells(j)%kind == CELL_NUMBER .and. tw_ > w - 2 * pad .and. owner(r, c) == 0) then
                text = repeat("#", max(1, int((w - 2 * pad) / max(0.1, m%advance(family, .false., .false., size, "#")))))
                tw_ = m%advance(family, rp%bold == 1, rp%italic == 1, size, text)
            end if
            select case (d%cell_styles(st2)%v_align)
            case (CELL_TOP); base = y + asc + 1.0 * scale
            case (CELL_CENTER); base = y + (h - (asc + desc)) / 2 + asc
            case default; base = y + h - desc - 1.0 * scale
            end select
            ! paragraphs of a cell stand on lines of their own
            if ((d%cell_styles(st2)%wrap .and. tw_ > w - 2 * pad) .or. index(text, achar(10)) > 0) then
                call wrapped(text, x + pad, w - 2 * pad, y, h, family, rp, size, asc, desc, lh, align)
                return
            end if
            ! text spills over empty cells to its right (left aligned) or
            ! left (right aligned), else it is cut at the cell
            room = w
            if (align == HALIGN_LEFT .and. sh%cells(j)%kind == CELL_STRING) then
                cc = c + 1
                do while (cc <= cr1 .and. room < tw_ + 2 * pad)
                    if (at(r, cc) > 0) then
                        if (len(sh%cells(at(r, cc))%text) > 0) exit
                    end if
                    room = room + (cx(cc + 1) - cx(cc))
                    cc = cc + 1
                end do
            end if
            ! text reaching past the page's last column is cut there
            if (align == HALIGN_LEFT .and. sh%cells(j)%kind == CELL_STRING .and. x + pad + tw_ > cx(cr1 + 1)) then
                do while (len(text) > 1)
                    if (x + pad + m%advance(family, rp%bold == 1, rp%italic == 1, size, text) <= cx(cr1 + 1)) exit
                    text = text(1:len(text) - 1)
                end do
                tw_ = m%advance(family, rp%bold == 1, rp%italic == 1, size, text)
            end if
            select case (align)
            case (HALIGN_RIGHT)
                call add_text(L, page, x + w - pad - tw_, base, tw_, size, family, rp, text, 0, 0, 0, m=m)
            case (HALIGN_CENTER)
                call add_text(L, page, x + (w - tw_) / 2, base, tw_, size, family, rp, text, 0, 0, 0, m=m)
            case default
                call add_text(L, page, x + pad + d%cell_styles(st2)%indent * 9.0 * scale, base, tw_, size, &
                    family, rp, text, 0, 0, 0, m=m)
            end select
        end subroutine cell_text

        subroutine wrapped(text, x, w, y, h, family, rp, size, asc, desc, lh, align)
            !! Text broken at spaces into lines of width w, from the cell's top.
            character(*), intent(in) :: text, family
            real, intent(in) :: x, w, y, h, size, asc, desc, lh
            type(rprops_t), intent(in) :: rp
            integer, intent(in) :: align
            integer :: a, b, last_space
            real :: base, lw
            base = y + asc + 1.0 * scale
            a = 1
            do while (a <= len(text))
                b = a
                last_space = 0
                do while (b <= len(text))
                    if (text(b:b) == achar(10)) exit
                    if (text(b:b) == " ") last_space = b
                    if (m%advance(family, rp%bold == 1, rp%italic == 1, size, text(a:b)) > w .and. last_space > a) then
                        b = last_space
                        exit
                    end if
                    b = b + 1
                end do
                b = min(b, len(text) + 1)
                lw = m%advance(family, rp%bold == 1, rp%italic == 1, size, text(a:b - 1))
                if (base - asc > y + h) exit
                select case (align)
                case (HALIGN_RIGHT)
                    call add_text(L, page, x + w - lw, base, lw, size, family, rp, text(a:b - 1), 0, 0, 0, m=m)
                case (HALIGN_CENTER)
                    call add_text(L, page, x + (w - lw) / 2, base, lw, size, family, rp, text(a:b - 1), 0, 0, 0, m=m)
                case default
                    call add_text(L, page, x, base, lw, size, family, rp, text(a:b - 1), 0, 0, 0, m=m)
                end select
                base = base + lh
                a = b + 1
            end do
        end subroutine wrapped
    end subroutine sheet_page

    subroutine layout_slides(d, m, L)
        !! A presentation's slides as pages: each slide's background, then
        !! its shapes in order (fill, outline, picture, and text laid out in
        !! the frame less its insets, anchored at the top, middle or bottom).
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(out) :: L
        type(flow_t) :: f
        integer :: k, j
        real :: w, h
        markup = .false.
        n_wraps = 0
        allocate (L%pages(0), L%items(1024), L%images(8))
        allocate (L%line_first(256), L%line_para(256), L%line_top(256), L%line_bottom(256))
        allocate (L%note_page(1))
        L%note_page = 0
        w = real(d%slide_w) / 12700.0
        h = real(d%slide_h) / 12700.0
        m%powerpoint = .true.
        L%loop = d%show_loop
        allocate (L%boxes(4, d%n_shapes), L%names(d%n_shapes))
        do k = 1, d%n_shapes
            L%boxes(:, k) = real([d%shapes(k)%x, d%shapes(k)%y, d%shapes(k)%cx, d%shapes(k)%cy]) / 12700.0
            L%names(k) = d%shapes(k)%name
        end do
        if (allocated(d%slides)) then
            do k = 1, size(d%slides)
                call push_page(L%pages, page_t(w=w, h=h, section=1, first=.true., number=size(L%pages) + 1, &
                    steps=d%slides(k)%steps, hidden=d%slides(k)%hidden, transition=d%slides(k)%transition, &
                    transition_ms=d%slides(k)%transition_ms, slide=k, advance_ms=d%slides(k)%advance_ms, &
                    transition_dir=d%slides(k)%transition_dir, through_black=d%slides(k)%through_black))
                if (allocated(d%slides(k)%effects)) then
                    L%pages(size(L%pages))%effects = d%slides(k)%effects
                else
                    allocate (L%pages(size(L%pages))%effects(0))
                end if
                f%page = size(L%pages)
                f%page_w = w
                f%page_h = h
                f%paging = .false.
                call draw_background(d%slides(k))
                do j = 1, size(d%slides(k)%shapes)
                    call draw_shape(d, m, L, f, d%slides(k)%shapes(j))
                end do
            end do
        end if
        m%powerpoint = .false.
        if (size(L%pages) == 0) L%pages = [page_t(w=w, h=h)]
        call put_behind(L)
    contains
        subroutine draw_background(sl)
            !! A slide's background picture, gradient or colour (white none).
            type(slide_t), intent(in) :: sl
            if (allocated(sl%background_image)) then
                if (len(sl%background_image) > 0) then
                    call add_image(L, f%page, 0.0, 0.0, w, h, sl%background_image, 0, 0)
                    return
                end if
            end if
            if (allocated(sl%background_gradient%colours)) then
                if (size(sl%background_gradient%colours) > 0) then
                    call add_gradient(L, f%page, reshape([0.0, 0.0, w, 0.0, w, h, 0.0, h], [2, 4]), &
                        sl%background_gradient, 0.0, 0.0, w, h, 0.0)
                    return
                end if
            end if
            if (sl%background >= 0 .and. sl%background /= int(z'FFFFFF')) &
                call add_rect(L, f%page, 0.0, 0.0, w, h, sl%background)
        end subroutine draw_background
    end subroutine layout_slides

    recursive subroutine draw_shape(d, m, L, f, k)
        !! Shape k of the document on page f%page.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(in) :: f
        integer, intent(in) :: k
        type(flow_t) :: cf
        type(border_t) :: edge
        type(shape_t) :: framed
        real :: x, y, w, h, top, used, room, dy, tb(4), cw, gap, shift, deepest, fx0, fy0, fw, fh, u, v, ca, sa
        integer :: first, j, drawn, quarter, l0, kk, col, i1
        drawn = L%n_items + 1
        call draw()
        ! the shape's items, and its paragraphs', shown and removed by builds
        do j = drawn, L%n_items
            L%items(j)%shape = k
            L%items(j)%appear = d%shapes(k)%appear
            L%items(j)%leave = d%shapes(k)%leave
            if (L%items(j)%para > 0 .and. L%items(j)%para <= d%n_paras) then
                L%items(j)%appear = max(L%items(j)%appear, d%paras(L%items(j)%para)%appear)
                if (d%paras(L%items(j)%para)%leave > 0) L%items(j)%leave = d%paras(L%items(j)%para)%leave
            end if
        end do
    contains
    recursive subroutine draw()
        associate (s => d%shapes(k))
            x = real(s%x) / 12700.0
            y = real(s%y) / 12700.0
            w = real(s%cx) / 12700.0
            h = real(s%cy) / 12700.0
            if (s%glow >= 0 .and. s%glow_radius > 0.0) call draw_halo(s, s%glow, s%glow_alpha, 0.0, 0.0, 1.0, 1.0, &
                s%glow_radius, s%glow_radius)
            if (s%shadow%color >= 0) call draw_halo(s, s%shadow%color, s%shadow%alpha, &
                s%shadow%dist * cos(s%shadow%dir * acos(-1.0) / 180.0), &
                s%shadow%dist * sin(s%shadow%dir * acos(-1.0) / 180.0), s%shadow%sx, s%shadow%sy, s%shadow%blur, 0.0)
            if (s%kind == SHAPE_PICTURE .or. s%kind == SHAPE_CHART) then
                ! a quarter turn shows the frame turned about its centre
                quarter = modulo(nint(s%rotation / 90.0), 4)
                if (abs(s%rotation - 90.0 * nint(s%rotation / 90.0)) > 0.5) quarter = 0
                if (s%kind == SHAPE_PICTURE .and. s%fill >= 0 .and. allocated(s%paths) .and. quarter == 0) then
                    framed = s
                    framed%kind = SHAPE_RECT
                    framed%line = -1
                    if (allocated(framed%image)) deallocate (framed%image)
                    call add_geometry(L, f%page, framed, x, y, w, h)
                else if (s%kind == SHAPE_PICTURE .and. s%fill >= 0) then
                    if (mod(quarter, 2) == 1) then
                        call add_rect(L, f%page, x + (w - h) / 2, y + (h - w) / 2, h, w, s%fill)
                    else
                        call add_rect(L, f%page, x, y, w, h, s%fill)
                    end if
                end if
                if (len(s%image) == 0) return
                if (s%kind == SHAPE_PICTURE .and. mod(quarter, 2) == 1) then
                    call add_image(L, f%page, x + (w - h) / 2, y + (h - w) / 2, h, w, s%image // &
                        picture_fx(s, quarter), 0, 0)
                else if (s%kind == SHAPE_PICTURE) then
                    call add_image(L, f%page, x, y, w, h, s%image // picture_fx(s, quarter), 0, 0)
                    ! a picture turned by other than quarters turns as a whole
                    if (quarter == 0) L%items(L%n_items)%turn = nint(s%rotation)
                    if (allocated(s%media)) then
                        L%items(L%n_items)%media = s%media
                        L%items(L%n_items)%video = s%video
                        L%items(L%n_items)%autoplay = s%autoplay
                    end if
                    ! its reflection below it: upside down, fading out
                    if (s%reflect_end > 0.0 .and. quarter == 0) call add_image(L, f%page, x, &
                        y + h + s%reflect_dist, w, h, s%image // reflected_fx(s), 0, 0)
                else
                    call add_image(L, f%page, x, y, w, h, s%image, 0, 0)
                end if
                ! its outline over it, along its shape where it has one
                if (s%kind == SHAPE_PICTURE .and. s%line >= 0 .and. s%line_w > 0 .and. quarter == 0 .and. &
                    allocated(s%paths)) then
                    framed = s
                    framed%kind = SHAPE_RECT
                    framed%fill = -1
                    framed%gradient = gradient_t()
                    if (allocated(framed%image)) deallocate (framed%image)
                    call add_geometry(L, f%page, framed, x, y, w, h)
                else if (s%kind == SHAPE_PICTURE .and. s%line >= 0 .and. s%line_w > 0 .and. quarter == 0) then
                    edge = border_t(style=1, size=max(1, nint(8.0 * real(s%line_w) / 12700.0)), color=s%line)
                    call hline(L, f%page, x, x + w, y, edge)
                    call hline(L, f%page, x, x + w, y + h, edge)
                    call vline(L, f%page, x, y, y + h, edge)
                    call vline(L, f%page, x + w, y, y + h, edge)
                end if
                if (len_trim(s%bevel) > 0 .and. quarter == 0) call add_bevel(L, f%page, s, x, y, w, h)
                return
            end if
            if (allocated(s%paths)) then
                ! its own outline
                call add_geometry(L, f%page, s, x, y, w, h)
                if (len_trim(s%bevel) > 0 .and. (s%fill >= 0 .or. graded(s%gradient))) &
                    call add_bevel(L, f%page, s, x, y, w, h)
            else if (s%fill >= 0 .and. graded(s%gradient)) then
                call add_gradient(L, f%page, reshape([x, y, x + w, y, x + w, y + h, x, y + h], [2, 4]), &
                    s%gradient, x, y, w, h, 0.0)
            else if (s%fill >= 0) then
                call add_rect(L, f%page, x, y, w, h, s%fill)
                if (len_trim(s%bevel) > 0) call add_bevel(L, f%page, s, x, y, w, h)
                L%items(L%n_items)%opacity = s%fill_alpha / 100000.0
            end if
            ! a picture fill over the frame
            if (allocated(s%image)) then
                if (len(s%image) > 0) call add_image(L, f%page, x, y, w, h, s%image // picture_fx(s, 0), 0, 0)
            end if
            if (s%line >= 0 .and. s%line_w > 0 .and. .not. allocated(s%paths) .and. len_trim(s%dash) > 0) then
                ! a dashed frame: its rectangle as a path, stroked in dashes
                framed = s
                framed%fill = -1
                allocate (framed%paths(1))
                framed%paths(1)%ops = [PATH_MOVE, PATH_LINE, PATH_LINE, PATH_LINE, PATH_CLOSE]
                framed%paths(1)%pts = reshape([0.0, 0.0, real(s%cx), 0.0, real(s%cx), real(s%cy), 0.0, &
                    real(s%cy)], [2, 4])
                call add_geometry(L, f%page, framed, x, y, w, h)
            else if (s%line >= 0 .and. s%line_w > 0 .and. .not. allocated(s%paths)) then
                edge = border_t(style=1, size=max(1, nint(8.0 * real(s%line_w) / 12700.0)), color=s%line)
                if (s%kind == SHAPE_LINE) then
                    if (h < 0.5) then
                        call hline(L, f%page, x, x + w, y, edge)
                    else if (w < 0.5) then
                        call vline(L, f%page, x, y, y + h, edge)
                    end if
                else
                    call hline(L, f%page, x, x + w, y, edge)
                    call hline(L, f%page, x, x + w, y + h, edge)
                    call vline(L, f%page, x, y, y + h, edge)
                    call vline(L, f%page, x + w, y, y + h, edge)
                end if
            end if
            do j = 1, size(s%children)
                call draw_shape(d, m, L, f, s%children(j))
            end do
            if (size(s%blocks) == 0) return
            cf = f
            cf%paging = .false.
            ! the text in its geometry's text box, less the insets
            ! turned text: laid out unturned in the frame turned at the origin,
            ! then turned into place
            fx0 = x
            fy0 = y
            fw = w
            fh = h
            if (s%text_turn == 90 .or. s%text_turn == 270) then
                x = 0.0
                y = 0.0
                w = fh
                h = fw
            end if
            tb = [0.0, 0.0, w, h]
            if (all(s%text_box >= 0) .and. s%text_turn == 0) tb = real(s%text_box) / 12700.0
            cf%x0 = x + tb(1) + real(s%insets(1)) / 12700.0
            cf%width = max(1.0, tb(3) - tb(1) - real(s%insets(1) + s%insets(3)) / 12700.0)
            if (.not. s%wrap) cf%width = 10000.0
            top = y + tb(2) + real(s%insets(2)) / 12700.0
            cf%y = top
            cf%top = top
            cf%at_top = .true.
            cf%soft_top = .true.
            cf%last_after = 0.0
            cf%last_style = ""
            cf%last_contextual = .false.
            cf%last_bordered = .false.
            cf%ncol = 1
            ! text columns: each as wide as its share of the box less the gaps
            gap = real(s%column_gap) / 12700.0
            if (s%columns > 1) cf%width = max(1.0, (cf%width - gap * (s%columns - 1)) / s%columns)
            cw = cf%width
            first = L%n_items + 1
            l0 = L%n_lines + 1
            call layout_blocks(d, m, L, cf, s%blocks)
            ! unwrapped text laid out from the frame's left edge: centred and
            ! right-aligned paragraphs then about the frame's middle or to its
            ! right edge
            if (.not. s%wrap) then
                do j = first, L%n_items
                    if (L%items(j)%para < 1 .or. L%items(j)%para > d%n_paras) cycle
                    select case (d%paras(L%items(j)%para)%pp%align)
                    case (ALIGN_CENTER)
                        call move_items(L, j, (tb(3) - tb(1) - real(s%insets(1) + s%insets(3)) / 12700.0 - &
                            cf%width) / 2, 0.0, f%page, j)
                    case (ALIGN_RIGHT)
                        call move_items(L, j, tb(3) - tb(1) - real(s%insets(1) + s%insets(3)) / 12700.0 - &
                            cf%width, 0.0, f%page, j)
                    end select
                end do
            end if
            ! the last paragraph's space after counts for no anchoring
            ! (PowerPoint without spcFirstLastPara, measured)
            used = cf%y - top - cf%last_after
            room = tb(4) - tb(2) - real(s%insets(2) + s%insets(4)) / 12700.0
            if (s%columns > 1 .and. L%n_lines >= l0) then
                ! lines below the box go on at the top of the next column
                col = 1
                shift = 0.0
                deepest = 0.0
                do kk = l0, L%n_lines
                    if (L%line_bottom(kk) - shift > top + room + 0.01 .and. col < s%columns .and. &
                        L%line_top(kk) - shift > top + 0.01) then
                        ! the space above the line kept at the column's top, as PowerPoint keeps it
                        col = col + 1
                        shift = L%line_top(kk) - top
                        if (kk > l0) shift = min(shift, L%line_bottom(kk - 1) - top)
                    end if
                    i1 = L%n_items
                    if (kk < L%n_lines) i1 = L%line_first(kk + 1) - 1
                    if (col > 1 .and. i1 >= L%line_first(kk)) call move_items(L, L%line_first(kk), &
                        (col - 1) * (cw + gap), -shift, f%page, i1)
                    if (col > 1) then
                        L%line_top(kk) = L%line_top(kk) - shift
                        L%line_bottom(kk) = L%line_bottom(kk) - shift
                    end if
                    deepest = max(deepest, L%line_bottom(kk) - top)
                end do
                used = deepest
            end if
            dy = 0.0
            select case (s%anchor)
            case (ANCHOR_MIDDLE); dy = (room - used) / 2
            case (ANCHOR_BOTTOM); dy = room - used
            end select
            if (dy /= 0.0 .and. L%n_items >= first) call move_items(L, first, 0.0, dy, f%page)
            if (s%text_turn == 90 .or. s%text_turn == 270) then
                do j = first, L%n_items
                    associate (it => L%items(j))
                        u = it%x
                        v = it%y
                        if (s%text_turn == 90) then
                            it%x = fx0 + fw - v
                            it%y = fy0 + u
                        else
                            it%x = fx0 + v
                            it%y = fy0 + fh - u
                        end if
                        if (it%kind == ITEM_TEXT) then
                            it%turn = s%text_turn
                        else
                            ! a box (a highlight, a rule) turned with its corner
                            u = it%w
                            it%w = it%h
                            it%h = u
                            if (s%text_turn == 90) it%x = it%x - it%w
                            if (s%text_turn == 270) it%y = it%y - it%h
                        end if
                    end associate
                end do
                x = fx0
                y = fy0
                w = fw
                h = fh
            end if
            ! a turned shape's text turns with it about the frame's centre
            if (abs(s%rotation) > 0.5 .and. abs(s%rotation - 360.0) > 0.5) then
                ca = cos(s%rotation * acos(-1.0) / 180.0)
                sa = sin(s%rotation * acos(-1.0) / 180.0)
                do j = first, L%n_items
                    associate (it => L%items(j))
                        u = it%x - (x + 0.5 * w)
                        v = it%y - (y + 0.5 * h)
                        it%x = x + 0.5 * w + ca * u - sa * v
                        it%y = y + 0.5 * h + sa * u + ca * v
                        if (it%kind == ITEM_TEXT) it%turn = modulo(it%turn + nint(s%rotation), 360)
                    end associate
                end do
            end if
        end associate
    end subroutine draw

    subroutine draw_halo(s, colour, alpha, dx, dy, sx, sy, blur, grow)
        !! A shadow or glow of s: its outline (or frame) in `colour` at
        !! `alpha` (thousandths of a percent), moved by (dx, dy), sized by
        !! (sx, sy) and grown by `grow` points all round; a blurred one as
        !! layers from blur/2 inside to blur/2 outside that outline, which
        !! together reach the opacity.
        type(shape_t), intent(in) :: s
        integer, intent(in) :: colour, alpha
        real, intent(in) :: dx, dy, sx, sy, blur, grow
        type(shape_t) :: ghost
        integer :: n, i, j0, j
        real :: g, sw, sh, a, x0, y0
        logical :: pictured
        pictured = .false.
        if (allocated(s%image)) pictured = len_trim(s%image) > 0
        if (s%fill < 0 .and. s%line < 0 .and. .not. pictured) return
        if (s%kind == SHAPE_LINE .or. s%kind == SHAPE_TABLE .or. s%kind == SHAPE_GROUP) return
        sw = w * sx
        sh = h * sy
        n = merge(4, 1, blur > 0.5)
        a = 1.0 - (1.0 - alpha / 100000.0) ** (1.0 / n)
        ghost = s
        ghost%gradient = gradient_t()
        ghost%fill = colour
        ghost%line = -1
        ! an outline without a fill casts the outline's shadow
        if (s%fill < 0 .and. .not. pictured) then
            ghost%fill = -1
            ghost%line = colour
        end if
        do i = 1, n
            g = grow
            if (n > 1) g = grow + blur * ((i - 0.5) / n - 0.5)
            x0 = x + dx + (w - sw) / 2 - g
            y0 = y + dy + (h - sh) / 2 - g
            j0 = L%n_items + 1
            if (allocated(s%paths)) then
                ! a picture's halo follows its outline, not its frame
                ghost%kind = SHAPE_RECT
                if (allocated(ghost%image)) deallocate (ghost%image)
                call add_geometry(L, f%page, ghost, x0, y0, sw + 2 * g, sh + 2 * g)
            else
                call add_rect(L, f%page, x0, y0, sw + 2 * g, sh + 2 * g, colour)
            end if
            do j = j0, L%n_items
                L%items(j)%opacity = a
            end do
        end do
    end subroutine draw_halo
    end subroutine draw_shape

    function reflected_fx(s) result(fx)
        !! A picture's effects for its reflection: flipped upside down and
        !! fading from the reflection's opacity at its top to its end one at
        !! the share it shows, transparent below.
        type(shape_t), intent(in) :: s
        character(len=:), allocatable :: fx
        character(len=96) :: t
        fx = picture_fx(s, 0)
        if (len(fx) == 0) fx = "#"
        write (t, '("v;m=",f0.4,",",f0.4,",",f0.4,";")') s%reflect_start, s%reflect_stop, s%reflect_end
        fx = fx // trim(t)
    end function reflected_fx

    function picture_fx(s, quarter) result(fx)
        !! What a slide's picture needs done to its pixels, after `#` in its
        !! image key: crop shares, quarter turns, flips, a colour change,
        !! brightness and contrast, opacity, grey and duotone; "" for nothing.
        type(shape_t), intent(in) :: s
        integer, intent(in) :: quarter
        character(len=:), allocatable :: fx
        character(len=96) :: t
        fx = ""
        if (any(s%crop /= 0.0)) then
            write (t, '("c=",3(f0.5,","),f0.5,";")') s%crop
            fx = fx // trim(t)
        end if
        ! a picture in a shape other than a rectangle shows only inside it
        fx = fx // outline_mask(s)
        if (quarter /= 0) fx = fx // "r=" // char(48 + quarter) // ";"
        if (s%flip_h) fx = fx // "h;"
        if (s%flip_v) fx = fx // "v;"
        if (s%recolour(1) >= 0) then
            write (t, '("k=",i0,",",i0,";")') s%recolour
            fx = fx // trim(t)
        end if
        if (s%bright /= 0 .or. s%contrast /= 0) then
            write (t, '("l=",i0,",",i0,";")') s%bright, s%contrast
            fx = fx // trim(t)
        end if
        if (s%alpha /= 100000) then
            write (t, '("a=",i0,";")') s%alpha
            fx = fx // trim(t)
        end if
        if (s%gray) fx = fx // "g;"
        if (s%soft_edge > 0.0 .and. s%cx > 0 .and. s%cy > 0) then
            write (t, '("e=",f0.4,",",f0.4,";")') s%soft_edge * 12700.0 / real(s%cx), s%soft_edge * 12700.0 / real(s%cy)
            fx = fx // trim(t)
        end if
        if (all(s%duotone >= 0)) then
            write (t, '("d=",i0,",",i0,";")') s%duotone
            fx = fx // trim(t)
        end if
        if (len(fx) > 0) fx = "#" // fx
    end function picture_fx

    function outline_mask(s) result(fx)
        !! A picture's outline as a mask after `p=`: the points of its first
        !! filled path, curves flattened, as shares of its frame (at most 64
        !! points); "" for a rectangle.
        type(shape_t), intent(in) :: s
        character(len=:), allocatable :: fx
        real, allocatable :: q(:, :)
        real :: a(2), b(2), c(2), e(2), t
        integer :: j, k, at, n, step
        character(len=16) :: num
        fx = ""
        if (.not. allocated(s%paths) .or. s%cx <= 0 .or. s%cy <= 0) return
        do j = 1, size(s%paths)
            if (s%paths(j)%fill == PATH_FILL_NONE .or. .not. allocated(s%paths(j)%ops)) cycle
            allocate (q(2, 0))
            at = 1
            a = 0.0
            do k = 1, size(s%paths(j)%ops)
                select case (s%paths(j)%ops(k))
                case (PATH_MOVE, PATH_LINE)
                    a = s%paths(j)%pts(:, at)
                    q = reshape([q, a], [2, size(q, 2) + 1])
                    at = at + 1
                case (PATH_CUBIC)
                    b = s%paths(j)%pts(:, at)
                    c = s%paths(j)%pts(:, at + 1)
                    e = s%paths(j)%pts(:, at + 2)
                    do n = 1, 8
                        t = real(n) / 8.0
                        q = reshape([q, (1 - t)**3 * a + 3 * (1 - t)**2 * t * b + 3 * (1 - t) * t**2 * c + t**3 * e], &
                            [2, size(q, 2) + 1])
                    end do
                    a = e
                    at = at + 3
                end select
            end do
            exit
        end do
        if (.not. allocated(q)) return
        if (size(q, 2) < 3) return
        q(1, :) = q(1, :) / real(s%cx)
        q(2, :) = q(2, :) / real(s%cy)
        ! a rectangle needs no mask
        if (size(q, 2) <= 5 .and. all(abs(q - nint(q)) < 1e-3)) return
        step = max(1, (size(q, 2) + 63) / 64)
        fx = "p="
        do k = 1, size(q, 2), step
            write (num, '(f0.3, ",", f0.3)') q(:, k)
            fx = fx // trim(num) // ","
        end do
        fx(len(fx):len(fx)) = ";"
    end function outline_mask

    subroutine push_page(pages, pg)
        !! pg after the pages (grown by moving, each copied by assignment, as
        !! pages carry a slide's effects).
        type(page_t), allocatable, intent(inout) :: pages(:)
        type(page_t), intent(in) :: pg
        type(page_t), allocatable :: grown(:)
        integer :: k
        allocate (grown(size(pages) + 1))
        do k = 1, size(pages)
            grown(k) = pages(k)
        end do
        grown(size(grown)) = pg
        call move_alloc(grown, pages)
    end subroutine push_page

    function layout_builds(L, leaving) result(B)
        !! L as a slide show: each slide of builds as one page per step,
        !! step 0 as the slide opens, then one more after each click, each
        !! page with the items shown at that step; hidden slides left out.
        !! Pages without builds stay as they are. With `leaving` the items
        !! a click removes stay on its page, for its exit effects to play.
        type(layout_t), intent(in) :: L
        logical, intent(in), optional :: leaving
        type(layout_t) :: B
        integer :: p, s, j, n, gone
        integer, allocatable :: first(:)
        gone = 0
        if (present(leaving)) then
            if (leaving) gone = 1
        end if
        B = L
        deallocate (B%pages)
        allocate (B%pages(0))
        B%n_items = 0
        allocate (first(size(L%pages)))
        first = 0
        do p = 1, size(L%pages)
            if (L%pages(p)%hidden) cycle
            first(p) = size(B%pages) + 1
            do s = 0, L%pages(p)%steps
                call push_page(B%pages, L%pages(p))
                B%pages(size(B%pages))%steps = 0
                B%pages(size(B%pages))%step = s
                ! only the slide comes on with its transition, not its builds
                if (s > 0) B%pages(size(B%pages))%transition = ""
            end do
        end do
        n = 0
        do j = 1, L%n_items
            if (L%items(j)%page < 1 .or. L%items(j)%page > size(L%pages)) cycle
            if (first(L%items(j)%page) == 0) cycle
            n = n + L%pages(L%items(j)%page)%steps + 1
        end do
        deallocate (B%items)
        allocate (B%items(max(1, n)))
        do j = 1, L%n_items
            p = L%items(j)%page
            if (p < 1 .or. p > size(L%pages)) cycle
            if (first(p) == 0) cycle
            do s = 0, L%pages(p)%steps
                if (L%pages(p)%steps > 0) then
                    if (L%items(j)%appear > s) cycle
                    if (L%items(j)%leave > 0 .and. L%items(j)%leave + gone <= s) cycle
                end if
                B%n_items = B%n_items + 1
                B%items(B%n_items) = L%items(j)
                B%items(B%n_items)%page = first(p) + s
            end do
        end do
    end function layout_builds

    recursive subroutine draw_box(d, m, L, f, j, x, y)
        !! Shape run j with its top left corner at (x, y): fill, outline and
        !! its text box's blocks inside the insets.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(in) :: f
        integer, intent(in) :: j
        real, intent(in) :: x, y
        type(flow_t) :: cf
        type(border_t) :: edge
        real :: w, h
        associate (r => d%runs(j))
            w = real(r%cx) / 12700.0
            h = real(r%cy) / 12700.0
            if (r%fill >= 0) then
                call add_rect(L, f%page, x, y, w, h, r%fill)
                if (r%behind) call to_front_of_page(L, L%n_items)
            end if
            if (r%line >= 0 .and. r%line_w > 0) then
                edge = border_t(style=1, size=max(1, nint(8.0 * real(r%line_w) / 12700.0)), color=r%line)
                call hline(L, f%page, x, x + w, y, edge)
                call hline(L, f%page, x, x + w, y + h, edge)
                call vline(L, f%page, x, y, y + h, edge)
                call vline(L, f%page, x + w, y, y + h, edge)
            end if
            if (.not. allocated(r%blocks)) return
            if (size(r%blocks) == 0) return
            cf = f
            cf%paging = .false.
            cf%x0 = x + real(r%insets(1)) / 12700.0
            cf%width = max(1.0, w - real(r%insets(1) + r%insets(3)) / 12700.0)
            cf%y = y + real(r%insets(2)) / 12700.0
            cf%at_top = .true.
            cf%soft_top = .false.
            cf%last_after = 0.0
            cf%last_style = ""
            cf%last_contextual = .false.
            cf%last_bordered = .false.
            cf%ncol = 1
            call layout_blocks(d, m, L, cf, r%blocks)
        end associate
    end subroutine draw_box

    recursive subroutine anchored_pictures(d, m, L, f, k)
        !! The anchored pictures and shapes of paragraph k at their positions
        !! on the current page. They take no room in the lines; one wrapped top
        !! and bottom moves the paragraph's text below it.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer, intent(in) :: k
        integer :: j
        real :: w, h, x, y, fx, fw, fy, fh
        do j = d%paras(k)%first_run, d%paras(k)%first_run + d%paras(k)%n_runs - 1
            associate (r => d%runs(j))
                if ((r%kind /= RUN_IMAGE .and. r%kind /= RUN_BOX) .or. .not. r%floating) cycle
                w = real(r%cx) / 12700.0
                h = real(r%cy) / 12700.0
                select case (trim(r%h_rel))
                case ("page")
                    fx = 0.0
                    fw = f%page_w
                case ("margin")
                    fx = f%margin_l
                    fw = f%page_w - f%margin_l - f%margin_r
                case ("leftMargin", "insideMargin")
                    fx = 0.0
                    fw = f%margin_l
                case ("rightMargin", "outsideMargin")
                    fx = f%page_w - f%margin_r
                    fw = f%margin_r
                case default
                    fx = f%x0
                    fw = f%width
                end select
                select case (trim(r%h_align))
                case ("left", "inside")
                    x = fx
                case ("center")
                    x = fx + 0.5 * (fw - w)
                case ("right", "outside")
                    x = fx + fw - w
                case default
                    x = fx + real(r%h_off) / 12700.0
                end select
                select case (trim(r%v_rel))
                case ("page")
                    fy = 0.0
                    fh = f%page_h
                case ("margin")
                    fy = f%top
                    fh = f%bottom - f%top
                case ("topMargin")
                    fy = 0.0
                    fh = f%top
                case ("bottomMargin")
                    fy = f%bottom
                    fh = f%page_h - f%bottom
                case default
                    fy = f%y
                    fh = 0.0
                end select
                select case (trim(r%v_align))
                case ("top")
                    y = fy
                case ("center")
                    y = fy + 0.5 * (fh - h)
                case ("bottom")
                    y = fy + fh - h
                case default
                    y = fy + real(r%v_off) / 12700.0
                end select
                if (r%kind == RUN_BOX) then
                    call draw_box(d, m, L, f, j, x + real(r%dx) / 12700.0, y + real(r%dy) / 12700.0)
                else
                    call add_image(L, f%page, x + real(r%dx) / 12700.0, y + real(r%dy) / 12700.0, w, h, &
                        r%image, k, j)
                    L%items(L%n_items)%crop = real(r%crop) / 100000.0
                    if (r%behind) call to_front_of_page(L, L%n_items)
                    call picture_outline(L, f%page, r, x, y, w, h)
                end if
                ! a picture on its own lines above where the text has got to on
                ! the page (placed at the top of the page or margin): the text
                ! below its top moves down under it, as Word lays the page again
                if (trim(r%wrap) == "topAndBottom" .and. f%paging .and. .not. r%behind .and. &
                    (trim(r%v_rel) == "page" .or. trim(r%v_rel) == "margin") .and. &
                    y < f%y - 0.01 .and. y >= f%top - 0.01) &
                    call push_below(L, f, y + real(r%dy - r%dist(2)) / 12700.0, &
                    h + real(r%dist(2) + r%dist(4)) / 12700.0, L%n_items)
                if (trim(r%wrap) == "topAndBottom" .and. y + h > f%y) f%y = y + h
                if (f%paging .and. n_wraps < MAX_WRAPS .and. .not. r%behind .and. &
                    (trim(r%wrap) == "square" .or. trim(r%wrap) == "tight" .or. &
                    trim(r%wrap) == "through" .or. trim(r%wrap) == "topAndBottom")) then
                    n_wraps = n_wraps + 1
                    wrap_page(n_wraps) = f%page
                    wrap_box(:, n_wraps) = [x + real(r%dx - r%dist(1)) / 12700.0, &
                        x + w + real(r%dx + r%dist(3)) / 12700.0, y + real(r%dy - r%dist(2)) / 12700.0, &
                        y + h + real(r%dy + r%dist(4)) / 12700.0]
                    wrap_side(n_wraps) = r%wrap_side
                    wrap_table(n_wraps) = .false.
                    if (trim(r%wrap) == "topAndBottom") wrap_side(n_wraps) = "none"
                end if
            end associate
        end do
    end subroutine anchored_pictures

    subroutine push_below(L, f, top, room, picture)
        !! The items of the flow's page from `top` down, except the picture,
        !! moved down by `room`, and the flow with them.
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        real, intent(in) :: top, room
        integer, intent(in) :: picture
        integer :: i
        do i = L%n_items, 1, -1
            if (L%items(i)%page /= f%page) exit
            if (i == picture) cycle
            if (L%items(i)%y + 0.01 >= top) L%items(i)%y = L%items(i)%y + room
        end do
        f%y = f%y + room
    end subroutine push_below

    subroutine break_lines(d, m, f, k, pieces, n, text_x, left, right, mark_asc, mark_h, ln, wrap)
        !! The lines of paragraph k, filled greedily word by word. With
        !! `wrap`, lines from the flow's place on pass the floating pictures
        !! of the page that text wraps around.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(flow_t), intent(in) :: f
        integer, intent(in) :: k
        integer, intent(inout) :: n
        type(piece_t), allocatable, intent(inout) :: pieces(:)
        real, intent(in) :: text_x, left, right, mark_asc, mark_h
        type(lines_t), intent(out) :: ln
        logical, intent(in), optional :: wrap
        integer :: i, j, first, last
        real :: avail, x, lw, asc, h, lw_tab, text_h, y_line, skip, full, shrink, spaces_w
        real :: plain_asc, plain_h
        real :: spacing
        real :: sym_asc, sym_desc, sym_h, text_asc, text_desc, text_nat
        logical :: hard_end, break_page, break_column, wrapping, hyphenate
        real, parameter :: MIN_SIDE = 36.0
        call alloc_lines(ln, 2 * n + 4)
        hyphenate = d%auto_hyphens .and. d%paras(k)%pp%no_hyphens /= 1
        shrink = 0.0
        ! Word 2013 and later squeeze a justified line's spaces; PowerPoint never does
        if (d%paras(k)%pp%align == ALIGN_BOTH .and. d%compat >= 15 .and. .not. on_slides(d)) shrink = 0.2
        full = f%width - right
        wrapping = .false.
        if (present(wrap)) wrapping = wrap .and. f%paging .and. any(wrap_page(1:n_wraps) == f%page)
        y_line = f%y
        h = mark_h
        first = 1
        do
            x = merge(text_x, left, first == 1)
            avail = full
            skip = 0.0
            spaces_w = 0.0
            if (wrapping) call around_pictures(x, avail, skip)
            y_line = y_line + skip
            last = first - 1
            lw = x
            hard_end = .false.
            break_page = .false.
            break_column = .false.
            i = first
            do while (i <= n)
                select case (pieces(i)%kind)
                case (RUN_BREAK)
                    last = i
                    hard_end = .true.
                    exit
                case (RUN_PAGE_BREAK)
                    ! table cells, headers and text boxes ignore page breaks
                    if (.not. f%paging) then
                        last = i
                        i = i + 1
                        cycle
                    end if
                    last = i
                    hard_end = .true.
                    break_page = .true.
                    exit
                case (RUN_COLUMN_BREAK)
                    last = i
                    hard_end = .true.
                    break_column = .true.
                    exit
                case (RUN_TAB)
                    lw_tab = tab_stop(d, d%paras(k)%pp, lw, segment(pieces, i, n))
                    if (lw_tab > avail .and. last >= first) exit
                    lw = lw_tab
                    last = i
                case (RUN_MATH)
                    ! a display equation stands on a line of its own
                    if (pieces(i)%display .and. last >= first) exit
                    if (lw + pieces(i)%w > avail .and. last >= first) exit
                    lw = lw + pieces(i)%w
                    last = i
                    if (pieces(i)%display) then
                        hard_end = .true.
                        exit
                    end if
                case default
                    ! East Asian line breaking lets closing punctuation hang;
                    ! Word 2013 on fits a word into a justified line by
                    ! shrinking its spaces by up to a fifth
                    ! spaces alone stand past the line's end rather than open a line
                    ! a word wider than the whole line breaks between letters
                    if (last < first .and. lw + pieces(i)%w > avail .and. avail - lw > 0.0) then
                        if (cut_word(i, avail - lw)) then
                            last = i
                            exit
                        end if
                    end if
                    if (lw + pieces(i)%w - pieces(i)%hang - shrink * spaces_w > avail .and. last >= first .and. &
                        .not. (pieces(i)%kind == RUN_TEXT .and. len(pieces(i)%text) == 0)) then
                        ! a word that leaves more than the hyphenation zone free
                        ! breaks with a hyphen where its language allows
                        if (hyphenate .and. avail - lw > d%hyphen_zone / 20.0) then
                            if (split_word(i, avail - lw)) then
                                last = i
                                exit
                            end if
                        end if
                        ! not inside a word: back to the piece that starts it
                        j = i
                        do while (j > first .and. pieces(j)%glued)
                            j = j - 1
                        end do
                        if (j > first) last = j - 1
                        exit
                    end if
                    lw = lw + pieces(i)%w + pieces(i)%space
                    spaces_w = spaces_w + pieces(i)%space
                    last = i
                end select
                i = i + 1
            end do
            if (last < first .and. first <= n) last = first
            call line_metrics(pieces, first, last, mark_asc, mark_h, asc, h, text_h, plain_asc, plain_h)
            if (ln%n + 2 > size(ln%first)) call alloc_lines(ln, 2 * size(ln%first))
            ln%n = ln%n + 1
            ln%first(ln%n) = first
            ln%last(ln%n) = last
            ln%x(ln%n) = x
            ln%h(ln%n) = line_height(d%paras(k)%pp, h, text_h, grid_pitch(d, f))
            ! PowerPoint spaces a line with an equation as its text alone, an
            ! equation taller than that line keeping its own height, which
            ! spacing above 100 % leaves alone and spacing below shrinks for
            ! a display equation only
            if (m%powerpoint .and. any(pieces(first:last)%kind == RUN_MATH) .and. &
                d%paras(k)%pp%line_rule == LINE_AUTO) then
                if (any(pieces(first:last)%kind == RUN_MATH .and. pieces(first:last)%display)) &
                    h = min(h, line_height(d%paras(k)%pp, h, h, grid_pitch(d, f)))
                ln%h(ln%n) = max(h, line_height(d%paras(k)%pp, plain_h, plain_h, grid_pitch(d, f)))
            end if
            ln%fit(ln%n) = ln%h(ln%n)
            if (d%paras(k)%pp%line_rule == LINE_AUTO .and. grid_pitch(d, f) <= 0.0) &
                ln%fit(ln%n) = min(ln%h(ln%n), h)
            ! on a document grid the text stands in the middle of its grid lines
            if (grid_pitch(d, f) > 0.0 .and. d%paras(k)%pp%snap_to_grid /= 0 .and. &
                d%paras(k)%pp%line_rule /= LINE_EXACT) asc = asc + 0.5 * (grid_pitch(d, f) * &
                max(1.0, real(ceiling(h / grid_pitch(d, f) - 0.01))) - h)
            ! PowerPoint's baseline in a line of proportional spacing f: the
            ! single line's (its descent above the foot) moved up with the
            ! foot below 100 %, but never above 0.9 f of the size, where it
            ! stays above 100 % (PowerPoint 2024's PDFs, f from 0.8 to 1.5)
            if (m%powerpoint .and. d%paras(k)%pp%line_rule == LINE_AUTO) then
                spacing = 1.0
                if (d%paras(k)%pp%line /= UNSET) spacing = d%paras(k)%pp%line / 240.0
                if (any(pieces(first:last)%kind == RUN_MATH)) then
                    asc = max(0.75 * spacing * plain_h, plain_asc - (1.0 - min(spacing, 1.0)) * plain_h) + &
                        max(0.0, asc - plain_asc)
                else
                    asc = max(0.75 * spacing * h, asc - (1.0 - min(spacing, 1.0)) * h)
                end if
            end if
            ln%asc(ln%n) = asc
            ln%hard(ln%n) = hard_end
            ln%page(ln%n) = break_page
            ln%col(ln%n) = break_column
            ln%right(ln%n) = avail
            ln%dy(ln%n) = skip
            y_line = y_line + ln%h(ln%n)
            h = ln%h(ln%n)
            first = last + 1
            if (first > n) then
                ! a line break that ends the paragraph leaves its mark on a line of
                ! its own, and so does a column break, in the next column (Word);
                ! after a page break the mark stays beside the break
                if (hard_end .and. n > 0) then
                    if (pieces(n)%kind == RUN_BREAK .or. (pieces(n)%kind == RUN_COLUMN_BREAK .and. &
                        f%paging .and. f%ncol > 1)) then
                        ln%n = ln%n + 1
                        ln%first(ln%n) = n + 1
                        ln%last(ln%n) = n
                        ln%x(ln%n) = left
                        ln%asc(ln%n) = mark_asc
                        ln%h(ln%n) = line_height(d%paras(k)%pp, mark_h, mark_h, grid_pitch(d, f))
                        ln%fit(ln%n) = ln%h(ln%n)
                        if (d%paras(k)%pp%line_rule == LINE_AUTO .and. grid_pitch(d, f) <= 0.0) &
                            ln%fit(ln%n) = min(ln%h(ln%n), mark_h)
                        ln%hard(ln%n) = .false.
                        ln%page(ln%n) = .false.
                        ln%col(ln%n) = .false.
                        ln%right(ln%n) = full
                        ln%dy(ln%n) = 0.0
                    end if
                end if
                exit
            end if
        end do
        ! a bullet in the Symbol font makes the first line taller by the
        ! amount its ascent exceeds the text's, not scaled by the line
        ! spacing (Word 2024; Wingdings bullets are shorter than text)
        if (ln%n > 0 .and. len(d%paras(k)%label) > 0 .and. trim(d%paras(k)%label_face) == "Symbol" .and. &
            d%paras(k)%pp%line_rule /= LINE_EXACT) then
            call m%metrics("Symbol", .false., .false., font_size(d%paras(k)%label_rp), sym_asc, sym_desc, sym_h)
            ! the text's top: its line height less its descent (Arial's and
            ! Times New Roman's line gap counts)
            call m%metrics(text_family(d, m, d%paras(k)%mark), d%paras(k)%mark%bold == 1, &
                d%paras(k)%mark%italic == 1, font_size(d%paras(k)%mark), text_asc, text_desc, text_nat)
            if (sym_asc > text_nat - text_desc) then
                ln%h(1) = ln%h(1) + sym_asc - (text_nat - text_desc)
                ln%fit(1) = ln%fit(1) + sym_asc - (text_nat - text_desc)
                ln%asc(1) = ln%asc(1) + sym_asc - (text_nat - text_desc)
            end if
        end if
    contains
        logical function split_word(ip, room) result(done)
            !! Piece ip, a word of its own, cut at its last hyphenation point
            !! whose part and hyphen fit in `room`: the part stays as piece ip
            !! with the hyphen's width, the rest becomes the piece after it.
            use office_hyphen, only: hyphen_points
            integer, intent(in) :: ip
            real, intent(in) :: room
            integer, allocatable :: pts(:)
            integer :: np, q, b, lead, trail
            real :: wp, wh
            character(len=:), allocatable :: family, word
            type(piece_t), allocatable :: grown(:)
            done = .false.
            if (pieces(ip)%kind /= RUN_TEXT .or. pieces(ip)%glued .or. pieces(ip)%run < 1) return
            if (ip < n) then
                if (pieces(ip + 1)%glued) return
            end if
            word = pieces(ip)%text
            associate (rp => d%runs(pieces(ip)%run)%rp)
                if (rp%caps == 1 .or. rp%small_caps == 1) return
                if (d%no_caps_hyphens .and. word == upper(word)) return
                ! the letters between leading and trailing punctuation
                lead = 0
                do while (lead < len(word))
                    if (is_letter(word(lead + 1:lead + 1))) exit
                    lead = lead + 1
                end do
                trail = len(word)
                do while (trail > lead)
                    if (is_letter(word(trail:trail))) exit
                    trail = trail - 1
                end do
                if (trail - lead < 4) return
                call hyphen_points(trim(rp%lang), word(lead + 1:trail), pts, np)
                if (np == 0) return
                pts(1:np) = pts(1:np) + lead
                family = text_family(d, m, rp)
                wh = m%advance(family, rp%bold == 1, rp%italic == 1, pieces(ip)%size, "-") * char_scale(rp)
                do q = np, 1, -1
                    b = pts(q)
                    wp = m%advance(family, rp%bold == 1, rp%italic == 1, pieces(ip)%size, word(1:b), &
                        kerned(rp, pieces(ip)%size)) * char_scale(rp)
                    if (wp + wh > room + 0.01) cycle
                    if (n == size(pieces)) then
                        allocate (grown(2 * size(pieces)))
                        grown(1:n) = pieces(1:n)
                        call move_alloc(grown, pieces)
                    end if
                    pieces(ip + 2:n + 1) = pieces(ip + 1:n)
                    pieces(ip + 1) = pieces(ip)
                    pieces(ip + 1)%text = word(b + 1:)
                    pieces(ip + 1)%offset = pieces(ip)%offset + b
                    pieces(ip + 1)%w = pieces(ip)%w - wp
                    pieces(ip)%text = word(1:b)
                    pieces(ip)%w = wp + wh
                    pieces(ip)%hyphen_w = wh
                    pieces(ip)%spaces = 0
                    pieces(ip)%space = 0.0
                    pieces(ip)%opens = .false.
                    n = n + 1
                    done = .true.
                    return
                end do
            end associate
        end function split_word

        logical function cut_word(ip, room) result(done)
            !! Piece ip, a word wider than its line, cut after its last
            !! character that still fits in `room` (at least one): the part
            !! stays as piece ip, the rest becomes the piece after it.
            integer, intent(in) :: ip
            real, intent(in) :: room
            integer :: b, c, best
            real :: wp, wbest
            character(len=:), allocatable :: family, word
            type(piece_t), allocatable :: grown(:)
            done = .false.
            if (pieces(ip)%kind /= RUN_TEXT .or. pieces(ip)%run < 1) return
            word = pieces(ip)%text
            if (len(word) < 2) return
            best = 0
            wbest = 0.0
            associate (rp => d%runs(pieces(ip)%run)%rp)
                family = text_family(d, m, rp)
                b = 0
                do while (b < len(word))
                    ! the next character's end (UTF-8)
                    c = b + 1
                    do while (c < len(word))
                        if (iand(iachar(word(c + 1:c + 1)), 192) /= 128) exit
                        c = c + 1
                    end do
                    if (c >= len(word)) exit
                    wp = m%advance(family, rp%bold == 1, rp%italic == 1, pieces(ip)%size, word(1:c), &
                        kerned(rp, pieces(ip)%size)) * char_scale(rp)
                    if (wp > room + 0.01 .and. best > 0) exit
                    best = c
                    wbest = wp
                    b = c
                end do
            end associate
            if (best == 0) return
            if (n == size(pieces)) then
                allocate (grown(2 * size(pieces)))
                grown(1:n) = pieces(1:n)
                call move_alloc(grown, pieces)
            end if
            pieces(ip + 2:n + 1) = pieces(ip + 1:n)
            pieces(ip + 1) = pieces(ip)
            pieces(ip + 1)%text = word(best + 1:)
            pieces(ip + 1)%offset = pieces(ip)%offset + best
            pieces(ip + 1)%w = pieces(ip)%w - wbest
            pieces(ip)%text = word(1:best)
            pieces(ip)%w = wbest
            pieces(ip)%spaces = 0
            pieces(ip)%space = 0.0
            pieces(ip)%opens = .false.
            n = n + 1
            done = .true.
        end function cut_word

        subroutine around_pictures(xl, xr, dy)
            !! The line's left start and right edge in the widest stretch
            !! between the pictures it meets, on the sides they let text take,
            !! that holds the line's first word (any stretch for a line without
            !! text); where none does, the line moves below the pictures.
            real, intent(inout) :: xl, xr
            real, intent(out) :: dy
            integer, parameter :: MAXS = 32
            real :: seg(2, MAXS), out(2, MAXS), y, need, cut0, cut1, best, lowest
            integer :: q, ns, i, guard, pick, j2, m2
            need = 0.0
            if (first <= n) then
                if (pieces(first)%kind == RUN_TEXT .or. pieces(first)%kind == RUN_IMAGE .or. &
                    pieces(first)%kind == RUN_MATH) need = pieces(first)%w
            end if
            dy = 0.0
            do guard = 1, 64
                y = y_line + dy
                ns = 1
                seg(:, 1) = [f%x0 + xl, f%x0 + xr]
                lowest = huge(1.0)
                do q = 1, n_wraps
                    if (wrap_page(q) /= f%page) cycle
                    if (wrap_box(3, q) >= y + h - 0.01 .or. wrap_box(4, q) <= y + 0.01) cycle
                    if (wrap_box(1, q) >= f%x0 + xr .or. wrap_box(2, q) <= f%x0 + xl) cycle
                    lowest = min(lowest, wrap_box(4, q))
                    cut0 = wrap_box(1, q)
                    cut1 = wrap_box(2, q)
                    select case (trim(wrap_side(q)))
                    case ("left")
                        cut1 = huge(1.0)
                    case ("right")
                        cut0 = -huge(1.0)
                    case ("largest")
                        if (wrap_box(1, q) - (f%x0 + xl) >= (f%x0 + xr) - wrap_box(2, q)) then
                            cut1 = huge(1.0)
                        else
                            cut0 = -huge(1.0)
                        end if
                    case ("none")
                        cut0 = -huge(1.0)
                        cut1 = huge(1.0)
                    end select
                    ! the stretches left of cut0 and right of cut1
                    m2 = 0
                    do j2 = 1, ns
                        if (cut0 > seg(1, j2) .and. m2 < MAXS) then
                            m2 = m2 + 1
                            out(:, m2) = [seg(1, j2), min(seg(2, j2), cut0)]
                        end if
                        if (cut1 < seg(2, j2) .and. m2 < MAXS) then
                            m2 = m2 + 1
                            out(:, m2) = [max(seg(1, j2), cut1), seg(2, j2)]
                        end if
                    end do
                    ns = m2
                    seg(:, 1:ns) = out(:, 1:ns)
                end do
                pick = 0
                best = -1.0
                do i = 1, ns
                    if (seg(2, i) - seg(1, i) + 0.01 < need) cycle
                    if (need > 0.0 .and. seg(2, i) - seg(1, i) < MIN_SIDE) cycle
                    if (seg(2, i) - seg(1, i) > best) then
                        best = seg(2, i) - seg(1, i)
                        pick = i
                    end if
                end do
                if (pick > 0) then
                    xl = seg(1, pick) - f%x0
                    xr = seg(2, pick) - f%x0
                    return
                end if
                if (lowest >= huge(1.0)) return
                dy = lowest - y_line
            end do
        end subroutine around_pictures
    end subroutine break_lines

    subroutine alloc_lines(ln, cap)
        !! Room for `cap` lines, keeping those there are.
        type(lines_t), intent(inout) :: ln
        integer, intent(in) :: cap
        type(lines_t) :: old
        integer :: k
        if (allocated(ln%first)) old = ln
        if (allocated(ln%first)) deallocate (ln%first, ln%last, ln%x, ln%asc, ln%h, ln%hard, ln%page, &
            ln%col, ln%right, ln%dy, ln%fit)
        allocate (ln%first(cap), ln%last(cap), ln%x(cap), ln%asc(cap), ln%h(cap), ln%hard(cap), &
            ln%page(cap), ln%col(cap), ln%right(cap), ln%dy(cap), ln%fit(cap))
        k = ln%n
        if (k == 0) return
        ln%first(1:k) = old%first(1:k)
        ln%last(1:k) = old%last(1:k)
        ln%x(1:k) = old%x(1:k)
        ln%asc(1:k) = old%asc(1:k)
        ln%h(1:k) = old%h(1:k)
        ln%hard(1:k) = old%hard(1:k)
        ln%page(1:k) = old%page(1:k)
        ln%col(1:k) = old%col(1:k)
        ln%right(1:k) = old%right(1:k)
        ln%dy(1:k) = old%dy(1:k)
        ln%fit(1:k) = old%fit(1:k)
    end subroutine alloc_lines

    pure logical function is_letter(c)
        !! An ASCII letter or a byte of a non-ASCII character.
        character, intent(in) :: c
        integer :: b
        b = iachar(c)
        is_letter = (b >= 65 .and. b <= 90) .or. (b >= 97 .and. b <= 122) .or. b >= 128
    end function is_letter

    function general_fit(m, v, shown, room, family_now, bold_now, italic_now, size_now) result(t)
        !! v in the General format at most `room` points wide: rounded to
        !! fewer decimals, else as 1.2E+07, with the decimal mark `shown`
        !! uses; unchanged where nothing fits (then ### shows).
        class(measurer_t), intent(inout) :: m
        real(8), intent(in) :: v
        character(*), intent(in) :: shown, family_now
        real, intent(in) :: room, size_now
        logical, intent(in) :: bold_now, italic_now
        character(len=:), allocatable :: t
        character(len=40) :: b
        character(len=1) :: mark
        integer :: k, e
        mark = "."
        if (index(shown, ",") > 0 .and. index(shown, ".") == 0) mark = ","
        t = shown
        do k = 9, 0, -1
            if (abs(v) >= 1.0d11) exit
            write (b, '(f0.' // itoa_k(k) // ')') v
            b = adjustl(b)
            ! trailing zeros and a bare point go, as General shows
            if (k > 0) then
                do while (len_trim(b) > 1 .and. b(len_trim(b):len_trim(b)) == "0")
                    b(len_trim(b):len_trim(b)) = " "
                end do
            end if
            if (b(len_trim(b):len_trim(b)) == ".") b(len_trim(b):len_trim(b)) = " "
            if (b(1:1) == ".") b = "0" // b
            if (b(1:2) == "-.") b = "-0" // b(2:)
            if (fits(trim(b))) then
                t = with_mark(trim(b))
                return
            end if
        end do
        do k = 5, 0, -1
            if (v == 0.0d0) exit
            e = floor(log10(abs(v)))
            write (b, '(f0.' // itoa_k(k) // ')') v / 10.0d0**e
            b = adjustl(b)
            if (b(1:1) == ".") b = "0" // b
            if (b(1:2) == "-.") b = "-0" // b(2:)
            b = trim(b) // "E" // merge("+", "-", e >= 0) // itoa_k2(abs(e))
            if (fits(trim(b))) then
                t = with_mark(trim(b))
                return
            end if
        end do
    contains
        logical function fits(x)
            character(*), intent(in) :: x
            fits = m%advance(family_now, bold_now, italic_now, size_now, with_mark(x)) <= room
        end function fits

        function with_mark(x) result(z)
            character(*), intent(in) :: x
            character(len=:), allocatable :: z
            integer :: q
            z = x
            if (mark == ".") return
            q = index(z, ".")
            if (q > 0) z(q:q) = ","
        end function with_mark
    end function general_fit

    function itoa_k(n) result(s2)
        integer, intent(in) :: n
        character(len=:), allocatable :: s2
        character(len=12) :: b2
        write (b2, '(i0)') n
        s2 = trim(b2)
    end function itoa_k

    function itoa_k2(n) result(s2)
        !! An exponent of at least two digits.
        integer, intent(in) :: n
        character(len=:), allocatable :: s2
        character(len=12) :: b2
        write (b2, '(i2.2)') n
        s2 = trim(b2)
    end function itoa_k2

    pure function lower_ascii(s) result(t)
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: i, c
        t = s
        do i = 1, len(s)
            c = iachar(s(i:i))
            if (c >= 65 .and. c <= 90) t(i:i) = achar(c + 32)
        end do
    end function lower_ascii

    subroutine line_metrics(pieces, first, last, mark_asc, mark_h, asc, h, text_h, plain_asc, plain_h)
        !! A line's ascent and height, and the height of its text alone (the
        !! paragraph mark's for a line of pictures), which line spacing scales;
        !! plain_asc and plain_h leave equations out as well.
        type(piece_t), intent(in) :: pieces(:)
        integer, intent(in) :: first, last
        real, intent(in) :: mark_asc, mark_h
        real, intent(out) :: asc, h, text_h, plain_asc, plain_h
        integer :: i
        logical :: blank, pictures
        asc = 0.0
        h = 0.0
        text_h = 0.0
        plain_asc = 0.0
        plain_h = 0.0
        ! a line of nothing but spaces or a page break is as high as the
        ! paragraph mark
        blank = .true.
        do i = first, last
            if (pieces(i)%kind == RUN_PAGE_BREAK .or. pieces(i)%kind == RUN_COLUMN_BREAK) cycle
            if (pieces(i)%kind /= RUN_TEXT .or. len(pieces(i)%text) > 0) blank = .false.
        end do
        do i = first, last
            if (blank) exit
            if (pieces(i)%kind == RUN_PAGE_BREAK .or. pieces(i)%kind == RUN_COLUMN_BREAK) cycle
            ! spaces leave the line's height alone, whatever their size (Word
            ! 2024: a 20 pt space between 7 pt words keeps a 7 pt line)
            if (pieces(i)%kind == RUN_TEXT .and. len_trim(pieces(i)%text) == 0) cycle
            asc = max(asc, pieces(i)%ascent)
            h = max(h, pieces(i)%height)
            if (pieces(i)%kind /= RUN_IMAGE) text_h = max(text_h, pieces(i)%height)
            if (pieces(i)%kind /= RUN_IMAGE .and. pieces(i)%kind /= RUN_MATH) then
                plain_asc = max(plain_asc, pieces(i)%ascent)
                plain_h = max(plain_h, pieces(i)%height)
            end if
        end do
        ! a line of pictures alone ends at their bottom, without the text's
        ! descent below it
        pictures = .not. blank .and. any(pieces(first:last)%kind == RUN_IMAGE)
        do i = first, last
            select case (pieces(i)%kind)
            case (RUN_IMAGE, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
            case (RUN_TEXT)
                if (len_trim(pieces(i)%text) > 0) pictures = .false.
            case default
                pictures = .false.
            end select
        end do
        if (pictures .and. asc > 0.0) h = asc
        if (h <= 0.0) then
            asc = mark_asc
            h = mark_h
        end if
        if (text_h <= 0.0) text_h = mark_h
        if (plain_h <= 0.0) then
            plain_asc = mark_asc
            plain_h = mark_h
        end if
    end subroutine line_metrics

    real function line_height(pp, natural, text_h, pitch) result(h)
        !! Word's line rules: exact, at least, or auto, where a multiple adds
        !! its share of the text's line and not of a picture's height. On a
        !! document grid of `pitch` points a line takes whole grid lines.
        use fortooxml, only: pprops_t
        type(pprops_t), intent(in) :: pp
        real, intent(in) :: natural, text_h
        real, intent(in), optional :: pitch
        real :: base
        h = natural
        if (present(pitch)) then
            if (pitch > 0.0 .and. pp%snap_to_grid /= 0 .and. pp%line_rule /= LINE_EXACT) then
                base = pitch * max(1.0, real(ceiling(natural / pitch - 0.01)))
                h = base
                if (pp%line == UNSET) return
                if (pp%line_rule == LINE_AT_LEAST) then
                    h = max(base, pp%line / 20.0)
                else
                    h = base * pp%line / 240.0
                end if
                return
            end if
        end if
        if (pp%line == UNSET) return
        if (pp%line_rule == LINE_EXACT) then
            h = pp%line / 20.0
        else if (pp%line_rule == LINE_AT_LEAST) then
            h = max(natural, pp%line / 20.0)
        else
            h = natural + text_h * (pp%line / 240.0 - 1.0)
        end if
    end function line_height

    real function grid_pitch(d, f) result(p)
        !! The line pitch of the flow's section's document grid, 0 without one.
        class(document_t), intent(in) :: d
        type(flow_t), intent(in) :: f
        p = 0.0
        if (.not. allocated(d%sections)) return
        if (f%section < 1 .or. f%section > size(d%sections)) return
        p = d%sections(f%section)%line_pitch / 20.0
    end function grid_pitch

    type(rprops_t) function marked(r) result(rp)
        !! A run's properties as the markup view shows its tracked change:
        !! insertions underlined, deletions struck, in its author's colour.
        use fortooxml, only: run_t
        type(run_t), intent(in) :: r
        integer, parameter :: COLOURS(6) = [int(z'C00000'), int(z'0070C0'), int(z'00B050'), &
            int(z'7030A0'), int(z'ED7D31'), int(z'1F7A7A')]
        integer :: k, h
        rp = r%rp
        if (.not. markup .or. r%change == 0) return
        h = 0
        do k = 1, len_trim(r%author)
            h = mod(h * 31 + iachar(r%author(k:k)), 6)
        end do
        rp%color = COLOURS(h + 1)
        if (r%change == CHANGE_INSERT) rp%underline = 1
        if (r%change == CHANGE_DELETE) rp%strike = 1
    end function marked

    subroutine draw_math(d, m, L, page, x, base, p, k)
        !! The glyphs and rules of an equation with its origin at (x, base).
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, k
        real, intent(in) :: x, base
        type(piece_t), intent(in) :: p
        type(mbox_t) :: mb
        type(rprops_t) :: rp
        character(len=:), allocatable :: fam
        integer :: i, colour
        fam = math_family(m)
        call math_equation(d%math, m, fam, d%runs(p%run)%math, p%size, d%runs(p%run)%display, mb, &
            math_text_family(d))
        rp = d%runs(p%run)%rp
        rp%italic = 0
        rp%underline = 0
        colour = 0
        if (rp%color /= UNSET .and. rp%color >= 0) colour = rp%color
        do i = 1, mb%n
            associate (op => mb%ops(i))
                if (op%kind == MOP_TEXT) then
                    rp%bold = merge(1, 0, op%bold)
                    if (len(op%family) > 0) then
                        call add_text(L, page, x + op%x, base + op%y, op%w, op%size, op%family, rp, op%text, &
                            k, p%run, 0)
                    else
                        call add_text(L, page, x + op%x, base + op%y, op%w, op%size, fam, rp, op%text, k, &
                            p%run, 0, op%glyph)
                    end if
                else
                    call add_rect(L, page, x + op%x, base + op%y, op%w, op%h, colour)
                end if
            end associate
        end do
    end subroutine draw_math

    subroutine spaced_text(d, m, L, page, x, y, p, rp, k)
        !! A piece with letter spacing, one item per character.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, k
        real, intent(in) :: x, y
        type(piece_t), intent(in) :: p
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family
        integer :: i, next
        real :: cx, w
        family = piece_family(d, m, p, rp)
        cx = x
        i = 1
        do while (i <= len(p%text))
            next = i + 1
            do while (next <= len(p%text))
                if (iand(iachar(p%text(next:next)), 192) /= 128) exit
                next = next + 1
            end do
            w = m%advance(family, rp%bold == 1, rp%italic == 1, p%size, p%text(i:next - 1)) * char_scale(rp)
            call add_text(L, page, cx, y, w, p%size, family, rp, p%text(i:next - 1), k, p%run, &
                p%offset + i - 1, m=m)
            cx = cx + w + tw(rp%spacing)
            i = next
        end do
    end subroutine spaced_text

    recursive subroutine emit_line(d, m, L, f, k, pieces, first, last, x_start, avail, align, final, base, &
            first_line, label_w)
        !! Items of one line, aligned; justified lines spread the free space
        !! over the spaces between words.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(in) :: f
        integer, intent(in) :: k, first, last, align
        type(piece_t), intent(in) :: pieces(:)
        real, intent(in) :: x_start, avail, base, label_w
        logical, intent(in) :: final, first_line
        real :: used, free, extra, x, x_tab, widest
        integer :: i, gaps, line_align, caret_run, n0, leader
        logical :: group
        logical :: has_visible
        type(rprops_t) :: shown, anchor_rp
        n0 = L%n_items
        used = x_start
        gaps = 0
        do i = first, last
            select case (pieces(i)%kind)
            case (RUN_TAB)
                used = tab_stop(d, d%paras(k)%pp, used, segment(pieces, i, last))
            case (RUN_TEXT, RUN_IMAGE, RUN_MATH)
                used = used + pieces(i)%w
                if (i < last) then
                    used = used + pieces(i)%space
                    if (pieces(i)%spaces > 0) gaps = gaps + 1
                end if
            end select
        end do
        free = avail - used
        ! a justified line may have its spaces shrunk (Word 2013 on); others
        ! have no negative free space
        if (.not. (align == ALIGN_BOTH .and. free < 0.0)) free = max(0.0, free)
        x = f%x0 + x_start
        extra = 0.0
        line_align = align
        group = .false.
        do i = first, last
            if (pieces(i)%display) group = .true.
        end do
        if (group) then
            ! Word's centred group (m:defJc centerGroup): the paragraph's
            ! display equations stand left-aligned under each other, the
            ! widest one centred
            widest = 0.0
            do i = first, last
                if (pieces(i)%display) widest = max(widest, group_width(pieces, i))
            end do
            x = x + max(0.0, 0.5 * (avail - x_start - widest))
            line_align = 0
        end if
        select case (line_align)
        case (ALIGN_CENTER)
            x = x + 0.5 * free
        case (ALIGN_RIGHT)
            x = x + free
        case (ALIGN_BOTH)
            if ((.not. final .or. free < 0.0) .and. gaps > 0) extra = free / real(gaps)
        end select
        if (first_line .and. len(d%paras(k)%label) > 0 .and. &
            f%x0 + label_left(d, k, label_w) >= f%clip_left - 0.5) then
            associate (lr => d%paras(k)%label_rp)
                call add_text(L, f%page, f%x0 + label_left(d, k, label_w), base, label_w, font_size(lr), &
                    text_family(d, m, lr), lr, d%paras(k)%label, k, 0, 0, m=m)
            end associate
        end if
        ! a line without visible items (an empty or spaces-only paragraph) holds
        ! the caret in an empty item in the formatting of its run or paragraph mark
        has_visible = .false.
        caret_run = 0
        do i = first, last
            if (pieces(i)%kind == RUN_MATH .or. pieces(i)%kind == RUN_IMAGE) then
                has_visible = .true.
                exit
            else if (pieces(i)%kind == RUN_TEXT) then
                if (len(pieces(i)%text) > 0) then
                    has_visible = .true.
                    exit
                end if
                if (caret_run == 0 .and. pieces(i)%run > 0) caret_run = pieces(i)%run
            end if
        end do
        if (.not. has_visible) then
            anchor_rp = d%paras(k)%mark
            if (caret_run > 0) anchor_rp = d%runs(caret_run)%rp
            call add_text(L, f%page, x, base, 0.0, font_size(anchor_rp), &
                text_family(d, m, anchor_rp), anchor_rp, "", k, 0, 0, m=m)
        end if
        do i = first, last
            associate (p => pieces(i))
                select case (p%kind)
                case (RUN_TAB)
                    x_tab = f%x0 + tab_stop(d, d%paras(k)%pp, x - f%x0, segment(pieces, i, last), leader)
                    if (leader > 0 .and. p%run > 0) call tab_leader(d, m, L, f%page, x, x_tab, base, &
                        d%runs(p%run)%rp, leader, owner(p, k))
                    ! an underlined tab draws its underline across the gap
                    if (p%run > 0 .and. x_tab > x + 0.01) then
                        associate (trp => d%runs(p%run)%rp)
                            ! where and as thick as text underlines are drawn
                            if (trp%underline == 1) call add_rect(L, f%page, x, &
                                base + 0.12 * font_size(trp), x_tab - x, max(0.4, font_size(trp) / 16.0), &
                                max(0, trp%color))
                        end associate
                    end if
                    x = x_tab
                case (RUN_TEXT)
                    if (len(p%text) > 0) then
                        associate (r => d%runs(p%run))
                            if (r%rp%shade /= UNSET .and. r%rp%shade >= 0) &
                                call add_rect(L, f%page, x, base - p%ascent, p%w + p%space, &
                                p%height, r%rp%shade, behind=.true.)
                            if (r%rp%highlight /= UNSET .and. r%rp%highlight >= 0) &
                                call add_rect(L, f%page, x, base - p%ascent, p%w + p%space, &
                                p%height, r%rp%highlight)
                            shown = marked(r)
                            if (markup .and. r%comment > 0) call add_rect(L, f%page, x, base - p%ascent, &
                                p%w + p%space, p%height, int(z'FFF2AB'), behind=.true.)
                            if (r%rp%spacing /= UNSET .and. r%rp%spacing /= 0) then
                                call spaced_text(d, m, L, f%page, x, base + p%shift, p, shown, owner(p, k))
                            else
                                call add_text(L, f%page, x, base + p%shift, p%w - p%hyphen_w, p%size, &
                                    piece_family(d, m, p, r%rp), shown, p%text, owner(p, k), p%run, p%offset, m=m)
                                if (p%hyphen_w > 0.0) call add_text(L, f%page, x + p%w - p%hyphen_w, &
                                    base + p%shift, p%hyphen_w, p%size, text_family(d, m, r%rp), shown, "-", &
                                    owner(p, k), 0, 0, m=m)
                            end if
                        end associate
                    end if
                    ! the spaces between underlined words underlined too
                    if (p%spaces > 0 .and. i < last .and. p%run > 0) then
                        if (d%runs(p%run)%rp%underline == 1 .and. pieces(i + 1)%kind == RUN_TEXT .and. &
                            pieces(i + 1)%run > 0) then
                            if (d%runs(pieces(i + 1)%run)%rp%underline == 1) call add_rect(L, f%page, x + p%w, &
                                base + 0.12 * p%size, p%space + merge(extra, 0.0, p%spaces > 0), &
                                max(0.4, p%size / 16.0), max(0, d%runs(p%run)%rp%color))
                        end if
                    end if
                    x = x + p%w + p%space
                    if (p%spaces > 0 .and. i < last) x = x + extra
                case (RUN_MATH)
                    call draw_math(d, m, L, f%page, x, base, p, k)
                    x = x + p%w
                case (RUN_IMAGE)
                    if (d%runs(p%run)%kind == RUN_BOX) then
                        call draw_box(d, m, L, f, p%run, x, base - p%ascent)
                    else
                        call add_image(L, f%page, x, base - p%ascent, p%w, p%img_h, &
                            d%runs(p%run)%image, k, p%run)
                        L%items(L%n_items)%crop = real(d%runs(p%run)%crop) / 100000.0
                        call picture_outline(L, f%page, d%runs(p%run), x, base - p%ascent, p%w, p%img_h)
                    end if
                    x = x + p%w
                end select
            end associate
        end do
        call visual_order(L, n0 + 1, f%x0 + x_start, f%x0 + avail, d%paras(k)%pp%bidi == 1)
    end subroutine emit_line

    real function group_width(pieces, i) result(w)
        !! The widest display equation of those next to piece i with nothing
        !! but line breaks and empty text between them: one m:oMathPara.
        type(piece_t), intent(in) :: pieces(:)
        integer, intent(in) :: i
        integer :: j
        w = pieces(i)%w
        do j = i - 1, 1, -1
            if (pieces(j)%display) then
                w = max(w, pieces(j)%w)
            else if (.not. between(pieces(j))) then
                exit
            end if
        end do
        do j = i + 1, size(pieces)
            if (pieces(j)%display) then
                w = max(w, pieces(j)%w)
            else if (.not. between(pieces(j))) then
                exit
            end if
        end do
    contains
        logical function between(p)
            type(piece_t), intent(in) :: p
            between = p%kind == RUN_BREAK .or. (p%kind == RUN_TEXT .and. len_trim(p%text) == 0)
        end function between
    end function group_width

    subroutine tab_leader(d, m, L, page, x0, x1, base, rp, leader, para)
        !! The leader's characters from x0 to the stop at x1, as many as fit
        !! with a space at either end, in the tab's font.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, leader, para
        real, intent(in) :: x0, x1, base
        type(rprops_t), intent(in) :: rp
        character(len=:), allocatable :: family, ch
        real :: cw, size
        integer :: n
        if (leader == 183) then
            ch = achar(194) // achar(183)
        else
            ch = achar(leader)
        end if
        family = text_family(d, m, rp)
        size = font_size(rp)
        cw = m%advance(family, rp%bold == 1, rp%italic == 1, size, ch)
        if (cw <= 0.0) return
        ! dots on a grid of their width, as Word aligns them from line to line
        n = floor((x1 - 0.5 * cw) / cw) - ceiling((x0 + 0.5 * cw) / cw)
        if (n < 1) return
        call add_text(L, page, cw * ceiling((x0 + 0.5 * cw) / cw), base, n * cw, size, family, rp, &
            repeat(ch, n), para, 0, 0, m=m)
    end subroutine tab_leader

    subroutine visual_order(L, first, a, b, rtl_para)
        !! Items first.. of a line laid out left to right in logical order,
        !! put in visual order: a right-to-left paragraph's line is mirrored
        !! between a and b with its left-to-right stretches mirrored back; in
        !! a left-to-right paragraph its right-to-left stretches are mirrored.
        !! Rectangles and pictures go with the text they stand under or after.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: first
        real, intent(in) :: a, b
        logical, intent(in) :: rtl_para
        integer, allocatable :: dir(:)
        integer :: i, j, last, flip, s0
        logical :: any_rtl
        last = L%n_items
        if (last < first) return
        allocate (dir(first:last))
        any_rtl = .false.
        do i = first, last
            dir(i) = 0
            if (L%items(i)%kind == ITEM_TEXT) dir(i) = text_direction(L%items(i)%text)
            if (dir(i) == 2) any_rtl = .true.
        end do
        if (.not. any_rtl .and. .not. rtl_para) return
        ! other items take the direction of the text at their place, else of
        ! the text before them, else the paragraph's
        do i = first, last
            if (dir(i) /= 0) cycle
            do j = i + 1, last
                if (dir(j) /= 0 .and. L%items(j)%kind == ITEM_TEXT .and. abs(L%items(j)%x - L%items(i)%x) < 0.01) then
                    dir(i) = dir(j)
                    exit
                end if
            end do
            if (dir(i) /= 0) cycle
            if (i > first) dir(i) = dir(i - 1)
            if (dir(i) == 0) dir(i) = merge(2, 1, rtl_para)
        end do
        ! brackets among right-to-left text face the other way
        do i = first, last
            if (dir(i) == 2 .and. L%items(i)%kind == ITEM_TEXT) then
                if (text_direction(L%items(i)%text) == 0) L%items(i)%text = mirrored(L%items(i)%text)
            end if
        end do
        if (rtl_para) then
            do i = first, last
                L%items(i)%x = a + b - L%items(i)%x - L%items(i)%w
            end do
            flip = 1
        else
            flip = 2
        end if
        i = first
        do while (i <= last)
            if (dir(i) /= flip) then
                i = i + 1
                cycle
            end if
            s0 = i
            do while (i < last)
                if (dir(i + 1) /= flip) exit
                i = i + 1
            end do
            call mirror(s0, i)
            i = i + 1
        end do
    contains
        subroutine mirror(p, q)
            integer, intent(in) :: p, q
            real :: lo, hi
            integer :: k
            lo = minval(L%items(p:q)%x)
            hi = maxval(L%items(p:q)%x + L%items(p:q)%w)
            do k = p, q
                L%items(k)%x = lo + hi - L%items(k)%x - L%items(k)%w
            end do
        end subroutine mirror
    end subroutine visual_order

    function mirrored(text) result(t)
        !! Paired punctuation in its mirrored form, read right to left.
        character(*), intent(in) :: text
        character(len=:), allocatable :: t
        character(*), parameter :: OPEN = "([{<", CLOSE = ")]}>"
        integer :: i, k
        t = ""
        do i = len(text), 1, -1
            k = index(OPEN, text(i:i))
            if (k > 0) then
                t = t // CLOSE(k:k)
                cycle
            end if
            k = index(CLOSE, text(i:i))
            if (k > 0) then
                t = t // OPEN(k:k)
                cycle
            end if
            t = t // text(i:i)
        end do
        if (len(text) > 0) then
            if (iachar(text(1:1)) >= 128) t = text
        end if
    end function mirrored

    integer function text_direction(text) result(dir)
        !! 2 for text with right-to-left letters, 1 for left-to-right
        !! letters or digits, 0 for none (spaces, punctuation).
        character(*), intent(in) :: text
        integer :: i, c
        dir = 0
        i = 1
        do while (i <= len(text))
            c = cp_at(text, i)
            if (is_rtl_char(c)) then
                dir = 2
                return
            end if
            if (is_strong_ltr(c) .or. (c >= 48 .and. c <= 57)) dir = 1
            i = next_char(text, i)
        end do
    end function text_direction

    ! --- tables -------------------------------------------------------------

    recursive subroutine layout_table(d, m, L, f, t)
        !! Rows one below the other at the column widths of the grid, scaled
        !! to the table's preferred width. A row taller than the rest of the
        !! page splits between lines of its cells unless it may not split,
        !! and header rows repeat at the top of every page the table reaches.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        integer, intent(in) :: t
        real, allocatable :: colx(:)
        real :: total, target, x, y_flow, y_top, after0
        integer :: r, c, ncol, nhead, page0
        logical :: floating
        associate (tb => d%tables(t))
            ncol = size(tb%grid)
            do r = 1, size(tb%rows)
                do c = 1, size(tb%rows(r)%cells)
                    ncol = max(ncol, tb%rows(r)%cells(c)%col + tb%rows(r)%cells(c)%span - 1)
                end do
            end do
            allocate (colx(ncol + 1))
            colx(1) = 0.0
            do c = 1, ncol
                if (size(tb%grid) >= c .and. sum(tb%grid) > 0) then
                    colx(c + 1) = colx(c) + tb%grid(c) / 20.0
                else
                    colx(c + 1) = colx(c) + f%width / real(max(1, ncol))
                end if
            end do
            total = colx(ncol + 1)
            target = total
            if (tb%width_type == WIDTH_PCT) then
                target = f%width * tb%width / 5000.0
                ! before Word 2013 the share is of the text width, which the cells'
                ! text then spans, their margins outside it (Word 2024: a 100 %
                ! table on 453.5 pt of text with 5.4 pt margins, 464.3 pt wide)
                if (d%compat < 15 .and. size(tb%rows) > 0) then
                    if (size(tb%rows(1)%cells) > 0) target = target + (tb%rows(1)%cells(1)%tc%margin(EDGE_LEFT) &
                        + tb%rows(1)%cells(size(tb%rows(1)%cells))%tc%margin(EDGE_RIGHT)) / 20.0
                end if
            end if
            if (tb%width_type == WIDTH_TWIPS) target = tb%width / 20.0
            ! an autofit table shrinks to the text width where cells leave their
            ! width to the content, else it keeps the cells' widths and
            ! reaches past the margin
            if (tb%width_type /= WIDTH_PCT .and. tb%width_type /= WIDTH_TWIPS .and. total > f%width &
                .and. .not. tb%fixed .and. auto_cells(tb)) target = f%width
            if (total > 0.0) colx = colx * (target / total)
            x = f%x0 + tb%indent / 20.0
            ! before Word 2013 the first cell's text, not its edge, sits at the indent
            if (d%compat < 15 .and. size(tb%rows) > 0) then
                if (size(tb%rows(1)%cells) > 0) x = x - tb%rows(1)%cells(1)%tc%margin(EDGE_LEFT) / 20.0
            end if
            if (tb%align == 1) x = f%x0 + 0.5 * (f%width - colx(ncol + 1))
            if (tb%align == 2) x = f%x0 + f%width - colx(ncol + 1)
            ! a floating table at its own place, out of the flow of text
            floating = tb%floating .and. f%paging
            ! a table in the flow goes below the floating tables and pictures it meets
            if (.not. floating .and. f%paging) then
                ! beside a floating table that starts at its left, as Word does even
                ! where it then reaches past the margin; below other floats
                call beside_tables(x)
                call below_wraps(x, x + colx(ncol + 1))
            end if
            if (floating) then
                y_flow = f%y
                page0 = f%page
                after0 = f%last_after
                call float_place(colx(ncol + 1), x, y_top)
                f%y = y_top
            end if
            nhead = 0
            do r = 1, size(tb%rows)
                if (.not. tb%rows(r)%header) exit
                nhead = r
            end do
            do r = 1, size(tb%rows)
                call layout_row(d, m, L, f, tb, r, x, colx, nhead)
            end do
            ! the line below the last row takes its own room, in Word; a
            ! slide's lines lie on the cell edges and take none
            if (.not. on_slides(d)) f%y = f%y + table_rule(tb)
            if (floating .and. f%page == page0) then
                ! text goes on beside or below it, as around a picture
                if (n_wraps < MAX_WRAPS) then
                    n_wraps = n_wraps + 1
                    wrap_page(n_wraps) = f%page
                    wrap_box(:, n_wraps) = [x - tb%from_text(1) / 20.0, x + colx(ncol + 1) + &
                        tb%from_text(3) / 20.0, y_top - tb%from_text(2) / 20.0, f%y + tb%from_text(4) / 20.0]
                    wrap_side(n_wraps) = "bothSides"
                    wrap_table(n_wraps) = .true.
                end if
                f%y = y_flow
                f%last_after = after0
                return
            end if
        end associate
        f%last_after = 0.0
        f%last_style = ""
        f%last_contextual = .false.
    contains
        subroutine beside_tables(x0)
            real, intent(inout) :: x0
            integer :: q
            do q = 1, n_wraps
                if (wrap_page(q) /= f%page .or. .not. wrap_table(q)) cycle
                if (wrap_box(3, q) > f%y + 1.0 .or. wrap_box(4, q) <= f%y + 1.0) cycle
                if (wrap_box(1, q) > f%x0 + 1.0 .or. wrap_box(2, q) <= x0) cycle
                ! not where too little room is left beside it
                if (f%x0 + f%width - wrap_box(2, q) < 36.0) cycle
                x0 = wrap_box(2, q)
            end do
        end subroutine beside_tables

        subroutine below_wraps(x0, x1)
            real, intent(in) :: x0, x1
            integer :: q, guard
            logical :: moved
            do guard = 1, 32
                moved = .false.
                do q = 1, n_wraps
                    if (wrap_page(q) /= f%page) cycle
                    if (wrap_box(1, q) >= x1 .or. wrap_box(2, q) <= x0) cycle
                    if (wrap_box(3, q) > f%y + 1.0 .or. wrap_box(4, q) <= f%y) cycle
                    f%y = wrap_box(4, q)
                    moved = .true.
                end do
                if (.not. moved) exit
            end do
        end subroutine below_wraps

        subroutine float_place(w, xt, yt)
            !! The floating table's left edge and top from w:tblpPr.
            real, intent(in) :: w
            real, intent(out) :: xt, yt
            real :: fx, fw, fy, fh
            associate (tb => d%tables(t))
                select case (trim(tb%h_anchor))
                case ("page")
                    fx = 0.0
                    fw = f%page_w
                case ("margin")
                    fx = f%margin_l
                    fw = f%page_w - f%margin_l - f%margin_r
                case default
                    fx = f%x0
                    fw = f%width
                end select
                select case (trim(tb%x_spec))
                case ("center")
                    xt = fx + 0.5 * (fw - w)
                case ("right", "outside")
                    xt = fx + fw - w
                case ("left", "inside")
                    xt = fx
                case default
                    xt = fx + tb%x / 20.0
                    ! before Word 2013 the first cell's text, not its edge, sits
                    ! there, as for a table in the flow (Word 2024: a floating
                    ! table at the margin has its text at 71.25 pt, the margin 72)
                    if (d%compat < 15 .and. size(tb%rows) > 0) then
                        if (size(tb%rows(1)%cells) > 0) xt = xt - tb%rows(1)%cells(1)%tc%margin(EDGE_LEFT) / 20.0
                    end if
                end select
                select case (trim(tb%v_anchor))
                case ("page")
                    fy = 0.0
                    fh = f%page_h
                case ("margin")
                    fy = f%top
                    fh = f%bottom - f%top
                case default
                    fy = f%y
                    fh = 0.0
                end select
                select case (trim(tb%y_spec))
                case ("center")
                    yt = fy + 0.5 * fh
                case ("bottom", "outside")
                    yt = fy + fh
                case ("top", "inside")
                    yt = fy
                case default
                    yt = fy + tb%y / 20.0
                end select
            end associate
        end subroutine float_place

        logical function auto_cells(tb)
            type(table_t), intent(in) :: tb
            integer :: r
            auto_cells = .false.
            do r = 1, size(tb%rows)
                if (any(tb%rows(r)%cells(:)%width <= 0)) auto_cells = .true.
            end do
        end function auto_cells
    end subroutine layout_table

    recursive subroutine layout_row(d, m, L, f, tb, r, x, colx, nhead, repeat)
        !! Row r at f%y, split over pages as needed; `repeat` draws a header
        !! row again at the top of a new page.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        type(table_t), intent(in) :: tb
        integer, intent(in) :: r, nhead
        real, intent(in) :: x, colx(:)
        logical, intent(in), optional :: repeat
        integer, parameter :: MAXC = 64
        integer :: nc, c, k, first(MAXC), last(MAXC), lines0(MAXC), lines1(MAXC), split(MAXC)
        integer :: placed_from(MAXC)
        real :: content(MAXC), shift(MAXC), part_h, avail, row_h, min_h, top, cut, notes_h, rule
        logical :: more, last_part, repeating
        type(flow_t) :: cf
        repeating = .false.
        if (present(repeat)) repeating = repeat
        associate (row => tb%rows(r))
            nc = min(size(row%cells), MAXC)
            ! the cells' blocks off the page at y = 0, with their lines
            do c = 1, nc
                associate (cell => row%cells(c))
                    cf = f
                    cf%paging = .false.
                    cf%x0 = x + colx(cell%col) + cell%tc%margin(EDGE_LEFT) / 20.0
                    cf%clip_left = x + colx(cell%col)
                    cf%width = max(1.0, colx(min(size(colx), cell%col + cell%span)) - colx(cell%col) - &
                        (cell%tc%margin(EDGE_LEFT) + cell%tc%margin(EDGE_RIGHT)) / 20.0)
                    cf%y = 0.0
                    cf%at_top = .true.
                    cf%soft_top = .false.
                    cf%last_after = 0.0
                    cf%last_style = ""
                    cf%last_contextual = .false.
                    cf%cell = .true.
                    first(c) = L%n_items + 1
                    lines0(c) = L%n_lines + 1
                    if (cell%vmerge /= VMERGE_CONTINUE) call layout_blocks(d, m, L, cf, &
                        cell%blocks(1:cell_blocks_shown(d, cell%blocks)))
                    last(c) = L%n_items
                    lines1(c) = L%n_lines
                    content(c) = cf%y
                    ! nor at its bottom
                    if (cf%last_contextual) content(c) = cf%y - cf%last_after
                    shift(c) = 0.0
                    split(c) = lines1(c) + 1
                end associate
            end do
            min_h = row%height / 20.0
            ! the line above a row takes its width from the row, also from one
            ! of at least a height, but not from one of an exact height
            rule = row_rule(tb, r)
            if (on_slides(d)) rule = 0.0
            do
                ! this part: the cells' lines from split(c) on that fit
                row_h = min_h + rule
                do c = 1, nc
                    ! a cell merged with the rows below spreads its text over them
                    if (spans_down(tb, r, row%cells(c)%col)) cycle
                    row_h = max(row_h, content(c) - shift(c) + pad(row%cells(c)) + rule)
                end do
                ! the last row of a vertical merge grows to hold the merged text
                do c = 1, nc
                    if (row%cells(c)%vmerge /= VMERGE_CONTINUE) cycle
                    if (spans_down(tb, r, row%cells(c)%col)) cycle
                    if (row%cells(c)%col > size(merge_need)) cycle
                    if (merge_page(row%cells(c)%col) == f%page) row_h = max(row_h, &
                        merge_need(row%cells(c)%col) - (f%y - merge_top(row%cells(c)%col)))
                end do
                if (row%exact) row_h = min_h
                ! footnotes referenced in the row take room at the page's bottom
                avail = f%bottom - f%y
                if (f%paging) then
                    call row_notes(.false., notes_h)
                    avail = avail - notes_h
                end if
                more = .false.
                if (f%paging .and. row_h > avail + 0.01 .and. .not. row%exact) then
                    if (row%cant_split .or. .not. f%at_top .and. .not. fits_a_line()) then
                        if (.not. f%at_top) then
                            call next_page()
                            cycle
                        end if
                    else
                        ! cut each cell before its first line that does not fit
                        part_h = 0.0
                        do c = 1, nc
                            cut = content(c)
                            do k = lines0(c), lines1(c)
                                if (L%line_top(k) < shift(c) - 0.01) cycle
                                if (L%line_bottom(k) - shift(c) + pad(row%cells(c)) > avail + 0.01) then
                                    cut = L%line_top(k)
                                    exit
                                end if
                            end do
                            split(c) = item_at(c, cut)
                            part_h = max(part_h, cut - shift(c) + pad(row%cells(c)))
                            if (cut < content(c) - 0.01) more = .true.
                        end do
                        if (more) row_h = max(part_h, min(min_h, avail))
                    end if
                end if
                top = f%y
                do c = 1, nc
                    if (row%cells(c)%vmerge == VMERGE_CONTINUE .or. row%cells(c)%col > size(merge_need)) cycle
                    if (.not. spans_down(tb, r, row%cells(c)%col)) cycle
                    merge_need(row%cells(c)%col) = content(c) - shift(c) + pad(row%cells(c))
                    merge_top(row%cells(c)%col) = top
                    merge_page(row%cells(c)%col) = f%page
                end do
                placed_from(1:nc) = first(1:nc)
                do c = 1, nc
                    associate (cell => row%cells(c))
                        k = merge(split(c) - 1, last(c), more)
                        if (.not. more .and. cell%vmerge /= VMERGE_CONTINUE .and. cell%col <= size(merge_need) .and. &
                            spans_down(tb, r, cell%col)) then
                            ! at the merge's top; aligned once its last row is laid out
                            call place_cell(L, first(c), k, top + rule, row_h - rule, cell, content(c), shift(c), &
                                .true., f%page)
                            merge_items(:, cell%col) = [first(c), k]
                            merge_align(cell%col) = 0.0
                            if (cell%tc%valign == CELL_CENTER) merge_align(cell%col) = 0.5
                            if (cell%tc%valign == CELL_BOTTOM) merge_align(cell%col) = 1.0
                        else
                            call place_cell(L, first(c), k, top + rule, row_h - rule, cell, content(c), shift(c), &
                                more, f%page)
                        end if
                        first(c) = k + 1
                    end associate
                end do
                ! a vertical merge ending in this row: its text aligned in all its rows
                do c = 1, nc
                    associate (col => row%cells(c)%col)
                        if (row%cells(c)%vmerge /= VMERGE_CONTINUE .or. more .or. col > size(merge_need)) cycle
                        if (spans_down(tb, r, col) .or. merge_items(1, col) == 0) cycle
                        if (merge_page(col) == f%page .and. merge_align(col) > 0.0 .and. &
                            top + row_h - merge_top(col) > merge_need(col)) call move_items(L, merge_items(1, col), &
                            0.0, merge_align(col) * (top + row_h - merge_top(col) - merge_need(col)), f%page, &
                            last=merge_items(2, col))
                        merge_items(:, col) = 0
                    end associate
                end do
                if (f%paging) call row_notes(.true., notes_h)
                last_part = .not. more
                call row_frame(L, f%page, tb, r, x, colx, top, row_h, repeating .or. &
                    (.not. last_part) .or. r == size(tb%rows))
                f%y = f%y + row_h
                f%at_top = .false.
                if (last_part) exit
                do c = 1, nc
                    shift(c) = cut_of(c)
                end do
                min_h = 0.0
                call next_page()
            end do
        end associate
    contains
        subroutine row_notes(reserve, h)
            !! Height of the footnotes that the row's items not yet placed
            !! reference and no page holds yet; with `reserve` the notes of
            !! the items just placed go on this page.
            logical, intent(in) :: reserve
            real, intent(out) :: h
            integer :: cc, i, i0, i1, nt
            h = 0.0
            if (.not. allocated(L%note_page)) return
            do cc = 1, nc
                if (reserve) then
                    i0 = placed_from(cc)
                    i1 = first(cc) - 1
                else
                    i0 = first(cc)
                    i1 = last(cc)
                end if
                do i = i0, i1
                    if (L%items(i)%run < 1) cycle
                    nt = d%runs(L%items(i)%run)%note
                    if (nt < 1 .or. nt > size(L%note_page)) cycle
                    if (d%notes(nt)%endnote .or. L%note_page(nt) > 0) cycle
                    h = h + note_height(d, m, f, nt)
                    if (reserve) L%note_page(nt) = f%page
                end do
            end do
            if (h > 0.0 .and. f%notes_h <= 0.0) h = h + NOTE_SEPARATOR
            if (reserve .and. h > 0.0) then
                f%notes_h = f%notes_h + h
                f%bottom = f%bottom - h
            end if
        end subroutine row_notes

        real function pad(cell)
            use fortooxml, only: cell_t
            type(cell_t), intent(in) :: cell
            pad = (cell%tc%margin(EDGE_TOP) + cell%tc%margin(EDGE_BOTTOM)) / 20.0
        end function pad

        logical function fits_a_line()
            !! Some cell's first line fits on this page, so splitting here helps.
            integer :: cc
            fits_a_line = .false.
            do cc = 1, nc
                if (lines1(cc) < lines0(cc)) cycle
                if (L%line_bottom(lines0(cc)) - shift(cc) + pad(tb%rows(r)%cells(cc)) <= &
                    f%bottom - f%y) fits_a_line = .true.
            end do
        end function fits_a_line

        integer function item_at(cc, y) result(i)
            !! The first item of cell cc at or below y (the line cut there).
            integer, intent(in) :: cc
            real, intent(in) :: y
            integer :: kk
            i = last(cc) + 1
            do kk = lines0(cc), lines1(cc)
                if (L%line_top(kk) >= y - 0.01) then
                    i = L%line_first(kk)
                    return
                end if
            end do
        end function item_at

        real function cut_of(cc)
            !! Where the next part of cell cc starts: the top of its first line left.
            integer, intent(in) :: cc
            integer :: kk
            cut_of = content(cc)
            do kk = lines0(cc), lines1(cc)
                if (L%line_first(kk) >= first(cc) .and. L%line_top(kk) >= shift(cc) - 0.01) then
                    cut_of = L%line_top(kk)
                    return
                end if
            end do
        end function cut_of

        subroutine next_page()
            integer :: h
            call new_page(L, f)
            if (repeating) return
            do h = 1, nhead
                if (h == r) exit
                call layout_row(d, m, L, f, tb, h, x, colx, nhead, repeat=.true.)
            end do
        end subroutine next_page
    end subroutine layout_row

    subroutine place_cell(L, i0, i1, top, row_h, cell, content, shift, cut, page)
        !! Items i0..i1 of a cell moved from its own coordinates to the row at
        !! `top`, aligned vertically in a row part that is not cut.
        use fortooxml, only: cell_t
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: i0, i1, page
        real, intent(in) :: top, row_h, content, shift
        type(cell_t), intent(in) :: cell
        logical, intent(in) :: cut
        real :: free, dy
        dy = top + cell%tc%margin(EDGE_TOP) / 20.0 - shift
        if (.not. cut) then
            free = row_h - (content - shift) - (cell%tc%margin(EDGE_TOP) + &
                cell%tc%margin(EDGE_BOTTOM)) / 20.0
            if (cell%tc%valign == CELL_CENTER) dy = dy + 0.5 * max(0.0, free)
            if (cell%tc%valign == CELL_BOTTOM) dy = dy + max(0.0, free)
        end if
        if (i1 >= i0) call move_items(L, i0, 0.0, dy, page, last=i1)
    end subroutine place_cell

    subroutine row_frame(L, page, tb, r, x, colx, top, h, bottom)
        !! Fills and borders of one part of row r. Each edge between two cells
        !! is drawn once, with the heavier of their borders as Word does; the
        !! bottom edge only for the table's last row or a row cut by the page.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, r
        type(table_t), intent(in) :: tb
        real, intent(in) :: x, colx(:), top, h
        logical, intent(in) :: bottom
        type(border_t) :: b
        integer :: c, j, nb
        real :: x0, x1
        associate (row => tb%rows(r))
            do c = 1, size(row%cells)
                associate (cell => row%cells(c))
                    x0 = x + colx(cell%col)
                    x1 = x + colx(min(size(colx), cell%col + cell%span))
                    if (cell%fill >= 0) call add_rect(L, page, x0, top, x1 - x0, h, cell%fill, behind=.true.)
                    b = cell%tc%edge(EDGE_TOP)
                    if (r > 1 .and. cell%vmerge /= VMERGE_CONTINUE) then
                        j = cell_at(tb%rows(r - 1), cell%col)
                        if (j > 0) b = heavier(tb%rows(r - 1)%cells(j)%tc%edge(EDGE_BOTTOM), b)
                    end if
                    if (cell%vmerge /= VMERGE_CONTINUE) call hline(L, page, x0, x1, top, b)
                    b = cell%tc%edge(EDGE_LEFT)
                    if (c > 1) b = heavier(row%cells(c - 1)%tc%edge(EDGE_RIGHT), b)
                    call vline(L, page, x0, top, top + h, b)
                    if (c == size(row%cells)) call vline(L, page, x1, top, top + h, cell%tc%edge(EDGE_RIGHT))
                    if (bottom) then
                        b = cell%tc%edge(EDGE_BOTTOM)
                        if (r < size(tb%rows)) then
                            nb = cell_at(tb%rows(r + 1), cell%col)
                            if (nb > 0) b = heavier(b, tb%rows(r + 1)%cells(nb)%tc%edge(EDGE_TOP))
                        end if
                        call hline(L, page, x0, x1, top + h, b)
                    end if
                end associate
            end do
        end associate
    end subroutine row_frame

    real function row_rule(tb, r) result(w)
        !! Width of the line above row r: the heavier of each cell's top
        !! border and the bottom border of the cell above it.
        type(table_t), intent(in) :: tb
        integer, intent(in) :: r
        type(border_t) :: b
        integer :: c, j
        w = 0.0
        associate (row => tb%rows(r))
            do c = 1, size(row%cells)
                if (row%cells(c)%vmerge == VMERGE_CONTINUE) cycle
                b = row%cells(c)%tc%edge(EDGE_TOP)
                if (r > 1) then
                    j = cell_at(tb%rows(r - 1), row%cells(c)%col)
                    if (j > 0) b = heavier(tb%rows(r - 1)%cells(j)%tc%edge(EDGE_BOTTOM), b)
                end if
                w = max(w, border_width(b))
            end do
        end associate
    end function row_rule

    logical function on_slides(d)
        !! Whether `d` is a deck of slides rather than a Word document.
        class(document_t), intent(in) :: d
        on_slides = .false.
        if (allocated(d%slides)) on_slides = size(d%slides) > 0
    end function on_slides

    real function table_rule(tb) result(w)
        !! Width of the line below the table's last row.
        type(table_t), intent(in) :: tb
        integer :: c
        w = 0.0
        if (size(tb%rows) == 0) return
        associate (row => tb%rows(size(tb%rows)))
            do c = 1, size(row%cells)
                w = max(w, border_width(row%cells(c)%tc%edge(EDGE_BOTTOM)))
            end do
        end associate
    end function table_rule

    real function border_width(b) result(w)
        !! The room a border line takes: its width, three for a double line.
        type(border_t), intent(in) :: b
        w = 0.0
        if (border_weight(b) == 0) return
        w = b%size / 8.0
        if (b%style == BORDER_DOUBLE) w = 3.0 * w
    end function border_width

    integer function cell_blocks_shown(d, blocks) result(n)
        !! The blocks of a cell that take room: an empty paragraph after a
        !! table at the cell's end, which Word requires there, takes none.
        class(document_t), intent(in) :: d
        integer, intent(in) :: blocks(:)
        integer :: p
        n = size(blocks)
        if (n < 2) return
        if (d%blocks(blocks(n))%kind /= BLOCK_PARA .or. d%blocks(blocks(n - 1))%kind /= BLOCK_TABLE) return
        p = d%blocks(blocks(n))%index
        if (d%paras(p)%n_runs == 0 .and. len(d%paras(p)%label) == 0) n = n - 1
    end function cell_blocks_shown

    logical function spans_down(tb, r, col)
        !! The cell of row r at grid column col goes on in the row below.
        type(table_t), intent(in) :: tb
        integer, intent(in) :: r, col
        integer :: j
        spans_down = .false.
        if (r >= size(tb%rows)) return
        j = cell_at(tb%rows(r + 1), col)
        if (j > 0) spans_down = tb%rows(r + 1)%cells(j)%vmerge == VMERGE_CONTINUE
    end function spans_down

    integer function cell_at(row, col) result(k)
        !! The cell of `row` that covers grid column `col` (0 for none).
        type(row_t), intent(in) :: row
        integer, intent(in) :: col
        do k = 1, size(row%cells)
            if (col >= row%cells(k)%col .and. col < row%cells(k)%col + row%cells(k)%span) return
        end do
        k = 0
    end function cell_at

    type(border_t) function heavier(a, b) result(w)
        type(border_t), intent(in) :: a, b
        w = b
        if (border_weight(a) > border_weight(b)) w = a
    end function heavier

    subroutine hline(L, page, x0, x1, y, b)
        !! A horizontal border centred on y.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        real, intent(in) :: x0, x1, y
        type(border_t), intent(in) :: b
        real :: t, xs
        integer :: colour
        if (border_weight(b) == 0) return
        t = b%size / 8.0
        colour = max(0, b%color)
        select case (b%style)
        case (BORDER_DOUBLE)
            call add_rect(L, page, x0, y - 1.5 * t, x1 - x0, t, colour)
            call add_rect(L, page, x0, y + 0.5 * t, x1 - x0, t, colour)
        case (BORDER_DOTTED, BORDER_DASHED)
            xs = x0
            do while (xs < x1)
                call add_rect(L, page, xs, y - 0.5 * t, min(dash(b), x1 - xs), t, colour)
                xs = xs + 2.0 * dash(b)
            end do
        case default
            call add_rect(L, page, x0 - 0.5 * t, y - 0.5 * t, x1 - x0 + t, t, colour)
        end select
    end subroutine hline

    subroutine vline(L, page, x, y0, y1, b)
        !! A vertical border centred on x.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        real, intent(in) :: x, y0, y1
        type(border_t), intent(in) :: b
        real :: t, ys
        integer :: colour
        if (border_weight(b) == 0) return
        t = b%size / 8.0
        colour = max(0, b%color)
        select case (b%style)
        case (BORDER_DOUBLE)
            call add_rect(L, page, x - 1.5 * t, y0, t, y1 - y0, colour)
            call add_rect(L, page, x + 0.5 * t, y0, t, y1 - y0, colour)
        case (BORDER_DOTTED, BORDER_DASHED)
            ys = y0
            do while (ys < y1)
                call add_rect(L, page, x - 0.5 * t, ys, t, min(dash(b), y1 - ys), colour)
                ys = ys + 2.0 * dash(b)
            end do
        case default
            call add_rect(L, page, x - 0.5 * t, y0, t, y1 - y0, colour)
        end select
    end subroutine vline

    pure real function dash(b)
        type(border_t), intent(in) :: b
        dash = merge(1.0, 3.0, b%style == BORDER_DOTTED) * max(0.5, b%size / 8.0)
    end function dash

    subroutine add_line(L, top, bottom, para)
        type(layout_t), intent(inout) :: L
        real, intent(in) :: top, bottom
        integer, intent(in) :: para
        integer, allocatable :: fi(:), pa(:)
        real, allocatable :: tp(:), bt(:)
        integer :: n
        n = L%n_lines
        if (n == size(L%line_first)) then
            allocate (fi(2 * n), pa(2 * n), tp(2 * n), bt(2 * n))
            fi(1:n) = L%line_first(1:n)
            pa(1:n) = L%line_para(1:n)
            call move_alloc(pa, L%line_para)
            tp(1:n) = L%line_top(1:n)
            bt(1:n) = L%line_bottom(1:n)
            call move_alloc(fi, L%line_first)
            call move_alloc(tp, L%line_top)
            call move_alloc(bt, L%line_bottom)
        end if
        L%n_lines = n + 1
        L%line_first(n + 1) = L%n_items + 1
        L%line_para(n + 1) = para
        L%line_top(n + 1) = top
        L%line_bottom(n + 1) = bottom
    end subroutine add_line

    pure integer function closing_tail(word) result(k)
        !! Bytes of the closing punctuation mark that ends `word`, 0 for none:
        !! the marks Word lets hang at a line end under East Asian rules.
        character(*), intent(in) :: word
        character(*), parameter :: ASCII = ").,:;!?]}%"
        character(*), parameter :: WIDE(14) = [character(3) :: &
            achar(226) // achar(128) // achar(153), achar(226) // achar(128) // achar(157), &
            achar(226) // achar(128) // achar(166), achar(227) // achar(128) // achar(129), &
            achar(227) // achar(128) // achar(130), achar(239) // achar(188) // achar(140), &
            achar(239) // achar(188) // achar(142), achar(239) // achar(188) // achar(154), &
            achar(239) // achar(188) // achar(155), achar(239) // achar(188) // achar(159), &
            achar(239) // achar(188) // achar(129), achar(239) // achar(188) // achar(137), &
            achar(227) // achar(128) // achar(141), achar(227) // achar(128) // achar(143)]
        integer :: n
        k = 0
        n = len(word)
        if (n < 2) return
        if (index(ASCII, word(n:n)) > 0) then
            k = 1
        else if (n >= 4) then
            if (any(WIDE == word(n - 2:n))) k = 3
        end if
    end function closing_tail

    subroutine blank_typographic(s)
        !! En, em, thin and other spaces as ASCII spaces, byte for byte.
        character(*), intent(inout) :: s
        integer :: i
        do i = 1, len(s) - 2
            if (s(i:i + 1) /= achar(226) // achar(128)) cycle
            if (iachar(s(i + 2:i + 2)) < 128 .or. iachar(s(i + 2:i + 2)) > 138) cycle
            s(i:i + 2) = "   "
        end do
    end subroutine blank_typographic

    real function typographic_spaces(m, family, bold, italic, size, s) result(dw)
        !! What the en, em, thin and other spaces of s (U+2000 to U+200A)
        !! add beyond the font's advance for them: Word sets them at their
        !! share of the em whatever the font has.
        class(measurer_t), intent(inout) :: m
        character(*), intent(in) :: family, s
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        real, parameter :: EM(0:10) = [0.5, 1.0, 0.5, 1.0, 1.0 / 3.0, 0.25, 1.0 / 6.0, 0.5, 0.25, 0.2, 0.1]
        integer :: i, k
        dw = 0.0
        i = index(s, achar(226) // achar(128))
        if (i == 0) return
        do i = 1, len(s) - 2
            if (s(i:i + 1) /= achar(226) // achar(128)) cycle
            k = iachar(s(i + 2:i + 2)) - 128
            if (k < 0 .or. k > 10) cycle
            dw = dw + size * EM(k) - m%advance(family, bold, italic, size, s(i:i + 2))
        end do
    end function typographic_spaces

    function east_family(d, m, rp, cp) result(family)
        !! The family of a run's Chinese, Japanese or Korean character `cp`:
        !! its East Asian font, else the one Word links for the language
        !! where that font lacks the character.
        class(document_t), intent(in) :: d
        class(measurer_t), intent(inout) :: m
        type(rprops_t), intent(in) :: rp
        integer, intent(in) :: cp
        character(len=:), allocatable :: family
        family = docx_font_ea(d, rp)
        if (.not. m%covers(family, cp)) family = docx_font_ea_default(d, rp)
    end function east_family

    pure logical function lone_sign(s)
        !! Whether s is one character from U+1F000 on, the supplementary
        !! signs (Wingdings' arrows) that text fonts lack.
        character(*), intent(in) :: s
        lone_sign = .false.
        if (len(s) /= 4) return
        lone_sign = iachar(s(1:1)) >= 240 .and. cp_at(s, 1) >= int(z'1F000')
    end function lone_sign

    function sign_family(m, cp, fam) result(family)
        !! The first installed symbol font that has sign cp, else `fam`.
        class(measurer_t), intent(inout) :: m
        integer, intent(in) :: cp
        character(*), intent(in) :: fam
        character(len=:), allocatable :: family
        character(*), parameter :: SIGNS(3) = [character(20) :: "Segoe UI Symbol", "Noto Sans Symbols 2", &
            "DejaVu Sans"]
        integer :: j
        family = fam
        do j = 1, size(SIGNS)
            if (.not. m%installed(trim(SIGNS(j)))) cycle
            if (m%covers(trim(SIGNS(j)), cp)) then
                family = trim(SIGNS(j))
                return
            end if
        end do
    end function sign_family

    pure integer function cp_at(s, i) result(c)
        !! The code point of the UTF-8 character at byte i.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        integer :: b0, n, k
        c = 0
        if (i < 1 .or. i > len(s)) return
        b0 = iachar(s(i:i))
        if (b0 < 128) then
            c = b0
            return
        else if (b0 >= 240) then
            n = 3
            c = iand(b0, 7)
        else if (b0 >= 224) then
            n = 2
            c = iand(b0, 15)
        else
            n = 1
            c = iand(b0, 31)
        end if
        do k = 1, n
            if (i + k > len(s)) exit
            c = c * 64 + iand(iachar(s(i + k:i + k)), 63)
        end do
    end function cp_at

    pure integer function next_char(s, i) result(j)
        !! The byte after the UTF-8 character at byte i.
        character(*), intent(in) :: s
        integer, intent(in) :: i
        j = i + 1
        do while (j <= len(s))
            if (iand(iachar(s(j:j)), 192) /= 128) exit
            j = j + 1
        end do
    end function next_char

    pure logical function is_cjk(c)
        !! Han, kana, Hangul, bopomofo, CJK punctuation and full-width forms:
        !! the characters Word draws in the East Asian font.
        integer, intent(in) :: c
        is_cjk = (c >= int(z'1100') .and. c <= int(z'11FF')) .or. (c >= int(z'2E80') .and. c <= int(z'2FFF')) &
            .or. (c >= int(z'3000') .and. c <= int(z'4DBF')) .or. (c >= int(z'4E00') .and. c <= int(z'9FFF')) &
            .or. (c >= int(z'A960') .and. c <= int(z'A97F')) .or. (c >= int(z'AC00') .and. c <= int(z'D7AF')) &
            .or. (c >= int(z'F900') .and. c <= int(z'FAFF')) .or. (c >= int(z'FE30') .and. c <= int(z'FE4F')) &
            .or. (c >= int(z'FF00') .and. c <= int(z'FFEF')) .or. (c >= int(z'20000') .and. c <= int(z'3FFFF'))
    end function is_cjk

    pure logical function east_break(a, b)
        !! A line may break between characters a and b where either is
        !! Chinese or Japanese, except before closing and after opening marks
        !! (kinsoku); Korean breaks at spaces.
        integer, intent(in) :: a, b
        integer, parameter :: NO_BEFORE(*) = [int(z'3001'), int(z'3002'), int(z'FF0C'), int(z'FF0E'), &
            int(z'FF1A'), int(z'FF1B'), int(z'FF1F'), int(z'FF01'), int(z'FF09'), int(z'300D'), int(z'300F'), &
            int(z'3011'), int(z'3015'), int(z'3009'), int(z'300B'), int(z'3017'), int(z'3019'), int(z'301B'), &
            int(z'FF5D'), int(z'FF3D'), int(z'30FC'), int(z'3005'), int(z'309D'), int(z'309E'), int(z'30FD'), &
            int(z'30FE'), int(z'3063'), int(z'3083'), int(z'3085'), int(z'3087'), int(z'30C3'), int(z'30E3'), &
            int(z'30E5'), int(z'30E7'), int(z'30A1'), int(z'30A3'), int(z'30A5'), int(z'30A7'), int(z'30A9'), &
            int(z'3041'), int(z'3043'), int(z'3045'), int(z'3047'), int(z'3049'), int(z'30FB'), int(z'2026'), &
            int(z'2025'), int(z'301C'), int(z'2019'), int(z'201D'), int(z'FF05'), int(z'2030'), int(z'2103'), &
            41, 44, 46, 58, 59, 33, 63, 93, 125, 37]
        integer, parameter :: NO_AFTER(*) = [int(z'FF08'), int(z'300C'), int(z'300E'), int(z'3010'), &
            int(z'3014'), int(z'3008'), int(z'300A'), int(z'3016'), int(z'3018'), int(z'301A'), int(z'FF5B'), &
            int(z'FF3B'), int(z'2018'), int(z'201C'), int(z'FF04'), int(z'FFE5'), 40, 91, 123]
        east_break = .false.
        if (.not. (han_kana(a) .or. han_kana(b))) return
        if (any(NO_BEFORE == b) .or. any(NO_AFTER == a)) return
        east_break = .true.
    contains
        pure logical function han_kana(c)
            integer, intent(in) :: c
            han_kana = is_cjk(c) .and. .not. (c >= int(z'AC00') .and. c <= int(z'D7AF')) .and. &
                .not. (c >= int(z'1100') .and. c <= int(z'11FF'))
        end function han_kana
    end function east_break

    pure logical function breaks_after(s, start, pos)
        !! A line may break before byte `pos`: after a hyphen that follows a
        !! letter and precedes no digit, after an en or em dash, or between
        !! Chinese and Japanese characters.
        character(*), intent(in) :: s
        integer, intent(in) :: start, pos
        integer :: prev
        breaks_after = .false.
        if (pos > len(s)) return
        if (s(pos:pos) == ' ') return
        if (pos > start .and. (iachar(s(pos:pos)) >= 128 .or. iachar(s(pos - 1:pos - 1)) >= 128)) then
            prev = pos - 1
            do while (prev > start)
                if (iand(iachar(s(prev:prev)), 192) /= 128) exit
                prev = prev - 1
            end do
            if (east_break(cp_at(s, prev), cp_at(s, pos))) then
                breaks_after = .true.
                return
            end if
        end if
        if (pos - 1 > start .and. s(pos - 1:pos - 1) == '-') then
            breaks_after = .not. (s(pos:pos) >= '0' .and. s(pos:pos) <= '9') .and. &
                s(pos - 2:pos - 2) /= ' '
        else if (pos - 3 > start) then
            breaks_after = s(pos - 3:pos - 1) == achar(226) // achar(128) // achar(147) .or. &
                s(pos - 3:pos - 1) == achar(226) // achar(128) // achar(148)
        end if
    end function breaks_after

    ! --- items and pages ----------------------------------------------------

    subroutine new_page(L, f, hard)
        !! A page after the current one; `hard` for page and section breaks,
        !! which keep the space before the next paragraph.
        type(layout_t), intent(inout) :: L
        type(flow_t), intent(inout) :: f
        logical, intent(in), optional :: hard
        type(page_t), allocatable :: more(:)
        logical :: page_break
        if (.not. f%paging) return
        page_break = .false.
        if (present(hard)) page_break = hard
        if (.not. page_break .and. f%col < f%ncol) then
            ! the next column of the same page
            f%col = f%col + 1
            f%x0 = f%col_left + (f%col - 1) * (f%col_w + f%col_gap)
            f%y = f%col_top
            f%at_top = .true.
            f%soft_top = .true.
            f%last_after = 0.0
            return
        end if
        allocate (more(size(L%pages) + 1))
        more(1:size(L%pages)) = L%pages
        more(size(L%pages) + 1) = page_t(w=f%page_w, h=f%page_h, section=f%section)
        call move_alloc(more, L%pages)
        f%page = size(L%pages)
        f%top = f%rest_top
        f%bottom = f%rest_bottom
        f%y = f%top
        f%notes_h = 0.0
        f%col = 1
        f%x0 = f%col_left
        f%col_top = f%top
        f%at_top = .true.
        f%soft_top = .true.
        if (present(hard)) f%soft_top = .not. hard
        ! after a section break or a page break before, the space before is
        ! less the last paragraph's space after, as on the page before (Word)
        if (f%soft_top) f%last_after = 0.0
    end subroutine new_page

    subroutine move_items(L, first, dx, dy, page, last)
        !! Items first..last (default: all after first) shifted and put on `page`.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: first, page
        real, intent(in) :: dx, dy
        integer, intent(in), optional :: last
        integer :: i, upto
        upto = L%n_items
        if (present(last)) upto = min(last, L%n_items)
        do i = first, upto
            L%items(i)%x = L%items(i)%x + dx
            L%items(i)%y = L%items(i)%y + dy
            L%items(i)%page = page
            if (allocated(L%items(i)%pts)) then
                L%items(i)%pts(1, :) = L%items(i)%pts(1, :) + dx
                L%items(i)%pts(2, :) = L%items(i)%pts(2, :) + dy
            end if
        end do
    end subroutine move_items

    integer function new_item(L) result(i)
        type(layout_t), intent(inout) :: L
        type(item_t), allocatable :: more(:)
        if (L%n_items == size(L%items)) then
            allocate (more(2 * L%n_items))
            more(1:L%n_items) = L%items(1:L%n_items)
            call move_alloc(more, L%items)
        end if
        L%n_items = L%n_items + 1
        i = L%n_items
        L%items(i) = item_t()
    end function new_item

    real function char_scale(rp) result(s)
        !! Width of a run's characters (w:w), 1 as designed.
        type(rprops_t), intent(in) :: rp
        s = 1.0
        if (rp%scale /= UNSET .and. rp%scale > 0) s = rp%scale / 100.0
    end function char_scale

    logical function kerned(rp, size)
        !! Whether Word kerns the run's characters at `size` points (w:kern,
        !! from a size in half points on).
        type(rprops_t), intent(in) :: rp
        real, intent(in) :: size
        kerned = .false.
        if (rp%kern /= UNSET .and. rp%kern > 0) kerned = 2.0 * size >= real(rp%kern) - 0.01
    end function kerned

    recursive subroutine add_text(L, page, x, y, w, size, family, rp, text, para, run, offset, glyph, m)
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, para, run, offset
        real, intent(in) :: x, y, w, size
        character(*), intent(in) :: family, text
        type(rprops_t), intent(in) :: rp
        integer, intent(in), optional :: glyph
        class(measurer_t), intent(inout), optional :: m
        integer :: i
        type(rprops_t) :: shade
        if (rp%shadow /= UNSET .and. rp%shadow >= 0) then
            ! its shadow first, behind it: no run of its own, so never edited
            shade = rp
            shade%shadow = UNSET
            shade%color = rp%shadow
            shade%underline = 0
            shade%strike = 0
            call add_text(L, page, x + rp%shadow_dx / 100.0, y + rp%shadow_dy / 100.0, w, size, family, shade, &
                text, para, 0, offset, glyph, m)
            L%items(L%n_items)%opacity = rp%shadow_alpha / 100000.0
        end if
        i = new_item(L)
        associate (it => L%items(i))
            it%kind = ITEM_TEXT
            it%page = page
            it%x = x
            it%y = y
            it%w = w
            it%size = size
            it%family = family
            it%bold = rp%bold == 1
            it%italic = rp%italic == 1
            it%underline = rp%underline == 1
            it%strike = rp%strike == 1
            it%kern = kerned(rp, size)
            it%scale = char_scale(rp)
            ! a stand-in drawn as wide as the family it stands for
            if (present(m)) it%scale = it%scale * m%stretch(family, rp%bold == 1)
            it%color = 0
            if (rp%color /= UNSET .and. rp%color >= 0) it%color = rp%color
            it%text = text
            it%para = para
            it%run = run
            it%offset = offset
            if (present(glyph)) it%glyph = glyph
        end associate
    end subroutine add_text

    subroutine add_bevel(L, page, s, x, y, w, h)
        !! The rim of s's top bevel over its face, lit from the top left as
        !! PowerPoint's default light: each edge's band of the bevel's width
        !! lightened where it faces the light and darkened where it faces
        !! away, in three steps fading inwards (a rounded bevel's shading).
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        type(shape_t), intent(in) :: s
        real, intent(in) :: x, y, w, h
        real, allocatable :: p(:, :), q(:, :, :), nrm(:, :)
        real :: c(2), bw, e(2), m(2), lit, side, band
        real, parameter :: LIGHT(2) = [-0.70710678, -0.70710678], STRENGTH(3) = [1.0, 0.6, 0.25]
        integer :: n, i, j, b, k
        p = outline_points(s, x, y, w, h)
        n = size(p, 2)
        if (n < 3) return
        bw = min(real(s%bevel_w) / 12700.0, 0.25 * min(w, h))
        if (bw <= 0.2) return
        c = [sum(p(1, :)), sum(p(2, :))] / n
        ! each edge's outward normal
        allocate (nrm(2, n))
        do i = 1, n
            j = modulo(i, n) + 1
            e = p(:, j) - p(:, i)
            if (norm2(e) < 1e-6) then
                nrm(:, i) = 0.0
                cycle
            end if
            nrm(:, i) = [e(2), -e(1)] / norm2(e)
            if (dot_product(nrm(:, i), 0.5 * (p(:, i) + p(:, j)) - c) < 0.0) nrm(:, i) = -nrm(:, i)
        end do
        ! the polygon moved inwards by a third, two thirds and all the width
        allocate (q(2, n, 0:3))
        q(:, :, 0) = p
        do i = 1, n
            m = nrm(:, i) + nrm(:, modulo(i - 2, n) + 1)
            if (norm2(m) < 1e-6) m = nrm(:, i)
            if (norm2(m) < 1e-6) cycle
            m = m / norm2(m)
            side = max(0.3, dot_product(m, nrm(:, i)))
            do b = 1, 3
                q(:, i, b) = p(:, i) - (bw * b / 3.0) * m / side
            end do
        end do
        do b = 1, 3
            band = STRENGTH(b)
            do i = 1, n
                if (all(nrm(:, i) == 0.0)) cycle
                j = modulo(i, n) + 1
                lit = dot_product(nrm(:, i), LIGHT)
                if (abs(lit) < 0.05) cycle
                k = new_item(L)
                L%items(k)%kind = ITEM_PATH
                L%items(k)%page = page
                L%items(k)%pts = reshape([q(:, i, b - 1), q(:, j, b - 1), q(:, j, b), q(:, i, b)], [2, 4])
                L%items(k)%x = minval(L%items(k)%pts(1, :))
                L%items(k)%y = minval(L%items(k)%pts(2, :))
                L%items(k)%w = maxval(L%items(k)%pts(1, :)) - L%items(k)%x
                L%items(k)%h = maxval(L%items(k)%pts(2, :)) - L%items(k)%y
                L%items(k)%starts = [1]
                L%items(k)%shut = [.true.]
                L%items(k)%line = -1
                L%items(k)%text = ""
                if (lit > 0.0) then
                    L%items(k)%color = int(z'FFFFFF')
                    L%items(k)%opacity = 0.45 * lit * band
                else
                    L%items(k)%color = 0
                    L%items(k)%opacity = 0.35 * (-lit) * band
                end if
            end do
        end do
    end subroutine add_bevel

    function outline_points(s, x, y, w, h) result(p)
        !! s's outline as points on the page: its first filled path with
        !! curves flattened, or its frame.
        type(shape_t), intent(in) :: s
        real, intent(in) :: x, y, w, h
        real, allocatable :: p(:, :)
        real :: a(2), b(2), c(2), e(2), t, sx, sy
        integer :: j, k, at, n
        p = reshape([x, y, x + w, y, x + w, y + h, x, y + h], [2, 4])
        if (.not. allocated(s%paths) .or. s%cx <= 0 .or. s%cy <= 0) return
        sx = w / real(s%cx)
        sy = h / real(s%cy)
        do j = 1, size(s%paths)
            if (s%paths(j)%fill == PATH_FILL_NONE .or. .not. allocated(s%paths(j)%ops)) cycle
            deallocate (p)
            allocate (p(2, 0))
            at = 1
            a = 0.0
            do k = 1, size(s%paths(j)%ops)
                select case (s%paths(j)%ops(k))
                case (PATH_MOVE, PATH_LINE)
                    a = s%paths(j)%pts(:, at)
                    p = reshape([p, x + a(1) * sx, y + a(2) * sy], [2, size(p, 2) + 1])
                    at = at + 1
                case (PATH_CUBIC)
                    b = s%paths(j)%pts(:, at)
                    c = s%paths(j)%pts(:, at + 1)
                    e = s%paths(j)%pts(:, at + 2)
                    do n = 1, 8
                        t = real(n) / 8.0
                        b = b
                        p = reshape([p, x + ((1 - t)**3 * a(1) + 3 * (1 - t)**2 * t * b(1) + 3 * (1 - t) * t**2 * c(1) + &
                            t**3 * e(1)) * sx, y + ((1 - t)**3 * a(2) + 3 * (1 - t)**2 * t * b(2) + &
                            3 * (1 - t) * t**2 * c(2) + t**3 * e(2)) * sy], [2, size(p, 2) + 1])
                    end do
                    a = e
                    at = at + 3
                end select
            end do
            exit
        end do
        if (size(p, 2) < 3) p = reshape([x, y, x + w, y, x + w, y + h, x, y + h], [2, 4])
    end function outline_points

    subroutine add_rect(L, page, x, y, w, h, color, behind)
        !! A filled rectangle; `behind` puts it before the items already on the
        !! page, so a cell's shading lies under its text.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, color
        real, intent(in) :: x, y, w, h
        logical, intent(in), optional :: behind
        integer :: i
        i = new_item(L)
        L%items(i)%kind = ITEM_RECT
        L%items(i)%page = page
        L%items(i)%x = x
        L%items(i)%y = y
        L%items(i)%w = w
        L%items(i)%h = h
        L%items(i)%color = color
        L%items(i)%text = ""
        if (present(behind)) then
            if (behind) call to_front_of_page(L, i)
        end if
    end subroutine add_rect

    logical function graded(g)
        !! Whether g is a gradient (has stops).
        type(gradient_t), intent(in) :: g
        graded = .false.
        if (allocated(g%colours)) graded = size(g%colours) > 0
    end function graded

    subroutine add_gradient(L, page, poly, g, x, y, w, h, rotation)
        !! The polygon poly (points on the page) filled with gradient g over
        !! the frame at (x, y), w by h points, turned by rotation degrees
        !! about its centre: linear bands across it, or rings painted from
        !! the outside in.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        real, intent(in) :: poly(:, :), x, y, w, h, rotation
        type(gradient_t), intent(in) :: g
        integer, parameter :: BANDS = 64, SIDES = 64
        real :: a, nrm(2), t0, t1, t, dt, corner(2, 4), cs, sn, c(2), mid(2), rad, e(2, SIDES), u
        real, allocatable :: q(:, :), outer(:, :)
        integer :: j, i
        logical :: see
        cs = cos(rotation * acos(-1.0) / 180.0)
        sn = sin(rotation * acos(-1.0) / 180.0)
        c = [x + w / 2, y + h / 2]
        if (g%radial) then
            ! the ellipse through the farthest corner, in the frame's
            ! proportions, shrunk ring by ring
            rad = 0.0
            do j = 0, 3
                rad = max(rad, norm2([real(mod(j, 2)) - g%centre(1), real(j / 2) - g%centre(2)]))
            end do
            mid = turn([x + w * g%centre(1), y + h * g%centre(2)])
            ! opaque rings painted over each other, see-through ones as
            ! rings with their inner ring cut out
            see = allocated(g%alphas)
            outer = poly
            if (.not. see) call put(poly, colour_at(g, 1.0), alpha_at(g, 1.0))
            do i = BANDS - 1, 1, -1
                u = real(i) / BANDS
                do j = 1, SIDES
                    t = 2 * acos(-1.0) * (j - 1) / SIDES
                    e(:, j) = turn([x + w * (g%centre(1) + u * rad * cos(t)), &
                        y + h * (g%centre(2) + u * rad * sin(t))])
                end do
                q = poly
                do j = 1, SIDES
                    ! inside the ring's edge from e(j) to e(j + 1), counter-clockwise on screen
                    nrm = [e(2, j) - e(2, modulo(j, SIDES) + 1), e(1, modulo(j, SIDES) + 1) - e(1, j)]
                    if (dot_product(nrm, mid - e(:, j)) < 0) nrm = -nrm
                    q = clip_half(q, nrm, dot_product(nrm, e(:, j)))
                    if (size(q, 2) < 3) exit
                end do
                if (see) then
                    if (size(q, 2) >= 3) then
                        call put(outer, colour_at(g, u + 0.5 / BANDS), alpha_at(g, u + 0.5 / BANDS), q)
                    else
                        call put(outer, colour_at(g, u + 0.5 / BANDS), alpha_at(g, u + 0.5 / BANDS))
                    end if
                    if (size(q, 2) < 3) return
                    outer = q
                else if (size(q, 2) >= 3) then
                    call put(q, colour_at(g, u - 0.5 / BANDS), alpha_at(g, u - 0.5 / BANDS))
                end if
            end do
            if (see) call put(outer, colour_at(g, 0.5 / BANDS), alpha_at(g, 0.5 / BANDS))
            return
        end if
        a = g%angle * acos(-1.0) / 180.0
        nrm = [cos(a), sin(a)]
        ! the angle in the unit square, stretched with it to the frame
        if (g%scaled .and. w > 0 .and. h > 0) nrm = [cos(a) / w, sin(a) / h]
        nrm = [cs * nrm(1) - sn * nrm(2), sn * nrm(1) + cs * nrm(2)]
        corner = reshape([turn([x, y]), turn([x + w, y]), turn([x + w, y + h]), turn([x, y + h])], [2, 4])
        t0 = minval(matmul(nrm, corner))
        t1 = maxval(matmul(nrm, corner))
        dt = (t1 - t0) / BANDS
        if (dt <= 0) then
            call put(poly, colour_at(g, 0.0), alpha_at(g, 0.0))
            return
        end if
        do i = 1, BANDS
            ! each opaque band a little wider than its step, so no seam shows
            q = clip_half(poly, nrm, t0 + (i - 1) * dt)
            if (i < BANDS) q = clip_half(q, -nrm, -(t0 + (i + merge(0.0, 0.5, allocated(g%alphas))) * dt))
            if (size(q, 2) >= 3) call put(q, colour_at(g, (i - 0.5) / BANDS), alpha_at(g, (i - 0.5) / BANDS))
        end do
    contains
        function turn(p) result(r)
            real, intent(in) :: p(2)
            real :: r(2)
            r = c + [cs * (p(1) - c(1)) - sn * (p(2) - c(2)), sn * (p(1) - c(1)) + cs * (p(2) - c(2))]
        end function turn

        subroutine put(pts, colour, opacity, hole)
            !! A band or ring of the gradient: pts filled, less `hole`.
            real, intent(in) :: pts(:, :)
            integer, intent(in) :: colour
            real, intent(in) :: opacity
            real, intent(in), optional :: hole(:, :)
            integer :: k
            k = new_item(L)
            L%items(k)%kind = ITEM_PATH
            L%items(k)%page = page
            L%items(k)%x = minval(pts(1, :))
            L%items(k)%y = minval(pts(2, :))
            L%items(k)%w = maxval(pts(1, :)) - L%items(k)%x
            L%items(k)%h = maxval(pts(2, :)) - L%items(k)%y
            L%items(k)%color = colour
            L%items(k)%opacity = opacity
            L%items(k)%line = -1
            L%items(k)%text = ""
            if (present(hole)) then
                ! the hole the other way round, a hole by either fill rule
                L%items(k)%pts = reshape([pts, hole(:, size(hole, 2):1:-1)], [2, size(pts, 2) + size(hole, 2)])
                L%items(k)%starts = [1, size(pts, 2) + 1]
                L%items(k)%shut = [.true., .true.]
            else
                L%items(k)%pts = pts
                L%items(k)%starts = [1]
                L%items(k)%shut = [.true.]
            end if
        end subroutine put
    end subroutine add_gradient

    function clip_half(p, nrm, t) result(q)
        !! The polygon p cut to the half plane nrm . x >= t.
        real, intent(in) :: p(:, :), nrm(2), t
        real, allocatable :: q(:, :)
        integer :: j, m
        real :: a, b, nxt(2)
        allocate (q(2, 0))
        m = size(p, 2)
        do j = 1, m
            nxt = p(:, modulo(j, m) + 1)
            a = dot_product(nrm, p(:, j)) - t
            b = dot_product(nrm, nxt) - t
            if (a >= 0) q = reshape([q, p(:, j)], [2, size(q, 2) + 1])
            if ((a >= 0) .neqv. (b >= 0)) q = reshape([q, p(:, j) + a / (a - b) * (nxt - p(:, j))], [2, size(q, 2) + 1])
        end do
    end function clip_half

    real function alpha_at(g, u) result(a)
        !! Gradient g's opacity at u (0 to 1), between its stops.
        type(gradient_t), intent(in) :: g
        real, intent(in) :: u
        integer :: j
        real :: f
        a = 1.0
        if (.not. allocated(g%alphas)) return
        a = g%alphas(1) / 100000.0
        if (u <= g%at(1)) return
        a = g%alphas(size(g%alphas)) / 100000.0
        do j = 2, size(g%at)
            if (u <= g%at(j)) then
                f = 0.0
                if (g%at(j) > g%at(j - 1)) f = (u - g%at(j - 1)) / (g%at(j) - g%at(j - 1))
                a = ((1 - f) * g%alphas(j - 1) + f * g%alphas(j)) / 100000.0
                return
            end if
        end do
    end function alpha_at

    integer function colour_at(g, u) result(c)
        !! Gradient g's colour at u (0 to 1), between its stops.
        type(gradient_t), intent(in) :: g
        real, intent(in) :: u
        integer :: j, ch
        real :: f
        c = g%colours(1)
        if (u <= g%at(1)) return
        c = g%colours(size(g%colours))
        do j = 2, size(g%at)
            if (u <= g%at(j)) then
                f = 0.0
                if (g%at(j) > g%at(j - 1)) f = (u - g%at(j - 1)) / (g%at(j) - g%at(j - 1))
                c = 0
                do ch = 2, 0, -1
                    c = ior(ishft(c, 8), nint((1 - f) * iand(ishft(g%colours(j - 1), -8 * ch), 255) + &
                        f * iand(ishft(g%colours(j), -8 * ch), 255)))
                end do
                return
            end if
        end do
    end function colour_at

    subroutine add_geometry(L, page, s, x, y, w, h)
        !! Shape s's outline paths as items, its frame at (x, y), w by h
        !! points: flipped, turned about the frame's centre, curves as short
        !! lines; each path filled in the shape's fill, darkened or
        !! lightened as the path asks, and stroked in its outline.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page
        type(shape_t), intent(in) :: s
        real, intent(in) :: x, y, w, h
        integer :: j, k, q, i, n, seg, b
        real, allocatable :: pts(:, :)
        integer, allocatable :: starts(:)
        logical, allocatable :: shut(:)
        real :: c, sn, p0(2), p1(2), p2(2), p3(2), t, lw
        integer :: fill, line
        c = cos(s%rotation * acos(-1.0) / 180.0)
        sn = sin(s%rotation * acos(-1.0) / 180.0)
        lw = real(s%line_w) / 12700.0
        do j = 1, size(s%paths)
            associate (g => s%paths(j))
                allocate (pts(2, 0), starts(0), shut(0))
                q = 0
                do k = 1, size(g%ops)
                    select case (g%ops(k))
                    case (PATH_MOVE)
                        q = q + 1
                        starts = [starts, size(pts, 2) + 1]
                        shut = [shut, .false.]
                        call put(g%pts(:, q))
                    case (PATH_LINE)
                        q = q + 1
                        if (size(starts) == 0) cycle
                        call put(g%pts(:, q))
                    case (PATH_CUBIC)
                        if (size(starts) == 0 .or. q == 0) then
                            q = q + 3
                            cycle
                        end if
                        p0 = g%pts(:, q)
                        p1 = g%pts(:, q + 1)
                        p2 = g%pts(:, q + 2)
                        p3 = g%pts(:, q + 3)
                        q = q + 3
                        ! about a segment per 2 points of the control polygon
                        n = max(4, min(64, ceiling((norm2(p1 - p0) + norm2(p2 - p1) + norm2(p3 - p2)) / &
                            12700.0 / 2.0)))
                        do seg = 1, n
                            t = real(seg) / n
                            call put((1 - t)**3 * p0 + 3 * (1 - t)**2 * t * p1 + 3 * (1 - t) * t**2 * p2 + t**3 * p3)
                        end do
                    case (PATH_CLOSE)
                        if (size(shut) > 0) shut(size(shut)) = .true.
                    end select
                end do
                fill = -1
                if (s%fill >= 0) fill = shade(s%fill, g%fill)
                line = -1
                if (g%stroke .and. s%line >= 0 .and. s%line_w > 0) line = s%line
                ! arrowheads at the outline's open ends
                if (line >= 0 .and. size(starts) > 0 .and. size(pts, 2) >= 2) then
                    if (j == 1 .and. len_trim(s%head) > 0 .and. .not. shut(1)) then
                        b = size(pts, 2)
                        if (size(starts) > 1) b = starts(2) - 1
                        if (b > 1) call arrowhead(pts(:, 1), pts(:, 2), s%head, s%head_w, s%head_len)
                    end if
                    if (j == size(s%paths) .and. len_trim(s%tail) > 0 .and. .not. shut(size(shut))) then
                        b = size(pts, 2)
                        if (b - starts(size(starts)) >= 1) &
                            call arrowhead(pts(:, b), pts(:, b - 1), s%tail, s%tail_w, s%tail_len)
                    end if
                end if
                ! a dashed outline: the fill as it is, the stroke in dashes
                if (len_trim(s%dash) > 0 .and. line >= 0 .and. size(pts, 2) >= 2) then
                    call dashed(pts, starts, shut)
                    line = -1
                end if
                ! a gradient in a single closed outline: its bands, then the stroke
                if (fill >= 0 .and. graded(s%gradient) .and. g%fill == PATH_FILL_NORM .and. size(starts) == 1 &
                    .and. size(pts, 2) >= 3) then
                    call add_gradient(L, page, pts, s%gradient, x, y, w, h, s%rotation)
                    fill = -1
                end if
                if (size(pts, 2) >= 2 .and. (fill >= 0 .or. line >= 0)) then
                    i = new_item(L)
                    L%items(i)%kind = ITEM_PATH
                    L%items(i)%page = page
                    L%items(i)%x = minval(pts(1, :))
                    L%items(i)%y = minval(pts(2, :))
                    L%items(i)%w = maxval(pts(1, :)) - L%items(i)%x
                    L%items(i)%h = maxval(pts(2, :)) - L%items(i)%y
                    L%items(i)%color = fill
                    L%items(i)%line = line
                    L%items(i)%line_w = lw
                    L%items(i)%opacity = s%fill_alpha / 100000.0
                    L%items(i)%text = ""
                    call move_alloc(pts, L%items(i)%pts)
                    call move_alloc(starts, L%items(i)%starts)
                    call move_alloc(shut, L%items(i)%shut)
                end if
                if (allocated(pts)) deallocate (pts, starts, shut)
            end associate
        end do
    contains
        subroutine dashed(pts, starts, shut)
            !! The outline through pts stroked in s%dash as an item of open
            !! subpaths, one a dash: DrawingML's patterns in line widths.
            real, intent(in) :: pts(:, :)
            integer, intent(in) :: starts(:)
            logical, intent(in) :: shut(:)
            real, allocatable :: pat(:), out(:, :)
            integer, allocatable :: begins(:)
            real :: w, pos, seg, t, a(2), b(2), d(2)
            integer :: j2, q, e, m, q2
            logical :: on
            w = max(lw, 0.75)
            select case (trim(s%dash))
            case ("dot"); pat = [1.0, 3.0]
            case ("lgDash"); pat = [8.0, 3.0]
            case ("dashDot"); pat = [4.0, 3.0, 1.0, 3.0]
            case ("lgDashDot"); pat = [8.0, 3.0, 1.0, 3.0]
            case ("lgDashDotDot"); pat = [8.0, 3.0, 1.0, 3.0, 1.0, 3.0]
            case ("sysDash"); pat = [3.0, 1.0]
            case ("sysDot"); pat = [1.0, 1.0]
            case ("sysDashDot"); pat = [3.0, 1.0, 1.0, 1.0]
            case ("sysDashDotDot"); pat = [3.0, 1.0, 1.0, 1.0, 1.0, 1.0]
            case default; pat = [4.0, 3.0]
            end select
            pat = pat * w
            allocate (out(2, 0), begins(0))
            do j2 = 1, size(starts)
                e = size(pts, 2)
                if (j2 < size(starts)) e = starts(j2 + 1) - 1
                m = 1
                pos = pat(1)
                on = .true.
                begins = [begins, size(out, 2) + 1]
                out = reshape([out, pts(:, starts(j2))], [2, size(out, 2) + 1])
                do q = starts(j2), e
                    if (q < e) then
                        q2 = q + 1
                    else if (shut(j2)) then
                        q2 = starts(j2)
                    else
                        exit
                    end if
                    a = pts(:, q)
                    b = pts(:, q2)
                    d = b - a
                    seg = norm2(d)
                    t = 0.0
                    do while (seg - t > pos)
                        t = t + pos
                        out = reshape([out, a + d * (t / seg)], [2, size(out, 2) + 1])
                        on = .not. on
                        m = mod(m, size(pat)) + 1
                        pos = pat(m)
                        if (on) begins = [begins, size(out, 2)]
                    end do
                    pos = pos - (seg - t)
                    if (on) out = reshape([out, b], [2, size(out, 2) + 1])
                end do
            end do
            ! the dashes: a subpath from each start to the point that ends it
            i = new_item(L)
            L%items(i)%kind = ITEM_PATH
            L%items(i)%page = page
            L%items(i)%x = minval(pts(1, :))
            L%items(i)%y = minval(pts(2, :))
            L%items(i)%w = maxval(pts(1, :)) - L%items(i)%x
            L%items(i)%h = maxval(pts(2, :)) - L%items(i)%y
            L%items(i)%color = -1
            L%items(i)%line = line
            L%items(i)%line_w = lw
            L%items(i)%text = ""
            call dash_runs(out, begins, L%items(i)%pts, L%items(i)%starts, L%items(i)%shut)
        end subroutine dashed

        subroutine arrowhead(tip, from, kind, w, length)
            !! An arrowhead filled in the outline's colour with its tip at
            !! `tip`, pointing away from `from`: its length and width 3
            !! line widths (6 pt at least), times 0.7 for sm and 1.5 for lg.
            real, intent(in) :: tip(2), from(2)
            character(*), intent(in) :: kind, w, length
            real :: u(2), n(2), hl, hw
            real, allocatable :: tri(:, :)
            integer :: q
            u = tip - from
            if (norm2(u) <= 0.0) return
            u = u / norm2(u)
            n = [-u(2), u(1)]
            hl = max(3.0 * lw, 6.0) * size_of(length)
            hw = max(3.0 * lw, 6.0) * size_of(w) * 0.7
            select case (kind)
            case ("oval", "diamond")
                tri = reshape([tip + u * hl / 2, tip + n * hw / 2, tip - u * hl / 2, tip - n * hw / 2], [2, 4])
            case ("arrow")
                ! an open arrow: two strokes, drawn as a thin chevron
                tri = reshape([tip, tip - u * hl + n * hw / 2, tip - u * hl * 0.85 + n * hw * 0.4, tip - u * lw, &
                    tip - u * hl * 0.85 - n * hw * 0.4, tip - u * hl - n * hw / 2], [2, 6])
            case ("stealth")
                tri = reshape([tip, tip - u * hl + n * hw / 2, tip - u * hl * 0.7, tip - u * hl - n * hw / 2], [2, 4])
            case default
                tri = reshape([tip, tip - u * hl + n * hw / 2, tip - u * hl - n * hw / 2], [2, 3])
            end select
            q = new_item(L)
            L%items(q)%kind = ITEM_PATH
            L%items(q)%page = page
            L%items(q)%x = minval(tri(1, :))
            L%items(q)%y = minval(tri(2, :))
            L%items(q)%w = maxval(tri(1, :)) - L%items(q)%x
            L%items(q)%h = maxval(tri(2, :)) - L%items(q)%y
            L%items(q)%color = line
            L%items(q)%line = -1
            L%items(q)%text = ""
            L%items(q)%pts = tri
            L%items(q)%starts = [1]
            L%items(q)%shut = [.true.]
        end subroutine arrowhead

        real function size_of(t)
            character(*), intent(in) :: t
            select case (t)
            case ("sm"); size_of = 0.7
            case ("lg"); size_of = 1.5
            case default; size_of = 1.0
            end select
        end function size_of

        subroutine put(e)
            !! A point of the frame in EMU, placed on the page.
            real, intent(in) :: e(2)
            real :: u, v
            u = e(1) / 12700.0
            v = e(2) / 12700.0
            if (s%flip_h) u = w - u
            if (s%flip_v) v = h - v
            u = u - w / 2
            v = v - h / 2
            pts = reshape([pts, x + w / 2 + c * u - sn * v, y + h / 2 + sn * u + c * v], [2, size(pts, 2) + 1])
        end subroutine put
    end subroutine add_geometry

    subroutine dash_runs(pts, begins, outp, starts, shut)
        !! Points with the indices where dashes begin as subpaths: each dash
        !! from its begin to the point before the next begin, the gaps left
        !! out (a gap's points are the dash's end and the next begin).
        real, intent(in) :: pts(:, :)
        integer, intent(in) :: begins(:)
        real, allocatable, intent(out) :: outp(:, :)
        integer, allocatable, intent(out) :: starts(:)
        logical, allocatable, intent(out) :: shut(:)
        integer :: j, a, b
        allocate (outp(2, 0), starts(0), shut(0))
        do j = 1, size(begins)
            a = begins(j)
            b = size(pts, 2)
            if (j < size(begins)) b = begins(j + 1) - 1
            ! a dash ends where the gap begins: drop a trailing gap point
            if (b - a < 1) cycle
            starts = [starts, size(outp, 2) + 1]
            shut = [shut, .false.]
            outp = reshape([outp, pts(:, a:b)], [2, size(outp, 2) + b - a + 1])
        end do
    end subroutine dash_runs

    integer function shade(rgb, mode) result(out)
        !! A path's fill from the shape's: DrawingML's darken and lighten
        !! shades (60 and 80 % of the colour, 40 and 20 % towards white).
        integer, intent(in) :: rgb, mode
        integer :: ch(3), k
        real :: f
        out = rgb
        ch = [iand(ishft(rgb, -16), 255), iand(ishft(rgb, -8), 255), iand(rgb, 255)]
        select case (mode)
        case (PATH_FILL_NONE)
            out = -1
            return
        case (PATH_FILL_DARKEN, PATH_FILL_DARKEN_LESS)
            f = merge(0.6, 0.8, mode == PATH_FILL_DARKEN)
            ch = nint(ch * f)
        case (PATH_FILL_LIGHTEN, PATH_FILL_LIGHTEN_LESS)
            f = merge(0.4, 0.2, mode == PATH_FILL_LIGHTEN)
            ch = [(nint(ch(k) + (255 - ch(k)) * f), k = 1, 3)]
        case default
            return
        end select
        out = ior(ior(ishft(ch(1), 16), ishft(ch(2), 8)), ch(3))
    end function shade

    subroutine picture_size(L, image, w, h)
        !! The size in points at which image `image` first stands, uncropped.
        type(layout_t), intent(in) :: L
        integer, intent(in) :: image
        real, intent(out) :: w, h
        integer :: i
        w = 0.0
        h = 0.0
        do i = 1, L%n_items
            if (L%items(i)%kind == ITEM_IMAGE .and. L%items(i)%image == image) then
                ! the whole picture, of which a cropped item shows a share
                w = L%items(i)%w / max(0.01, 1.0 - L%items(i)%crop(1) - L%items(i)%crop(3))
                h = L%items(i)%h / max(0.01, 1.0 - L%items(i)%crop(2) - L%items(i)%crop(4))
                return
            end if
        end do
    end subroutine picture_size

    subroutine to_front_of_page(L, i)
        !! Item i goes behind the other items of its page once the layout is
        !! done (put_behind), so that item numbers stay put while it runs.
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: i
        L%items(i)%behind = .true.
    end subroutine to_front_of_page

    subroutine put_behind(L)
        !! In every stretch of items of one page, those behind go first, each
        !! group in its order.
        type(layout_t), intent(inout) :: L
        type(item_t), allocatable :: run(:)
        integer :: a, b, k, n
        a = 1
        do while (a <= L%n_items)
            b = a
            do while (b < L%n_items)
                if (L%items(b + 1)%page /= L%items(a)%page) exit
                b = b + 1
            end do
            if (any(L%items(a:b)%behind) .and. .not. all(L%items(a:b)%behind)) then
                allocate (run(b - a + 1))
                n = 0
                do k = a, b
                    if (.not. L%items(k)%behind) cycle
                    n = n + 1
                    run(n) = L%items(k)
                end do
                do k = a, b
                    if (L%items(k)%behind) cycle
                    n = n + 1
                    run(n) = L%items(k)
                end do
                L%items(a:b) = run
                deallocate (run)
            end if
            a = b + 1
        end do
    end subroutine put_behind

    subroutine add_image(L, page, x, y, w, h, part, para, run)
        type(layout_t), intent(inout) :: L
        integer, intent(in) :: page, para, run
        real, intent(in) :: x, y, w, h
        character(*), intent(in) :: part
        character(len=1024), allocatable :: more(:)
        integer :: i, j, img
        img = 0
        do j = 1, L%n_images
            if (L%images(j) == part) img = j
        end do
        if (img == 0) then
            if (L%n_images == size(L%images)) then
                allocate (more(2 * L%n_images))
                more(1:L%n_images) = L%images(1:L%n_images)
                call move_alloc(more, L%images)
            end if
            L%n_images = L%n_images + 1
            L%images(L%n_images) = part
            img = L%n_images
        end if
        i = new_item(L)
        L%items(i)%kind = ITEM_IMAGE
        L%items(i)%page = page
        L%items(i)%x = x
        L%items(i)%y = y
        L%items(i)%w = w
        L%items(i)%h = h
        L%items(i)%image = img
        L%items(i)%para = para
        L%items(i)%run = run
        L%items(i)%text = ""
    end subroutine add_image

    pure real function tw(v)
        !! Twips to points, 0 for unset.
        integer, intent(in) :: v
        tw = 0.0
        if (v /= UNSET) tw = v / 20.0
    end function tw

    real function tab_stop(d, pp, x, seg, leader) result(nx)
        !! Where a tab at x goes: the next custom stop after x, with the text
        !! of width `seg` after the tab ending at a right or decimal stop and
        !! centred on a center stop; the left indent of a hanging indent; else
        !! the next default stop. Positions are from the text's left edge.
        use fortooxml, only: pprops_t, TAB_CENTER, TAB_RIGHT, TAB_DECIMAL, TAB_BAR, TAB_CLEAR
        class(document_t), intent(in) :: d
        type(pprops_t), intent(in) :: pp
        real, intent(in) :: x, seg
        integer, intent(out), optional :: leader
        real :: pos, step, hang
        integer :: j
        if (present(leader)) leader = 0
        hang = huge(1.0)
        if (tw(pp%ind_first) < 0.0 .and. tw(pp%ind_left) > x + 0.01) hang = tw(pp%ind_left)
        do j = 1, pp%n_tabs
            if (pp%tab_kind(j) == TAB_BAR .or. pp%tab_kind(j) == TAB_CLEAR) cycle
            pos = pp%tab_pos(j) / 20.0
            if (pos <= x + 0.01) cycle
            if (hang < pos) exit
            select case (pp%tab_kind(j))
            case (TAB_RIGHT, TAB_DECIMAL)
                nx = max(x, pos - seg)
            case (TAB_CENTER)
                nx = max(x, pos - 0.5 * seg)
            case default
                nx = pos
            end select
            if (present(leader)) leader = pp%tab_leader(j)
            return
        end do
        step = max(1.0, d%default_tab / 20.0)
        nx = (floor(x / step + 1.0e-4) + 1) * step
        if (hang < nx) nx = hang
    end function tab_stop

    real function segment(pieces, i, last) result(w)
        !! Width of the text after tab piece i up to the next tab or break.
        type(piece_t), intent(in) :: pieces(:)
        integer, intent(in) :: i, last
        integer :: j
        w = 0.0
        do j = i + 1, last
            select case (pieces(j)%kind)
            case (RUN_TAB, RUN_BREAK, RUN_PAGE_BREAK, RUN_COLUMN_BREAK)
                exit
            case default
                w = w + pieces(j)%w
                if (j < last) then
                    if (pieces(j + 1)%kind /= RUN_TAB) w = w + pieces(j)%space
                end if
            end select
        end do
    end function segment

    pure function upper(s) result(t)
        !! ASCII and Latin-1 letters (two-byte UTF-8 after C3) in capitals.
        character(*), intent(in) :: s
        character(len=len(s)) :: t
        integer :: k, c
        t = s
        do k = 1, len(s)
            c = iachar(s(k:k))
            if (c >= 97 .and. c <= 122) t(k:k) = achar(c - 32)
            if (k > 1) then
                if (iachar(s(k - 1:k - 1)) == 195 .and. c >= 160 .and. c <= 190 .and. c /= 183) &
                    t(k:k) = achar(c - 32)
            end if
        end do
    end function upper

end module office_layout
