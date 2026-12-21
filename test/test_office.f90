module fixed_measure_m
    !! Every character 0.5 em wide, ascent 0.8 em, line 1.2 em: layouts that
    !! can be checked by hand. "Times Roman" counts as not installed.
    use office_layout, only: measurer_t
    implicit none
    type, extends(measurer_t) :: fixed_t
    contains
        procedure :: advance => fixed_advance
        procedure :: metrics => fixed_metrics
        procedure :: has_family => fixed_has
    end type fixed_t
    ! "Narrowed" drawn by a stand-in scaled to 0.9 of its width
    type, extends(fixed_t) :: narrowed_t
    contains
        procedure :: advance => narrowed_advance
        procedure :: stretch => narrowed_stretch
    end type narrowed_t
contains
    real function fixed_advance(self, family, bold, italic, size, text, kern) result(w)
        class(fixed_t), intent(inout) :: self
        character(*), intent(in) :: family, text
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        logical, intent(in), optional :: kern
        w = 0.5 * size * len(text)
    end function fixed_advance
    logical function fixed_has(self, family)
        class(fixed_t), intent(inout) :: self
        character(*), intent(in) :: family
        fixed_has = family /= "Times Roman"
    end function fixed_has
    subroutine fixed_metrics(self, family, bold, italic, size, ascent, descent, height)
        class(fixed_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        real, intent(out) :: ascent, descent, height
        ascent = 0.8 * size
        descent = 0.2 * size
        height = 1.2 * size
        ! Symbol rises above the others, as on Windows
        if (family == "Symbol") ascent = 1.1 * size
    end subroutine fixed_metrics
    real function narrowed_advance(self, family, bold, italic, size, text, kern) result(w)
        class(narrowed_t), intent(inout) :: self
        character(*), intent(in) :: family, text
        logical, intent(in) :: bold, italic
        real, intent(in) :: size
        logical, intent(in), optional :: kern
        w = 0.5 * size * len(text) * self%stretch(family, bold)
    end function narrowed_advance
    real function narrowed_stretch(self, family, bold) result(s)
        class(narrowed_t), intent(inout) :: self
        character(*), intent(in) :: family
        logical, intent(in) :: bold
        s = 1.0
        if (family == "Narrowed" .and. .not. bold) s = 0.9
    end function narrowed_stretch
end module fixed_measure_m

program test_office
    !! The Word reader end to end:
    !! - with fixed-width text, lines break where they fill the text width,
    !!   justified lines end at the right margin, a hanging list label sits at
    !!   its indent, table cells start in their grid columns, a page break
    !!   starts a page, and every text item's anchor points at its text;
    !! - `fortoffice docx read` prints what helpy prints, where helpy is installed;
    !! - in a document of Liberation Serif, the page count equals LibreOffice's,
    !!   where both are installed;
    !! - the window shows the sample's first page offscreen (glyphs on white);
    !! - a C program reads the same text through the C interface, and an MCP
    !!   client the same outline through `fortoffice mcp`.
    use iso_fortran_env, only: int8
    use fortstd, only: status_t, str_to_bytes, write_file, read_file, utf8_valid
    use fortzip, only: zip_writer_t, zip_add, zip_finish
    use fortimg, only: image_t, png_encode
    use fortooxml, only: docx_t, docx_open, docx_open_file, docx_para_text, RUN_TEXT, RUN_IMAGE, CHANGE_INSERT, &
        CHANGE_DELETE, CHANGE_NONE
    use office_docx, only: docx_kind_headings, docx_kind_go_para, sheet_set_cell, docx_kind_styles
    use fortdoc, only: doc_para_text, doc_body_paras, ALIGN_CENTER, doc_diff
    use fortodf, only: odt_t, odt_open_file
    use office_docx, only: docx_kind_t, docx_kind_edit, docx_kind_caret, docx_kind_move, docx_kind_where, &
        docx_kind_spell, docx_kind_suggestions, docx_kind_caret_x
    use ooxml_sample, only: docx_sample
    use office_layout, only: layout_t, layout_document, layout_slides, layout_builds, layout_sheets, ITEM_TEXT, ITEM_RECT, &
        ITEM_IMAGE
    use office_cli, only: docx_command
    use office_prefs, only: prefs_use_dir
    use office_measure, only: ui_measurer_t
    use fixed_measure_m, only: fixed_t, narrowed_t
    implicit none
    integer :: failures = 0
    character(len=:), allocatable :: dir

    dir = scratch_dir()
    ! the tests' recent documents and recovery copies stay in their folder
    call prefs_use_dir(dir // "/prefs")
    call check_lines()
    call check_lists_tables_breaks()
    call check_spacing()
    call check_pagination()
    call check_columns_and_anchors()
    call check_word_defaults()
    call check_word_pages()
    call check_footnotes()
    call check_word_quirks()
    call check_east_asian()
    call check_grid_and_layers()
    call check_right_to_left()
    call check_chart()
    call check_chart_axis()
    call check_diagram()
    call check_leaders()
    call check_form_blanks()
    call check_empty_file()
    call check_top_figure()
    call check_math_spacing()
    call check_slides()
    call check_bevel()
    call check_anchor_space_after()
    call check_underlined_spaces()
    call check_slide_gradients()
    call check_slide_table_rows()
    call check_slide_typing()
    call check_typing_undo()
    call check_shape_drag()
    call check_slide_equation_lines()
    call check_stand_in_width()
    call check_media_player()
    call check_slide_justify()
    call check_turned_shapes()
    call check_shadows()
    call check_hidden_slide()
    call check_unwrapped()
    call check_long_word()
    call check_opacity()
    call check_picture_outline()
    call check_sheets()
    call check_selection()
    call check_editing()
    call check_odt_editing()
    call check_table_editing()
    call check_editor_commands()
    call check_spelling()
    call check_prefs()
    call check_markup()
    call check_table_pages()
    call check_keep_next_spacing()
    call check_enter_and_typing_format()
    call check_terminal_cells()
    call check_cli()
    call check_east_asian_lines()
    call check_outline()
    call check_clipboard()
    call check_pdf()
    call check_pages_against_libreoffice()
    call check_window()
    call check_render_dark()
    call check_render_blank()
    call check_legacy_files()
    call check_edits_keep_format()
    call check_condition_looks()
    call check_show_effects()
    call check_show_morph()
    call check_slide_ops()
    call check_show_clicks()
    call check_anim_formulas()
    call check_slide_tools()
    call check_sheet_tools()
    call check_book_calc_on_open()
    call check_sheet_grid()
    call check_impress()
    call check_control_tools()
    call check_graph()
    call check_render_ellipse()
    call check_picture_effects()
    call check_forty()
    call check_forty_model()
    call check_api()
    call check_c_interface()
    call check_mcp()
    if (failures > 0) then
        print '(i0, a)', failures, " office checks failed"
        error stop 1
    end if
    print '(a)', "fortoffice: all checks passed"

contains

    subroutine check(ok, what)
        logical, intent(in) :: ok
        character(*), intent(in) :: what
        if (ok) return
        failures = failures + 1
        print '(a)', "FAIL: " // what
    end subroutine check

    function docx(body, font, styles, sect, fonts, size) result(bytes)
        !! A minimal package around body XML, with default font `font` at 10 pt
        !! (`size` half points, "" for none), further `styles`, the final `sect`
        !! instead of a Letter page and `fonts` in a font table.
        character(*), intent(in) :: body, font
        character(*), intent(in), optional :: styles, sect, fonts, size
        integer(int8), allocatable :: bytes(:)
        type(zip_writer_t) :: z
        character(len=:), allocatable :: more, last, sz
        character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        more = ""
        if (present(styles)) more = styles
        last = '<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" ' // &
            'w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>'
        if (present(sect)) last = sect
        sz = '<w:sz w:val="20"/>'
        if (present(size)) then
            sz = ""
            if (len(size) > 0) sz = '<w:sz w:val="' // size // '"/>'
        end if
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Override PartName="/word/document.xml" ' // &
            'ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/>' // &
            '<Override PartName="/word/styles.xml" ' // &
            'ContentType="application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="r1" ' // &
            'Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" ' // &
            'Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="r1" ' // &
            'Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" ' // &
            'Target="styles.xml"/><Relationship Id="r2" Type="http://schemas.openxmlformats.org/' // &
            'officeDocument/2006/relationships/fontTable" Target="fontTable.xml"/></Relationships>'))
        if (present(fonts)) call zip_add(z, "word/fontTable.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:fonts ' // W // '>' // fonts // '</w:fonts>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // W // '>' // &
            '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="' // font // '" w:hAnsi="' // font // &
            '"/>' // sz // '</w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="0" ' // &
            'w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults>' // &
            more // '</w:styles>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // W // &
            '><w:body>' // body // last // '</w:body></w:document>'))
        call zip_finish(z, bytes)
    end function docx

    function para(text, ppr) result(s)
        character(*), intent(in) :: text
        character(*), intent(in), optional :: ppr
        character(len=:), allocatable :: s
        s = '<w:p>'
        if (present(ppr)) s = s // '<w:pPr>' // ppr // '</w:pPr>'
        s = s // '<w:r><w:t xml:space="preserve">' // text // '</w:t></w:r></w:p>'
    end function para

    subroutine layout(bytes, d, lay)
        integer(int8), intent(in) :: bytes(:)
        type(docx_t), intent(out) :: d
        type(layout_t), intent(out) :: lay
        type(status_t) :: st
        type(fixed_t) :: m
        call docx_open(bytes, d, st)
        call check(st%ok(), "test document opens")
        call layout_document(d, m, lay)
    end subroutine layout

    subroutine check_lines()
        !! Letter page, 1 inch margins: 468 pt of text, 5 pt per character at 10 pt.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer :: i, lines, bad
        real :: last_y, right
        character(len=:), allocatable :: words
        words = repeat("abcdefghi ", 30)   ! 30 words of 9 letters, 50 pt with the space
        call layout(docx(para(words) // para(words, '<w:jc w:val="both"/>'), "Liberation Serif"), d, lay)
        lines = 0
        last_y = -1.0
        bad = 0
        right = 0.0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind /= ITEM_TEXT .or. it%para /= 1) cycle
                if (it%y /= last_y) lines = lines + 1
                last_y = it%y
                right = max(right, it%x + it%w)
                associate (r => d%runs(it%run))
                    if (r%text(it%offset + 1:it%offset + len(it%text)) /= it%text) bad = bad + 1
                end associate
            end associate
        end do
        ! 468 pt hold 9 words (9 * 50 - 5 = 445), not 10 (495 - 5 = 490)
        call check(lines == 4, "30 words of 50 pt wrap into 4 lines of at most 9")
        call check(right <= 72.0 + 468.0 + 1.0e-3, "no line passes the right margin")
        call check(bad == 0, "every item's anchor points at its text")
        right = 0.0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind == ITEM_TEXT .and. it%para == 2 .and. abs(it%y - first_y(lay, 2)) < 1.0e-3) &
                    right = max(right, it%x + it%w)
            end associate
        end do
        call check(abs(right - (72.0 + 468.0)) < 0.01, "a justified line ends at the right margin")
    end subroutine check_lines

    real function first_y(lay, p) result(y)
        type(layout_t), intent(in) :: lay
        integer, intent(in) :: p
        integer :: i
        y = huge(1.0)
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%para == p) y = min(y, lay%items(i)%y)
        end do
    end function first_y

    subroutine check_spacing()
        !! 10 pt text of 5 pt characters, lines of 12 pt with ascent 8 pt.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer :: i
        real :: y1, y2
        logical :: split
        call layout(docx(para("First", '<w:spacing w:before="360" w:after="180"/>') // &
            para("Second", '<w:spacing w:before="360"/>') // &
            para(repeat("w", 88) // " ab-cd"), "Mono"), d, lay)
        y1 = first_y(lay, 1)
        y2 = first_y(lay, 2)
        call check(abs(y1 - (72.0 + 18.0 + 8.0)) < 1.0e-3, &
            "the first paragraph keeps its space before at the top of the first page")
        call check(abs(y2 - y1 - (12.0 + 18.0)) < 1.0e-3, &
            "between paragraphs the larger of space after and space before")
        split = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "ab-") split = .true.
        end do
        call check(split, "a line breaks after a hyphen")
    end subroutine check_spacing

    subroutine check_pagination()
        !! Lines of 12 pt on a page of 648 pt: 54 lines per page.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: fill, long
        integer :: i, k, on1, on2, head_page, body_page
        logical :: hung
        ! a closing parenthesis hangs past the margin under East Asian rules:
        ! 85 + 1 + 7 characters of 5 pt fill 465 pt; with the parenthesis 470 > 468
        call layout(docx('<w:p><w:r><w:rPr><w:rFonts w:eastAsiaTheme="minorEastAsia"/>' // &
            '<w:lang w:eastAsia="zh-CN"/></w:rPr><w:t>' // repeat("w", 85) // " abcdefg) next" // &
            '</w:t></w:r></w:p>', "Mono"), d, lay)
        hung = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%text == "abcdefg)") hung = abs(lay%items(i)%y - first_y(lay, 1)) < 1.0e-3
        end do
        call check(hung, "a closing parenthesis hangs under East Asian line breaking")
        call layout(docx(para(repeat("w", 85) // " abcdefg)" // " next"), "Mono"), d, lay)
        hung = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%text == "abcdefg)") hung = abs(lay%items(i)%y - first_y(lay, 1)) < 1.0e-3
        end do
        call check(.not. hung, "without East Asian rules the parenthesis wraps")
        ! 53 one-line paragraphs, then one of three lines: two lines stay
        ! together on the next page instead of leaving one there alone
        fill = ""
        do k = 1, 52
            fill = fill // para("x")
        end do
        long = repeat("w", 90) // " " // repeat("w", 90) // " end"
        call layout(docx(fill // para(long), "Mono"), d, lay)
        on1 = 0
        on2 = 0
        do i = 1, lay%n_items
            if (lay%items(i)%para == 53 .and. lay%items(i)%kind == ITEM_TEXT) then
                if (lay%items(i)%page == 1) on1 = on1 + 1
                if (lay%items(i)%page == 2) on2 = on2 + 1
            end if
        end do
        call check(on1 == 0 .and. on2 == 3, "widow control keeps a three-line paragraph together")
        ! a heading kept with the next paragraph moves to its page
        call layout(docx(fill // para("x") // para("Head", '<w:keepNext/>') // para(long), "Mono"), &
            d, lay)
        head_page = 0
        body_page = 0
        do i = 1, lay%n_items
            if (lay%items(i)%text == "Head") head_page = lay%items(i)%page
            if (lay%items(i)%text == "end") body_page = lay%items(i)%page
        end do
        call check(head_page == 2 .and. body_page == 2, "a heading kept with next moves to the next page")
    end subroutine check_pagination

    subroutine check_word_defaults()
        !! 10 pt text without w:sz; a break that ends a paragraph adds a line;
        !! a top border of 1 pt with 4 pt space lowers the text by 5 pt; a font
        !! that is not installed draws as the font table's alternative.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer :: i
        real :: y2, y3
        character(len=:), allocatable :: fam
        call layout(docx('<w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:t>a</w:t><w:br/></w:r></w:p>' // &
            '<w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:t>b</w:t></w:r></w:p>' // &
            '<w:p><w:pPr><w:spacing w:after="0"/><w:pBdr><w:top w:val="single" w:sz="8" ' // &
            'w:space="4"/></w:pBdr></w:pPr><w:r><w:rPr><w:rFonts w:ascii="Times Roman"/></w:rPr>' // &
            '<w:t>c</w:t></w:r></w:p>', "Mono", size="", fonts='<w:font w:name="Times Roman">' // &
            '<w:altName w:val="Times New Roman"/></w:font>'), d, lay)
        y2 = first_y(lay, 2)
        y3 = first_y(lay, 3)
        call check(abs(first_y(lay, 1) - (72.0 + 8.0)) < 1.0e-3, "10 pt text without a font size")
        call check(abs(y2 - first_y(lay, 1) - 24.0) < 1.0e-3, "a trailing break adds a line")
        call check(abs(y3 - y2 - 12.0 - 5.0) < 1.0e-3, "a top border with its space lowers the text")
        fam = ""
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "c") fam = trim(lay%items(i)%family)
        end do
        call check(fam == "Times New Roman", "a missing font draws as its alternative")
        ! small caps: "Ab" as "A" at 10 pt and "B" at 8 pt; spacing 2 pt after
        ! each character of "xy"; a yellow shading behind "sh"
        call layout(docx('<w:p><w:r><w:rPr><w:smallCaps/></w:rPr><w:t>Ab</w:t></w:r><w:r><w:rPr>' // &
            '<w:spacing w:val="40"/></w:rPr><w:t xml:space="preserve"> xy</w:t></w:r><w:r><w:rPr>' // &
            '<w:shd w:fill="FFFF00"/></w:rPr><w:t xml:space="preserve"> sh</w:t></w:r></w:p>', "Mono"), &
            d, lay)
        call check(item_size(lay, "A") == 10.0 .and. item_size(lay, "B") == 8.0, &
            "small caps: lowercase as smaller capitals")
        call check(abs(item_x(lay, "y") - item_x(lay, "x") - 7.0) < 1.0e-3, "letter spacing between characters")
        fam = ""
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'FFFF00')) fam = "shaded"
        end do
        call check(fam == "shaded", "run shading behind the text")
        ! a display fraction: a line of its own, centred on the text width,
        ! numerator above the bar, denominator below
        call layout(docx(para("before") // '<w:p><m:oMathPara xmlns:m="http://schemas.openxmlformats.' // &
            'org/officeDocument/2006/math"><m:oMath><m:f><m:num><m:r><m:t>a</m:t></m:r></m:num><m:den>' // &
            '<m:r><m:t>b</m:t></m:r></m:den></m:f></m:oMath></m:oMathPara></w:p>', "Mono"), d, lay)
        block
            real :: bar_x, bar_w, bar_y, ya, yb
            bar_w = -1.0
            ya = -1.0
            yb = -1.0
            do i = 1, lay%n_items
                if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%page == 1) then
                    bar_x = lay%items(i)%x
                    bar_w = lay%items(i)%w
                    bar_y = lay%items(i)%y
                end if
                if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%para == 2) then
                    if (ya < 0.0) then
                        ya = lay%items(i)%y
                    else
                        yb = lay%items(i)%y
                    end if
                end if
            end do
            call check(bar_w > 0.0, "a fraction bar")
            if (bar_w > 0.0) then
                call check(abs(bar_x + 0.5 * bar_w - 306.0) < 1.0, "a display equation is centred")
                call check(ya < bar_y .and. yb > bar_y, "numerator above the bar, denominator below")
            end if
        end block
    end subroutine check_word_defaults

    subroutine check_word_pages()
        !! A word split over two runs stays on one line; a chain of paragraphs
        !! kept with the next that is taller than a page breaks where the page
        !! ends; a page break that ends a paragraph adds no line; a header of
        !! three lines from 36 pt pushes the body below the 72 pt top margin,
        !! except on a title page without a first-page header; a right tab
        !! stop ends its text there.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: chain
        integer :: i, k, pages_before
        real :: x_end
        logical :: split
        ! 90 + 1 + 4 characters fit 475 pt; the word goes on over a run boundary
        call layout(docx('<w:p><w:r><w:t xml:space="preserve">' // repeat("w", 90) // ' ab</w:t></w:r>' // &
            '<w:r><w:t>cd</w:t></w:r></w:p>', "Mono"), d, lay)
        split = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%text == "ab") split = abs(lay%items(i)%y - first_y(lay, 1)) < 1.0e-3
        end do
        call check(.not. split, "a word split over two runs wraps whole")
        chain = ""
        do k = 1, 70
            chain = chain // para("k", '<w:keepNext/>')
        end do
        call layout(docx(chain, "Mono"), d, lay)
        call check(size(lay%pages) == 2, "a keep chain taller than a page breaks at the page end")
        call layout(docx('<w:p><w:r><w:t>a</w:t><w:br w:type="page"/></w:r></w:p>' // para("b"), "Mono"), &
            d, lay)
        call check(size(lay%pages) == 2 .and. abs(first_y(lay, 2) - (72.0 + 8.0)) < 1.0e-3, &
            "a trailing page break adds no line")
        ! space before at the top of a page (Word 2024, measured): none after a
        ! page break character, less the last paragraph's space after (here
        ! the package's 0) after a section break
        call layout(docx('<w:p><w:r><w:t>a</w:t><w:br w:type="page"/></w:r></w:p>' // &
            para("b", '<w:spacing w:before="480"/>'), "Mono"), d, lay)
        call check(abs(first_y(lay, 2) - (72.0 + 8.0)) < 1.0e-3, "no space before after a page break")
        call layout(docx(para("a", '<w:spacing w:after="160"/><w:sectPr/>') // &
            para("b", '<w:spacing w:before="480"/>'), "Mono"), d, lay)
        call check(abs(first_y(lay, 2) - (72.0 + 16.0 + 8.0)) < 1.0e-3, &
            "space before less the space after after a section break")
        call layout(header_doc(.false.), d, lay)
        call check(abs(first_y(lay, 1) - (36.0 + 3.0 * 12.0 + 8.0)) < 1.0e-3, &
            "a header taller than the top margin pushes the body down")
        call layout(header_doc(.true.), d, lay)
        call check(abs(first_y(lay, 1) - (72.0 + 8.0)) < 1.0e-3, &
            "a title page without a first-page header keeps the top margin")
        call layout(docx(para("x", '<w:tabs><w:tab w:val="right" w:pos="4000"/></w:tabs>') // &
            '<w:p><w:pPr><w:tabs><w:tab w:val="right" w:pos="4000"/></w:tabs></w:pPr><w:r><w:t>a</w:t>' // &
            '<w:tab/><w:t>endsat</w:t></w:r></w:p>', "Mono"), d, lay)
        x_end = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%text == "endsat") x_end = lay%items(i)%x + lay%items(i)%w
        end do
        call check(abs(x_end - (72.0 + 200.0)) < 1.0e-3, "text after a right tab ends at the stop")
        call layout(header_doc(.false., header='<w:p><w:fldSimple w:instr="PAGE"><w:r><w:t>9</w:t>' // &
            '</w:r></w:fldSimple><w:r><w:t xml:space="preserve"> of </w:t></w:r><w:r><w:fldChar ' // &
            'w:fldCharType="begin"/></w:r><w:r><w:instrText>NUMPAGES</w:instrText></w:r><w:r>' // &
            '<w:fldChar w:fldCharType="end"/></w:r></w:p>', more_sect='<w:pgNumType w:start="3" ' // &
            'w:fmt="lowerRoman"/>', body=para("one") // '<w:p><w:r><w:br w:type="page"/></w:r></w:p>' // &
            para("two")), d, lay)
        call check(header_text(lay, 1) == "iii of 2" .and. header_text(lay, 2) == "iv of 2", &
            "page fields show each page's number and the page count")
        ! a cell merged over two rows with three lines: the rows keep one line
        ! each, the second grows to hold the third line
        call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="2000"/><w:gridCol w:w="2000"/></w:tblGrid>' // &
            '<w:tr><w:tc><w:tcPr><w:vMerge w:val="restart"/></w:tcPr>' // para("m1") // para("m2") // &
            para("m3") // '</w:tc><w:tc>' // para("r1") // '</w:tc></w:tr><w:tr><w:tc><w:tcPr><w:vMerge/>' // &
            '</w:tcPr><w:p/></w:tc><w:tc>' // para("r2") // '</w:tc></w:tr></w:tbl>' // para("after"), &
            "Mono"), d, lay)
        call check(abs(item_y(lay, "r2") - item_y(lay, "r1") - 12.0) < 1.0e-3, &
            "a vertically merged cell's text does not stretch its first row")
        call check(abs(item_y(lay, "after") - item_y(lay, "m1") - 36.0) < 1.0e-3, &
            "the last merged row grows to hold the merged text")
        ! a centred cell merged over two rows of a line each: its line in
        ! the middle of both
        call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="2000"/><w:gridCol w:w="2000"/></w:tblGrid>' // &
            '<w:tr><w:tc><w:tcPr><w:vMerge w:val="restart"/><w:vAlign w:val="center"/></w:tcPr>' // para("mc") // &
            '</w:tc><w:tc>' // para("r1") // '</w:tc></w:tr><w:tr><w:tc><w:tcPr><w:vMerge/></w:tcPr><w:p/>' // &
            '</w:tc><w:tc>' // para("r2") // '</w:tc></w:tr></w:tbl>', "Mono"), d, lay)
        call check(abs(item_y(lay, "mc") - item_y(lay, "r1") - 6.0) < 1.0e-3, &
            "a centred merged cell's text in the middle of all its rows")
        call layout(docx(para("a") // '<w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr></w:p>' // para("b"), &
            "Mono"), d, lay)
        call check(abs(item_y(lay, "b") - item_y(lay, "a") - 12.0) < 1.0e-3, &
            "an empty paragraph with a hidden mark takes no room")
        pages_before = 0
    end subroutine check_word_pages

    function header_doc(title, header, more_sect, body, footer) result(bytes)
        !! A header part of three lines at 36 pt from the top, and a footer
        !! where `footer` gives one.
        logical, intent(in) :: title
        character(*), intent(in), optional :: header, more_sect, body, footer
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: hdr, main
        character(len=:), allocatable :: sect
        type(zip_writer_t) :: z
        character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: R = 'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RT = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        sect = '<w:sectPr ' // R // '><w:headerReference w:type="default" r:id="h1"/>'
        if (present(footer)) sect = sect // '<w:footerReference w:type="default" r:id="f1"/>'
        sect = sect // &
            '<w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" ' // &
            'w:left="1440" w:header="720"/>'
        if (title) sect = sect // '<w:titlePg/>'
        if (present(more_sect)) sect = sect // more_sect
        sect = sect // '</w:sectPr>'
        hdr = para("h") // para("h") // para("h")
        if (present(header)) hdr = header
        main = para("body")
        if (present(body)) main = body
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default ' // &
            'Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Override ' // &
            'PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.' // &
            'wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="r1" ' // &
            'Type="' // RT // 'officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="s1" Type="' // RT // 'styles" Target="styles.xml"/>' // &
            '<Relationship Id="h1" Type="' // RT // 'header" Target="header1.xml"/>' // &
            '<Relationship Id="f1" Type="' // RT // 'footer" Target="footer1.xml"/></Relationships>'))
        if (present(footer)) call zip_add(z, "word/footer1.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:ftr ' // W // '>' // footer // '</w:ftr>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // W // '>' // &
            '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Mono" w:hAnsi="Mono"/><w:sz ' // &
            'w:val="20"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="0" ' // &
            'w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults></w:styles>'))
        call zip_add(z, "word/header1.xml", str_to_bytes('<?xml version="1.0"?><w:hdr ' // W // '>' // &
            hdr // '</w:hdr>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // W // &
            '><w:body>' // main // sect // '</w:body></w:document>'))
        call zip_finish(z, bytes)
    end function header_doc

    subroutine check_markup()
        !! Final view: the deletion is gone. Markup view: it is struck through,
        !! the insertion underlined, both in their authors' colours, and a
        !! comment stands in a pane right of the page.
        type(docx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: fm
        type(status_t) :: st
        integer :: i
        logical :: gone_seen, struck, underlined
        call docx_open(docx('<w:p><w:r><w:t xml:space="preserve">keep </w:t></w:r><w:ins w:author="A">' // &
            '<w:r><w:t xml:space="preserve">added </w:t></w:r></w:ins><w:del w:author="B"><w:r>' // &
            '<w:delText>gone</w:delText></w:r></w:del></w:p>', "Mono"), d, st)
        call layout_document(d, fm, lay)
        gone_seen = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "gone") gone_seen = .true.
        end do
        call check(.not. gone_seen, "the final view leaves deletions out")
        call layout_document(d, fm, lay, show_markup=.true.)
        struck = .false.
        underlined = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (lay%items(i)%text == "gone") struck = lay%items(i)%strike .and. lay%items(i)%color /= 0
            if (lay%items(i)%text == "added") underlined = lay%items(i)%underline .and. lay%items(i)%color /= 0
        end do
        call check(struck, "markup shows a deletion struck through in colour")
        call check(underlined, "markup shows an insertion underlined in colour")
        ! a comment: in a pane right of the Letter page, level with its text
        call docx_open(parts_docx('<w:p><w:commentRangeStart w:id="0"/><w:r><w:t>noted</w:t></w:r>' // &
            '<w:commentRangeEnd w:id="0"/><w:r><w:commentReference w:id="0"/></w:r></w:p>', &
            comments='<w:comment w:id="0" w:author="Ann"><w:p><w:r><w:t>why</w:t></w:r></w:p></w:comment>'), d, st)
        call layout_document(d, fm, lay, show_markup=.true.)
        call check(abs(lay%pages(1)%w - (612.0 + 200.0)) < 1.0e-3 .and. item_x(lay, "why") > 612.0 .and. &
            item_x(lay, "Ann") > 612.0 .and. abs(item_y(lay, "why") - item_y(lay, "noted")) < 30.0, &
            "a comment in the margin beside its text")
        call layout_document(d, fm, lay)
        call check(abs(lay%pages(1)%w - 612.0) < 1.0e-3 .and. item_x(lay, "why") < 0.0, &
            "no comments in the final view")
    end subroutine check_markup

    subroutine check_odt_editing()
        !! An OpenDocument text edited through the same commands as a Word
        !! document: typing, bold, centring, undo, saved and read again.
        type(docx_kind_t) :: k
        type(odt_t) :: o
        type(docx_t) :: w
        type(status_t) :: st
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        character(*), parameter :: NS = 'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
            'xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0" ' // &
            'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" ' // &
            'xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0"'
        call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.text"), 0)
        call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NS // '><office:body>' // &
            '<office:text><text:p>one two</text:p><text:p>three</text:p></office:text></office:body>' // &
            '</office:document-content>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/edit.odt", bytes, st)
        call k%open(dir // "/edit.odt", st)
        call check(st%ok() .and. k%words == 3, "an OpenDocument text opens for editing")
        call docx_kind_caret(k, 1, 3)
        call docx_kind_edit(k, "type", ",")
        call check(doc_para_text(k%doc, 1) == "one, two", "typing into an OpenDocument text")
        call docx_kind_caret(k, 1, 0)
        call docx_kind_caret(k, 1, 3, extend=.true.)
        call k%run("format.bold", st)
        call check(k%doc%runs(k%doc%paras(1)%first_run)%rp%bold == 1 .and. doc_para_text(k%doc, 1) == "one, two", &
            "bold in an OpenDocument text")
        call k%run("format.align_center", st)
        call check(k%doc%paras(1)%pp%align == ALIGN_CENTER, "centred")
        call k%run("edit.undo", st)
        call check(k%doc%paras(1)%pp%align /= ALIGN_CENTER .and. k%doc%runs(k%doc%paras(1)%first_run)%rp%bold == 1, &
            "undo in an OpenDocument text")
        call k%save(dir // "/edited.odt", st)
        call odt_open_file(dir // "/edited.odt", o, st)
        call check(st%ok() .and. doc_para_text(o, 1) == "one, two" .and. &
            o%runs(o%paras(1)%first_run)%rp%bold == 1, "the saved OpenDocument text holds the edits")
        call k%save(dir // "/converted.docx", st)
        call docx_open_file(dir // "/converted.docx", w, st)
        call check(st%ok() .and. doc_diff(o, w) == "" .and. k%path == dir // "/converted.docx", &
            "Save as Word writes the text as a Word document")
        call docx_kind_caret(k, 2, 5)
        call docx_kind_edit(k, "type", "!")
        call k%save(k%path, st)
        call docx_open_file(dir // "/converted.docx", w, st)
        call check(st%ok() .and. doc_para_text(w, 2) == "three!", "editing goes on in the Word document")
    end subroutine check_odt_editing

    subroutine check_editing()
        !! Typing, Backspace, Enter and joining paragraphs at the caret, typing
        !! into an empty paragraph and over a selection, undo and redo, and
        !! the saved file read back.
        use forthost, only: command_t
        type(docx_kind_t) :: k
        type(docx_t) :: e
        type(status_t) :: st
        type(command_t), allocatable :: cmds(:)
        character(len=:), allocatable :: name1, text1
        real :: x0, x1, x2
        call write_file(dir // "/edit.docx", docx(para("ab cd") // para(""), "Liberation Serif"), st)
        call k%open(dir // "/edit.docx", st)
        call check(st%ok(), "a document opens for editing")
        if (.not. st%ok()) return
        call k%run("edit.select_all", st)
        cmds = k%commands()
        call check(cmds(14)%enabled .and. cmds(15)%enabled .and. cmds(16)%enabled .and. &
            cmds(29)%enabled, "select_all enables formatting and insert commands")
        ! Typing spaces at the end of a paragraph or in an empty paragraph moves the caret.
        call docx_kind_caret(k, 1, 5)
        x0 = docx_kind_caret_x(k)
        call docx_kind_edit(k, "type", " ")
        x1 = docx_kind_caret_x(k)
        call docx_kind_edit(k, "type", " ")
        x2 = docx_kind_caret_x(k)
        call check(x1 > x0 + 0.5 .and. x2 > x1 + 0.5, "trailing spaces move the caret right")
        call docx_kind_edit(k, "back", "")
        call docx_kind_edit(k, "back", "")
        call check(abs(docx_kind_caret_x(k) - x0) < 0.01, "backspace over trailing spaces restores caret")
        call docx_kind_caret(k, 2, 0)
        x0 = docx_kind_caret_x(k)
        call docx_kind_edit(k, "type", " ")
        x1 = docx_kind_caret_x(k)
        call docx_kind_edit(k, "type", " ")
        x2 = docx_kind_caret_x(k)
        call check(k%focus%item > 0 .and. x1 > x0 + 0.5 .and. x2 > x1 + 0.5, &
            "spaces in an empty paragraph keep and advance the caret")
        call docx_kind_edit(k, "back", "")
        call docx_kind_edit(k, "back", "")
        call docx_kind_caret(k, 1, 2)
        call docx_kind_edit(k, "type", "X")
        call check(doc_para_text(k%doc, 1) == "abX cd", "typing at the caret")
        call docx_kind_edit(k, "type", "Y")
        call check(doc_para_text(k%doc, 1) == "abXY cd", "the caret follows the typed text")
        call docx_kind_edit(k, "back", "")
        call docx_kind_edit(k, "back", "")
        call check(doc_para_text(k%doc, 1) == "ab cd", "Backspace deletes before the caret")
        call docx_kind_edit(k, "split", "")
        call check(k%doc%n_paras == 3 .and. doc_para_text(k%doc, 1) == "ab" .and. &
            doc_para_text(k%doc, 2) == " cd", "Enter splits the paragraph")
        call docx_kind_edit(k, "back", "")
        call check(k%doc%n_paras == 2 .and. doc_para_text(k%doc, 1) == "ab cd", &
            "Backspace at a paragraph's start joins it to the one before")
        call docx_kind_caret(k, 2, 0)
        call docx_kind_edit(k, "type", "Z")
        call check(doc_para_text(k%doc, 2) == "Z", "typing into an empty paragraph")
        call k%run("edit.undo", st)
        call check(doc_para_text(k%doc, 2) == "", "undo")
        call k%run("edit.redo", st)
        call check(doc_para_text(k%doc, 2) == "Z", "redo")
        call docx_kind_caret(k, 1, 0)
        call docx_kind_caret(k, 1, 2, extend=.true.)
        call docx_kind_edit(k, "type", "Q")
        call check(doc_para_text(k%doc, 1) == "Q cd", "typing replaces the selection")
        call docx_kind_edit(k, "forward", "")
        call check(doc_para_text(k%doc, 1) == "Qcd", "Delete removes the character after the caret")
        call docx_kind_caret(k, 1, 0)
        call docx_kind_caret(k, 1, 2, extend=.true.)
        call k%run("format.bold", st)
        call check(k%doc%runs(k%doc%paras(1)%first_run)%text == "Qc" .and. &
            k%doc%runs(k%doc%paras(1)%first_run)%rp%bold == 1 .and. &
            k%doc%runs(k%doc%paras(1)%first_run + 1)%rp%bold /= 1, "Bold on the selection")
        call k%run("format.bold", st)
        call check(k%doc%runs(k%doc%paras(1)%first_run)%rp%bold == 0, "Bold again switches it off")
        call k%run("edit.undo", st)
        call check(k%doc%runs(k%doc%paras(1)%first_run)%rp%bold == 1, "formatting is undone")
        call k%run("format.style.heading1", st)
        call k%doc%part_text(1, name1, text1)
        call check(index(text1, '<w:pStyle w:val="Heading1"/>') > 0, &
            "a heading style on the selected paragraph")
        call k%run("edit.undo", st)
        call k%run("edit.undo", st)
        call k%run("review.track", st)
        call docx_kind_caret(k, 1, 0)
        call docx_kind_edit(k, "type", "N")
        call check(doc_para_text(k%doc, 1) == "NQcd" .and. k%doc%runs(k%doc%paras(1)%first_run)%change == &
            CHANGE_INSERT .and. len_trim(k%doc%runs(k%doc%paras(1)%first_run)%author) > 0, &
            "typing while tracking is an insertion by the author")
        call docx_kind_edit(k, "forward", "")
        call check(any(k%doc%runs(1:k%doc%n_runs)%change == CHANGE_DELETE), &
            "Delete while tracking marks the text deleted")
        call k%run("review.reject_all", st)
        call check(doc_para_text(k%doc, 1) == "Qcd" .and. all(k%doc%runs(1:k%doc%n_runs)%change == CHANGE_NONE), &
            "rejecting all changes restores the text")
        call k%run("review.track", st)
        call k%save(dir // "/edited.docx", st)
        call docx_open_file(dir // "/edited.docx", e, st)
        call check(st%ok() .and. docx_para_text(e, 1) == "Qcd" .and. docx_para_text(e, 2) == "Z", &
            "the saved document holds the edits")
    end subroutine check_editing

    subroutine check_table_editing()
        !! Tab between cells and past the last one, rows inserted and deleted,
        !! and a picture inserted at the caret, scaled to the text width.
        type(docx_kind_t) :: k
        type(status_t) :: st
        type(image_t) :: img
        integer(int8), allocatable :: png(:)
        integer :: n, j
        logical :: found
        character(*), parameter :: CELL1 = '<w:tc><w:p><w:r><w:t>a</w:t></w:r></w:p></w:tc>', &
            CELL2 = '<w:tc><w:p><w:r><w:t>b</w:t></w:r></w:p></w:tc>'
        call write_file(dir // "/table.docx", docx('<w:tbl><w:tblGrid><w:gridCol w:w="2000"/><w:gridCol ' // &
            'w:w="2000"/></w:tblGrid><w:tr>' // CELL1 // CELL2 // '</w:tr></w:tbl>' // para("after"), &
            "Liberation Serif"), st)
        call k%open(dir // "/table.docx", st)
        if (.not. st%ok()) return
        call check(k%words == 3, "the words of the table's cells counted too")
        n = k%doc%n_paras
        call docx_kind_caret(k, 1, 0)
        call docx_kind_edit(k, "next_cell", "")
        call docx_kind_edit(k, "type", "X")
        call check(doc_para_text(k%doc, 2) == "X", "Tab selects the next cell's text, which typing replaces")
        call docx_kind_edit(k, "previous_cell", "")
        call docx_kind_edit(k, "type", "Y")
        call check(doc_para_text(k%doc, 1) == "Y", "Shift+Tab selects the cell before's text")
        call docx_kind_edit(k, "next_cell", "")
        call docx_kind_edit(k, "next_cell", "")
        call check(k%doc%n_paras == n + 2, "Tab in the last cell adds a row")
        call docx_kind_edit(k, "type", "Z")
        call check(doc_para_text(k%doc, 3) == "Z", "and goes to its first cell")
        call k%run("table.delete_row", st)
        call check(k%doc%n_paras == n, "the row deleted")
        call k%run("table.insert_row_above", st)
        call check(k%doc%n_paras == n + 2 .and. doc_para_text(k%doc, 1) == "", "a row inserted above")
        allocate (img%pixels(4, 2000, 10))
        img%width = 2000
        img%height = 10
        img%channels = 4
        img%pixels = -1_int8
        call png_encode(img, png)
        call write_file(dir // "/wide.png", png, st)
        call docx_kind_caret(k, n + 2, 0)
        call docx_kind_edit(k, "picture", dir // "/wide.png")
        found = .false.
        do j = 1, k%doc%n_runs
            if (k%doc%runs(j)%kind == RUN_IMAGE) found = k%doc%runs(j)%cx == (12240 - 2880) * 635
        end do
        if (.not. found .and. allocated(k%message)) print '(a)', "insert picture: " // k%message
        call check(found, "a picture wider than the text is scaled to the text width")
        ! the picture takes no place in the text: typing goes on where the
        ! caret was, and Backspace after it takes whole characters
        call docx_kind_edit(k, "type", "Q")
        call check(doc_para_text(k%doc, n + 2) == "Qafter", "typed after the picture: " // doc_para_text(k%doc, n + 2))
        call docx_kind_caret(k, n + 2, 6)
        call docx_kind_edit(k, "type", "ä")
        call docx_kind_edit(k, "back", "")
        call check(doc_para_text(k%doc, n + 2) == "Qafter", "Backspace takes the whole ä after a picture: " // &
            doc_para_text(k%doc, n + 2))
    end subroutine check_table_editing

    subroutine check_editor_commands()
        !! The caret by words, paragraphs and to the document's ends; a
        !! paragraph centred and indented; a word made larger and struck; a
        !! page break; cut; bullets, numbering and a table; find and replace;
        !! a new empty document.
        use office_blank, only: blank_docx
        use fortooxml, only: ALIGN_CENTER, RUN_PAGE_BREAK
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: pk, idx, n, j
        logical :: found
        call write_file(dir // "/commands.docx", docx(para("one two  three") // para("four five") // &
            para("six"), "Liberation Serif"), st)
        call k%open(dir // "/commands.docx", st)
        if (.not. st%ok()) return
        call docx_kind_caret(k, 1, 0)
        call docx_kind_move(k, "word")
        call docx_kind_where(k, pk, idx)
        call check(pk == 1 .and. idx == 4, "Ctrl+Right to the next word")
        call docx_kind_move(k, "word")
        call docx_kind_move(k, "word")
        call docx_kind_where(k, pk, idx)
        call check(pk == 1 .and. idx == 14, "Ctrl+Right to the paragraph's end")
        call docx_kind_move(k, "word_back")
        call docx_kind_where(k, pk, idx)
        call check(pk == 1 .and. idx == 9, "Ctrl+Left to the word's start")
        call docx_kind_move(k, "paragraph")
        call docx_kind_where(k, pk, idx)
        call check(pk == 2 .and. idx == 0, "Ctrl+Down to the next paragraph")
        call docx_kind_move(k, "end")
        call docx_kind_where(k, pk, idx)
        call check(pk == 3 .and. idx == 3, "Ctrl+End to the document's end")
        call docx_kind_move(k, "start")
        call docx_kind_where(k, pk, idx)
        call check(pk == 1 .and. idx == 0, "Ctrl+Home to the document's start")
        call k%run("format.align_center", st)
        call check(k%doc%paras(1)%pp%align == ALIGN_CENTER, "a paragraph centred")
        call k%run("format.indent", st)
        call k%run("format.indent", st)
        call k%run("format.outdent", st)
        call check(k%doc%paras(1)%pp%ind_left == 720, "indents increased twice and decreased once")
        call docx_kind_caret(k, 2, 0)
        call docx_kind_caret(k, 2, 4, extend=.true.)
        call k%run("format.grow", st)
        call check(k%doc%runs(k%doc%paras(2)%first_run)%rp%size == 22, "10 pt text grows to 11 pt")
        call k%run("format.font:Arial", st)
        call k%run("format.size:14", st)
        call k%run("format.color:FF0000", st)
        call k%run("format.highlight:FFFF00", st)
        associate (rp => k%doc%runs(k%doc%paras(2)%first_run)%rp)
            call check(trim(rp%font) == "Arial" .and. rp%size == 28 .and. rp%color == int(z'FF0000') .and. &
                rp%highlight == int(z'FFFF00'), "family, size, colour and highlight of the selection")
        end associate
        call k%run("edit.cut", st)
        call check(doc_para_text(k%doc, 2) == " five", "cut removes the selection")
        call docx_kind_caret(k, 3, 0)
        call k%run("insert.page_break", st)
        found = .false.
        do j = k%doc%paras(3)%first_run, k%doc%paras(3)%first_run + k%doc%paras(3)%n_runs - 1
            if (k%doc%runs(j)%kind == RUN_PAGE_BREAK) found = .true.
        end do
        call check(found, "a page break inserted")
        call docx_kind_caret(k, 1, 0)
        call k%run("format.bullets", st)
        call check(len(k%doc%paras(1)%label) > 0, "a paragraph bulleted")
        call k%run("format.bullets", st)
        call check(len(k%doc%paras(1)%label) == 0, "and out of the list again")
        call k%run("format.numbering", st)
        call check(k%doc%paras(1)%label == "1.", "a paragraph numbered")
        call k%replace("five", "5", .true., n)
        call check(n == 1 .and. doc_para_text(k%doc, 2) == " 5", "replace all")
        n = k%doc%n_tables
        call k%run("insert.table", st)
        call check(k%doc%n_tables == n + 1, "a table inserted")
        call docx_kind_edit(k, "type", "T")
        call check(k%doc%n_tables > 0, "a table there")
        if (k%doc%n_tables > 0) call check(doc_para_text(k%doc, table_first_para(k, k%doc%n_tables)) == "T", &
            "typing goes into the new table's first cell")
        ! the pages turned across and narrow margins, one undo step each
        call k%run("layout.landscape", st)
        call check(k%lay%pages(1)%w > k%lay%pages(1)%h, "the pages turned across: " // &
            itoa(nint(k%lay%pages(1)%w)) // " by " // itoa(nint(k%lay%pages(1)%h)))
        call k%run("layout.margins_narrow", st)
        call check(k%doc%sections(size(k%doc%sections))%left == 720, "narrow margins: half an inch")
        call k%run("edit.undo", st)
        call k%run("edit.undo", st)
        call check(k%lay%pages(1)%w < k%lay%pages(1)%h, "and back upright after undo")
        call write_file(dir // "/blank.docx", blank_docx(), st)
        call k%open(dir // "/blank.docx", st)
        call check(st%ok() .and. k%doc%n_paras == 1 .and. abs(k%lay%pages(1)%w - 595.3) < 0.1, &
            "a new document: one paragraph on an A4 page")
    end subroutine check_editor_commands

    integer function table_first_para(k, t) result(p)
        !! The paragraph of table t's first cell.
        use fortdoc, only: BLOCK_PARA
        type(docx_kind_t), intent(in) :: k
        integer, intent(in) :: t
        integer :: j
        p = 0
        associate (cell => k%doc%tables(t)%rows(1)%cells(1))
            do j = 1, size(cell%blocks)
                if (k%doc%blocks(cell%blocks(j))%kind /= BLOCK_PARA) cycle
                p = k%doc%blocks(cell%blocks(j))%index
                return
            end do
        end associate
    end function table_first_para

    subroutine check_spelling()
        !! Where English and German Hunspell dictionaries are installed: "Thsi"
        !! and "tset" are marked in English text, "Haustür" and "Häuser" are
        !! not in German text, "Hasu" is; a word split over two runs counts whole.
        type(docx_kind_t) :: k
        type(status_t) :: st
        logical :: en, de
        character(len=64) :: words(5)
        integer :: n
        inquire (file="/usr/share/hunspell/en_US.dic", exist=en)
        inquire (file="/usr/share/hunspell/de_AT.dic", exist=de)
        if (.not. (en .and. de)) return
        call write_file(dir // "/spell.docx", docx('<w:p><w:r><w:rPr><w:lang w:val="en-US"/></w:rPr><w:t>' // &
            'Thsi is a tset of spel</w:t></w:r><w:r><w:rPr><w:lang w:val="en-US"/></w:rPr><w:t>ling.' // &
            '</w:t></w:r></w:p><w:p><w:r><w:rPr><w:lang w:val="de-AT"/></w:rPr><w:t>Die Haustür der ' // &
            'Häuser, Hasu.</w:t></w:r></w:p>', "Mono"), st)
        call k%open(dir // "/spell.docx", st)
        if (.not. st%ok()) return
        call docx_kind_spell(k, 1)
        call check(marked(k, "Thsi") .and. marked(k, "tset") .and. .not. marked(k, "is") .and. &
            .not. marked(k, "spel") .and. .not. marked(k, "ling."), &
            "English misspellings marked, a word over two runs whole")
        call check(.not. marked(k, "Haustür") .and. .not. marked(k, "Häuser,") .and. marked(k, "Hasu."), &
            "German compounds and forms known, a misspelling marked")
        ! "Thsi" at the caret: "This" among the suggestions, and chosen
        call docx_kind_caret(k, 1, 1)
        call docx_kind_suggestions(k, words, n)
        call check(any(words(1:n) == "This"), "a suggestion for a misspelled word")
        call k%run("spell.replace:This", st)
        call check(index(doc_para_text(k%doc, 1), "This is ") == 1, "a suggestion replaces the word")
    end subroutine check_spelling

    logical function marked(k, text)
        type(docx_kind_t), intent(in) :: k
        character(*), intent(in) :: text
        integer :: i
        marked = .false.
        do i = 1, k%lay%n_items
            if (k%lay%items(i)%kind == ITEM_TEXT .and. k%lay%items(i)%text == text) marked = k%wrong(i)
        end do
    end function marked

    subroutine check_prefs()
        !! The documents opened last, newest first and each once, and a
        !! recovery copy written, found and removed.
        use office_prefs, only: recent_add, recent_list, recovery_path, recovery_exists, recovery_drop, &
            recovery_ready
        character(len=1024) :: paths(10)
        integer :: n, u, ios
        type(status_t) :: st
        call prefs_use_dir(dir // "/prefs-check")
        open (newunit=u, file=dir // "/prefs-check/recent", status="old", iostat=ios)
        if (ios == 0) close (u, status="delete")
        call recent_add("/a/one.docx")
        call recent_add("/b/two.docx")
        call recent_add("/a/one.docx")
        call recent_list(paths, n)
        call check(n == 2 .and. trim(paths(1)) == "/a/one.docx" .and. trim(paths(2)) == "/b/two.docx", &
            "recent documents newest first, each once")
        call check(recovery_ready(), "a folder for recovery copies")
        call write_file(recovery_path("/a/one.docx"), str_to_bytes("x"), st)
        call check(recovery_exists("/a/one.docx") .and. .not. recovery_exists("/b/two.docx"), &
            "a recovery copy found for its document")
        call recovery_drop("/a/one.docx")
        call check(.not. recovery_exists("/a/one.docx"), "a recovery copy removed")
        call prefs_use_dir(dir // "/prefs")
    end subroutine check_prefs

    subroutine check_pdf()
        !! The sample (heading, table, picture) exported as PDF: as many pages
        !! as laid out, and where the tools exist, qpdf finds no errors and
        !! pdftotext gives the text back.
        use office_pdf, only: export_pdf
        type(docx_t) :: d
        type(layout_t) :: lay
        type(ui_measurer_t) :: m
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: pdf, text
        character(len=16) :: count
        call docx_sample(bytes)
        call docx_open(bytes, d, st)
        call layout_document(d, m, lay)
        call export_pdf(d, lay, dir // "/sample.pdf", st)
        call check(st%ok(), "the sample exports as PDF")
        call read_file(dir // "/sample.pdf", bytes, st)
        pdf = transfer(bytes, repeat(" ", size(bytes)))
        write (count, '("/Count ", i0, " ")') size(lay%pages)
        call check(index(pdf, trim(count) // " ") > 0, "a PDF page for every laid-out page")
        call check(index(pdf, "/FontFile2") > 0 .and. index(pdf, "/ToUnicode") > 0 .and. &
            index(pdf, "/Subtype /Image") > 0, "embedded fonts with ToUnicode, and the picture")
        if (run("command -v qpdf > /dev/null")) &
            call check(run("qpdf --check " // dir // "/sample.pdf > /dev/null 2>&1"), "qpdf --check passes")
        if (run("command -v pdftotext > /dev/null")) then
            call check(run("pdftotext " // dir // "/sample.pdf " // dir // "/sample-pdf.txt"), "pdftotext reads it")
            call read_file(dir // "/sample-pdf.txt", bytes, st)
            text = transfer(bytes, repeat(" ", size(bytes)))
            call check(index(text, "Coil design review") > 0 .and. index(text, "Quantity") > 0, &
                "text and table text can be extracted")
        end if
    end subroutine check_pdf

    subroutine check_selection()
        !! 10 pt characters of 5 pt: a point on a line selects the nearest
        !! character boundary; the text between two places comes from the runs
        !! with line ends between paragraphs; boxes cover the selected text.
        use office_select, only: place_t, box_t, hit_place, word_range, paragraph_range, &
            selection_text, selection_boxes, find_next
        type(docx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: fm
        type(place_t) :: a, b, at
        type(box_t), allocatable :: boxes(:)
        integer :: n
        logical :: found
        call layout(docx(para("alpha beta") // para("gamma delta"), "Mono"), d, lay)
        ! "beta" starts at 72 + 30; its second character ends at 112
        a = hit_place(lay, fm, 1, 111.0, first_y(lay, 1) - 3.0)
        call check(a%item > 0, "a point on a line hits a place")
        if (a%item == 0) return
        call check(lay%items(a%item)%text == "beta" .and. a%byte == 2, "the nearest character boundary")
        b = hit_place(lay, fm, 1, 82.0, first_y(lay, 2) + 1.0)
        call check(lay%items(b%item)%text == "gamma" .and. b%byte == 2, "a place in the next paragraph")
        call check(selection_text(d, lay, a, b) == "ta" // achar(10) // "ga", &
            "selected text across a paragraph end")
        call check(selection_text(d, lay, b, a) == "ta" // achar(10) // "ga", "either direction")
        at = a
        call word_range(lay, at, a, b)
        call check(selection_text(d, lay, a, b) == "beta", "a word")
        at = b
        call paragraph_range(lay, at, a, b)
        call check(selection_text(d, lay, a, b) == "alpha beta", "a paragraph")
        call selection_boxes(lay, fm, a, b, 1, boxes, n)
        call check(n == 2 .and. abs(boxes(1)%x - 72.0) < 1.0e-3 .and. &
            abs(boxes(1)%x + boxes(1)%w - boxes(2)%x) < 1.0e-3 .and. &
            abs(boxes(2)%x + boxes(2)%w - (72.0 + 50.0)) < 1.0e-3, "boxes cover the selected words")
        call check(find_next(d, lay, place_t(1, 0), "ELT", a, b), "a match is found ignoring case")
        call check(selection_text(d, lay, a, b) == "elt", "the match is selected")
        at = b
        found = find_next(d, lay, at, "alpha", a, b)
        call check(found, "search wraps around to the start")
        call check(selection_text(d, lay, a, b) == "alpha", "the wrapped match is selected")
    end subroutine check_selection
    subroutine check_footnotes()
        !! A footnote of one 12 pt line sits above the bottom margin (720 pt on
        !! Letter) under a separator: its baseline at 720 - 12 + 8.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer(int8), allocatable :: bytes(:)
        type(zip_writer_t) :: z
        integer :: i
        real :: y_note
        logical :: rule
        character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: RT = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default ' // &
            'Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Override ' // &
            'PartName="/word/document.xml" ContentType="application/vnd.openxmlformats-officedocument.' // &
            'wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="r1" ' // &
            'Type="' // RT // 'officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="s1" Type="' // RT // 'styles" Target="styles.xml"/>' // &
            '<Relationship Id="f1" Type="' // RT // 'footnotes" Target="footnotes.xml"/></Relationships>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // W // '>' // &
            '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Mono" w:hAnsi="Mono"/><w:sz ' // &
            'w:val="20"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="0" ' // &
            'w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults></w:styles>'))
        call zip_add(z, "word/footnotes.xml", str_to_bytes('<?xml version="1.0"?><w:footnotes ' // W // &
            '><w:footnote w:id="2"><w:p><w:r><w:footnoteRef/></w:r><w:r><w:t xml:space="preserve"> ' // &
            'noted</w:t></w:r></w:p></w:footnote></w:footnotes>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // W // &
            '><w:body><w:p><w:r><w:t>text</w:t></w:r><w:r><w:footnoteReference w:id="2"/></w:r>' // &
            '</w:p><w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" ' // &
            'w:bottom="1440" w:left="1440"/></w:sectPr></w:body></w:document>'))
        call zip_finish(z, bytes)
        call layout(bytes, d, lay)
        y_note = -1.0
        rule = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "noted") y_note = lay%items(i)%y
            if (lay%items(i)%kind == ITEM_RECT .and. abs(lay%items(i)%w - 144.0) < 1.0e-3) rule = .true.
        end do
        call check(abs(y_note - (720.0 - 12.0 + 8.0)) < 1.0e-3, "a footnote above the bottom margin")
        call check(rule, "a separator line above the footnotes")
    end subroutine check_footnotes

    function parts_docx(body, footnotes, numbering, settings, comments) result(bytes)
        !! A package of 10 pt Mono text on a Letter page with `body`, the
        !! footnotes, numbering and settings parts given, and a picture under
        !! id "p1".
        character(*), intent(in) :: body
        character(*), intent(in), optional :: footnotes, numbering, settings, comments
        integer(int8), allocatable :: bytes(:), png(:)
        type(zip_writer_t) :: z
        type(image_t) :: img
        character(len=:), allocatable :: rels
        character(*), parameter :: W = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: RT = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: NS = 'xmlns:v="urn:schemas-microsoft-com:vml" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:w10="urn:schemas-microsoft-com:office:word"'
        img%width = 2
        img%height = 2
        img%channels = 3
        allocate (img%pixels(3, 2, 2))
        img%pixels = 0_int8
        call png_encode(img, png)
        rels = '<Relationship Id="s1" Type="' // RT // 'styles" Target="styles.xml"/>' // &
            '<Relationship Id="p1" Type="' // RT // 'image" Target="media/p1.png"/>'
        if (present(footnotes)) rels = rels // '<Relationship Id="f1" Type="' // RT // &
            'footnotes" Target="footnotes.xml"/>'
        if (present(numbering)) rels = rels // '<Relationship Id="n1" Type="' // RT // &
            'numbering" Target="numbering.xml"/>'
        if (present(settings)) rels = rels // '<Relationship Id="t1" Type="' // RT // &
            'settings" Target="settings.xml"/>'
        if (present(comments)) rels = rels // '<Relationship Id="c1" Type="' // RT // &
            'comments" Target="comments.xml"/>'
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default ' // &
            'Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' // &
            '<Default Extension="xml" ContentType="application/xml"/><Default Extension="png" ' // &
            'ContentType="image/png"/><Override PartName="/word/document.xml" ContentType="application/' // &
            'vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?><Relationships ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/relationships"><Relationship Id="r1" ' // &
            'Type="' // RT // 'officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/_rels/document.xml.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            rels // '</Relationships>'))
        call zip_add(z, "word/styles.xml", str_to_bytes('<?xml version="1.0"?><w:styles ' // W // '>' // &
            '<w:docDefaults><w:rPrDefault><w:rPr><w:rFonts w:ascii="Mono" w:hAnsi="Mono"/><w:sz ' // &
            'w:val="20"/></w:rPr></w:rPrDefault><w:pPrDefault><w:pPr><w:spacing w:after="0" ' // &
            'w:line="240" w:lineRule="auto"/></w:pPr></w:pPrDefault></w:docDefaults></w:styles>'))
        if (present(footnotes)) call zip_add(z, "word/footnotes.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:footnotes ' // W // '>' // footnotes // '</w:footnotes>'))
        if (present(numbering)) call zip_add(z, "word/numbering.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:numbering ' // W // '>' // numbering // '</w:numbering>'))
        if (present(settings)) call zip_add(z, "word/settings.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:settings ' // W // '>' // settings // '</w:settings>'))
        if (present(comments)) call zip_add(z, "word/comments.xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<w:comments ' // W // '>' // comments // '</w:comments>'))
        call zip_add(z, "word/media/p1.png", png)
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // W // &
            ' ' // NS // '><w:body>' // body // '<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar ' // &
            'w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr></w:body></w:document>'))
        call zip_finish(z, bytes)
    end function parts_docx

    subroutine check_east_asian()
        !! Chinese text of 10 pt Mono characters 15 pt wide (three bytes of
        !! 5 pt), 31 to the 468 pt line: lines break between any two
        !! characters but not before a full stop, which goes to the next line
        !! with the character before it; the characters are in the East Asian
        !! font (SimSun for a document without one), "ab" in the run's.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: han, stop_mark
        integer :: i, first_line, second_line
        real :: y0
        han = achar(228) // achar(184) // achar(173)          ! U+4E2D
        stop_mark = achar(227) // achar(128) // achar(130)    ! U+3002
        call layout(docx(para("ab" // repeat(han, 40)), "Mono"), d, lay)
        y0 = item_y(lay, "ab")
        first_line = 0
        second_line = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. lay%items(i)%text /= han) cycle
            if (abs(lay%items(i)%y - y0) < 1.0e-3) then
                first_line = first_line + 1
            else
                second_line = second_line + 1
            end if
        end do
        call check(first_line == 30 .and. second_line == 10, "Chinese lines break between characters")
        call check(trim(lay%items(item_index(lay, han))%family) == "SimSun" .and. &
            trim(lay%items(item_index(lay, "ab"))%family) == "Mono", "Chinese characters in the East Asian font")
        call layout(docx(para("ab" // repeat(han, 30) // stop_mark // repeat(han, 5)), "Mono"), d, lay)
        first_line = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. lay%items(i)%text /= han) cycle
            if (abs(lay%items(i)%y - item_y(lay, "ab")) < 1.0e-3) first_line = first_line + 1
        end do
        call check(first_line == 29 .and. item_y(lay, han // stop_mark) > item_y(lay, "ab") + 1.0, &
            "a full stop does not begin a line: it takes the character before along")
    end subroutine check_east_asian

    subroutine check_grid_and_layers()
        !! On a document grid of 18 pt, lines of 12 pt Mono text take one grid
        !! line each. Shading behind the footer's text, drawn before the
        !! page's other items, leaves the header's border where it is.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: bdr
        integer :: i, lines
        call layout(docx(para("a") // para("b"), "Mono", sect='<w:sectPr><w:pgSz w:w="12240" ' // &
            'w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/>' // &
            '<w:docGrid w:type="lines" w:linePitch="360"/></w:sectPr>'), d, lay)
        call check(abs(item_y(lay, "b") - item_y(lay, "a") - 18.0) < 1.0e-3, "lines snap to the document grid")
        ! a column break that ends a paragraph leaves the paragraph's mark on a
        ! line of the next column, as Word sets it: x one line (12 pt) below
        ! the column's top
        call layout(docx('<w:p><w:r><w:t>a</w:t><w:br w:type="column"/></w:r></w:p>' // para("x"), "Mono", &
            sect='<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" ' // &
            'w:bottom="1440" w:left="1440"/><w:cols w:num="2" w:space="720"/></w:sectPr>'), d, lay)
        call check(item_x(lay, "x") > 300.0 .and. abs(item_y(lay, "x") - item_y(lay, "a") - 12.0) < 1.0e-3, &
            "a column break's paragraph mark on a line of the next column")
        bdr = '<w:pBdr><w:bottom w:val="single" w:sz="8" w:space="0"/></w:pBdr>'
        call layout(header_doc(.false., header='<w:p><w:pPr>' // bdr // '</w:pPr></w:p>', &
            footer='<w:p><w:r><w:rPr><w:shd w:fill="FFFF00"/></w:rPr><w:t>f</w:t></w:r></w:p>'), d, lay)
        lines = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%h < 2.0 .and. lay%items(i)%w > 100.0 &
                .and. lay%items(i)%y < 72.0) lines = lines + 1
        end do
        call check(lines == 1 .and. item_y(lay, "f") > 700.0, &
            "the header's border stays at the top beside a footer with shading behind its text")
    end subroutine check_grid_and_layers

    subroutine check_right_to_left()
        !! A right-to-left paragraph "salam abc": the Arabic word, joined
        !! (initial sin, lam-alef, isolated mim) and reversed, ends at the
        !! right margin; "abc" stands left of it.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: salam, shaped
        integer :: k
        salam = u8(int(z'0633')) // u8(int(z'0644')) // u8(int(z'0627')) // u8(int(z'0645'))
        shaped = u8(int(z'FEE1')) // u8(int(z'FEFC')) // u8(int(z'FEB3'))
        call layout(docx('<w:p><w:pPr><w:bidi/></w:pPr><w:r><w:t xml:space="preserve">' // salam // &
            ' abc</w:t></w:r></w:p>', "Mono"), d, lay)
        k = item_index(lay, shaped)
        call check(lay%items(k)%text == shaped .and. abs(lay%items(k)%x + lay%items(k)%w - 540.0) < 1.0e-3 &
            .and. item_x(lay, "abc") < lay%items(k)%x, "Arabic shaped, right to left, at the right margin")
    end subroutine check_right_to_left

    subroutine check_underlined_spaces()
        !! Two underlined words: the space between them underlined too.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, BLOCK_PARA, doc_add_shape, doc_add_para, doc_add_run, &
            doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, p, r, i, gaps
        real :: x_ab, w_ab, x_cd
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=914400_8, y=914400_8, cx=4572000_8, cy=914400_8, insets=0_8))
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0, line=240, line_rule=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "ab cd", rprops_t(size=20, underline=1, color=0))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1))
        d%slides(1)%shapes = [sh]
        allocate (d%sections(0), d%body(0))
        call layout_slides(d, m, lay)
        x_ab = -1.0
        x_cd = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (index(lay%items(i)%text, "ab") == 1) then
                x_ab = lay%items(i)%x
                w_ab = lay%items(i)%w
            end if
            if (lay%items(i)%text == "cd") x_cd = lay%items(i)%x
        end do
        gaps = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_RECT) cycle
            if (abs(lay%items(i)%x - (x_ab + w_ab)) < 0.5 .and. abs(lay%items(i)%x + lay%items(i)%w - x_cd) < 0.5) &
                gaps = gaps + 1
        end do
        call check(gaps == 1, "the space between underlined words underlined")
    end subroutine check_underlined_spaces

    subroutine check_anchor_space_after()
        !! A paragraph centred in a box sits where it sits without its space
        !! after: PowerPoint leaves the last paragraph's space after out.
        real :: y0, y1
        y0 = centred_text_y(0)
        y1 = centred_text_y(240)
        call check(abs(y0 - y1) < 0.01, "a centred line ignores its space after")
    end subroutine check_anchor_space_after

    real function centred_text_y(after) result(y)
        !! The baseline of a line centred in a box, its paragraph's space
        !! after `after` twips.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, ANCHOR_MIDDLE, BLOCK_PARA, doc_add_shape, doc_add_para, &
            doc_add_run, doc_add_block, pprops_t, rprops_t
        integer, intent(in) :: after
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, p, r, i
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=914400_8, y=914400_8, cx=1828800_8, cy=1828800_8, &
            fill=int(z'FF0000'), anchor=ANCHOR_MIDDLE, insets=0_8))
        p = doc_add_para(d, pprops_t(space_before=0, space_after=after, line=240, line_rule=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "mid", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1))
        d%slides(1)%shapes = [sh]
        allocate (d%sections(0), d%body(0))
        call layout_slides(d, m, lay)
        y = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT) y = lay%items(i)%y
        end do
    end function centred_text_y

    subroutine check_bevel()
        !! A red box with a bevel 6 points wide: its rim lightened on the
        !! top and left, darkened on the bottom and right.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, doc_add_shape
        use office_layout, only: ITEM_PATH
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, i, light, dark
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=914400_8, y=914400_8, cx=1828800_8, cy=914400_8, &
            fill=int(z'FF0000'), bevel="circle", bevel_w=76200_8))
        allocate (d%slides(1))
        d%slides(1)%shapes = [sh]
        allocate (d%sections(0), d%body(0))
        call layout_slides(d, m, lay)
        light = 0
        dark = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_PATH .or. lay%items(i)%opacity >= 1.0) cycle
            ! the top band, within 6 points of the box's top edge
            if (lay%items(i)%color == int(z'FFFFFF') .and. lay%items(i)%y >= 71.5 .and. &
                lay%items(i)%y + lay%items(i)%h <= 78.5 .and. lay%items(i)%w > 100.0) light = light + 1
            ! the bottom band, within 6 points of its bottom edge
            if (lay%items(i)%color == 0 .and. lay%items(i)%y + lay%items(i)%h <= 144.5 .and. &
                lay%items(i)%y >= 137.5 .and. lay%items(i)%w > 100.0) dark = dark + 1
        end do
        call check(light == 3 .and. dark == 3, "a bevel's rim lit above and shaded below, in three steps")
    end subroutine check_bevel

    subroutine check_slides()
        !! A slide of 720 by 540 pt with a red box of 144 by 72 pt at (72, 36)
        !! whose text is anchored in the middle: one page of the slide's size,
        !! the box's fill, and the text's line centred in the box.
        use fortooxml, only: pptx_t, pptx_open
        use office_measure, only: ui_measurer_t
        use fortdoc, only: shape_t, SHAPE_RECT, SHAPE_CHART, SHAPE_PICTURE, ANCHOR_MIDDLE, BLOCK_PARA, slide_t, doc_add_shape, doc_add_para, &
            doc_add_run, doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        type(shape_t) :: s
        type(ui_measurer_t) :: pm
        type(layout_t) :: built
        integer :: sh, p, r, i
        real :: y_text, red_y, red_h, asc, desc, lh
        d%slide_w = 9144000
        d%slide_h = 6858000
        s = shape_t(kind=SHAPE_RECT, x=914400_8, y=457200_8, cx=1828800_8, cy=914400_8, fill=int(z'FF0000'), &
            anchor=ANCHOR_MIDDLE, insets=0_8)
        sh = doc_add_shape(d, s)
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0, line=240, line_rule=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "mid", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1))
        d%slides(1)%shapes = [sh]
        allocate (d%sections(0), d%body(0))
        call layout_slides(d, m, lay)
        call check(size(lay%pages) == 1 .and. abs(lay%pages(1)%w - 720.0) < 1.0e-3 .and. &
            abs(lay%pages(1)%h - 540.0) < 1.0e-3, "a slide is a page of its size")
        red_y = -1.0
        y_text = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'FF0000')) then
                red_y = lay%items(i)%y
                red_h = lay%items(i)%h
            end if
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "mid") y_text = lay%items(i)%y
        end do
        call check(abs(red_y - 36.0) < 1.0e-3 .and. abs(red_h - 72.0) < 1.0e-3, "a shape's fill at its frame")
        ! a 10 pt line 12 pt high centred in 72 pt: top at 30, the baseline
        ! 9 below, PowerPoint's least (0.9 of the size) above this
        ! measurer's ascent of 8
        call check(abs(y_text - (36.0 + 30.0 + 9.0)) < 1.0e-2, "text anchored in the middle of its shape")
        ! a chart: its part drawn as a picture in its frame
        sh = doc_add_shape(d, shape_t(kind=SHAPE_CHART, x=0_8, y=12700_8 * 300, cx=12700_8 * 200, &
            cy=12700_8 * 100, image="ppt/charts/chart1.xml"))
        d%slides(1)%shapes = [d%slides(1)%shapes, sh]
        call layout_slides(d, m, lay)
        red_y = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_IMAGE .and. abs(lay%items(i)%y - 300.0) < 1.0e-3 .and. &
                abs(lay%items(i)%w - 200.0) < 1.0e-3) red_y = 1.0
        end do
        call check(red_y > 0, "a slide's chart in its frame")
        ! a 10 pt line at 90 % at the top of a shape: PowerPoint moves the
        ! baseline up with the line's foot (8 - 1.2 pt) but not above 0.9 of
        ! the spaced size (8.1 pt)
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=0_8, y=12700_8 * 400, cx=12700_8 * 200, &
            cy=12700_8 * 100, insets=0_8))
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0, line=216, line_rule=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "ninety", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        d%slides(1)%shapes = [d%slides(1)%shapes, sh]
        call layout_slides(d, m, lay)
        y_text = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "ninety") y_text = lay%items(i)%y
        end do
        call check(abs(y_text - 408.1) < 1.0e-2, "proportional spacing scales a slide line's ascent")
        ! the desktop measures slide lines as PowerPoint sets them
        pm%powerpoint = .true.
        call pm%metrics("Arial", .false., .false., 10.0, asc, desc, lh)
        call check(abs(lh - 12.0) < 1.0e-4 .and. abs(asc + desc - lh) < 1.0e-4 .and. desc >= 2.295 - 1.0e-4 .and. &
            desc < 3.0, "PowerPoint's lines: 1.2 times the size, the baseline the font's descent above the foot")
        ! builds: the red box leaves on the second click, the 90 % paragraph
        ! appears on the first; a page per step, each with what it shows
        d%shapes(d%slides(1)%shapes(1))%leave = 2
        d%paras(p)%appear = 1
        d%slides(1)%steps = 2
        call layout_slides(d, m, lay)
        built = layout_builds(lay)
        call check(size(built%pages) == 3, "a slide of two clicks as three pages")
        if (size(built%pages) /= 3) return
        call check(count_on(built, 1, "ninety") == 0 .and. count_on(built, 2, "ninety") == 1 .and. &
            count_on(built, 3, "ninety") == 1, "a paragraph shown from its click on")
        call check(count_on(built, 1, "mid") == 1 .and. count_on(built, 2, "mid") == 1 .and. &
            count_on(built, 3, "mid") == 0, "a shape removed on its click")
        ! a picture turned a quarter, cropped and washed out: its image in
        ! the turned box, with the effects in its key
        sh = doc_add_shape(d, shape_t(kind=SHAPE_PICTURE, x=0_8, y=0_8, cx=12700_8 * 200, cy=12700_8 * 100, &
            image="ppt/media/a.png", rotation=90.0, crop=[0.25, 0.0, 0.0, 0.0], bright=70000, contrast=-70000))
        d%slides(1)%shapes = [sh]
        d%slides(1)%steps = 0
        call layout_slides(d, m, lay)
        red_y = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_IMAGE) cycle
            if (abs(lay%items(i)%x - 50.0) < 1.0e-3 .and. abs(lay%items(i)%y + 50.0) < 1.0e-3 .and. &
                abs(lay%items(i)%w - 100.0) < 1.0e-3 .and. abs(lay%items(i)%h - 200.0) < 1.0e-3 .and. &
                index(lay%images(lay%items(i)%image), "ppt/media/a.png#c=") == 1 .and. &
                index(lay%images(lay%items(i)%image), ";r=1;l=70000,-70000;") > 0) red_y = 1.0
        end do
        call check(red_y > 0, "a quarter-turned picture in its turned box with its effects")
        ! a rectangle filled with a picture: the picture over its frame
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=12700_8 * 10, y=12700_8 * 20, cx=12700_8 * 30, &
            cy=12700_8 * 40, image="ppt/media/icon.png"))
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        red_y = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_IMAGE .and. abs(lay%items(i)%x - 10.0) < 1.0e-3 .and. &
                abs(lay%items(i)%h - 40.0) < 1.0e-3 .and. lay%images(lay%items(i)%image) == "ppt/media/icon.png") &
                red_y = 1.0
        end do
        call check(red_y > 0, "a shape's picture fill over its frame")
    end subroutine check_slides

    subroutine check_slide_table_rows()
        !! A slide table of three rows of 72 pt with 1 pt lines between
        !! them: as in PowerPoint, each row starts 72 pt below the one above,
        !! the lines taking no room of their own.
        use fortooxml, only: pptx_t, pptx_open
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: LN = '<a:lnT w="12700"><a:solidFill><a:srgbClr val="000000"/></a:solidFill>' // &
            '</a:lnT><a:lnB w="12700"><a:solidFill><a:srgbClr val="000000"/></a:solidFill></a:lnB>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: i
        real :: third
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="2" name="Table"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="0" y="0"/><a:ext cx="1828800" cy="2743200"/></p:xfrm>' // &
            '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/table"><a:tbl>' // &
            '<a:tblPr/><a:tblGrid><a:gridCol w="1828800"/></a:tblGrid>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>a</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>b</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="00FF00"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>c</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="0000FF"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '</a:tbl></a:graphicData></a:graphic></p:graphicFrame></p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        call check(st%ok(), "a slide with a table opens")
        if (.not. st%ok()) return
        call layout_slides(d, m, lay)
        third = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'0000FF')) third = lay%items(i)%y
        end do
        call check(abs(third - 144.0) < 0.01, "a slide table's rows at their heights, the lines between taking no room")
    end subroutine check_slide_table_rows

    subroutine check_slide_equation_lines()
        !! A fraction over a line of 20 pt exactly: PowerPoint 2024 keeps an
        !! equation line's height at 120 % spacing, shrinks a display
        !! equation's at 90 % and keeps an inline one's, so the text below
        !! stands where it does at 100 % but for the shrunk display line.
        real :: base, wide, narrow, inline, inline_narrow
        base = text_below_equation(100000, .true.)
        wide = text_below_equation(120000, .true.)
        narrow = text_below_equation(90000, .true.)
        inline = text_below_equation(100000, .false.)
        inline_narrow = text_below_equation(90000, .false.)
        call check(base > 0.0, "text below a slide equation")
        call check(abs(wide - base) < 1.0e-3, "120 % leaves a slide equation's line as high as it is")
        call check(narrow < base - 1.0, "90 % shrinks a display equation's line")
        call check(abs(inline_narrow - inline) < 1.0e-3, "90 % leaves an inline equation's line as high as it is")
    end subroutine check_slide_equation_lines

    real function text_below_equation(spacing, display) result(y)
        !! The baseline of a 20 pt exact line after a paragraph of `spacing`
        !! (thousandths of a percent) holding a display or inline fraction.
        use fortooxml, only: pptx_t, pptx_open
        integer, intent(in) :: spacing
        logical, intent(in) :: display
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:a14="http://schemas.microsoft.com/office/drawing/2010/main" ' // &
            'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: FRAC = '<m:oMath><m:f><m:num><m:r><m:t>a</m:t></m:r></m:num><m:den><m:r>' // &
            '<m:t>b</m:t></m:r></m:den></m:f></m:oMath>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(pptx_t) :: d
        type(status_t) :: st
        type(layout_t) :: lay
        type(fixed_t) :: m
        character(len=:), allocatable :: eq
        character(len=12) :: pct
        integer :: i
        write (pct, '(i0)') spacing
        if (display) then
            eq = '<a14:m><m:oMathPara>' // FRAC // '</m:oMathPara></a14:m>'
        else
            eq = '<a:r><a:rPr sz="1000"/><a:t>x</a:t></a:r><a14:m>' // FRAC // '</a14:m>'
        end if
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="T"/><p:cNvSpPr txBox="1"/><p:nvPr/></p:nvSpPr><p:spPr>' // &
            '<a:xfrm><a:off x="0" y="0"/><a:ext cx="5486400" cy="2743200"/></a:xfrm><a:prstGeom prst="rect">' // &
            '<a:avLst/></a:prstGeom></p:spPr><p:txBody><a:bodyPr lIns="0" tIns="0" rIns="0" bIns="0"/>' // &
            '<a:p><a:pPr><a:lnSpc><a:spcPct val="' // trim(pct) // '"/></a:lnSpc></a:pPr>' // eq // &
            '<a:endParaRPr sz="1000"/></a:p><a:p><a:pPr><a:lnSpc><a:spcPts val="2000"/></a:lnSpc></a:pPr>' // &
            '<a:r><a:rPr sz="1000"/><a:t>after</a:t></a:r></a:p></p:txBody></p:sp></p:spTree></p:cSld>' // &
            '</p:sld>'))
        call zip_finish(z, bytes)
        call pptx_open(bytes, d, st)
        y = -1.0
        if (.not. st%ok()) return
        call layout_slides(d, m, lay)
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "after") y = lay%items(i)%y
        end do
    end function text_below_equation

    subroutine check_stand_in_width()
        !! Text in a family drawn by a stand-in scaled to 0.9 of its width:
        !! the item as wide as measured and its glyphs drawn at that scale.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, BLOCK_PARA, doc_add_shape, doc_add_para, doc_add_run, &
            doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(narrowed_t) :: m
        type(rprops_t) :: rp
        integer :: sh, p, r, i, found
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=0_8, y=0_8, cx=914400_8 * 4, cy=914400_8, insets=0_8))
        rp = rprops_t(size=20)
        rp%font = "Narrowed"
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0), rp)
        r = doc_add_run(d, RUN_TEXT, "abcd", rp)
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        found = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. lay%items(i)%text /= "abcd") cycle
            found = found + 1
            call check(abs(lay%items(i)%w - 0.9 * 0.5 * 10.0 * 4) < 1.0e-4, "a stand-in's text as wide as measured")
            call check(abs(lay%items(i)%scale - 0.9) < 1.0e-6, "a stand-in's glyphs drawn at its width's scale")
        end do
        call check(found == 1, "the stand-in's text laid out")
    end subroutine check_stand_in_width

    integer function count_tables(k) result(n)
        !! Shapes holding a table, on all of k's slides.
        use fortdoc, only: BLOCK_TABLE
        type(docx_kind_t), intent(in) :: k
        integer :: s, j
        n = 0
        do s = 1, size(k%doc%slides)
            do j = 1, size(k%doc%slides(s)%shapes)
                associate (sh => k%doc%shapes(k%doc%slides(s)%shapes(j)))
                    if (.not. allocated(sh%blocks)) cycle
                    if (size(sh%blocks) == 0) cycle
                    if (k%doc%blocks(sh%blocks(1))%kind == BLOCK_TABLE) n = n + 1
                end associate
            end do
        end do
    end function count_tables

    subroutine check_slide_typing()
        !! The table deck of check_slide_table_rows in the window: a click's
        !! caret in a cell, a letter typed there, the slide drawn again, and
        !! the typing undone (the first keystroke on a slide crashed).
        use fortui, only: ui_init, ui_shutdown
        use fortui_backend_headless, only: headless_backend_t
        use office_tools, only: tool_run
        character(len=:), allocatable :: out
        logical :: is_error, edited
        type(docx_kind_t) :: k
        integer :: stat, para, j
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: LN = '<a:lnT w="12700"><a:solidFill><a:srgbClr val="000000"/></a:solidFill>' // &
            '</a:lnT><a:lnB w="12700"><a:solidFill><a:srgbClr val="000000"/></a:solidFill></a:lnB>'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:graphicFrame><p:nvGraphicFramePr><p:cNvPr id="2" name="Table"/><p:cNvGraphicFramePr/><p:nvPr/>' // &
            '</p:nvGraphicFramePr><p:xfrm><a:off x="0" y="0"/><a:ext cx="1828800" cy="2743200"/></p:xfrm>' // &
            '<a:graphic><a:graphicData uri="http://schemas.openxmlformats.org/drawingml/2006/table"><a:tbl>' // &
            '<a:tblPr/><a:tblGrid><a:gridCol w="1828800"/></a:tblGrid>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>a</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>b</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="00FF00"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '<a:tr h="914400"><a:tc><a:txBody><a:bodyPr/><a:p><a:r><a:t>c</a:t></a:r></a:p></a:txBody><a:tcPr>' // &
            LN // '<a:solidFill><a:srgbClr val="0000FF"/></a:solidFill></a:tcPr></a:tc></a:tr>' // &
            '</a:tbl></a:graphicData></a:graphic></p:graphicFrame></p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/typing.pptx", bytes, st)
        call ui_init(headless_backend_t(), 800, 600, "typing", stat=stat)
        call k%open(dir // "/typing.pptx", st)
        call check(st%ok(), "a deck with a table opens in the window")
        if (.not. st%ok()) return
        call view_frames(k)
        para = 0
        do j = 1, k%doc%n_paras
            if (doc_para_text(k%doc, j) == "b") para = j
        end do
        call check(para > 0, "the cell's paragraph")
        if (para == 0) return
        call tool_run(k, "office_read", '{}', "", out, is_error, edited)
        call check(index(out, "p" // itoa(para) // " [row 2, cell 1]: b") > 0, &
            "the tools read a slide table cell by cell: " // out)
        call docx_kind_caret(k, para, 1)
        call docx_kind_edit(k, "type", "X")
        call view_frames(k)
        call check(doc_para_text(k%doc, para) == "bX", "a letter typed in a slide's table cell")
        call k%run("edit.undo", st)
        call view_frames(k)
        call check(doc_para_text(k%doc, para) == "b", "and undone")
        call ui_shutdown()
    end subroutine check_slide_typing

    subroutine view_frames(k)
        !! Two frames of k's page view, drawn headless.
        use fortui, only: ui_frame_begin, ui_present
        type(docx_kind_t), intent(inout) :: k
        integer :: f
        do f = 1, 2
            call ui_frame_begin()
            call k%view("pages")
            call ui_present()
        end do
    end subroutine view_frames

    subroutine check_typing_undo()
        !! Characters typed one after another are one undo step, a word with
        !! its space; a click elsewhere starts the next.
        type(docx_kind_t) :: k
        type(status_t) :: st
        call write_file(dir // "/typing.docx", docx(para("x"), "Liberation Serif"), st)
        call k%open(dir // "/typing.docx", st)
        if (.not. st%ok()) return
        call docx_kind_caret(k, 1, 1)
        call docx_kind_edit(k, "type", "a")
        call docx_kind_edit(k, "type", "b")
        call docx_kind_edit(k, "type", " ")
        call docx_kind_edit(k, "type", "c")
        call docx_kind_edit(k, "type", "d")
        call check(doc_para_text(k%doc, 1) == "xab cd", "typed: " // doc_para_text(k%doc, 1))
        call k%run("edit.undo", st)
        call check(doc_para_text(k%doc, 1) == "xab ", "undo takes back the last word typed")
        call k%run("edit.undo", st)
        call check(doc_para_text(k%doc, 1) == "x", "and the word before with its space")
        call docx_kind_caret(k, 1, 1)
        call docx_kind_edit(k, "type", "e")
        call docx_kind_caret(k, 1, 0)
        call docx_kind_edit(k, "type", "f")
        call k%run("edit.undo", st)
        call check(doc_para_text(k%doc, 1) == "xe", "typing elsewhere is a step of its own")
    end subroutine check_typing_undo

    subroutine check_shape_drag()
        !! A rectangle without text on a slide, in the window: chosen by a
        !! press on it, dragged 30 pt to the right, and deleted with Delete.
        use iso_fortran_env, only: int64
        use fortui, only: ui_init, ui_shutdown, KEY_DELETE
        use fortui_backend_headless, only: headless_backend_t
        use fortui_testing, only: ui_inject_pointer, ui_inject_key, ui_node_rect
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        type(docx_kind_t) :: k
        integer :: stat, n0
        real :: cx, cy, cw, ch, wx, wy
        integer(int64) :: x0
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="1270000" y="1270000"/><a:ext cx="1270000" cy="1270000"/></a:xfrm><a:prstGeom prst="rect">' // &
            '<a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/box.pptx", bytes, st)
        call ui_init(headless_backend_t(), 800, 700, "shape drag", stat=stat)
        call k%open(dir // "/box.pptx", st)
        call check(st%ok(), "a deck with a box opens in the window")
        if (.not. st%ok()) return
        call view_frames(k)
        call check(ui_node_rect("pages", cx, cy, cw, ch), "the page view")
        n0 = size(k%doc%slides(1)%shapes)
        x0 = k%doc%shapes(k%doc%slides(1)%shapes(1))%x
        ! the box's middle, 150 pt from the slide's corner, and 30 pt right of it
        call to_window(k, cx, cy, 150.0, 150.0, wx, wy)
        call ui_inject_pointer(wx, wy, .true.)
        call view_frames(k)
        call to_window(k, cx, cy, 180.0, 150.0, wx, wy)
        call ui_inject_pointer(wx, wy, .true.)
        call view_frames(k)
        call ui_inject_pointer(wx, wy, .false.)
        call view_frames(k)
        call check(abs(k%doc%shapes(k%doc%slides(1)%shapes(1))%x - (x0 + 30 * 12700)) < 12700, &
            "a box dragged 30 pt to the right")
        call ui_inject_key(KEY_DELETE)
        call view_frames(k)
        call check(size(k%doc%slides(1)%shapes) == n0 - 1, "and deleted with Delete")
        call ui_shutdown()
    end subroutine check_shape_drag

    subroutine to_window(k, cx, cy, px, py, x, y)
        !! Point (px, py) of k's first page in window pixels, the page view's
        !! canvas at (cx, cy).
        type(docx_kind_t), intent(in) :: k
        real, intent(in) :: cx, cy, px, py
        real, intent(out) :: x, y
        x = cx + k%pv%view%pan_x + px * k%pv%view%zoom
        y = cy + k%pv%view%pan_y + (k%pv%top(1) + py) * k%pv%view%zoom
    end subroutine to_window

    subroutine check_shadows()
        !! A white box casting a half-transparent black shadow 4 pt to the
        !! right, and its text casting a red one 2 pt down: each shadow drawn
        !! before what casts it, moved by its offset.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, shadow_t, SHAPE_RECT, BLOCK_PARA, doc_add_shape, doc_add_para, doc_add_run, &
            doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        type(rprops_t) :: rp
        integer :: sh, p, r, i, box_shadow, box, text_shadow, text, glow
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=914400_8, y=914400_8, cx=914400_8, cy=914400_8, &
            fill=int(z'FFFFFF'), insets=0_8, shadow=shadow_t(color=0, alpha=50000, dist=4.0, dir=0.0), &
            glow=int(z'00FF00'), glow_radius=3.0))
        rp = rprops_t(size=20)
        rp%shadow = int(z'FF0000')
        rp%shadow_dy = 200
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0), rp)
        r = doc_add_run(d, RUN_TEXT, "lit", rp)
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        box_shadow = 0
        box = 0
        glow = 0
        text_shadow = 0
        text = 0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind == ITEM_RECT .and. it%color == 0 .and. abs(it%x - 76.0) < 0.01) box_shadow = i
                if (it%kind == ITEM_RECT .and. it%color == int(z'00FF00') .and. it%x < 72.0 .and. &
                    it%x + it%w > 144.0 .and. glow == 0) glow = i
                if (it%kind == ITEM_RECT .and. it%color == int(z'FFFFFF') .and. abs(it%x - 72.0) < 0.01) box = i
                if (it%kind == ITEM_TEXT .and. it%text == "lit" .and. it%color == int(z'FF0000')) text_shadow = i
                if (it%kind == ITEM_TEXT .and. it%text == "lit" .and. it%color == 0) text = i
            end associate
        end do
        call check(box_shadow > 0 .and. box > box_shadow, "a box's shadow 4 pt to its right, drawn before it")
        call check(glow > 0 .and. box > glow, "a green glow round the box, behind it")
        if (box_shadow > 0) call check(abs(lay%items(box_shadow)%opacity - 0.5) < 1.0e-3, "the shadow's opacity")
        call check(text_shadow > 0 .and. text > text_shadow, "a text's shadow drawn before it")
        if (text_shadow > 0 .and. text > 0) call check(abs(lay%items(text_shadow)%y - lay%items(text)%y - 2.0) &
            < 1.0e-3 .and. lay%items(text_shadow)%run == 0, "2 pt below it and no run of its own")
        ! the same text turned a quarter clockwise reads down the box's right side
        d%shapes(sh)%text_turn = 90
        d%shapes(sh)%shadow = shadow_t()
        d%runs(r)%rp%shadow = -1
        call layout_slides(d, m, lay)
        text = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "lit") text = i
        end do
        call check(text > 0, "turned text laid out")
        if (text > 0) call check(lay%items(text)%turn == 90 .and. lay%items(text)%x > 108.0 .and. &
            lay%items(text)%x <= 144.0 .and. lay%items(text)%y < 90.0, "turned text along the box's right edge, from its top")
    end subroutine check_shadows

    subroutine check_turned_shapes()
        !! A box turned 30 degrees turns its text with it about its centre,
        !! and a picture turned 10 degrees is drawn turned as a whole.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, SHAPE_PICTURE, BLOCK_PARA, doc_add_shape, doc_add_para, &
            doc_add_run, doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, pic, p, r, i, text, image
        d%slide_w = 9144000
        d%slide_h = 6858000
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=914400_8, y=914400_8, cx=1828800_8, cy=914400_8, &
            insets=0_8, rotation=30.0))
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "tilt", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        pic = doc_add_shape(d, shape_t(kind=SHAPE_PICTURE, x=0_8, y=0_8, cx=914400_8, cy=914400_8, &
            image="ppt/media/a.png", rotation=10.0))
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [sh, pic]
        call layout_slides(d, m, lay)
        text = 0
        image = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "tilt") text = i
            if (lay%items(i)%kind == ITEM_IMAGE) image = i
        end do
        call check(text > 0 .and. image > 0, "a turned box's text and a turned picture laid out")
        if (text == 0 .or. image == 0) return
        call check(lay%items(text)%turn == 30 .and. lay%items(text)%x > 72.0, "the text turned with its box")
        call check(lay%items(image)%turn == 10, "the picture turned by its angle")
    end subroutine check_turned_shapes

    subroutine check_slide_justify()
        !! A justified paragraph 3 pt too wide for its slide box breaks, as in
        !! PowerPoint, instead of squeezing its spaces as Word does.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, BLOCK_PARA, ALIGN_BOTH, doc_add_shape, doc_add_para, doc_add_run, &
            doc_add_block, pprops_t, rprops_t
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, p, r, i
        real :: y0
        logical :: broken
        d%slide_w = 9144000
        d%slide_h = 6858000
        d%compat = 15
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=0_8, y=0_8, cx=92_8 * 12700, cy=914400_8, insets=0_8))
        p = doc_add_para(d, pprops_t(align=ALIGN_BOTH, space_before=0, space_after=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "aaaa bbbb cccc dddd", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        y0 = -1.0
        broken = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (y0 < 0.0) y0 = lay%items(i)%y
            if (abs(lay%items(i)%y - y0) > 1.0) broken = .true.
        end do
        call check(broken, "a slide's justified line keeps its spaces and breaks")
    end subroutine check_slide_justify

    subroutine check_media_player()
        !! A video of 1 s made by FFmpeg, where it is installed, played by the
        !! slide show's player: within a few seconds it shows a picture of
        !! its item's size, and it stops after its end.
        use office_media, only: player_t, media_start, media_tick, media_stop, media_available
        use fortui, only: ui_time
        type(player_t) :: p
        character(len=:), allocatable :: data
        integer(int8), allocatable :: bytes(:)
        type(status_t) :: st
        integer :: ios, k
        logical :: changed, shown
        double precision :: t0
        if (.not. media_available()) return
        call execute_command_line("ffmpeg -v error -y -f lavfi -i testsrc=size=64x48:rate=10:duration=1 " // &
            "-c:v libx264 -pix_fmt yuv420p " // dir // "/clip.mp4", exitstat=ios)
        if (ios /= 0) return
        call read_file(dir // "/clip.mp4", bytes, st)
        if (.not. st%ok()) return
        data = transfer(bytes, repeat(" ", size(bytes)))
        t0 = ui_time()
        call media_start(p, 1, "ppt/media/clip.mp4", data, .true., 32, 24, t0)
        call check(p%on, "a video starts")
        shown = .false.
        do k = 1, 400
            call media_tick(p, ui_time(), changed)
            if (p%frame > 0) shown = .true.
            if (shown) exit
            call execute_command_line("sleep 0.01")
        end do
        call check(shown .and. all(shape(p%shown(:, :, 1)) == [32, 24]), "its first picture at its item's size")
        call media_tick(p, t0 + 3.0d0, changed)
        call check(.not. p%on, "it stops after its end")
        call media_stop(p)
    end subroutine check_media_player

    subroutine check_slide_gradients()
        !! A 720 by 540 pt slide whose background runs from red at the top to
        !! blue at the bottom, a box with a white centre fading to black, and
        !! a slide with a picture background.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, gradient_t, SHAPE_RECT, doc_add_shape
        use office_layout, only: ITEM_PATH
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: i, top, foot, inner
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(2), d%sections(0), d%body(0))
        d%slides(1)%background_gradient = gradient_t(colours=[int(z'FF0000'), int(z'0000FF')], at=[0.0, 1.0], &
            angle=90.0)
        d%slides(1)%shapes = [doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=12700_8 * 300, y=12700_8 * 200, &
            cx=12700_8 * 100, cy=12700_8 * 100, fill=int(z'808080'), gradient=gradient_t(colours=[int(z'FFFFFF'), &
            0], at=[0.0, 1.0], radial=.true.)))]
        d%slides(2)%background_image = "ppt/media/sky.png"
        allocate (d%slides(2)%shapes(0))
        call layout_slides(d, m, lay)
        top = 0
        foot = 0
        inner = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_PATH .and. lay%items(i)%page == 1) then
                if (lay%items(i)%y < 1.0e-3 .and. lay%items(i)%w > 719.0) top = lay%items(i)%color
                if (lay%items(i)%y + lay%items(i)%h > 539.0 .and. lay%items(i)%w > 719.0) foot = lay%items(i)%color
                ! the last ring, around the box's centre
                if (lay%items(i)%x > 300.0 .and. lay%items(i)%x < 350.0) inner = lay%items(i)%color
            end if
        end do
        call check(iand(ishft(top, -16), 255) > 240 .and. iand(foot, 255) > 240, &
            "a linear gradient background from its first stop at the top to its last at the foot")
        call check(iand(inner, 255) > 240, "a radial gradient's first stop at the centre")
        i = lay%n_items
        call check(lay%items(i)%kind == ITEM_IMAGE .and. lay%items(i)%page == 2 .and. abs(lay%items(i)%w - 720.0) &
            < 1.0e-3 .and. index(lay%images(lay%items(i)%image), "ppt/media/sky.png") == 1, &
            "a picture background over the whole slide")
    end subroutine check_slide_gradients

    subroutine check_hidden_slide()
        !! Two slides, the second hidden: both pages in the editor, only the
        !! first in the slide show and in the PDF.
        use fortooxml, only: pptx_t
        use office_pdf, only: export_pdf
        use fortdoc, only: shape_t, SHAPE_RECT, doc_add_shape
        type(pptx_t) :: d
        type(layout_t) :: lay, show
        type(fixed_t) :: m
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: pdf
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(2), d%sections(0), d%body(0))
        d%slides(1)%shapes = [doc_add_shape(d, shape_t(kind=SHAPE_RECT, cx=914400_8, cy=914400_8, &
            fill=int(z'FF0000')))]
        d%slides(2)%shapes = [doc_add_shape(d, shape_t(kind=SHAPE_RECT, cx=914400_8, cy=914400_8, &
            fill=int(z'0000FF')))]
        d%slides(2)%hidden = .true.
        call layout_slides(d, m, lay)
        call check(size(lay%pages) == 2 .and. lay%pages(2)%hidden .and. any(lay%items(:lay%n_items)%page == 2), &
            "a hidden slide laid out for the editor")
        show = layout_builds(lay)
        call check(size(show%pages) == 1 .and. all(show%items(:show%n_items)%color /= int(z'0000FF')), &
            "a hidden slide left out of the slide show")
        call export_pdf(d, lay, dir // "/hidden.pdf", st)
        call read_file(dir // "/hidden.pdf", bytes, st)
        pdf = transfer(bytes, repeat(" ", size(bytes)))
        call check(index(pdf, "/Count 1 ") > 0, "a hidden slide left out of the PDF")
    end subroutine check_hidden_slide

    subroutine check_unwrapped()
        !! A centred line in a 200 pt box that does not wrap: centred in
        !! the box, not in the 10000 pt it is laid out in.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, doc_add_shape, doc_add_para, doc_add_run, doc_add_block, &
            pprops_t, rprops_t, BLOCK_PARA, ALIGN_CENTER
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, p, r, i
        real :: mid
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(1), d%sections(0), d%body(0))
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=12700_8 * 100, cx=12700_8 * 200, cy=12700_8 * 50, &
            insets=0_8, wrap=.false.))
        p = doc_add_para(d, pprops_t(align=ALIGN_CENTER, space_before=0, space_after=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "mid", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        mid = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "mid") &
                mid = lay%items(i)%x + lay%items(i)%w / 2
        end do
        call check(abs(mid - 200.0) < 1.0, "unwrapped centred text in the middle of its box")
    end subroutine check_unwrapped

    subroutine check_long_word()
        !! A word of 10 letters, 50 pt wide, in a box 30 pt wide: broken
        !! between letters over two lines, none past the box.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_RECT, doc_add_shape, doc_add_para, doc_add_run, doc_add_block, &
            pprops_t, rprops_t, BLOCK_PARA
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: sh, p, r, i, lines
        real :: right
        character(len=:), allocatable :: seen
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(1), d%sections(0), d%body(0))
        sh = doc_add_shape(d, shape_t(kind=SHAPE_RECT, cx=12700_8 * 30, cy=12700_8 * 100, insets=0_8))
        p = doc_add_para(d, pprops_t(space_before=0, space_after=0), rprops_t(size=20))
        r = doc_add_run(d, RUN_TEXT, "abcdefghij", rprops_t(size=20))
        d%paras(p)%n_runs = 1
        call doc_add_block(d, BLOCK_PARA, p, d%shapes(sh)%blocks)
        d%slides(1)%shapes = [sh]
        call layout_slides(d, m, lay)
        lines = 0
        right = 0.0
        seen = ""
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. len(lay%items(i)%text) == 0) cycle
            lines = lines + 1
            right = max(right, lay%items(i)%x + lay%items(i)%w)
            seen = seen // lay%items(i)%text
        end do
        call check(lines == 2 .and. right <= 30.01 .and. seen == "abcdefghij", &
            "a word wider than its line broken between letters")
    end subroutine check_long_word

    subroutine check_opacity()
        !! A black box at 40 % opacity and one fading from opaque red at its
        !! top to clear at its foot: see-through on screen and in the PDF.
        use fortooxml, only: pptx_t
        use office_pdf, only: export_pdf
        use fortdoc, only: shape_t, gradient_t, SHAPE_RECT, doc_add_shape
        use office_layout, only: ITEM_PATH
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: pdf
        real :: veil, top, foot
        integer :: i
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [doc_add_shape(d, shape_t(kind=SHAPE_RECT, cx=914400_8, cy=914400_8, fill=0, &
            fill_alpha=40000)), doc_add_shape(d, shape_t(kind=SHAPE_RECT, x=12700_8 * 200, cx=914400_8, &
            cy=914400_8, fill=int(z'FF0000'), gradient=gradient_t(colours=[int(z'FF0000'), int(z'FF0000')], &
            at=[0.0, 1.0], alphas=[100000, 0], angle=90.0)))]
        call layout_slides(d, m, lay)
        veil = -1.0
        top = -1.0
        foot = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == 0) veil = lay%items(i)%opacity
            if (lay%items(i)%kind == ITEM_PATH .and. lay%items(i)%color == int(z'FF0000')) then
                if (lay%items(i)%y < 1.0e-3) top = lay%items(i)%opacity
                if (lay%items(i)%y + lay%items(i)%h > 71.9) foot = lay%items(i)%opacity
            end if
        end do
        call check(abs(veil - 0.4) < 1.0e-4, "a see-through fill at its opacity")
        call check(top > 0.95 .and. foot < 0.05, "a gradient's opacity from stop to stop")
        call export_pdf(d, lay, dir // "/opacity.pdf", st)
        call read_file(dir // "/opacity.pdf", bytes, st)
        pdf = transfer(bytes, repeat(" ", size(bytes)))
        call check(index(pdf, "/ExtGState << /GA1 << /ca 0.4") > 0, "see-through fills in the PDF")
    end subroutine check_opacity

    subroutine check_picture_outline()
        !! A picture with a red outline of 1 pt: the outline on its four edges.
        use fortooxml, only: pptx_t
        use fortdoc, only: shape_t, SHAPE_PICTURE, doc_add_shape
        type(pptx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: i, n
        d%slide_w = 9144000
        d%slide_h = 6858000
        allocate (d%slides(1), d%sections(0), d%body(0))
        d%slides(1)%shapes = [doc_add_shape(d, shape_t(kind=SHAPE_PICTURE, cx=914400_8, cy=914400_8, &
            image="ppt/media/a.png", line=int(z'FF0000'), line_w=12700_8))]
        call layout_slides(d, m, lay)
        n = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_IMAGE .and. lay%items(i)%color == int(z'FF0000')) n = n + 1
        end do
        call check(n == 4, "a picture's outline on its four edges")
    end subroutine check_picture_outline

    integer function count_on(b, page, text) result(n)
        !! The text items on a page of layout b that read `text`.
        type(layout_t), intent(in) :: b
        integer, intent(in) :: page
        character(*), intent(in) :: text
        integer :: j
        n = 0
        do j = 1, b%n_items
            if (b%items(j)%page /= page .or. b%items(j)%kind /= ITEM_TEXT) cycle
            if (b%items(j)%text == text) n = n + 1
        end do
    end function count_on

    subroutine check_impress()
        !! An Impress file: a slide page of its master's size, its text read
        !! by office_read under its slide, edited by office_edit, saved as
        !! .odp and read back.
        use office_tools, only: tool_run
        character(*), parameter :: NSO = 'xmlns:office="urn:oasis:names:tc:opendocument:xmlns:office:1.0" ' // &
            'xmlns:style="urn:oasis:names:tc:opendocument:xmlns:style:1.0" ' // &
            'xmlns:text="urn:oasis:names:tc:opendocument:xmlns:text:1.0" ' // &
            'xmlns:fo="urn:oasis:names:tc:opendocument:xmlns:xsl-fo-compatible:1.0" ' // &
            'xmlns:svg="urn:oasis:names:tc:opendocument:xmlns:svg-compatible:1.0" ' // &
            'xmlns:draw="urn:oasis:names:tc:opendocument:xmlns:drawing:1.0" ' // &
            'xmlns:presentation="urn:oasis:names:tc:opendocument:xmlns:presentation:1.0"'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k, back
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: is_error, edited
        call zip_add(z, "mimetype", str_to_bytes("application/vnd.oasis.opendocument.presentation"), 0)
        call zip_add(z, "styles.xml", str_to_bytes('<office:document-styles ' // NSO // '><office:automatic-' // &
            'styles><style:page-layout style:name="PM1"><style:page-layout-properties fo:page-width="25.4cm" ' // &
            'fo:page-height="19.05cm"/></style:page-layout></office:automatic-styles><office:master-styles>' // &
            '<style:master-page style:name="Default" style:page-layout-name="PM1"/></office:master-styles>' // &
            '</office:document-styles>'))
        call zip_add(z, "content.xml", str_to_bytes('<office:document-content ' // NSO // '><office:body>' // &
            '<office:presentation><draw:page draw:master-page-name="Default"><draw:frame svg:x="2cm" ' // &
            'svg:y="2cm" svg:width="20cm" svg:height="3cm"><draw:text-box><text:p>Agenda</text:p></draw:text-box>' // &
            '</draw:frame></draw:page></office:presentation></office:body></office:document-content>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/talk.odp", bytes, st)
        call k%open(dir // "/talk.odp", st)
        call check(st%ok(), "an Impress file opens")
        if (.not. st%ok()) return
        call check(size(k%lay%pages) == 1 .and. abs(k%lay%pages(1)%w - 720.0) < 0.5, "one slide of 10 inches")
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "Slide 1") > 0 .and. index(out, "Agenda") > 0, "its text under its slide")
        call tool_run(k, "office_edit", '{"edits":[{"op":"set_text","at":"p1","text":"Plan"}]}', "", out, &
            is_error, edited)
        call check(.not. is_error .and. edited, "its text edited: " // out)
        call k%save(dir // "/talk2.odp", st)
        call check(st%ok(), "saved as .odp")
        call back%open(dir // "/talk2.odp", st)
        call tool_run(back, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(st%ok() .and. index(out, "Plan") > 0 .and. index(out, "Agenda") == 0, "read back as edited")
    end subroutine check_impress

    subroutine check_control_tools()
        !! A form field in a content control, filled through office_find and
        !! office_edit: find gives character offsets and whole characters
        !! around a match, insert takes character offsets, and the text that
        !! replaces the field's dots stays inside the control.
        use office_tools, only: tool_run
        use fortooxml, only: docx_t, package_part
        character(*), parameter :: NSW = 'xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main"'
        character(*), parameter :: DOTS = char(226) // char(128) // char(166) // char(226) // char(128) // char(166)
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k
        type(status_t) :: st
        character(len=:), allocatable :: out, xml
        logical :: is_error, edited
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?>' // &
            '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' // &
            '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.' // &
            'relationships+xml"/><Default Extension="xml" ContentType="application/xml"/>' // &
            '<Override PartName="/word/document.xml" ContentType="application/vnd.' // &
            'openxmlformats-officedocument.wordprocessingml.document.main+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<?xml version="1.0"?>' // &
            '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' // &
            '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships/officeDocument" Target="word/document.xml"/></Relationships>'))
        call zip_add(z, "word/document.xml", str_to_bytes('<?xml version="1.0"?><w:document ' // NSW // &
            '><w:body><w:p><w:r><w:t xml:space="preserve">Name: </w:t></w:r><w:sdt><w:sdtPr><w:id w:val="1"/>' // &
            '<w:text/></w:sdtPr><w:sdtContent><w:r><w:t>' // DOTS // '</w:t></w:r></w:sdtContent></w:sdt>' // &
            '<w:r><w:t xml:space="preserve"> end</w:t></w:r></w:p></w:body></w:document>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/form.docx", bytes, st)
        call k%open(dir // "/form.docx", st)
        call check(st%ok(), "a form with a field in a content control opens")
        if (.not. st%ok()) return
        call tool_run(k, "office_find", '{"query":"' // DOTS(1:3) // '"}', "", out, is_error, edited)
        call check(index(out, "p1 at 6:") > 0 .and. index(out, "p1 at 7:") > 0, "find counts characters: " // out)
        call check(utf8_valid(out), "find shows whole characters around a match")
        call tool_run(k, "office_edit", '{"edits":[{"op":"insert","at":"p1","offset":7,"text":"x"}]}', "", out, &
            is_error, edited)
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "Name: " // DOTS(1:3) // "x" // DOTS(4:6) // " end") > 0, &
            "insert counts characters: " // out)
        call tool_run(k, "office_edit", '{"edits":[{"op":"replace","at":"p1","find":"' // DOTS(1:3) // "x" // &
            DOTS(4:6) // '","replace":"Ann"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. edited, "the field replaced: " // out)
        call check(index(out, "p1: Name: Ann end") > 0, "replace shows the paragraph as it reads now: " // out)
        select type (d => k%doc)
        type is (docx_t)
            call package_part(d%pkg, "word/document.xml", xml, st)
            call check(index(xml, ">Ann</w:t></w:r></w:sdtContent>") > 0, &
                "the new text stays in the content control: " // xml)
        class default
            call check(.false., "a Word document held as docx_t")
        end select
    end subroutine check_control_tools

    subroutine check_book_calc_on_open()
        !! A workbook whose formula was saved without its result (as by a
        !! program that does not calculate) shows the result once opened.
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: NSS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: j
        character(len=:), allocatable :: shown
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'worksheet" Target="worksheets/sheet1.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes('<workbook ' // NSS // '><sheets><sheet name="Data" ' // &
            'sheetId="1" r:id="rId1"/></sheets></workbook>'))
        call zip_add(z, "xl/worksheets/sheet1.xml", str_to_bytes('<worksheet ' // NSS // '><sheetData><row r="1">' // &
            '<c r="B1"><v>2</v></c><c r="C1"><f>B1*3</f><v></v></c></row></sheetData></worksheet>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/uncalculated.xlsx", bytes, st)
        call k%open(dir // "/uncalculated.xlsx", st)
        call check(st%ok(), "a workbook with an uncalculated formula opens")
        if (.not. st%ok()) return
        shown = ""
        do j = 1, k%xlsx%sheets(1)%n_cells
            if (k%xlsx%sheets(1)%cells(j)%row == 1 .and. k%xlsx%sheets(1)%cells(j)%col == 3) &
                shown = k%xlsx%sheets(1)%cells(j)%text
        end do
        call check(shown == "6", "its formula calculated on opening: " // shown)
        call check(.not. k%modified, "without the workbook counting as changed")
    end subroutine check_book_calc_on_open

    subroutine check_sheet_grid()
        !! A workbook in the window's grid: a click into B2, 42 typed and
        !! Enter write the cell and move down; Delete clears it again, and
        !! undo brings it back.
        use fortui, only: ui_init, ui_shutdown, KEY_ENTER, KEY_DELETE, KEY_ARROW_UP, ui_clipboard_text, &
            ui_clipboard_set
        use fortui_backend_headless, only: headless_backend_t
        use fortui_testing, only: ui_inject_pointer, ui_inject_key, ui_inject_text, ui_node_rect
        use office_grid, only: grid_cell_text
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: NSS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: stat
        real :: cx, cy, cw, ch, zoom
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'worksheet" Target="worksheets/sheet1.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes('<workbook ' // NSS // '><sheets><sheet name="Data" ' // &
            'sheetId="1" r:id="rId1"/></sheets></workbook>'))
        call zip_add(z, "xl/worksheets/sheet1.xml", str_to_bytes('<worksheet ' // NSS // '><sheetData><row r="1">' // &
            '<c r="A1"><v>1</v></c></row></sheetData></worksheet>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/grid.xlsx", bytes, st)
        call ui_init(headless_backend_t(), 800, 600, "grid", stat=stat)
        call k%open(dir // "/grid.xlsx", st)
        call check(st%ok(), "a workbook opens in the grid")
        if (.not. st%ok()) return
        call view_frames(k)
        call check(ui_node_rect("pages", cx, cy, cw, ch), "the grid's canvas")
        ! B2's middle: right of the row numbers (34 pt) and column A (48 pt),
        ! below the letters (15 pt) and row 1 (15 pt), at 96/72 pixels a point
        zoom = 96.0 / 72.0
        call ui_inject_pointer(cx + (34.0 + 48.0 + 20.0) * zoom, cy + (15.0 + 15.0 + 7.0) * zoom, .true.)
        call view_frames(k)
        call ui_inject_pointer(cx + (34.0 + 48.0 + 20.0) * zoom, cy + (15.0 + 15.0 + 7.0) * zoom, .false.)
        call view_frames(k)
        call check(k%grid%row == 2 .and. k%grid%col == 2, "a click chooses B2")
        call ui_inject_text("42")
        call view_frames(k)
        call ui_inject_key(KEY_ENTER)
        call view_frames(k)
        call check(cell_shown(k, 2, 2) == "42", "42 typed into B2: " // cell_shown(k, 2, 2))
        call check(k%grid%row == 3, "and Enter moves down")
        call ui_inject_key(KEY_ARROW_UP)
        call view_frames(k)
        call ui_inject_key(KEY_DELETE)
        call view_frames(k)
        call check(cell_shown(k, 2, 2) == "", "Delete clears it")
        call k%run("edit.undo", st)
        call check(cell_shown(k, 2, 2) == "42", "and undo brings it back")
        ! B2 again (A1 1, B2 42): panes frozen at B2 and unfrozen again
        k%grid%row = 2
        k%grid%col = 2
        call k%run("view.freeze_panes", st)
        call check(k%xlsx%sheets(1)%freeze_rows == 1 .and. k%xlsx%sheets(1)%freeze_cols == 1, &
            "panes frozen above and left of B2")
        call k%run("view.freeze_panes", st)
        call check(k%xlsx%sheets(1)%freeze_rows == 0 .and. k%xlsx%sheets(1)%freeze_cols == 0, &
            "and unfrozen")
        ! Filter on the data around A1 (with B3 7: A1 to B3, row 1 the
        ! headings); in column B's list "42", which hides row 3
        call sheet_set_cell(k, 1, 3, 2, "7", st)
        k%grid%row = 1
        k%grid%col = 1
        call k%run("edit.filter", st)
        call check(all(k%grid%filter == [1, 1, 3, 2]), "filter buttons on the data around A1")
        call view_frames(k)
        ! column B's button at B1's right, and the list's "(Show all)" first
        call ui_inject_pointer(cx + (34.0 + 48.0 + 48.0 - 6.5) * zoom, cy + (15.0 + 7.5) * zoom, .true.)
        call view_frames(k)
        call ui_inject_pointer(cx + (34.0 + 48.0 + 48.0 - 6.5) * zoom, cy + (15.0 + 7.5) * zoom, .false.)
        call view_frames(k)
        call check(k%grid%drop_col == 2, "its button opens column B's list")
        if (k%grid%drop_col == 2) call check(size(k%grid%drop_items) == 3, "of (Show all), 7 and 42")
        ! the third entry, 42 (numbers in order: 7, 42)
        call ui_inject_pointer(cx + (34.0 + 48.0 + 10.0) * zoom, cy + (15.0 + 15.0 + 30.0 + 7.5) * zoom, .true.)
        call view_frames(k)
        call ui_inject_pointer(cx + (34.0 + 48.0 + 10.0) * zoom, cy + (15.0 + 15.0 + 30.0 + 7.5) * zoom, .false.)
        call view_frames(k)
        call check(all(k%xlsx%sheets(1)%filter == [1, 1, 3, 2]), "42 chosen: the sheet filtered")
        if (allocated(k%xlsx%sheets(1)%row_hidden)) then
            if (size(k%xlsx%sheets(1)%row_hidden) >= 3) call check(k%xlsx%sheets(1)%row_hidden(3) .and. &
                .not. k%xlsx%sheets(1)%row_hidden(2), "row 3 (7) hidden, row 2 (42) shown")
        end if
        ! A1:A2 (1 and =A1*2) copied as text, a row a line, and pasted at
        ! C5 with the formula's reference moved along, as one undo step
        call sheet_set_cell(k, 1, 2, 1, "=A1*2", st)
        k%grid%row0 = 1
        k%grid%col0 = 1
        k%grid%row = 2
        k%grid%col = 1
        call k%run("edit.copy", st)
        call check(ui_clipboard_text() == "1" // achar(10) // "2" // achar(10), "a range copied as lines")
        k%grid%row0 = 5
        k%grid%col0 = 3
        k%grid%row = 5
        k%grid%col = 3
        call k%run("edit.paste", st)
        call check(cell_shown(k, 5, 3) == "1" .and. cell_shown(k, 6, 3) == "2", "and pasted at C5")
        call check(grid_cell_text(k%xlsx%sheets(1), 6, 3) == "=C5*2", "its formula moved along: " // &
            grid_cell_text(k%xlsx%sheets(1), 6, 3))
        call k%run("edit.undo", st)
        call check(cell_shown(k, 5, 3) == "" .and. cell_shown(k, 6, 3) == "", "one undo takes the paste back")
        ! text from elsewhere: a tab a cell
        call ui_clipboard_set("x" // achar(9) // "3")
        call k%run("edit.paste", st)
        call check(cell_shown(k, 5, 3) == "x" .and. cell_shown(k, 5, 4) == "3", "a tab a cell")
        call ui_shutdown()
    end subroutine check_sheet_grid

    subroutine check_sheet_tools()
        !! A workbook edited through office_edit: a number and a formula set,
        !! the cells' areas there to point at, one edit undone, and the
        !! workbook saved and opened again with the other.
        use office_tools, only: tool_run
        use office_layout, only: ITEM_CELL
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: NSS = 'xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k, back
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: is_error, edited
        integer :: i, cells
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes('<Relationships xmlns="http://schemas.openxmlformats.org/' // &
            'package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // 'officeDocument" ' // &
            'Target="xl/workbook.xml"/></Relationships>'))
        call zip_add(z, "xl/_rels/workbook.xml.rels", str_to_bytes('<Relationships xmlns="http://schemas.' // &
            'openxmlformats.org/package/2006/relationships"><Relationship Id="rId1" Type="' // RELS // &
            'worksheet" Target="worksheets/sheet1.xml"/></Relationships>'))
        call zip_add(z, "xl/workbook.xml", str_to_bytes('<workbook ' // NSS // '><sheets><sheet name="Data" ' // &
            'sheetId="1" r:id="rId1"/></sheets></workbook>'))
        call zip_add(z, "xl/worksheets/sheet1.xml", str_to_bytes('<worksheet ' // NSS // '><sheetData><row r="1">' // &
            '<c r="A1" t="inlineStr"><is><t>Price</t></is></c></row></sheetData></worksheet>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/book.xlsx", bytes, st)
        call k%open(dir // "/book.xlsx", st)
        call check(st%ok(), "a workbook opens for editing")
        if (.not. st%ok()) return
        cells = 0
        do i = 1, k%lay%n_items
            if (k%lay%items(i)%kind == ITEM_CELL) cells = cells + 1
        end do
        call check(cells > 0, "its cells' areas to point at")
        call tool_run(k, "office_edit", '{"edits":[{"op":"set_cell","cell":"B1","text":"5"},' // &
            '{"op":"set_cell","sheet":"Data","cell":"C1","text":"=B1*2"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. edited .and. k%modified, "two cells set: " // out)
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "5") > 0 .and. index(out, "B1*2") > 0, "the number and the formula read")
        call check(cell_shown(k, 1, 3) == "10", "the formula calculated: " // cell_shown(k, 1, 3))
        ! a row inserted above and deleted again: the formula moves with its cells
        call tool_run(k, "office_edit", '{"edits":[{"op":"insert_rows","row":"1","count":"2"}]}', "", out, &
            is_error, edited)
        call check(.not. is_error .and. cell_shown(k, 3, 3) == "10" .and. index(read_formulas(k), "B3*2") > 0, &
            "two rows inserted, the formula moved and still 10: " // out)
        call tool_run(k, "office_edit", '{"edits":[{"op":"delete_rows","row":"1","count":"2"}]}', "", out, &
            is_error, edited)
        call check(cell_shown(k, 1, 3) == "10" .and. index(read_formulas(k), "B1*2") > 0, "and deleted again")
        call tool_run(k, "office_edit", '{"edits":[{"op":"set_cell","cell":"B1","text":"7"}]}', "", out, is_error, &
            edited)
        call check(cell_shown(k, 1, 3) == "14", "and again after the cell it uses changed: " // cell_shown(k, 1, 3))
        call k%run("edit.undo", st)
        call k%run("edit.undo", st)
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "B1*2") == 0 .and. index(out, "Price") > 0, "the formula undone")
        call k%save(dir // "/book2.xlsx", st)
        call check(st%ok(), "the workbook saved")
        call back%open(dir // "/book2.xlsx", st)
        call tool_run(back, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(st%ok() .and. index(out, "Price") > 0 .and. index(out, "5") > 0, "opened again with its number")
        ! rows sorted by a column: their formulas move with them
        call tool_run(back, "office_edit", '{"edits":[{"op":"set_cell","cell":"A2","text":"b"},' // &
            '{"op":"set_cell","cell":"B2","text":"2"},{"op":"set_cell","cell":"C2","text":"=B2*10"},' // &
            '{"op":"set_cell","cell":"A3","text":"a"},{"op":"set_cell","cell":"B3","text":"3"},' // &
            '{"op":"set_cell","cell":"C3","text":"=B3*10"},{"op":"set_cell","cell":"A4","text":"c"},' // &
            '{"op":"set_cell","cell":"B4","text":"1"},{"op":"set_cell","cell":"C4","text":"=B4*10"},' // &
            '{"op":"sort","range":"A2:C4","by":"B"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. cell_shown(back, 2, 1) == "c" .and. cell_shown(back, 3, 1) == "b" .and. &
            cell_shown(back, 4, 1) == "a", "rows sorted by their scores: " // out)
        call check(cell_shown(back, 2, 3) == "10" .and. cell_shown(back, 4, 3) == "30" .and. &
            index(read_formulas(back), "B2*10") > 0, "the formulas moved with their rows and still read their row")
        ! a filter hiding the row whose score is not above 1, the header frozen
        call tool_run(back, "office_edit", '{"edits":[{"op":"filter","range":"A1:C4","by":"B","criterion":">1"},' // &
            '{"op":"freeze","cell":"A2"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. back%xlsx%sheets(1)%row_hidden(2) .and. .not. back%xlsx%sheets(1)%row_hidden(3), &
            "the filtered row hidden: " // out)
    end subroutine check_sheet_tools

    function read_formulas(k) result(t)
        !! The formulas of the first sheet of k's workbook, one after another.
        type(docx_kind_t), intent(in) :: k
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, k%xlsx%sheets(1)%n_cells
            if (allocated(k%xlsx%sheets(1)%cells(j)%formula)) t = t // k%xlsx%sheets(1)%cells(j)%formula // ";"
        end do
    end function read_formulas

    function cell_shown(k, row, col) result(t)
        !! The text the first sheet of k's workbook shows in cell (row, col).
        type(docx_kind_t), intent(in) :: k
        integer, intent(in) :: row, col
        character(len=:), allocatable :: t
        integer :: j
        t = ""
        do j = 1, k%xlsx%sheets(1)%n_cells
            if (k%xlsx%sheets(1)%cells(j)%row == row .and. k%xlsx%sheets(1)%cells(j)%col == col) &
                t = k%xlsx%sheets(1)%cells(j)%text
        end do
    end function cell_shown

    subroutine check_sheets()
        !! A sheet of a text cell and a number cell in columns 48 pt wide on an
        !! A4 page with Excel's margins: one page, the text at the first
        !! column's left with 2.25 pt of padding, the number ending 2.25 pt
        !! before the second column's right edge.
        use fortooxml, only: xlsx_t
        use fortdoc, only: sheet_t, sheet_cell_t, cell_style_t, sheet_add_cell, CELL_STRING, CELL_NUMBER, &
            shape_t, doc_add_shape, SHAPE_CHART
        use iso_fortran_env, only: int64
        type(xlsx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        integer :: i
        real :: xt, xn, wn
        allocate (d%sheets(1), d%cell_styles(1), d%sections(0), d%body(0))
        d%cell_styles(1)%font%size = 20
        d%cell_styles(1)%font%font = "Mono"
        allocate (d%sheets(1)%col_width(2), d%sheets(1)%row_height(1), d%sheets(1)%col_hidden(2), &
            d%sheets(1)%row_hidden(1), d%sheets(1)%merges(4, 0))
        d%sheets(1)%col_width = 0
        d%sheets(1)%row_height = 0
        d%sheets(1)%col_hidden = .false.
        d%sheets(1)%row_hidden = .false.
        call sheet_add_cell(d%sheets(1), sheet_cell_t(row=1, col=1, kind=CELL_STRING, style=1, text="ab"))
        call sheet_add_cell(d%sheets(1), sheet_cell_t(row=1, col=2, kind=CELL_NUMBER, style=1, value=7d0, text="7"))
        call layout_sheets(d, m, lay)
        call check(size(lay%pages) == 1, "a small sheet prints on one page")
        xt = -1.0
        xn = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (lay%items(i)%text == "ab") xt = lay%items(i)%x
            if (lay%items(i)%text == "7") then
                xn = lay%items(i)%x
                wn = lay%items(i)%w
            end if
        end do
        call check(abs(xt - (50.4 + 2.25)) < 1.0e-3, "text at its cell's left")
        call check(abs(xn + wn - (50.4 + 96.0 - 2.25)) < 1.0e-3, "a number ends at its cell's right")
        ! a General number too long for its 43.5 pt (8 characters of 5 pt):
        ! fewer decimals, as Excel shows it, not ###
        d%sheets(1)%cells(2)%value = 2153.2142857d0
        d%sheets(1)%cells(2)%text = "2153.2142857"
        call layout_sheets(d, m, lay)
        xt = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (lay%items(i)%text == "2153.214") xt = 1.0
        end do
        call check(xt > 0, "a long General number rounded to fit its cell")
        d%sheets(1)%cells(2)%value = 7d0
        d%sheets(1)%cells(2)%text = "7"
        ! a chart from 10 pt into B3 (x 58 pt, y 30 pt), 100 by 60 pt: on the
        ! page at the margins plus its offset; the used range grows to hold it
        allocate (d%shapes(0), d%sheets(1)%shapes(0))
        i = doc_add_shape(d, shape_t(kind=SHAPE_CHART, x=58_int64 * 12700, y=30_int64 * 12700, &
            cx=100_int64 * 12700, cy=60_int64 * 12700, image="xl/charts/chart1.xml"))
        d%sheets(1)%shapes = [i]
        call layout_sheets(d, m, lay)
        xt = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_IMAGE) cycle
            if (abs(lay%items(i)%x - (50.4 + 58.0)) < 1.0e-3 .and. abs(lay%items(i)%y - (54.0 + 30.0)) < 1.0e-3 &
                .and. abs(lay%items(i)%w - 100.0) < 1.0e-3) xt = 1.0
        end do
        call check(xt > 0, "a sheet's chart at its place on the page")
        ! a chart wider than the page: its left share on the first page, the
        ! rest on the next
        d%shapes(d%sheets(1)%shapes(1))%cx = 800_int64 * 12700
        call layout_sheets(d, m, lay)
        xt = 0.0
        xn = 0.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_IMAGE) cycle
            if (lay%items(i)%page == 1) xt = lay%items(i)%crop(3)
            if (lay%items(i)%page == 2) xn = lay%items(i)%crop(1)
        end do
        call check(size(lay%pages) == 2 .and. xt > 0.0 .and. abs(xt + xn - 1.0) < 1.0e-3, &
            "a wide chart shared between two pages")
        deallocate (d%sheets(1)%shapes)
        ! two sheets with a header of page fields; a cell of two paragraphs
        d%sheets = [d%sheets(1), d%sheets(1)]
        d%sheets(1)%header = "&CPage &P of &N &&"
        d%sheets(2)%header = "&CPage &P of &N &&"
        d%sheets(2)%cells(1)%text = "a" // achar(10) // "b"
        call layout_sheets(d, m, lay)
        call check(size(lay%pages) == 2, "two sheets on two pages")
        xt = -1.0
        xn = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (lay%items(i)%text == "Page 2 of 2 &" .and. lay%items(i)%page == 2) xt = lay%items(i)%y
            if (lay%items(i)%text == "b" .and. lay%items(i)%page == 2) xn = lay%items(i)%y
            if (lay%items(i)%text == "a" .and. lay%items(i)%page == 2) wn = lay%items(i)%y
        end do
        call check(xt > d%sheets(1)%margins(5) .and. xt < d%sheets(1)%margins(3), "the header's fields at its margin")
        call check(xn > wn, "a cell's paragraphs on lines of their own")
        ! a workbook without cells: one page with its header
        d%sheets(1)%n_cells = 0
        d%sheets(2)%n_cells = 0
        call layout_sheets(d, m, lay)
        xt = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "Page 1 of 1 &") xt = 1.0
        end do
        call check(size(lay%pages) == 1 .and. xt > 0, "an empty workbook prints one page with its header")
    end subroutine check_sheets

    subroutine check_math_spacing()
        !! In the math font at 10 pt: "a=b" takes 5/18 em of space on either
        !! side of the relation; two display equations of one m:oMathPara
        !! start at the same place, the group centred on the text width.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(*), parameter :: M = 'xmlns:m="http://schemas.openxmlformats.org/officeDocument/2006/math"'
        character(*), parameter :: A = achar(240) // achar(157) // achar(145) // achar(142), &
            B = achar(240) // achar(157) // achar(145) // achar(143)
        integer :: i, ia, ie, ib, first_b, last_b
        call layout(docx('<w:p><m:oMath ' // M // '><m:r><m:t>a=b</m:t></m:r></m:oMath><w:r><w:t>z</w:t>' // &
            '</w:r></w:p>', "Mono"), d, lay)
        ia = math_item(lay, A, 1)
        ie = math_item(lay, "=", 1)
        ib = math_item(lay, B, 1)
        call check(ia > 0 .and. ie > 0 .and. ib > 0, "a=b: three glyphs of the math font")
        if (ia > 0 .and. ie > 0 .and. ib > 0) then
            call check(abs(lay%items(ie)%x - lay%items(ia)%x - lay%items(ia)%w - 50.0 / 18.0) < 1.0e-3 .and. &
                abs(lay%items(ib)%x - lay%items(ie)%x - lay%items(ie)%w - 50.0 / 18.0) < 1.0e-3, &
                "thick spaces around a relation")
        end if
        call layout(docx('<w:p><m:oMathPara ' // M // '><m:oMath><m:r><m:t>a</m:t></m:r></m:oMath>' // &
            '<m:oMath><m:r><m:t>bbb</m:t></m:r></m:oMath></m:oMathPara></w:p>', "Mono"), d, lay)
        ia = math_item(lay, A, 1)
        first_b = math_item(lay, B, 1)
        last_b = math_item(lay, B, 3)
        call check(ia > 0 .and. first_b > 0 .and. last_b > 0, "two display equations")
        if (ia > 0 .and. first_b > 0 .and. last_b > 0) then
            call check(abs(lay%items(ia)%x - lay%items(first_b)%x) < 1.0e-3 .and. &
                abs(lay%items(first_b)%x - (72.0 + 0.5 * (468.0 - (lay%items(last_b)%x + lay%items(last_b)%w - &
                lay%items(first_b)%x)))) < 1.0e-2, "display equations of a group left-aligned, the group centred")
        end if
        ! normal text in an equation: one run with its spaces, in the text font
        call layout(docx('<w:p><m:oMath ' // M // '><m:r><m:rPr><m:nor/></m:rPr><m:t>if x</m:t></m:r>' // &
            '</m:oMath></w:p>', "Mono"), d, lay)
        ia = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "if x") ia = i
        end do
        call check(ia > 0, "normal text in an equation keeps its spaces")
        if (ia > 0) call check(lay%items(ia)%glyph == 0 .and. trim(lay%items(ia)%family) == "Calibri", &
            "normal text in an equation in the text font")
    end subroutine check_math_spacing

    integer function math_item(lay, text, nth) result(k)
        !! The nth math glyph item showing text, 0 when there is none.
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        integer, intent(in) :: nth
        integer :: seen
        seen = 0
        do k = 1, lay%n_items
            if (lay%items(k)%kind /= ITEM_TEXT .or. lay%items(k)%glyph <= 0) cycle
            if (lay%items(k)%text /= text) cycle
            seen = seen + 1
            if (seen == nth) return
        end do
        k = 0
    end function math_item

    subroutine check_top_figure()
        !! A picture 50 pt high at the top of the margin, wrapped top and
        !! bottom, anchored in the second paragraph: the first paragraph's
        !! text, laid out before it, moves below it as in Word.
        type(docx_t) :: d
        type(layout_t) :: lay
        call layout(docx(para("first") // '<w:p><w:r><w:drawing><wp:anchor xmlns:wp="http://schemas.' // &
            'openxmlformats.org/drawingml/2006/wordprocessingDrawing"><wp:positionH relativeFrom="margin">' // &
            '<wp:align>center</wp:align></wp:positionH><wp:positionV relativeFrom="margin"><wp:align>top' // &
            '</wp:align></wp:positionV><wp:extent cx="1270000" cy="635000"/><wp:wrapTopAndBottom/>' // &
            '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData>' // &
            '<a:blip r:embed="rId9" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships"/></a:graphicData></a:graphic></wp:anchor></w:drawing></w:r>' // &
            '<w:r><w:t>second</w:t></w:r></w:p>', "Mono"), d, lay)
        call check(item_y(lay, "first") > 72.0 + 50.0 .and. item_y(lay, "second") > item_y(lay, "first"), &
            "text laid out before a figure at the top of the page moves below it")
    end subroutine check_top_figure

    subroutine check_empty_file()
        !! An empty .docx file opens as a new document of one page.
        use office_blank, only: open_docx_file
        type(docx_t) :: d
        type(layout_t) :: lay
        type(status_t) :: st
        type(fixed_t) :: fm
        integer :: u
        character(len=256) :: tmp
        integer :: n
        call get_environment_variable("TMPDIR", tmp, n)
        if (n == 0) tmp = "/tmp"
        open (newunit=u, file=trim(tmp) // "/fortoffice-empty.docx", status="replace", access="stream")
        close (u)
        call open_docx_file(trim(tmp) // "/fortoffice-empty.docx", d, st)
        call check(st%ok(), "an empty file opens")
        if (.not. st%ok()) return
        call layout_document(d, fm, lay)
        call check(size(lay%pages) == 1, "as one blank page")
    end subroutine check_empty_file

    subroutine check_form_blanks()
        !! A form field's four en spaces between "a" and "b" are half an em
        !! each whatever the font gives them, drawn as plain spaces; an
        !! underlined tab draws its underline to the stop at 3 in.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: en
        integer :: k, i
        logical :: line
        en = achar(226) // achar(128) // achar(130)
        call layout(docx(para("a" // repeat(en, 4) // "b"), "Mono"), d, lay)
        k = item_index(lay, "a" // repeat(" ", 12) // "b")
        call check(lay%items(k)%text == "a" // repeat(" ", 12) // "b" .and. abs(lay%items(k)%w - 30.0) < 1.0e-3, &
            "en spaces half an em wide, drawn blank")
        call layout(docx('<w:p><w:pPr><w:tabs><w:tab w:val="left" w:pos="4320"/></w:tabs></w:pPr>' // &
            '<w:r><w:rPr><w:u w:val="single"/></w:rPr><w:t>a</w:t><w:tab/></w:r>' // &
            '<w:r><w:t>b</w:t></w:r></w:p>', "Mono"), d, lay)
        line = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. abs(lay%items(i)%x - 77.0) < 1.0e-3 .and. &
                abs(lay%items(i)%x + lay%items(i)%w - 288.0) < 1.0e-3) line = .true.
        end do
        call check(line, "an underlined tab underlines the gap to its stop")
    end subroutine check_form_blanks

    subroutine check_leaders()
        !! A right tab stop at 6 in with a dot leader: the dots fill the line
        !! from after "a" to before "9", on a grid of their 5 pt width.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer :: k
        call layout(docx('<w:p><w:pPr><w:tabs><w:tab w:val="right" w:leader="dot" w:pos="8640"/>' // &
            '</w:tabs></w:pPr><w:r><w:t>a</w:t></w:r><w:r><w:tab/><w:t>9</w:t></w:r></w:p>', "Mono"), d, lay)
        k = 0
        do k = 1, lay%n_items
            if (lay%items(k)%kind == ITEM_TEXT .and. index(lay%items(k)%text, "..") == 1) exit
        end do
        call check(k <= lay%n_items, "a dot leader is drawn")
        if (k > lay%n_items) return
        call check(lay%items(k)%x >= item_x(lay, "a") + 5.0 .and. &
            lay%items(k)%x + lay%items(k)%w <= item_x(lay, "9") + 1.0e-3 .and. &
            abs(mod(lay%items(k)%x, 5.0)) < 1.0e-3 .and. len(lay%items(k)%text) > 80, &
            "dots from after the text to the stop on their grid")
    end subroutine check_leaders

    subroutine check_diagram()
        !! A SmartArt drawing of one red ellipse filling it, drawn 100 by 100
        !! points: red in the middle, nothing in the corners.
        use office_picture, only: picture_decode
        use fortimg, only: image_convert
        type(docx_t) :: d
        type(image_t) :: img
        integer :: status, cx, cy
        character(len=:), allocatable :: xml
        xml = '<?xml version="1.0"?><dsp:drawing xmlns:dsp="http://schemas.microsoft.com/office/drawing/' // &
            '2008/diagram" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><dsp:spTree>' // &
            '<dsp:sp><dsp:spPr><a:xfrm><a:off x="0" y="0"/><a:ext cx="1270000" cy="1270000"/></a:xfrm>' // &
            '<a:prstGeom prst="ellipse"/><a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></dsp:spPr>' // &
            '</dsp:sp></dsp:spTree></dsp:drawing>'
        call picture_decode(d, xml, 100.0, 100.0, img, status)
        call check(status == 0 .and. img%width > 50, "a SmartArt drawing is drawn")
        if (status /= 0) return
        call image_convert(img, 4)
        cx = img%width / 2
        cy = img%height / 2
        call check(iand(int(img%pixels(1, cx, cy)), 255) > 200 .and. iand(int(img%pixels(2, cx, cy)), 255) < 60 &
            .and. iand(int(img%pixels(4, 2, 2)), 255) == 0, "its ellipse in red, the corners empty")
    end subroutine check_diagram

    function labels(text) result(digits)
        !! The digits and spaces of text, for a failure's message.
        character(*), intent(in) :: text
        character(len=:), allocatable :: digits
        integer :: i
        digits = ""
        do i = 1, len(text)
            if (index("0123456789", text(i:i)) > 0) then
                digits = digits // text(i:i)
            else if (len(digits) > 0) then
                if (digits(len(digits):) /= " ") digits = digits // " "
            end if
        end do
    end function labels

    subroutine check_chart_axis()
        !! A bar chart of 72000, 96000 and 192000 drawn 300 by 120 points: its
        !! value axis in coarser steps than 20000, which would crowd the
        !! labels, up to at least a twentieth of the range above the largest
        !! bar.
        use office_chart, only: chart_emf
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: xml, text
        integer :: i
        xml = '<?xml version="1.0"?><c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/' // &
            '2006/chart" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><c:chart>' // &
            '<c:autoTitleDeleted val="1"/><c:plotArea><c:barChart><c:barDir val="bar"/><c:ser><c:idx val="0"/>' // &
            '<c:cat><c:strRef><c:strCache><c:ptCount val="3"/><c:pt idx="0"><c:v>a</c:v></c:pt><c:pt idx="1">' // &
            '<c:v>b</c:v></c:pt><c:pt idx="2"><c:v>c</c:v></c:pt></c:strCache></c:strRef></c:cat><c:val>' // &
            '<c:numRef><c:numCache><c:ptCount val="3"/><c:pt idx="0"><c:v>72000</c:v></c:pt><c:pt idx="1">' // &
            '<c:v>96000</c:v></c:pt><c:pt idx="2"><c:v>192000</c:v></c:pt></c:numCache></c:numRef></c:val>' // &
            '</c:ser></c:barChart><c:catAx/><c:valAx/></c:plotArea></c:chart></c:chartSpace>'
        call chart_emf(xml, [(0, i = 1, 12)], 300.0, 120.0, bytes)
        ! the labels' UTF-16 text with its zero bytes dropped
        text = ""
        do i = 1, size(bytes)
            if (bytes(i) /= 0_int8) text = text // achar(iand(int(bytes(i)), 255))
        end do
        ! steps of 50000 with Carlito, of 100000 with wider fonts: either
        ! way coarser than 20000 and with room above 192000
        call check((index(text, "250000") > 0 .or. index(text, "300000") > 0) .and. index(text, "40000") == 0 .and. &
            index(text, "220000") == 0, "a crowded value axis in coarser steps, with headroom above the largest " // &
            "value: " // labels(text))
        ! a pie of 1 and 3 labelled with their shares
        xml = '<?xml version="1.0"?><c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/' // &
            '2006/chart"><c:chart><c:autoTitleDeleted val="1"/><c:plotArea><c:pieChart><c:varyColors val="1"/>' // &
            '<c:ser><c:explosion val="10"/><c:dLbls><c:showPercent val="1"/></c:dLbls><c:val><c:numLit>' // &
            '<c:ptCount val="2"/><c:pt idx="0"><c:v>1</c:v></c:pt><c:pt idx="1"><c:v>3</c:v></c:pt></c:numLit>' // &
            '</c:val></c:ser></c:pieChart></c:plotArea></c:chart></c:chartSpace>'
        call chart_emf(xml, [(0, i = 1, 12)], 200.0, 200.0, bytes)
        text = ""
        do i = 1, size(bytes)
            if (bytes(i) /= 0_int8) text = text // achar(iand(int(bytes(i)), 255))
        end do
        call check(index(text, "25%") > 0 .and. index(text, "75%") > 0, "a pie's slices labelled with their shares")
    end subroutine check_chart_axis

    subroutine check_chart()
        !! A line chart of one red series rising over two points, drawn 200
        !! by 100 points: red pixels low on the left and high on the right,
        !! none in the corners.
        use office_picture, only: picture_decode
        use fortimg, only: image_convert
        type(docx_t) :: d
        type(image_t) :: img
        integer :: status, lo_left, hi_right, i, j
        character(len=:), allocatable :: xml
        xml = '<?xml version="1.0"?><c:chartSpace xmlns:c="http://schemas.openxmlformats.org/drawingml/' // &
            '2006/chart" xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><c:chart>' // &
            '<c:autoTitleDeleted val="1"/><c:plotArea><c:lineChart><c:ser><c:idx val="0"/><c:spPr><a:ln>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></a:ln></c:spPr><c:cat><c:strRef>' // &
            '<c:strCache><c:ptCount val="2"/><c:pt idx="0"><c:v>a</c:v></c:pt><c:pt idx="1"><c:v>b</c:v>' // &
            '</c:pt></c:strCache></c:strRef></c:cat><c:val><c:numRef><c:numCache><c:ptCount val="2"/>' // &
            '<c:pt idx="0"><c:v>1</c:v></c:pt><c:pt idx="1"><c:v>9</c:v></c:pt></c:numCache></c:numRef>' // &
            '</c:val></c:ser></c:lineChart><c:catAx/><c:valAx/></c:plotArea></c:chart></c:chartSpace>'
        call picture_decode(d, xml, 200.0, 100.0, img, status)
        call check(status == 0 .and. img%width > 100, "a chart is drawn")
        if (status /= 0) return
        call image_convert(img, 4)
        lo_left = 0
        hi_right = 0
        do j = 1, img%height
            do i = 1, img%width
                if (iand(int(img%pixels(1, i, j)), 255) < 200 .or. iand(int(img%pixels(2, i, j)), 255) > 80 .or. &
                    iand(int(img%pixels(4, i, j)), 255) < 200) cycle
                if (i < img%width / 2 .and. j > img%height / 2) lo_left = lo_left + 1
                if (i > img%width / 2 .and. j < img%height / 2) hi_right = hi_right + 1
            end do
        end do
        call check(lo_left > 10 .and. hi_right > 10, "the series rises from left to right in its colour")
    end subroutine check_chart

    function u8(c) result(t)
        !! Code point c (U+0080 to U+FFFF) in UTF-8.
        integer, intent(in) :: c
        character(len=:), allocatable :: t
        if (c < 2048) then
            t = achar(192 + c / 64) // achar(128 + mod(c, 64))
        else
            t = achar(224 + c / 4096) // achar(128 + mod(c / 64, 64)) // achar(128 + mod(c, 64))
        end if
    end function u8

    integer function item_index(lay, text) result(k)
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        do k = 1, lay%n_items
            if (lay%items(k)%kind == ITEM_TEXT .and. lay%items(k)%text == text) return
        end do
        k = 1
    end function item_index

    subroutine check_word_quirks()
        !! Word's rules, with 10 pt Mono text of 5 pt characters and 12 pt lines:
        !! a deleted paragraph mark joins two paragraphs into one line; a column
        !! break moves the text to the next column; a table whose cells have
        !! widths keeps them past the margin; a multiple of line spacing adds
        !! its share of the text's line, not of a picture's; a footnote
        !! referenced in a table cell goes to the cell's page; a list label left
        !! of its cell is not drawn; a VML picture takes its style's size,
        !! w:position lowers it, and one past the page's edge is cut there; a floating table stands at
        !! its place beside the text; a line of spaces is as high as the mark;
        !! a word that does not fit breaks at a hyphenation point; a justified
        !! line shrinks its spaces by up to a fifth to take another word; a
        !! chain of paragraphs kept together that is taller than a page breaks;
        !! spaces after a full line open no line; HTML's automatic spacing is
        !! 14 pt, none at a page's top.
        type(docx_t) :: d
        type(layout_t) :: lay
        integer :: i, k, labels
        real :: x_pic, w_pic, crop_l, y1, y2
        logical :: there
        character(len=:), allocatable :: chain
        character(len=:), allocatable :: cell, tbl, body
        call layout(docx('<w:p><w:pPr><w:rPr><w:del w:id="1" w:author="a"/></w:rPr></w:pPr><w:r>' // &
            '<w:t>ab</w:t></w:r></w:p>' // para("cd"), "Mono"), d, lay)
        call check(abs(item_y(lay, "cd") - item_y(lay, "ab")) < 1.0e-3 .and. &
            abs(item_x(lay, "cd") - (72.0 + 10.0)) < 1.0e-3, "a deleted paragraph mark joins the paragraphs")
        call layout(docx(para("left") // '<w:p><w:r><w:br w:type="column"/><w:t>right</w:t></w:r></w:p>', &
            "Mono", sect='<w:sectPr><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" ' // &
            'w:right="1440" w:bottom="1440" w:left="1440"/><w:cols w:num="2" w:space="720"/></w:sectPr>'), d, lay)
        call check(abs(item_x(lay, "right") - (72.0 + 216.0 + 36.0)) < 1.0e-3 .and. &
            abs(item_y(lay, "right") - item_y(lay, "left")) < 1.0e-3, "a column break starts the next column")
        cell = '<w:tc><w:tcPr><w:tcW w:w="6000" w:type="dxa"/></w:tcPr>' // para("x") // '</w:tc>'
        tbl = '<w:tbl><w:tblPr><w:tblW w:w="0" w:type="auto"/></w:tblPr><w:tblGrid><w:gridCol ' // &
            'w:w="6000"/><w:gridCol w:w="6000"/></w:tblGrid><w:tr>' // cell // &
            '<w:tc><w:tcPr><w:tcW w:w="6000" w:type="dxa"/></w:tcPr>' // para("y") // '</w:tc></w:tr></w:tbl>'
        call layout(docx(tbl, "Mono"), d, lay)
        call check(item_x(lay, "y") > 72.0 + 280.0, "a table of cell widths reaches past the margin")
        call layout(parts_docx('<w:p><w:pPr><w:spacing w:line="360" w:lineRule="auto"/></w:pPr><w:r>' // &
            '<w:pict><v:shape style="width:100pt;height:50pt"><v:imagedata r:id="p1"/></v:shape>' // &
            '</w:pict></w:r></w:p>' // para("after")), d, lay)
        x_pic = -1.0
        w_pic = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_IMAGE) then
                w_pic = lay%items(i)%w
                y1 = lay%items(i)%y + lay%items(i)%h
            end if
        end do
        call check(abs(w_pic - 100.0) < 1.0e-3, "a VML picture in its style's width")
        ! the picture's line: 50 pt picture, no descent below a line of
        ! pictures alone, 6 pt of 1.5 lines (Word 2024: a 100 pt picture at 1.5
        ! lines of 13.8 pt text takes 107.25 pt, alone at single lines 100.5)
        y2 = item_y(lay, "after")
        call check(abs(y2 - (72.0 + 50.0 + 6.0 + 8.0)) < 1.0e-3, &
            "line spacing scales the text's line, not the picture")
        ! lowered by 6 pt (w:position -12): the picture 6 pt further below the
        ! text before it than without
        do k = 1, 2
            call layout(parts_docx('<w:p><w:r><w:t>a</w:t></w:r><w:r><w:rPr><w:position w:val="' // &
                trim(merge("0  ", "-12", k == 1)) // '"/></w:rPr><w:pict><v:shape style="width:100pt;' // &
                'height:50pt"><v:imagedata r:id="p1"/></v:shape></w:pict></w:r></w:p>'), d, lay)
            do i = 1, lay%n_items
                if (lay%items(i)%kind == ITEM_IMAGE) y1 = lay%items(i)%y + lay%items(i)%h
            end do
            if (k == 1) y2 = y1 - item_y(lay, "a")
        end do
        call check(abs(y1 - item_y(lay, "a") - y2 - 6.0) < 1.0e-3, "w:position lowers an inline picture")
        ! w:kern 24: kerned from 12 pt on
        call layout(parts_docx('<w:p><w:r><w:rPr><w:kern w:val="24"/><w:sz w:val="24"/></w:rPr><w:t>big ' // &
            '</w:t></w:r><w:r><w:rPr><w:kern w:val="24"/><w:sz w:val="20"/></w:rPr><w:t>small</w:t></w:r></w:p>'), &
            d, lay)
        k = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT) cycle
            if (lay%items(i)%text == "big" .and. lay%items(i)%kern) k = k + 1
            if (lay%items(i)%text == "small" .and. .not. lay%items(i)%kern) k = k + 1
        end do
        call check(k == 2, "w:kern kerns a run from its size on")
        call layout(parts_docx('<w:p><w:r><w:pict><v:shape style="position:absolute;margin-left:-20pt;' // &
            'margin-top:0;width:100pt;height:50pt;mso-position-horizontal-relative:page"><v:imagedata ' // &
            'r:id="p1"/></v:shape></w:pict></w:r></w:p>'), d, lay)
        crop_l = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_IMAGE) then
                x_pic = lay%items(i)%x
                w_pic = lay%items(i)%w
                crop_l = lay%items(i)%crop(1)
            end if
        end do
        call check(abs(x_pic) < 1.0e-3 .and. abs(w_pic - 80.0) < 1.0e-3 .and. abs(crop_l - 0.2) < 1.0e-4, &
            "a picture past the page's edge is cut there")
        call layout(parts_docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc>' // &
            '<w:p><w:r><w:t>cell</w:t></w:r><w:r><w:footnoteReference w:id="2"/></w:r></w:p></w:tc>' // &
            '</w:tr></w:tbl>', footnotes='<w:footnote w:id="2"><w:p><w:r><w:t>noted</w:t></w:r></w:p>' // &
            '</w:footnote>'), d, lay)
        call check(abs(item_y(lay, "noted") - (720.0 - 12.0 + 8.0)) < 1.0e-3, &
            "a footnote referenced in a table cell")
        call layout(parts_docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc>' // &
            '<w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr><w:ind w:left="0"/>' // &
            '</w:pPr><w:r><w:t>item</w:t></w:r></w:p></w:tc></w:tr></w:tbl>' // &
            '<w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr></w:pPr><w:r>' // &
            '<w:t>body</w:t></w:r></w:p>', numbering='<w:abstractNum w:abstractNumId="0"><w:lvl ' // &
            'w:ilvl="0"><w:start w:val="1"/><w:numFmt w:val="decimal"/><w:lvlText w:val="%1."/><w:pPr>' // &
            '<w:ind w:left="720" w:hanging="720"/></w:pPr></w:lvl></w:abstractNum><w:num w:numId="1">' // &
            '<w:abstractNumId w:val="0"/></w:num>'), d, lay)
        labels = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. (lay%items(i)%text == "1." .or. lay%items(i)%text == "2.")) &
                labels = labels + 1
        end do
        call check(labels == 1, "a list label left of its cell is not drawn")
        ! HTML's automatic spacing is not there between items of one list,
        ! but before the paragraph after it (14 pt)
        block
            character(*), parameter :: AUTO = '<w:spacing w:before="100" w:beforeAutospacing="1" ' // &
                'w:after="100" w:afterAutospacing="1"/>'
            character(*), parameter :: ITEM = '<w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr>'
            call layout(parts_docx('<w:p><w:pPr>' // ITEM // AUTO // '</w:pPr><w:r><w:t>one</w:t></w:r></w:p>' // &
                '<w:p><w:pPr>' // ITEM // AUTO // '</w:pPr><w:r><w:t>two</w:t></w:r></w:p>' // &
                '<w:p><w:pPr>' // AUTO // '</w:pPr><w:r><w:t>after</w:t></w:r></w:p>', &
                numbering='<w:abstractNum w:abstractNumId="0"><w:lvl w:ilvl="0"><w:numFmt w:val="bullet"/>' // &
                '<w:lvlText w:val="o"/></w:lvl></w:abstractNum><w:num w:numId="1"><w:abstractNumId ' // &
                'w:val="0"/></w:num>'), d, lay)
            call check(abs(item_y(lay, "after") - item_y(lay, "two") - (item_y(lay, "two") - item_y(lay, "one")) &
                - 14.0) < 1.0e-3, "no automatic spacing between items of one list")
        end block
        ! a Symbol bullet makes its line taller by Symbol's ascent above the
        ! text's top (1.1 against 1.2 - 0.2 of 10 pt), unscaled by the spacing
        call layout(parts_docx('<w:p><w:pPr><w:numPr><w:ilvl w:val="0"/><w:numId w:val="1"/></w:numPr>' // &
            '<w:spacing w:after="0"/></w:pPr><w:r><w:t>first</w:t></w:r></w:p>' // &
            '<w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:t>second</w:t></w:r></w:p>', &
            numbering='<w:abstractNum w:abstractNumId="0"><w:lvl w:ilvl="0"><w:numFmt w:val="bullet"/>' // &
            '<w:lvlText w:val="' // achar(239) // achar(130) // achar(183) // '"/><w:rPr><w:rFonts ' // &
            'w:ascii="Symbol" w:hAnsi="Symbol"/></w:rPr></w:lvl></w:abstractNum><w:num w:numId="1">' // &
            '<w:abstractNumId w:val="0"/></w:num>'), d, lay)
        block
            real :: plain
            plain = item_y(lay, "second")
            call layout(parts_docx('<w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:t>first</w:t></w:r>' // &
                '</w:p><w:p><w:pPr><w:spacing w:after="0"/></w:pPr><w:r><w:t>second</w:t></w:r></w:p>'), d, lay)
            call check(abs(plain - item_y(lay, "second") - 0.1 * 10.0) < 1.0e-3, &
                "a Symbol bullet's line is taller by Symbol's ascent above the text")
        end block
        ! a table floating at 360 pt from the page's left and 72 pt from its
        ! top leaves the text where it was
        call layout(docx('<w:tbl><w:tblPr><w:tblpPr w:vertAnchor="page" w:horzAnchor="page" ' // &
            'w:tblpX="7200" w:tblpY="1440"/><w:tblCellMar><w:left w:w="0" w:type="dxa"/></w:tblCellMar>' // &
            '</w:tblPr><w:tblGrid><w:gridCol w:w="1440"/></w:tblGrid><w:tr><w:tc>' // para("cell") // &
            '</w:tc></w:tr></w:tbl>' // para("body"), "Mono"), d, lay)
        call check(abs(item_x(lay, "cell") - 360.0) < 1.0e-3 .and. abs(item_y(lay, "cell") - 80.0) < 1.0e-3, &
            "a floating table at its place")
        call check(abs(item_y(lay, "body") - 80.0) < 1.0e-3, "text beside a floating table")
        ! HTML's automatic spacing: none at the page's top, 14 pt between
        call layout(docx(para("one", '<w:spacing w:beforeAutospacing="1" w:afterAutospacing="1"/>') // &
            para("two", '<w:spacing w:beforeAutospacing="1" w:afterAutospacing="1"/>'), "Mono"), d, lay)
        call check(abs(item_y(lay, "one") - 80.0) < 1.0e-3 .and. abs(item_y(lay, "two") - (80.0 + 12.0 + 14.0)) &
            < 1.0e-3, "HTML's automatic spacing, none at the page's top")
        ! with the setting that switches it off, the spaces given count
        call layout(parts_docx(para("one", '<w:spacing w:before="100" w:after="100" w:beforeAutospacing="1" ' // &
            'w:afterAutospacing="1"/>') // para("two", '<w:spacing w:before="100" w:after="100" ' // &
            'w:beforeAutospacing="1" w:afterAutospacing="1"/>'), settings='<w:compat>' // &
            '<w:doNotUseHTMLParagraphAutoSpacing/></w:compat>'), d, lay)
        call check(abs(item_y(lay, "two") - item_y(lay, "one") - (12.0 + 5.0)) < 1.0e-3, &
            "automatic spacing switched off by the settings")
        ! a table in the flow beside a floating one it meets (Word 2024: the
        ! same top, to its right)
        call layout(docx('<w:tbl><w:tblPr><w:tblpPr w:vertAnchor="page" w:horzAnchor="page" w:tblpX="1440" ' // &
            'w:tblpY="1440"/></w:tblPr><w:tblGrid><w:gridCol w:w="2000"/></w:tblGrid><w:tr><w:tc>' // &
            para("float") // para("more") // '</w:tc></w:tr></w:tbl><w:tbl><w:tblGrid><w:gridCol w:w="9000"/>' // &
            '</w:tblGrid><w:tr><w:tc>' // para("inline") // '</w:tc></w:tr></w:tbl>' // para("end"), "Mono"), d, lay)
        call check(abs(item_y(lay, "inline") - item_y(lay, "float")) < 1.0e-3 .and. &
            item_x(lay, "inline") > item_x(lay, "float") + 90.0, "a table in the flow beside a floating table")
        ! a row's border line of 1 pt adds to its height, in Word 2007 and
        ! 2013 modes alike (Word 2024: 12.5 pt between rows of 11.5 pt lines)
        tbl = '<w:tbl><w:tblPr><w:tblBorders><w:top w:val="single" w:sz="8"/><w:insideH w:val="single" ' // &
            'w:sz="8"/></w:tblBorders><w:tblCellMar><w:top w:w="0" w:type="dxa"/><w:bottom w:w="0" ' // &
            'w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc>' // &
            para("r1") // '</w:tc></w:tr><w:tr><w:tc>' // para("r2") // '</w:tc></w:tr></w:tbl>' // para("end")
        call layout(docx(tbl, "Mono"), d, lay)
        call check(abs(item_y(lay, "r2") - item_y(lay, "r1") - 13.0) < 1.0e-3, "a border's width in the row, Word 2007")
        call layout(parts_docx(tbl, settings='<w:compat><w:compatSetting w:name="compatibilityMode" ' // &
            'w:uri="http://schemas.microsoft.com/office/word" w:val="15"/></w:compat>'), d, lay)
        call check(abs(item_y(lay, "r2") - item_y(lay, "r1") - 13.0) < 1.0e-3, "a border's width in the row, Word 2013")
        ! a row of at least 20 pt grows by its line, one of exactly 20 pt not,
        ! and the line below the last row takes its own room (Word 2024: 23,
        ! 20 and 3 pt with 3 pt lines)
        tbl = '<w:tbl><w:tblPr><w:tblBorders><w:top w:val="single" w:sz="24"/><w:insideH w:val="single" ' // &
            'w:sz="24"/><w:bottom w:val="single" w:sz="24"/></w:tblBorders></w:tblPr><w:tblGrid><w:gridCol ' // &
            'w:w="4000"/></w:tblGrid><w:tr><w:trPr><w:trHeight w:val="400"/></w:trPr><w:tc>' // para("r1") // &
            '</w:tc></w:tr><w:tr><w:trPr><w:trHeight w:val="400" w:hRule="exact"/></w:trPr><w:tc>' // &
            para("r2") // '</w:tc></w:tr><w:tr><w:tc>' // para("r3") // '</w:tc></w:tr></w:tbl>' // para("end")
        call layout(docx(tbl, "Mono"), d, lay)
        call check(abs(item_y(lay, "r2") - item_y(lay, "r1") - 23.0) < 1.0e-3 .and. &
            abs(item_y(lay, "r3") - item_y(lay, "r2") - 20.0) < 1.0e-3 .and. &
            abs(item_y(lay, "end") - item_y(lay, "r3") - 15.0) < 1.0e-3, &
            "rows of at least and of exactly a height with their lines, the last line below")
        ! an empty paragraph after a nested table at a cell's end takes no room
        ! (Word 2024: the next row one line below the nested table's last)
        tbl = '<w:tbl><w:tblGrid><w:gridCol w:w="2000"/></w:tblGrid><w:tr><w:tc>' // para("n1") // &
            '</w:tc></w:tr></w:tbl>'
        call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc>' // tbl // &
            '<w:p/></w:tc></w:tr><w:tr><w:tc>' // para("r2") // '</w:tc></w:tr></w:tbl>', "Mono"), d, lay)
        call check(abs(item_y(lay, "r2") - item_y(lay, "n1") - 12.0) < 1.0e-3, &
            "an empty paragraph after a nested table at a cell's end takes no room")
        ! characters at half their width (w:w 50) take half the room
        call layout(docx('<w:p><w:r><w:t xml:space="preserve">abcd </w:t></w:r><w:r><w:rPr><w:w w:val="50"/>' // &
            '</w:rPr><w:t>efgh</w:t></w:r></w:p>', "Mono"), d, lay)
        call check(abs(lay%items(item_index(lay, "efgh"))%w - 0.5 * lay%items(item_index(lay, "abcd"))%w) < 1.0e-3 &
            .and. abs(lay%items(item_index(lay, "efgh"))%scale - 0.5) < 1.0e-6, "characters at half their width")
        ! contextual spacing drops the space at a cell's top and bottom (Word
        ! 2024: a row of one such paragraph with 8 pt before and after is one
        ! line high)
        call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc>' // &
            para("c1", '<w:contextualSpacing/><w:spacing w:before="160" w:after="160"/>') // '</w:tc></w:tr>' // &
            '<w:tr><w:tc>' // para("c2") // '</w:tc></w:tr></w:tbl>', "Mono"), d, lay)
        call check(abs(item_y(lay, "c2") - item_y(lay, "c1") - 12.0) < 1.0e-3, &
            "contextual spacing at a cell's top and bottom")
        ! the leading of a multiple below the page's last line may reach past
        ! the margin (Word 2024: 21 lines of 2.5 lines' spacing on a page with
        ! room for 20.8)
        body = ""
        do k = 1, 30
            body = body // para("line", '<w:spacing w:line="600" w:lineRule="auto"/>')
        end do
        call layout(docx(body, "Mono"), d, lay)
        labels = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. lay%items(i)%page /= 1) cycle
            if (lay%items(i)%text == "line") labels = labels + 1
        end do
        call check(labels == 22, "a multiple's leading past the bottom margin")
        ! before Word 2013 a 100 % table's cell text spans the text width, its
        ! cell margins outside (Word 2024: 464.3 pt wide on 453.5 pt of text)
        call layout(docx('<w:tbl><w:tblPr><w:tblW w:w="5000" w:type="pct"/><w:tblCellMar><w:left w:w="108" ' // &
            'w:type="dxa"/><w:right w:w="108" w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblGrid><w:gridCol ' // &
            'w:w="9000"/></w:tblGrid><w:tr><w:tc>' // para("right", '<w:jc w:val="right"/>') // '</w:tc></w:tr>' // &
            '</w:tbl>', "Mono"), d, lay)
        i = item_index(lay, "right")
        call check(abs(lay%items(i)%x + lay%items(i)%w - 540.0) < 0.01, "a 100 % table's text spans the margins")
        ! before Word 2013 a floating table's first cell text, not its edge,
        ! stands at its position (Word 2024: 71.25 pt at the 72 pt margin)
        call layout(docx('<w:tbl><w:tblPr><w:tblpPr w:vertAnchor="text" w:tblpY="1"/><w:tblCellMar><w:left ' // &
            'w:w="108" w:type="dxa"/></w:tblCellMar></w:tblPr><w:tblGrid><w:gridCol w:w="3000"/></w:tblGrid>' // &
            '<w:tr><w:tc>' // para("floating") // '</w:tc></w:tr></w:tbl>' // para("end"), "Mono"), d, lay)
        call check(abs(item_x(lay, "floating") - 72.0) < 0.01, "a floating table's text at its position")
        ! a large space between words leaves the line's height alone
        call layout(docx('<w:p><w:r><w:t>abc</w:t></w:r><w:r><w:rPr><w:sz w:val="40"/></w:rPr><w:t xml:space=' // &
            '"preserve"> </w:t></w:r><w:r><w:t>def</w:t></w:r></w:p>' // para("next"), "Mono"), d, lay)
        call check(abs(item_y(lay, "next") - item_y(lay, "abc") - 12.0) < 1.0e-3, "spaces leave the line's height alone")
        ! a line breaks after a hyphen that ends a run (Word 2024)
        call layout(docx('<w:p><w:r><w:t xml:space="preserve">' // repeat("xxxx ", 17) // 'yab</w:t></w:r><w:r>' // &
            '<w:t>c-</w:t></w:r><w:r><w:t>rest</w:t></w:r></w:p>', "Mono"), d, lay)
        call check(item_y(lay, "rest") > item_y(lay, "c-") + 1.0, "a line breaks after a hyphen ending a run")
        ! a page break in a table cell is ignored, the text after it goes on
        ! in the same line (Word 2024)
        call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc><w:p><w:r>' // &
            '<w:t xml:space="preserve">a </w:t><w:br w:type="page"/><w:t>b</w:t></w:r></w:p></w:tc></w:tr></w:tbl>' // &
            para("end"), "Mono"), d, lay)
        call check(abs(item_y(lay, "b") - item_y(lay, "a")) < 1.0e-3 .and. size(lay%pages) == 1, &
            "a page break in a table cell is ignored")
        ! a line of only a page break is as high as the paragraph mark, not as
        ! its run (Word 2024: 9 pt mark, 11 pt run)
        do k = 1, 2
            call layout(docx('<w:tbl><w:tblGrid><w:gridCol w:w="4000"/></w:tblGrid><w:tr><w:tc><w:p><w:pPr>' // &
                '<w:rPr><w:sz w:val="18"/></w:rPr></w:pPr>' // trim(merge('<w:r><w:rPr><w:sz w:val="40"/>' // &
                '</w:rPr><w:br w:type="page"/></w:r>', repeat(' ', 65), k == 1)) // '</w:p></w:tc></w:tr>' // &
                '</w:tbl>' // para("end"), "Mono"), d, lay)
            if (k == 1) y1 = item_y(lay, "end")
        end do
        call check(abs(item_y(lay, "end") - y1) < 1.0e-3, "a line of a page break as high as its paragraph mark")
        ! spaces after a full line stand past its end and open no line
        call layout(docx('<w:p><w:r><w:t xml:space="preserve">' // repeat("a", 93) // ' </w:t></w:r><w:r>' // &
            '<w:t xml:space="preserve">  </w:t></w:r></w:p>' // para("after"), "Mono"), d, lay)
        call check(abs(item_y(lay, "after") - (72.0 + 12.0 + 8.0)) < 1.0e-3, "spaces past a line's end")
        ! a line of nothing but a space is as high as its 3 pt paragraph mark
        call layout(docx('<w:p><w:pPr><w:rPr><w:sz w:val="6"/></w:rPr></w:pPr><w:r><w:t xml:space=' // &
            '"preserve"> </w:t></w:r></w:p>' // para("next"), "Mono"), d, lay)
        call check(abs(item_y(lay, "next") - (72.0 + 3.6 + 8.0)) < 1.0e-3, "a line of spaces")
        ! 19 words of 20 pt with 5 pt spaces need 470 pt, 2 pt more than the
        ! line has: a justified line takes them all by shrinking its spaces
        call layout(parts_docx('<w:p><w:pPr><w:jc w:val="both"/></w:pPr><w:r><w:t>' // words19() // &
            ' last</w:t></w:r></w:p>', settings='<w:compat><w:compatSetting w:name="compatibilityMode" ' // &
            'w:uri="http://schemas.microsoft.com/office/word" w:val="15"/></w:compat>'), d, lay)
        call check(abs(item_y(lay, "w19a") - item_y(lay, "w01a")) < 1.0e-3 .and. item_y(lay, "last") > &
            item_y(lay, "w01a") .and. item_x(lay, "w19a") + 20.0 <= 72.0 + 468.0 + 1.0e-3, &
            "a justified line shrinks its spaces to take another word")
        ! 60 paragraphs kept with the next, more than a page of 54 lines,
        ! break where the page ends
        chain = ""
        do i = 1, 60
            chain = chain // para("k" // itoa_t(i), '<w:keepNext/>')
        end do
        call layout(docx(chain // para("end"), "Mono"), d, lay)
        call check(item_page(lay, "k8") == 1 .and. item_page(lay, "k54") == 1 .and. item_page(lay, "k55") == 2, &
            "a chain of kept paragraphs taller than a page breaks at the page's end")
        ! 17 words of 25 pt leave 43 pt for "hyphenation", which breaks as
        ! "hyphen-" where an English hyphenation dictionary is installed
        inquire (file="/usr/share/hyphen/hyph_en_US.dic", exist=there)
        if (there) then
            call layout(parts_docx('<w:p><w:r><w:rPr><w:lang w:val="en-US"/></w:rPr><w:t>' // &
                repeat("aaaa ", 17) // 'hyphenation</w:t></w:r></w:p>', settings='<w:autoHyphenation/>'), &
                d, lay)
            call check(item_x(lay, "hyphen") > 0.0 .and. abs(item_x(lay, "-") - (item_x(lay, "hyphen") + 30.0)) &
                < 1.0e-3 .and. item_y(lay, "ation") > item_y(lay, "hyphen"), "a word hyphenated at the line's end")
        end if
    end subroutine check_word_quirks

    integer function item_page(lay, text) result(p)
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        integer :: i
        p = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == text) p = lay%items(i)%page
        end do
    end function item_page

    function itoa_t(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=12) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa_t

    function words19() result(s)
        !! "w01a w02a ... w19a".
        character(len=:), allocatable :: s
        character(len=4) :: w
        integer :: k
        s = ""
        do k = 1, 19
            write (w, '(a, i2.2, a)') "w", k, "a"
            if (k > 1) s = s // " "
            s = s // w
        end do
    end function words19

    real function item_x(lay, text) result(x)
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        integer :: i
        x = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == text) x = lay%items(i)%x
        end do
    end function item_x

    real function item_size(lay, text) result(sz)
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        integer :: i
        sz = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == text) sz = lay%items(i)%size
        end do
    end function item_size

    real function item_y(lay, text) result(y)
        type(layout_t), intent(in) :: lay
        character(*), intent(in) :: text
        integer :: i
        y = -1.0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == text) y = lay%items(i)%y
        end do
    end function item_y

    function header_text(lay, page) result(t)
        !! The header's words on `page` (items above the top margin), joined by spaces.
        type(layout_t), intent(in) :: lay
        integer, intent(in) :: page
        character(len=:), allocatable :: t
        integer :: i
        t = ""
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_TEXT .or. lay%items(i)%page /= page) cycle
            if (lay%items(i)%y > 70.0) cycle
            if (len(t) > 0) t = t // " "
            t = t // lay%items(i)%text
        end do
    end function header_text

    subroutine check_columns_and_anchors()
        !! A title, then a continuous section of two columns of 9 pt gap:
        !! 60 lines fill the first column below the title and go on in the
        !! second at the same top. An anchored picture wrapped top and bottom
        !! sits at the page's right edge and moves its paragraph's text below.
        use office_cli, only: docx_command
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: body, out
        type(status_t) :: st
        type(fixed_t) :: fm
        integer :: k, i, col2
        real :: top1, top2, xpic, ytext
        logical :: fill_ok
        body = para("Title") // '<w:p><w:pPr><w:sectPr><w:type w:val="nextPage"/></w:sectPr></w:pPr></w:p>'
        do k = 1, 60
            body = body // para("c" // repeat("x", mod(k, 3)))
        end do
        call layout(docx(body, "Mono", sect='<w:sectPr><w:type w:val="continuous"/><w:cols ' // &
            'w:num="2" w:space="180"/><w:pgSz w:w="12240" w:h="15840"/><w:pgMar w:top="1440" ' // &
            'w:right="1440" w:bottom="1440" w:left="1440"/></w:sectPr>'), d, lay)
        call check(size(lay%pages) == 1, "a continuous section stays on the page")
        col2 = 0
        top1 = huge(1.0)
        top2 = huge(1.0)
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind /= ITEM_TEXT .or. it%para < 3) cycle
                if (abs(it%x - 72.0) < 1.0e-3) top1 = min(top1, it%y)
                if (abs(it%x - (72.0 + (468.0 - 9.0) / 2.0 + 9.0)) < 1.0e-3) then
                    col2 = col2 + 1
                    top2 = min(top2, it%y)
                end if
            end associate
        end do
        call check(col2 > 0 .and. abs(top1 - top2) < 1.0e-3, &
            "the second column starts at the first column's top, below the title")
        ! an empty paragraph that only carries the break to a continuous
        ! section takes no room, its spacing neither
        call layout(docx(para("X") // '<w:p><w:pPr><w:spacing w:after="480"/><w:sectPr/></w:pPr></w:p>' // &
            para("Y"), "Mono", sect='<w:sectPr><w:type w:val="continuous"/></w:sectPr>'), d, lay)
        top1 = item_y(lay, "Y")
        call layout(docx(para("X") // para("Y"), "Mono", sect='<w:sectPr><w:type w:val="continuous"/></w:sectPr>'), &
            d, lay)
        call check(top1 > 0.0 .and. abs(top1 - item_y(lay, "Y")) < 1.0e-3, &
            "an empty section break paragraph before a continuous section takes no room")
        ! ten lines in two columns before a continuous section break: five in
        ! each, and the next section starts below the fifth
        body = ""
        do k = 1, 9
            body = body // para("x")
        end do
        body = body // '<w:p><w:pPr><w:sectPr><w:cols w:num="2" w:space="180"/><w:pgSz w:w="12240" ' // &
            'w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440"/>' // &
            '</w:sectPr></w:pPr><w:r><w:t>x</w:t></w:r></w:p>' // para("after")
        call layout(docx(body, "Mono", sect='<w:sectPr><w:type w:val="continuous"/><w:pgSz ' // &
            'w:w="12240" w:h="15840"/><w:pgMar w:top="1440" w:right="1440" w:bottom="1440" ' // &
            'w:left="1440"/></w:sectPr>'), d, lay)
        col2 = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "x" .and. lay%items(i)%x > 200.0) &
                col2 = col2 + 1
        end do
        call check(col2 == 5, "balanced columns hold five lines each")
        call check(abs(item_y(lay, "after") - (72.0 + 5.0 * 12.0 + 8.0)) < 1.0e-3, &
            "the next section starts below the balanced columns")
        call layout(docx('<w:p><w:r><w:drawing><wp:anchor xmlns:wp="http://schemas.openxmlformats.org/' // &
            'drawingml/2006/wordprocessingDrawing"><wp:positionH relativeFrom="page"><wp:align>right' // &
            '</wp:align></wp:positionH><wp:positionV relativeFrom="paragraph"><wp:posOffset>0' // &
            '</wp:posOffset></wp:positionV><wp:extent cx="1270000" cy="635000"/><wp:wrapTopAndBottom/>' // &
            '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData>' // &
            '<a:blip r:embed="rId9" xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/' // &
            'relationships"/><a:srcRect l="50000"/><a:spPr><a:ln w="12700"><a:solidFill><a:srgbClr ' // &
            'val="FF0000"/></a:solidFill></a:ln></a:spPr></a:graphicData></a:graphic></wp:anchor>' // &
            '</w:drawing></w:r>' // &
            '<w:r><w:t>below</w:t></w:r></w:p>', "Mono"), d, lay)
        xpic = -1.0
        ytext = -1.0
        k = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_IMAGE) call check(abs(lay%items(i)%crop(1) - 0.5) < 1.0e-6, &
                "a picture keeps its crop")
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'FF0000')) k = k + 1
            if (lay%items(i)%kind == ITEM_IMAGE) xpic = lay%items(i)%x
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "below") ytext = lay%items(i)%y
        end do
        call check(abs(xpic - (612.0 - 100.0)) < 1.0e-3, "an anchored picture aligned right on the page")
        call check(k == 4, "a picture's outline on its four edges")
        call check(abs(ytext - (72.0 + 50.0 + 8.0)) < 1.0e-3, "text below a picture wrapped top and bottom")
        ! a text box 100 by 50 pt at the margin plus 10 pt, green, insets 0 and 7.2/3.6 pt
        call layout(docx('<w:p><w:r><w:drawing><wp:anchor xmlns:wp="http://schemas.openxmlformats.org/' // &
            'drawingml/2006/wordprocessingDrawing"><wp:positionH relativeFrom="margin"><wp:posOffset>' // &
            '127000</wp:posOffset></wp:positionH><wp:positionV relativeFrom="page"><wp:posOffset>' // &
            '1270000</wp:posOffset></wp:positionV><wp:extent cx="1270000" cy="635000"/><wp:wrapNone/>' // &
            '<a:graphic xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main"><a:graphicData>' // &
            '<wps:wsp xmlns:wps="http://schemas.microsoft.com/office/word/2010/wordprocessingShape">' // &
            '<wps:spPr><a:solidFill><a:srgbClr val="00FF00"/></a:solidFill></wps:spPr><wps:txbx>' // &
            '<w:txbxContent><w:p><w:r><w:t>boxed</w:t></w:r></w:p></w:txbxContent></wps:txbx>' // &
            '<wps:bodyPr lIns="0"/></wps:wsp></a:graphicData></a:graphic></wp:anchor></w:drawing></w:r>' // &
            '<w:r><w:t>main</w:t></w:r></w:p>', "Mono"), d, lay)
        xpic = -1.0
        ytext = -1.0
        fill_ok = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'00FF00')) &
                fill_ok = abs(lay%items(i)%x - 82.0) < 1.0e-3 .and. abs(lay%items(i)%y - 100.0) < 1.0e-3
            if (lay%items(i)%kind == ITEM_TEXT .and. lay%items(i)%text == "boxed") then
                xpic = lay%items(i)%x
                ytext = lay%items(i)%y
            end if
        end do
        call check(fill_ok, "a text box's fill at its anchored place")
        call check(abs(xpic - 82.0) < 1.0e-3 .and. abs(ytext - (100.0 + 3.6 + 8.0)) < 1.0e-3, &
            "a text box's text inside its insets")
        ! the layout report: index, page, baseline, lines, last page, letters
        ! and digits, line top
        call write_file(dir // "/report.docx", docx(para("ab cd") // para(""), "Mono"), st)
        call docx_command("layout", dir // "/report.docx", "", .false., fm, out, st)
        call check(st%ok() .and. index(out, "1" // achar(9) // "1" // achar(9) // "80.00" // achar(9) // &
            "1" // achar(9) // "1" // achar(9) // "4" // achar(9) // "72.00" // achar(9) // "1" // achar(10)) == 1 &
            .and. &
            index(out, "pages" // achar(9) // "1" // achar(10)) > 0, "layout report of a paragraph")
    end subroutine check_columns_and_anchors

    subroutine check_table_pages()
        !! A table as pandoc writes it: its style draws only the line under the
        !! header row; one row of 80 lines splits over two pages, and the
        !! header row repeats on the second.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: long
        integer :: i, k, head_pages(2), long_pages(2), lines
        real :: head_bottom, rule
        rule = 0.0
        long = ""
        do k = 1, 80
            long = long // para("line")
        end do
        call layout(docx('<w:tbl><w:tblPr><w:tblStyle w:val="Table"/><w:tblW w:type="pct" ' // &
            'w:w="5000"/><w:tblLook w:firstRow="1"/></w:tblPr><w:tblGrid><w:gridCol w:w="2000"/>' // &
            '<w:gridCol w:w="2000"/></w:tblGrid>' // &
            '<w:tr><w:trPr><w:tblHeader/></w:trPr><w:tc>' // para("Head") // '</w:tc><w:tc>' // &
            para("Col") // '</w:tc></w:tr><w:tr><w:tc>' // long // '</w:tc><w:tc>' // para("x") // &
            '</w:tc></w:tr></w:tbl>', "Mono", '<w:style w:type="table" w:styleId="Table">' // &
            '<w:tblStylePr w:type="firstRow"><w:tcPr><w:tcBorders><w:bottom w:val="single" ' // &
            'w:sz="8"/></w:tcBorders></w:tcPr></w:tblStylePr></w:style>'), d, lay)
        call check(size(lay%pages) == 2, "the long row continues on a second page")
        head_pages = 0
        long_pages = 0
        lines = 0
        head_bottom = 72.0 + 12.0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind == ITEM_TEXT .and. it%text == "Head") head_pages(it%page) = 1
                if (it%kind == ITEM_TEXT .and. it%text == "line") then
                    long_pages(it%page) = 1
                    lines = lines + 1
                end if
                if (it%kind == ITEM_RECT .and. it%page == 1) then
                    call check(abs(it%h - 1.0) < 1.0e-3 .and. abs(it%y + 0.5 * it%h - head_bottom) < &
                        1.0e-3, "the only lines on page 1 are 1 pt lines under the header row")
                    rule = rule + it%w - it%h
                end if
            end associate
        end do
        ! the 100 % table spans the text width and its 5.4 pt cell margins
        ! before Word 2013 (Word 2024: 464.3 pt on 453.5 pt of text)
        call check(abs(rule - 478.8) < 1.0e-3, "the header's line spans the text width and the cell margins")
        call check(all(head_pages == 1), "the header row repeats on the second page")
        call check(all(long_pages == 1) .and. lines == 80, "the long row splits between lines")
    end subroutine check_table_pages

    subroutine check_enter_and_typing_format()
        !! Enter at the end of a heading begins a paragraph of its next style;
        !! Bold with nothing selected makes the text typed next bold.
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: j
        logical :: bold
        character(len=40), allocatable :: names(:)
        call write_file(dir // "/next.docx", docx(para("Title", '<w:pStyle w:val="Heading1"/>'), "Mono", &
            '<w:style w:type="paragraph" w:default="1" w:styleId="Normal"><w:name w:val="Normal"/></w:style>' // &
            '<w:style w:type="paragraph" w:styleId="Heading1"><w:name w:val="heading 1"/>' // &
            '<w:next w:val="Normal"/></w:style>'), st)
        call k%open(dir // "/next.docx", st)
        if (.not. st%ok()) return
        call docx_kind_caret(k, 1, 5)
        call docx_kind_edit(k, "split", "")
        call check(k%doc%n_paras == 2, "Enter begins a paragraph")
        if (k%doc%n_paras == 2) call check(trim(k%doc%paras(2)%pp%style) /= "Heading1", &
            "after a heading of its next style: " // trim(k%doc%paras(2)%pp%style))
        call k%run("format.bold", st)
        call docx_kind_edit(k, "type", "B")
        call docx_kind_edit(k, "type", "c")
        bold = .false.
        do j = k%doc%paras(2)%first_run, k%doc%paras(2)%first_run + k%doc%paras(2)%n_runs - 1
            if (allocated(k%doc%runs(j)%text)) then
                if (index(k%doc%runs(j)%text, "B") > 0) bold = k%doc%runs(j)%rp%bold == 1
            end if
        end do
        call check(doc_para_text(k%doc, 2) == "Bc" .and. bold, "Bold with nothing selected: the typed text bold")
        ! the style list: Word's quick styles, the caret's paragraph Normal
        call docx_kind_styles(k, names, j)
        call check(size(names) >= 6 .and. j == 1, "the style list with Normal chosen")
        call docx_kind_caret(k, 1, 0)
        call docx_kind_styles(k, names, j)
        call check(j == findloc(names, "Heading 1", 1), "the heading's style shown as Word names it")
        call k%run("format.style:Title", st)
        call check(trim(k%doc%paras(1)%pp%style) == "Title", "a style chosen by its name: " // &
            trim(k%doc%paras(1)%pp%style))
    end subroutine check_enter_and_typing_format

    subroutine check_keep_next_spacing()
        !! A heading kept with the next paragraph and 60 pt of space above it
        !! is never left alone at a page's foot: for every filling of the page
        !! before it, the heading and the next paragraph's first line share a
        !! page, its space above counted when the two are measured together.
        type(docx_t) :: d
        type(layout_t) :: lay
        character(len=:), allocatable :: fill
        integer :: n, k, i, heading_page, next_page
        logical :: apart
        apart = .false.
        do n = 44, 56
            fill = ""
            do k = 1, n
                fill = fill // para("line")
            end do
            call layout(docx(fill // para("Heading", '<w:keepNext/><w:spacing w:before="1200"/>') // &
                para("next"), "Mono"), d, lay)
            heading_page = 0
            next_page = 0
            do i = 1, lay%n_items
                if (lay%items(i)%kind /= ITEM_TEXT) cycle
                if (lay%items(i)%text == "Heading") heading_page = lay%items(i)%page
                if (lay%items(i)%text == "next") next_page = lay%items(i)%page
            end do
            if (heading_page /= next_page) apart = .true.
        end do
        call check(.not. apart, "a kept heading stays with the next paragraph, its space above counted")
    end subroutine check_keep_next_spacing

    subroutine check_terminal_cells()
        !! A document measured as a terminal shows it: a character a column, a
        !! paragraph's lines on consecutive rows from column 0 and no wider than
        !! the text's 78 columns, and a numbered rule before the second page.
        use office_measure, only: ui_measurer_t, in_cells
        use office_cells, only: cell_map_t, cell_map, cell_paint
        use iso_fortran_env, only: int32
        type(docx_t) :: d
        type(layout_t) :: lay
        type(status_t) :: st
        type(ui_measurer_t) :: m
        type(cell_map_t) :: map
        character(len=:), allocatable :: long
        integer(int32), allocatable :: cp(:), fg(:), bg(:), at(:)
        integer :: i, k, lo, hi, widest, last_row, nr
        long = ""
        do k = 1, 40
            long = long // "abcd "
        end do
        call docx_open(docx(para(long) // para("next") // '<w:p><w:r><w:br w:type="page"/></w:r></w:p>' // &
            para("last"), "Mono"), d, st)
        call check(st%ok(), "the terminal's document opens")
        in_cells = .true.
        call layout_document(d, m, lay)
        in_cells = .false.
        call cell_map(lay, map)
        lo = huge(1)
        hi = 0
        widest = 0
        last_row = 0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind /= ITEM_TEXT) cycle
                if (index(it%text, "abcd") > 0) then
                    lo = min(lo, map%row(i))
                    hi = max(hi, map%row(i))
                    widest = max(widest, map%col(i) + len_trim(it%text))
                    if (map%row(i) == lo) call check(map%col(i) >= 0, "a line starts at or after column 0")
                end if
                if (it%text == "last") last_row = map%row(i)
            end associate
        end do
        call check(hi - lo == 2, "200 characters in 78 columns: three lines on consecutive rows")
        call check(widest <= 78 .and. widest >= 70, "a terminal line as wide as the text's columns")
        call check(last_row > 0, "the second page's text has a row")
        if (last_row > 0) call check(any(map%row_page(1:last_row) == -2), "a rule before the second page")
        nr = map%rows
        allocate (cp(80 * nr), fg(80 * nr), bg(80 * nr), at(80 * nr))
        call cell_paint(lay, map, 0, 0, 80, nr, cp, fg, bg, at)
        call check(cp((lo - 1) * 80 + 1) == iachar("a") .and. cp((lo - 1) * 80 + 5) == iachar(" "), &
            "the first line's characters in its cells")
    end subroutine check_terminal_cells

    subroutine check_lists_tables_breaks()
        type(docx_t) :: d
        type(layout_t) :: lay
        integer(int8), allocatable :: bytes(:)
        integer :: i, label, cell2, after
        call docx_sample(bytes)
        call layout(bytes, d, lay)
        call check(size(lay%pages) == 2, "the sample's page break gives two pages")
        label = 0
        cell2 = 0
        after = 0
        do i = 1, lay%n_items
            associate (it => lay%items(i))
                if (it%kind /= ITEM_TEXT) cycle
                if (it%text == "1." .and. it%run == 0) label = i
                if (it%text == "Unit") cell2 = i
                if (it%text == "After") after = i
            end associate
        end do
        call check(label > 0, "the first list label is laid out")
        if (label > 0) call check(abs(lay%items(label)%x - (1417.0 + 720.0 - 360.0) / 20.0) < 1.0e-3, &
            "the label hangs at left indent minus hanging")
        call check(cell2 > 0, "the second cell's text is laid out")
        ! without a compatibility mode of Word 2013 the table's edge sits one
        ! cell margin left of the text margin, so cell text aligns with body text
        if (cell2 > 0) call check(abs(lay%items(cell2)%x - (1417.0 + 3000.0) / 20.0) < 1.0e-3, &
            "a cell's text starts at its grid column, the table outdented by the cell margin")
        call check(after > 0, "text after the page break is laid out")
        if (after > 0) call check(lay%items(after)%page == 2, "text after a page break is on page 2")
        call check(count(lay%items(1:lay%n_items)%kind == ITEM_RECT) >= 8, "table borders are drawn")
    end subroutine check_lists_tables_breaks

    subroutine check_cli()
        type(ui_measurer_t) :: m
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: out
        call docx_sample(bytes)
        call write_file(dir // "/sample.docx", bytes, st)
        call docx_command("read", dir // "/sample.docx", "", .false., m, out, st)
        call check(st%ok() .and. index(out, "Coil design review" // achar(10)) == 1, "read prints paragraphs")
        call write_file(dir // "/ours.txt", str_to_bytes(out), st)
        if (run("command -v helpy > /dev/null")) then
            call check(run("helpy docx read " // dir // "/sample.docx > " // dir // "/helpy.txt && cmp -s " // &
                dir // "/helpy.txt " // dir // "/ours.txt"), "read prints exactly what helpy prints")
        end if
        call docx_command("outline", dir // "/sample.docx", "", .true., m, out, st)
        call check(index(out, '"level": 2, "text": "Results & outlook"') > 0, "outline in JSON")
        call docx_command("nonsense", dir // "/sample.docx", "", .false., m, out, st)
        call check(.not. st%ok(), "an unknown verb is an error")
    end subroutine check_cli

    subroutine check_east_asian_lines()
        !! Word's single lines of Malgun Gothic at 10 pt are 17.25 pt apart
        !! (Word 2024, positions in steps of 0.75 pt), 1.3 times the font's
        !! Windows ascent and descent, whether the font is installed or not.
        type(ui_measurer_t) :: m
        real :: asc, desc, h
        call m%metrics("Malgun Gothic", .false., .false., 10.0, asc, desc, h)
        call check(abs(h - 17.25) < 0.375 .and. abs(asc + desc - h) < 0.01, &
            "lines of an East Asian font 1.3 times its Windows height")
        ! Word's lines of Cambria 12 pt are 14.04 pt apart on average (Word
        ! 2024), installed or not
        call m%metrics("Cambria", .false., .false., 12.0, asc, desc, h)
        call check(abs(h - 14.04) < 0.05, "lines of Cambria as in Word")
    end subroutine check_east_asian_lines

    subroutine check_pages_against_libreoffice()
        !! 120 paragraphs of 60 words each in Liberation Serif.
        type(ui_measurer_t) :: m
        type(status_t) :: st
        character(len=:), allocatable :: body, out, ours
        integer :: k, theirs, ios, u
        if (.not. run("command -v soffice > /dev/null && fc-list | grep -q 'Liberation Serif'")) then
            print '(a)', "LibreOffice or Liberation Serif missing: page count comparison skipped"
            return
        end if
        body = ""
        do k = 1, 120
            body = body // para(repeat("plasma ", 30) // repeat("stellarator ", 30), &
                '<w:spacing w:after="120"/>')
        end do
        call write_file(dir // "/long.docx", docx(body, "Liberation Serif"), st)
        call docx_command("info", dir // "/long.docx", "", .true., m, out, st)
        ours = out(index(out, '"pages": ') + 9:)
        ours = ours(1:index(ours, ',') - 1)
        call check(run("cd " // dir // " && soffice --headless --convert-to pdf long.docx > /dev/null 2>&1 " // &
            "&& grep -a -c '/Type */Page[^s]' long.pdf > pages.txt"), "LibreOffice converts the document")
        open (newunit=u, file=dir // "/pages.txt", status="old", iostat=ios)
        theirs = -1
        if (ios == 0) read (u, *, iostat=ios) theirs
        close (u)
        print '(a, a, a, i0)', "pages: fortoffice ", ours, ", LibreOffice ", theirs
        call check(ours == itoa(theirs), "page count equals LibreOffice's")
    end subroutine check_pages_against_libreoffice

    subroutine check_clipboard()
        !! Copy gives HTML with the runs' emphasis; a paste of another
        !! program's HTML keeps its paragraphs and emphasis, as one undo step.
        use fortui, only: ui_init, ui_shutdown, ui_clipboard_set, ui_clipboard_html
        use fortui_backend_headless, only: headless_backend_t
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: stat, n, j, bold_runs
        character(len=:), allocatable :: html
        call ui_init(headless_backend_t(), 400, 300, "clip", stat=stat)
        call write_file(dir // "/clip.docx", docx(para("plain") // &
            '<w:p><w:r><w:rPr><w:b/></w:rPr><w:t>strong</w:t></w:r></w:p>', "Liberation Serif"), st)
        call k%open(dir // "/clip.docx", st)
        if (.not. st%ok()) return
        call k%run("edit.select_all", st)
        call k%run("edit.copy", st)
        html = ui_clipboard_html()
        call check(index(html, ">plain<") > 0 .and. index(html, "<b>strong</b>") > 0 .and. &
            index(html, "<b>plain") == 0 .and. index(html, "</p><p>") > 0, &
            "copy gives paragraphs and bold as HTML")
        call ui_clipboard_set("x y", html='<html><body><!--StartFragment--><p>one <b>two</b></p>' // &
            '<p><span style="font-style:italic">three</span> &amp; four</p><!--EndFragment--></body></html>')
        n = k%doc%n_paras
        call docx_kind_caret(k, 2, 6)
        call k%run("edit.paste", st)
        call check(k%doc%n_paras == n + 1, "the pasted paragraphs are kept")
        call check(doc_para_text(k%doc, 2) == "strongone two" .and. doc_para_text(k%doc, 3) == &
            "three & four", "their text, spaces and entities: " // doc_para_text(k%doc, 2))
        bold_runs = 0
        do j = k%doc%paras(3)%first_run, k%doc%paras(3)%first_run + k%doc%paras(3)%n_runs - 1
            if (k%doc%runs(j)%text == "three" .and. k%doc%runs(j)%rp%italic > 0) bold_runs = bold_runs + 1
        end do
        call check(bold_runs == 1, "italic from a span's style")
        call k%run("edit.undo", st)
        call check(k%doc%n_paras == n .and. doc_para_text(k%doc, 2) == "strong", "one undo takes it all back")
        call ui_shutdown()
    end subroutine check_clipboard

    subroutine check_outline()
        !! The headings beside the pages, and the caret moved to one of them.
        type(docx_kind_t) :: k
        type(status_t) :: st
        character(len=120), allocatable :: labels(:)
        integer, allocatable :: levels(:), paras(:)
        integer :: n, j, at, para, idx
        call k%open(dir // "/sample.docx", st)
        call check(st%ok(), "the sample opens")
        if (.not. st%ok()) return
        call docx_kind_headings(k, labels, levels, paras, n)
        at = 0
        do j = 1, n
            if (trim(labels(j)) == "Results & outlook") at = j
        end do
        call check(at > 0, "the outline lists Results & outlook")
        if (at == 0) return
        call check(levels(at) == 2, "at level 2")
        call docx_kind_go_para(k, paras(at))
        call docx_kind_where(k, para, idx)
        call check(para == paras(at) .and. idx == 0, "choosing it puts the caret at its start")
    end subroutine check_outline

    subroutine check_picture_effects()
        !! A picture's effects on its pixels: crop, a quarter turn clockwise,
        !! and PowerPoint's washout, which keeps white and lifts grey 90 to
        !! about 222.
        use office_picture, only: picture_effects, picture_part
        type(image_t) :: img
        integer :: x
        img%width = 4
        img%height = 2
        img%channels = 3
        allocate (img%pixels(3, 4, 2))
        img%pixels = -1_int8
        img%pixels(:, 2, 1) = 90_int8
        call picture_effects(img, "ppt/media/a.png#c=0.25,0,0,0;r=1;l=70000,-70000;")
        call check(picture_part("ppt/media/a.png#r=1;") == "ppt/media/a.png", "an image key's part")
        call check(img%width == 2 .and. img%height == 3, "cropped to 3 by 2, turned to 2 by 3")
        if (img%width /= 2 .or. img%height /= 3) return
        ! the grey pixel, first of the cropped top row, is top right after the turn
        x = iand(int(img%pixels(1, 2, 1)), 255)
        call check(abs(x - 222) <= 2 .and. iand(int(img%pixels(1, 1, 1)), 255) == 255, &
            "washout keeps white and lifts grey 90 to 222")
        ! a negative crop pads: half the width more on the left, transparent
        img%width = 2
        img%height = 1
        img%channels = 3
        deallocate (img%pixels)
        allocate (img%pixels(3, 2, 1))
        img%pixels = -1_int8
        call picture_effects(img, "ppt/media/a.png#c=-0.5,0,0,0;")
        call check(img%width == 3 .and. img%pixels(4, 1, 1) == 0_int8 .and. img%pixels(4, 2, 1) == -1_int8, &
            "a negative crop pads the picture with transparent pixels")
        ! a white pixel cut out by a colour change, a black one in a navy to yellow duotone
        img%width = 2
        img%height = 1
        img%channels = 3
        deallocate (img%pixels)
        allocate (img%pixels(3, 2, 1))
        img%pixels(:, 1, 1) = -1_int8
        img%pixels(:, 2, 1) = 0_int8
        call picture_effects(img, "ppt/media/a.png#k=16777215,-1;d=128,16776960;")
        call check(img%pixels(4, 1, 1) == 0_int8 .and. img%pixels(4, 2, 1) == -1_int8, &
            "a colour changed to transparent cut out, the others kept")
        call check(iand(int(img%pixels(3, 2, 1)), 255) == 128 .and. img%pixels(1, 2, 1) == 0_int8, &
            "black takes a duotone's dark colour")
        ! a reflection's fade: opaque at the top, none below half the height
        img%width = 1
        img%height = 4
        img%channels = 3
        deallocate (img%pixels)
        allocate (img%pixels(3, 1, 4))
        img%pixels = 0_int8
        call picture_effects(img, "ppt/media/a.png#m=1,0,0.5;")
        call check(iand(int(img%pixels(4, 1, 1)), 255) > 150 .and. img%pixels(4, 1, 3) == 0_int8 .and. &
            img%pixels(4, 1, 4) == 0_int8, "a reflection fades out at its end")
        ! a picture in a diamond: its corners cut away, its middle kept
        img%width = 8
        img%height = 8
        img%channels = 3
        deallocate (img%pixels)
        allocate (img%pixels(3, 8, 8))
        img%pixels = -1_int8
        call picture_effects(img, "ppt/media/a.png#p=0.5,0,1,0.5,0.5,1,0,0.5;")
        call check(img%pixels(4, 1, 1) == 0_int8 .and. img%pixels(4, 8, 8) == 0_int8 .and. &
            img%pixels(4, 4, 4) == -1_int8, "a picture masked by its shape's outline")
    end subroutine check_picture_effects

    subroutine check_show(path)
        !! The slide show of a deck of two slides: a page each, the next
        !! step, the one before, the first and the last, a black end page
        !! after the last, and the end after it.
        use fortui, only: ui_init, ui_shutdown
        use fortui_gui, only: gui_backend_t
        use office_app, only: app_setup, app_open, app_command
        character(*), intent(in) :: path
        type(docx_kind_t) :: k
        type(status_t) :: st
        type(gui_backend_t) :: b
        integer :: stat
        call k%open(path, st)
        call check(st%ok(), "a deck opens for its show")
        if (.not. st%ok()) return
        call k%run("view.slideshow", st)
        call check(k%showing .and. size(k%show%pages) == 2 .and. k%show_page == 1, "the show starts on the first slide")
        call check(k%show%pages(2)%transition == "push" .and. k%show%pages(2)%transition_ms == 500, &
            "the second slide pushed in within half a second")
        call k%run("show.next", st)
        call k%run("show.previous", st)
        call k%run("show.next", st)
        call check(k%showing .and. k%show_page == 2, "next, back and next again: the second slide")
        call k%run("show.next", st)
        call check(k%showing .and. k%show_page == 3, "after the last slide a black end page")
        call k%run("show.previous", st)
        call check(k%show_page == 2, "and back from it to the last slide")
        call k%run("show.first", st)
        call check(k%show_page == 1, "Home: the first slide")
        call k%run("show.last", st)
        call k%run("show.next", st)
        call k%run("show.next", st)
        call check(.not. k%showing, "End, then the end page, then the show ends")
        k%pv%page = 2
        call k%run("view.slideshow_here", st)
        call check(k%showing .and. k%show_page == 2, "Shift+F5: the show from the slide in view")
        call k%run("show.end", st)
        ! the deck in a window, and its show there
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 800, 600, "show", stat=stat)
        call check(stat == 0, "offscreen window for a deck")
        if (stat /= 0) return
        call app_setup()
        call app_open(path)
        call app_frames(3)
        call app_command("view.slideshow", st)
        call app_frames(3)
        call check(st%ok(), "a deck opens in the window and shows: " // st%message)
        call app_command("show.end", st)
        call app_frames(1)
        call ui_shutdown()
    end subroutine check_show

    subroutine check_anim_formulas()
        !! Formulas of PowerPoint's animations: a fly in from below the
        !! slide, a spiral's trigonometry, an unknown name refused.
        use office_anim, only: anim_eval, look_t, recolour
        type(look_t) :: look
        real :: base(4)
        logical :: ok
        base = [0.5, 0.25, 0.2, 0.1]
        call check(abs(anim_eval("1+#ppt_h/2", base, 0.0, ok) - 1.05) < 1e-6 .and. ok, "below the slide")
        call check(abs(anim_eval("#ppt_x+(cos(-2*pi*(1-$))*-#ppt_x)*(1-$)", base, 0.5, ok) - 0.75) < 1e-5 .and. ok, &
            "a spiral half way")
        call check(abs(anim_eval("2^3+max(1,3)*.5e1", base, 0.0, ok) - 23.0) < 1e-5 .and. ok, &
            "powers, functions and exponents")
        call check(anim_eval("#ppt_q", base, 0.0, ok) == 0.0 .and. .not. ok, "an unknown name refused")
        ! colour emphasis: red's fill lightened by a quarter, text turned
        ! half way to blue, the outline untouched
        look%hsl(:, 2) = [0.0, 0.0, 0.25]
        look%colour_to(1) = int(z'0000FF')
        look%colour_mix(1) = 0.5
        call check(recolour(int(z'FF0000'), look, 2) == int(z'FF8080') .and. &
            recolour(int(z'FF0000'), look, 1) == int(z'800080') .and. &
            recolour(int(z'FF0000'), look, 3) == int(z'FF0000'), "colour emphasis on fill, text and outline")
    end subroutine check_anim_formulas

    subroutine check_show_morph()
        !! Two slides with a red box of the same name, at the left on the
        !! first and at the right on the second, which comes on by a morph
        !! of a second: half way the box is half way.
        use fortui, only: ui_init, ui_shutdown, ui_time
        use fortui_gui, only: gui_backend_t
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships" ' // &
            'xmlns:mc="http://schemas.openxmlformats.org/markup-compatibility/2006" ' // &
            'xmlns:p159="http://schemas.microsoft.com/office/powerpoint/2015/09/main"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:), pix(:, :, :)
        type(status_t) :: st
        type(docx_kind_t) :: k
        type(gui_backend_t) :: b
        integer :: stat
        real :: zoom, ox, oy
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/></p:sldIdLst><p:sldSz cx="9144000" ' // &
            'cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            morph_box(914400) // '</p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/slide2.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            morph_box(5486400) // '</p:spTree></p:cSld><mc:AlternateContent><mc:Choice Requires="p159">' // &
            '<p:transition spd="slow" p14:dur="1000" xmlns:p14="http://schemas.microsoft.com/office/powerpoint/' // &
            '2010/main"><p159:morph option="byObject"/></p:transition></mc:Choice><mc:Fallback><p:transition ' // &
            'spd="slow"><p:fade/></p:transition></mc:Fallback></mc:AlternateContent></p:sld>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/morph.pptx", bytes, st)
        call k%open(dir // "/morph.pptx", st)
        call check(st%ok(), "a deck with a morph opens")
        if (.not. st%ok()) return
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 800, 600, "morph", stat=stat)
        if (stat /= 0) return
        call k%run("view.slideshow", st)
        call k%run("show.next", st)
        call check(k%show%pages(2)%transition == "morph" .and. k%show%pages(2)%transition_ms == 1000, &
            "the second slide morphs in a second")
        k%show_since = ui_time() - 0.5d0
        k%show_start = k%show_since + 1.0d0
        call show_frame(k, pix, ox, oy, zoom)
        ! the box, 144 points wide, from x = 72 to x = 432: half way at 252
        call check(red_at(pix, ox, oy, zoom, 324.0) .and. .not. red_at(pix, ox, oy, zoom, 100.0) .and. &
            .not. red_at(pix, ox, oy, zoom, 560.0), "half way through the morph the box is half way")
        call ui_shutdown()
    end subroutine check_show_morph

    function morph_box(x) result(xml)
        !! A red box named Box at x EMU.
        integer, intent(in) :: x
        character(len=:), allocatable :: xml
        character(len=12) :: t
        write (t, '(i0)') x
        xml = '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr>' // &
            '<a:xfrm><a:off x="' // trim(t) // '" y="914400"/><a:ext cx="1828800" cy="1828800"/></a:xfrm>' // &
            '<a:prstGeom prst="rect"/><a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp>'
    end function morph_box

    logical function red_at(pix, ox, oy, zoom, x)
        !! Whether the slide drawn at (ox, oy), zoom pixels a point, is
        !! red at (x, 144) points.
        integer(int8), intent(in) :: pix(:, :, :)
        real, intent(in) :: ox, oy, zoom, x
        integer :: px, py
        px = nint(ox + x * zoom) + 1
        py = nint(oy + 144.0 * zoom) + 1
        red_at = iand(int(pix(1, px, py)), 255) > 200 .and. iand(int(pix(2, px, py)), 255) < 40
    end function red_at

    subroutine check_show_clicks()
        !! A click on an action button on the first of three slides jumps
        !! to the third; a click beside it goes to the next.
        use fortui, only: ui_init, ui_shutdown
        use fortui_gui, only: gui_backend_t
        use fortui_testing, only: ui_inject_pointer
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:), pix(:, :, :)
        type(status_t) :: st
        type(docx_kind_t) :: k
        type(gui_backend_t) :: b
        integer :: stat, j
        real :: zoom, ox, oy
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/><Relationship Id="rId4" Type="' // RELS // &
            'slide" Target="slides/slide3.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/><p:sldId id="258" r:id="rId4"/>' // &
            '</p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'slide" Target="slide3.xml"/></Relationships>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Jump"><a:hlinkClick r:id="rId1" action="ppaction://' // &
            'hlinksldjump"/></p:cNvPr><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="914400" ' // &
            'y="914400"/><a:ext cx="1828800" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill>' // &
            '<a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp></p:spTree></p:cSld></p:sld>'))
        do j = 2, 3
            call zip_add(z, "ppt/slides/slide" // achar(48 + j) // ".xml", str_to_bytes('<p:sld ' // NSP // &
                '><p:cSld><p:spTree/></p:cSld></p:sld>'))
        end do
        call zip_finish(z, bytes)
        call write_file(dir // "/clicks.pptx", bytes, st)
        call k%open(dir // "/clicks.pptx", st)
        call check(st%ok(), "a deck with an action button opens")
        if (.not. st%ok()) return
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 800, 600, "clicks", stat=stat)
        if (stat /= 0) return
        call k%run("view.slideshow", st)
        call show_frame(k, pix, ox, oy, zoom)
        call click_show_at(k, pix, ox, oy, zoom, ox + 144.0 * zoom, oy + 108.0 * zoom)
        call check(k%showing .and. k%show_page == 3, "the action button jumps to the third slide")
        call k%run("show.first", st)
        call show_frame(k, pix, ox, oy, zoom)
        call click_show_at(k, pix, ox, oy, zoom, ox + 600.0 * zoom, oy + 400.0 * zoom)
        call check(k%showing .and. k%show_page == 2, "a click beside it goes to the next slide")
        ! with the pen a drag draws a red stroke and the show stays
        k%show_tool = 1
        call ui_inject_pointer(ox + 100.0 * zoom, oy + 300.0 * zoom, .true.)
        call show_frame(k, pix, ox, oy, zoom)
        call ui_inject_pointer(ox + 500.0 * zoom, oy + 300.0 * zoom, .true.)
        call show_frame(k, pix, ox, oy, zoom)
        call ui_inject_pointer(ox + 500.0 * zoom, oy + 300.0 * zoom, .false.)
        call show_frame(k, pix, ox, oy, zoom)
        call check(k%show_page == 2 .and. red_at_y(pix, ox, oy, zoom, 300.0, 300.0), &
            "the pen draws on the slide without going on")
        call ui_shutdown()
    end subroutine check_show_clicks

    logical function red_at_y(pix, ox, oy, zoom, x, y)
        !! Whether the slide drawn at (ox, oy), zoom pixels a point, is
        !! red near (x, y) points.
        integer(int8), intent(in) :: pix(:, :, :)
        real, intent(in) :: ox, oy, zoom, x, y
        integer :: px, py, d
        red_at_y = .false.
        do d = -2, 2
            px = nint(ox + x * zoom) + 1
            py = nint(oy + y * zoom) + 1 + d
            if (iand(int(pix(1, px, py)), 255) > 200 .and. iand(int(pix(2, px, py)), 255) < 60) red_at_y = .true.
        end do
    end function red_at_y

    subroutine click_show_at(k, pix, ox, oy, zoom, x, y)
        !! A click at (x, y) on k's show: pressed in one frame, let go in the next.
        use fortui_testing, only: ui_inject_pointer
        type(docx_kind_t), intent(inout) :: k
        integer(int8), allocatable, intent(inout) :: pix(:, :, :)
        real, intent(inout) :: ox, oy, zoom
        real, intent(in) :: x, y
        call ui_inject_pointer(x, y, .true.)
        call show_frame(k, pix, ox, oy, zoom)
        call ui_inject_pointer(x, y, .false.)
        call show_frame(k, pix, ox, oy, zoom)
    end subroutine click_show_at

    subroutine check_slide_ops()
        !! The two-slide deck of check_show_morph: a slide duplicated, a new
        !! one added, one moved and one deleted through office_edit, and the
        !! window's New slide undone.
        use office_tools, only: tool_run
        use fortui, only: ui_init, ui_shutdown
        use fortui_backend_headless, only: headless_backend_t
        integer :: stat
        integer :: n_tables
        type(docx_kind_t) :: k
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: is_error, edited
        call k%open(dir // "/morph.pptx", st)
        call check(st%ok() .and. size(k%doc%slides) == 2, "a deck of two slides")
        if (.not. st%ok()) return
        call tool_run(k, "office_edit", '{"edits":[{"op":"duplicate_slide","slide":"1"},' // &
            '{"op":"add_slide","slide":"3"},{"op":"move_slide","slide":"4","to":"1"},' // &
            '{"op":"delete_slide","slide":"2"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. size(k%doc%slides) == 3 .and. size(k%lay%pages) == 3, &
            "copied, added, moved and deleted: " // out)
        k%pv%page = 1
        ! a show ended on its second slide leaves the editor there
        call ui_init(headless_backend_t(), 800, 600, "show end", stat=stat)
        call view_frames(k)
        call k%run("view.slideshow", st)
        call k%run("show.next", st)
        call k%run("show.end", st)
        call view_frames(k)
        call check(k%pv%page == 2, "the editor at the slide the show ended on")
        call ui_shutdown()
        ! Insert › Table without a caret: a table on the slide in view
        n_tables = count_tables(k)
        call k%run("insert.table", st)
        call check(count_tables(k) == n_tables + 1, "a table inserted on the slide in view")
        call k%run("edit.undo", st)
        call check(count_tables(k) == n_tables, "and undone")
        k%pv%page = 1
        call k%run("insert.new_slide", st)
        call check(size(k%doc%slides) == 4, "New slide in the window")
        call k%run("edit.undo", st)
        call check(size(k%doc%slides) == 3, "and undone")
        ! two boxes aligned at their left edges, then sent behind the first
        call tool_run(k, "office_edit", '{"edits":[{"op":"add_shape","slide":"1","name":"P","x":"100",' // &
            '"y":"300","width":"50","height":"50"},{"op":"add_shape","slide":"1","name":"Q","x":"300","y":"400",' // &
            '"width":"80","height":"50"},{"op":"align","slide":"1","shapes":["P","Q"],"edge":"left"},' // &
            '{"op":"order","slide":"1","shape":"Q","to":"back"}]}', "", out, is_error, edited)
        call check(.not. is_error .and. abs(x_of(k, "P") - x_of(k, "Q")) < 1 .and. &
            abs(x_of(k, "P") - 100 * 12700) < 13000, &
            "aligned at the left edge: " // out)
        call check(trim(k%doc%shapes(k%doc%slides(1)%shapes(1))%name) == "Q", "Q sent to the back")
    end subroutine check_slide_ops

    integer(8) function x_of(k, name)
        !! The left edge (EMU) of the shape named `name` on k's first slide.
        type(docx_kind_t), intent(in) :: k
        character(*), intent(in) :: name
        integer :: j
        x_of = -1
        do j = 1, size(k%doc%slides(1)%shapes)
            if (trim(k%doc%shapes(k%doc%slides(1)%shapes(j))%name) == name) &
                x_of = k%doc%shapes(k%doc%slides(1)%shapes(j))%x
        end do
    end function x_of

    subroutine check_show_effects()
        !! A red box wiped in from the left on the first click in one
        !! second and faded out on the second, drawn in an offscreen show:
        !! hidden before its click, half shown half way, whole at the end,
        !! half faded half way out, then gone.
        use fortui, only: ui_init, ui_shutdown, ui_time, ui_frame_begin, ui_present
        use fortui_gui, only: gui_backend_t
        use fortui_testing, only: ui_node_rect, ui_node_text
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:), pix(:, :, :)
        type(status_t) :: st
        type(docx_kind_t) :: k
        type(gui_backend_t) :: b
        integer :: stat
        real :: zoom, ox, oy, x, y, cw, ch, sx, sy, sw, sh
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree><p:sp>' // &
            '<p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off ' // &
            'x="914400" y="914400"/><a:ext cx="3657600" cy="1828800"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '<a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp></p:spTree></p:cSld><p:timing>' // &
            '<p:tnLst><p:par><p:cTn id="1" nodeType="tmRoot"><p:childTnLst><p:seq><p:cTn id="2" ' // &
            'nodeType="mainSeq"><p:childTnLst>' // show_click(3, "entr", 22, '<p:set><p:cBhvr><p:cTn id="6" ' // &
            'dur="1"/><p:tgtEl><p:spTgt spid="2"/></p:tgtEl><p:attrNameLst><p:attrName>style.visibility' // &
            '</p:attrName></p:attrNameLst></p:cBhvr><p:to><p:strVal val="visible"/></p:to></p:set><p:animEffect ' // &
            'transition="in" filter="wipe(right)"><p:cBhvr><p:cTn id="7" dur="1000"/><p:tgtEl><p:spTgt ' // &
            'spid="2"/></p:tgtEl></p:cBhvr></p:animEffect>') // show_click(13, "exit", 10, '<p:animEffect ' // &
            'transition="out" filter="fade"><p:cBhvr><p:cTn id="17" dur="1000"/><p:tgtEl><p:spTgt spid="2"/>' // &
            '</p:tgtEl></p:cBhvr></p:animEffect><p:set><p:cBhvr><p:cTn id="18" dur="1"><p:stCondLst><p:cond ' // &
            'delay="999"/></p:stCondLst></p:cTn><p:tgtEl><p:spTgt spid="2"/></p:tgtEl><p:attrNameLst>' // &
            '<p:attrName>style.visibility</p:attrName></p:attrNameLst></p:cBhvr><p:to><p:strVal val="hidden"/>' // &
            '</p:to></p:set>') // '</p:childTnLst></p:cTn></p:seq></p:childTnLst></p:cTn></p:par></p:tnLst>' // &
            '</p:timing></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'notesSlide" Target="../notesSlides/notesSlide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/notesSlides/notesSlide1.xml", str_to_bytes('<p:notes ' // NSP // '><p:cSld>' // &
            '<p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="Notes"/><p:cNvSpPr/><p:nvPr><p:ph type="body" ' // &
            'idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:p><a:r><a:t>Say it</a:t></a:r>' // &
            '</a:p></p:txBody></p:sp></p:spTree></p:cSld></p:notes>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/effects.pptx", bytes, st)
        call k%open(dir // "/effects.pptx", st)
        call check(st%ok(), "a deck with effects opens")
        if (.not. st%ok()) return
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 800, 600, "effects", stat=stat)
        if (stat /= 0) return
        call k%run("view.slideshow", st)
        call check(size(k%show%pages) == 3, "a page for the slide and each of its two clicks")
        call show_frame(k, pix, ox, oy, zoom)
        call check(box_seen(pix, ox, oy, zoom) == 0, "the box hidden before its click")
        call k%run("show.next", st)
        k%show_start = ui_time() - 0.5d0
        call show_frame(k, pix, ox, oy, zoom)
        call check(box_seen(pix, ox, oy, zoom, 0.25) == 1 .and. box_seen(pix, ox, oy, zoom, 0.75) == 0, "half way through the wipe its left half shows")
        k%show_start = -1.0d0
        call show_frame(k, pix, ox, oy, zoom)
        call check(box_seen(pix, ox, oy, zoom, 0.25) == 1 .and. box_seen(pix, ox, oy, zoom, 0.75) == 1, "the whole box once the wipe is over")
        call k%run("show.next", st)
        k%show_start = ui_time() - 0.5d0
        call show_frame(k, pix, ox, oy, zoom)
        call check(box_seen(pix, ox, oy, zoom) == 2, "half way through the fade the box half shows")
        k%show_start = -1.0d0
        call show_frame(k, pix, ox, oy, zoom)
        call check(box_seen(pix, ox, oy, zoom) == 0, "the box gone after its exit")
        call k%run("show.end", st)
        ! the presenter's view: the slide beside the next page and the notes
        call k%run("view.presenter", st)
        call check(k%showing .and. k%presenting, "the presenter's view starts the show")
        call show_frame(k, pix, ox, oy, zoom)
        call check(ui_node_rect("presenter/presenter-panes/presenter-side/presenter-next", x, y, cw, ch), "the next page beside the slide")
        call check(ui_node_rect("presenter/presenter-panes/slide-show", sx, sy, sw, sh), "the slide in the view")
        call check(sw < 800.0 .and. sx + sw <= x, "the slide left of the next page")
        call check(index(ui_node_text("presenter/presenter-panes/presenter-side/presenter-notes"), "Say it") > 0, "the slide's notes beside it")
        ! the audience's window of the presenter's view: the slide alone
        call ui_frame_begin()
        call k%view("audience")
        call ui_present()
        call check(ui_node_rect("slide-show", sx, sy, sw, sh) .and. sw > 700.0 .and. &
            .not. ui_node_rect("presenter/presenter-panes/presenter-side/presenter-next", x, y, cw, ch), &
            "the audience sees the slide alone")
        call ui_shutdown()
    end subroutine check_show_effects

    function show_click(id, cls, preset, behaviours) result(x)
        !! A click's group of one effect with these behaviours.
        integer, intent(in) :: id, preset
        character(*), intent(in) :: cls, behaviours
        character(len=:), allocatable :: x
        character(len=8) :: a, p
        write (a, '(i0)') id
        write (p, '(i0)') preset
        x = '<p:par><p:cTn id="' // trim(a) // '1" fill="hold"><p:stCondLst><p:cond delay="indefinite"/>' // &
            '</p:stCondLst><p:childTnLst><p:par><p:cTn id="' // trim(a) // '2" fill="hold"><p:stCondLst>' // &
            '<p:cond delay="0"/></p:stCondLst><p:childTnLst><p:par><p:cTn id="' // trim(a) // '" presetID="' // &
            trim(p) // '" presetClass="' // cls // '" nodeType="clickEffect"><p:stCondLst><p:cond delay="0"/>' // &
            '</p:stCondLst><p:childTnLst>' // behaviours // '</p:childTnLst></p:cTn></p:par></p:childTnLst>' // &
            '</p:cTn></p:par></p:childTnLst></p:cTn></p:par>'
    end function show_click

    subroutine show_frame(k, pix, ox, oy, zoom)
        !! Two frames of k's show; their pixels, and where its 720 by 540
        !! point slide lies (corner ox, oy, pixels a point zoom).
        use fortui, only: ui_frame_begin, ui_present
        use fortui_gui, only: gui_read_pixels
        use fortui_context, only: fortui_context_t, get_default_context
        use fortui_testing, only: ui_node_rect
        type(docx_kind_t), intent(inout) :: k
        integer(int8), allocatable, intent(inout) :: pix(:, :, :)
        real, intent(out) :: ox, oy, zoom
        type(fortui_context_t), pointer :: ctx
        integer :: j, w, h
        real :: x, y, cw, ch
        do j = 1, 2
            call ui_frame_begin()
            call k%view("pages")
            call ui_present()
        end do
        ctx => get_default_context()
        call gui_read_pixels(ctx%backend, pix, w, h)
        ox = 0.0
        oy = 0.0
        zoom = 1.0
        if (ui_node_rect("slide-show", x, y, cw, ch)) then
            zoom = min(cw / 720.0, ch / 540.0)
            ox = x + (cw - 720.0 * zoom) / 2
            oy = y + (ch - 540.0 * zoom) / 2
        end if
    end subroutine show_frame

    integer function box_seen(pix, ox, oy, zoom, share)
        !! At share (default a half) across the box of 288 by 144
        !! points at (72, 72), half way down: 1 red, 2 pink (half
        !! faded), 0 white.
        integer(int8), intent(in) :: pix(:, :, :)
        real, intent(in) :: ox, oy, zoom
        real, intent(in), optional :: share
        real :: s
        integer :: j, c(3)
        s = 0.5
        if (present(share)) s = share
        c = [(iand(int(pix(j, nint(ox + (72.0 + 288.0 * s) * zoom) + 1, nint(oy + 144.0 * zoom) + 1)), 255), &
            j = 1, 3)]
        box_seen = 0
        if (c(1) > 200 .and. c(2) < 40) box_seen = 1
        if (c(1) > 200 .and. c(2) > 80 .and. c(2) < 180) box_seen = 2
    end function box_seen

    subroutine check_render_dark()
        !! Two slides on a black background, the first with a white box,
        !! rendered to PNG: each page is cut from the frame where the view
        !! draws it, not where white begins, so its corners are black and the
        !! box at its place.
        use office_render, only: render_pages
        use fortimg, only: png_decode, png_encode
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(image_t) :: img
        type(status_t) :: st
        integer :: n, ios
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/><Relationship Id="rId3" Type="' // RELS // &
            'slide" Target="slides/slide2.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/><p:sldId id="257" r:id="rId3"/></p:sldIdLst><p:sldSz cx="9144000" ' // &
            'cy="6858000"/></p:presentation>'))
        ! the second slide's picture reaches above it, over the gap to the first
        call zip_add(z, "ppt/slides/slide2.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:bg><p:bgPr>' // &
            '<a:solidFill><a:srgbClr val="000000"/></a:solidFill></p:bgPr></p:bg><p:spTree><p:pic><p:nvPicPr>' // &
            '<p:cNvPr id="2" name="Up"/><p:cNvPicPr/><p:nvPr/></p:nvPicPr><p:blipFill><a:blip r:embed="rId1"/>' // &
            '<a:stretch><a:fillRect/></a:stretch></p:blipFill><p:spPr><a:xfrm><a:off x="0" y="-1828800"/>' // &
            '<a:ext cx="9144000" cy="2743200"/></a:xfrm><a:prstGeom prst="rect"/></p:spPr></p:pic></p:spTree>' // &
            '</p:cSld><p:transition spd="fast"><p:push/></p:transition></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide2.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'image" Target="../media/white.png"/></Relationships>'))
        img%width = 4
        img%height = 4
        img%channels = 3
        allocate (img%pixels(3, 4, 4))
        img%pixels = -1_int8
        call png_encode(img, bytes)
        call zip_add(z, "ppt/media/white.png", bytes)
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:bg><p:bgPr>' // &
            '<a:solidFill><a:srgbClr val="000000"/></a:solidFill></p:bgPr></p:bg><p:spTree><p:sp><p:nvSpPr>' // &
            '<p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="914400" ' // &
            'y="457200"/><a:ext cx="1828800" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill>' // &
            '<a:srgbClr val="FFFFFF"/></a:solidFill></p:spPr></p:sp><p:sp><p:nvSpPr><p:cNvPr id="3" ' // &
            'name="Over"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off x="-457200" y="-457200"/>' // &
            '<a:ext cx="914400" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/><a:solidFill><a:srgbClr ' // &
            'val="FFFFFF"/></a:solidFill></p:spPr></p:sp></p:spTree></p:cSld></p:sld>'))
        ! notes left empty
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'notesSlide" Target="../notesSlides/notesSlide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/notesSlides/notesSlide1.xml", str_to_bytes('<p:notes ' // NSP // '><p:cSld>' // &
            '<p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="Notes"/><p:cNvSpPr/><p:nvPr><p:ph type="body" ' // &
            'idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:p/></p:txBody></p:sp></p:spTree>' // &
            '</p:cSld></p:notes>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/dark.pptx", bytes, st)
        call execute_command_line("mkdir -p " // dir // "/dark", exitstat=ios)
        call render_pages(dir // "/dark.pptx", dir // "/dark", 72.0, n, st)
        call check(st%ok() .and. n == 2, "dark slides render: " // st%message)
        if (.not. st%ok()) return
        call read_file(dir // "/dark/page-1.png", bytes, st)
        call png_decode(bytes, img, ios)
        call check(ios == 0 .and. img%width == 720 .and. img%height == 540, "the page at its size")
        if (ios /= 0 .or. img%width /= 720 .or. img%height /= 540) return
        call check(all(img%pixels(1:3, 3, 3) == -1_int8) .and. all(img%pixels(1:3, 40, 40) == 0_int8) .and. &
            all(img%pixels(1:3, 720, 540) == 0_int8), "a box over its corner cut at the page's edge")
        call check(all(img%pixels(1:3, 144, 72) == -1_int8) .and. all(img%pixels(1:3, 68, 72) == 0_int8), &
            "the white box at its place, black beside it")
        call check(all(img%pixels(1:3, 360, 538) == 0_int8), "a picture above the next slide not over this one")
        call read_file(dir // "/dark/page-2.png", bytes, st)
        call png_decode(bytes, img, ios)
        if (ios /= 0) return
        call check(all(img%pixels(1:3, 360, 30) == -1_int8) .and. all(img%pixels(1:3, 360, 100) == 0_int8), &
            "the part of the picture on its slide")
        call check_show(dir // "/dark.pptx")
        call check_present(dir // "/dark.pptx")
    end subroutine check_render_dark

    subroutine check_present(path)
        !! A show driven as an agent drives it (office_present): started, at
        !! slide 2, then ended; outside a window the tool says where to open
        !! the deck instead.
        use office_tools, only: tool_run, tool_run_file
        character(*), intent(in) :: path
        type(docx_kind_t) :: k
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: failed, edited
        call k%open(path, st)
        if (.not. st%ok()) return
        call tool_run(k, "office_present", '{"action":"start"}', "Agent", out, failed, edited)
        call check(.not. failed .and. out == "Showing slide 1 of 2, click 0.", "a show started: " // out)
        call tool_run(k, "office_present", '{"action":"go","slide":2}', "Agent", out, failed, edited)
        call check(out == "Showing slide 2 of 2, click 0.", "and at slide 2: " // out)
        call tool_run(k, "office_present", '{"action":"end"}', "Agent", out, failed, edited)
        call check(.not. k%showing, "and ended")
        call tool_run_file("office_present", '{"file":"' // path // '","action":"start"}', out, failed)
        call check(failed .and. index(out, "open it there") > 0, "a deck not in a window is not presented")
    end subroutine check_present

    subroutine check_legacy_files()
        !! Office 97-2003 files (fortmsbin's test files) opened as their Office
        !! Open XML counterparts, which saving would write next to them; a
        !! workbook renders as its printed pages.
        use office_render, only: render_pages
        character(*), parameter :: DATA = "build/dependencies/fortmsbin/test/data/"
        type(docx_kind_t) :: k
        type(status_t) :: st
        integer :: n, ios
        call k%open(DATA // "legacy.doc", st)
        call check(st%ok(), "a Word 97-2003 document opens")
        if (st%ok()) then
            call check(doc_para_text(k%doc, 1) == "Legacy test document" .and. k%doc%n_tables == 1, &
                "its text and table")
            call check(ends_with_text(k%path, "legacy.docx") .and. k%modified, "saved as legacy.docx")
        end if
        call k%open(DATA // "legacy.ppt", st)
        call check(st%ok() .and. k%slides, "a PowerPoint 97-2003 deck opens as slides")
        if (st%ok()) call check(size(k%doc%slides) == 2, "with its two slides")
        call execute_command_line("mkdir -p " // dir // "/legacy_xls", exitstat=ios)
        call render_pages(DATA // "legacy.xls", dir // "/legacy_xls", 72.0, n, st)
        call check(st%ok() .and. n >= 1, "an Excel 97-2003 workbook renders its printed pages")
    end subroutine check_legacy_files

    subroutine check_condition_looks()
        !! Conditional formats worked out from the cells: a red-to-green
        !! scale over A1:A3 (1, 2, 3: red, the blend halfway, green), and an
        !! expression $A1>1 over B1:B3 that makes B2 and B3 bold on yellow,
        !! empty as they are; the page draws B3's yellow.
        use fortooxml, only: xlsx_t
        use fortdoc, only: sheet_cell_t, sheet_add_cell, cond_format_t, cell_look_t, CELL_NUMBER, CELL_STRING, &
            COND_SCALE, COND_EXPRESSION
        use office_looks, only: condition_looks, cell_look
        type(xlsx_t) :: d
        type(layout_t) :: lay
        type(fixed_t) :: m
        type(cell_look_t) :: lk
        integer :: r, i
        logical :: yellow
        allocate (d%sheets(1), d%cell_styles(1), d%sections(0), d%body(0))
        d%sheets(1)%name = "S"
        allocate (d%sheets(1)%col_width(2), d%sheets(1)%row_height(3), d%sheets(1)%col_hidden(2), &
            d%sheets(1)%row_hidden(3), d%sheets(1)%merges(4, 0))
        d%sheets(1)%col_width = 0
        d%sheets(1)%row_height = 0
        d%sheets(1)%col_hidden = .false.
        d%sheets(1)%row_hidden = .false.
        do r = 1, 3
            call sheet_add_cell(d%sheets(1), sheet_cell_t(row=r, col=1, kind=CELL_NUMBER, style=1, value=real(r, 8), &
                text=achar(48 + r)))
        end do
        ! B1 holds a text, so column B is printed
        call sheet_add_cell(d%sheets(1), sheet_cell_t(row=1, col=2, kind=CELL_STRING, style=1, text="x"))
        allocate (d%sheets(1)%conds(2))
        d%sheets(1)%conds(1) = cond_format_t(kind=COND_SCALE, priority=1, n_points=2)
        d%sheets(1)%conds(1)%ranges = reshape([1, 1, 3, 1], [4, 1])
        d%sheets(1)%conds(1)%point_kind(1:2) = ["min", "max"]
        d%sheets(1)%conds(1)%point_colour(1:2) = [int(z'FF0000'), int(z'00FF00')]
        d%sheets(1)%conds(2) = cond_format_t(kind=COND_EXPRESSION, priority=2, fill=int(z'FFFF00'), bold=1)
        d%sheets(1)%conds(2)%ranges = reshape([1, 2, 3, 2], [4, 1])
        d%sheets(1)%conds(2)%formula = "$A1>1"
        call condition_looks(d)
        lk = cell_look(d%sheets(1), 1, 1)
        yellow = lk%fill == int(z'FF0000')
        lk = cell_look(d%sheets(1), 2, 1)
        yellow = yellow .and. lk%fill == int(z'808000')
        lk = cell_look(d%sheets(1), 3, 1)
        call check(yellow .and. lk%fill == int(z'00FF00'), "a colour scale from red through the halfway blend to green")
        lk = cell_look(d%sheets(1), 1, 2)
        call check(lk%fill < 0 .and. lk%bold < 0, "an expression false: no look")
        lk = cell_look(d%sheets(1), 3, 2)
        call check(lk%fill == int(z'FFFF00') .and. lk%bold == 1, "an expression true: yellow and bold")
        call layout_sheets(d, m, lay)
        yellow = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind == ITEM_RECT .and. lay%items(i)%color == int(z'FFFF00')) yellow = .true.
        end do
        call check(yellow, "the page draws a conditional fill on an empty cell")
    end subroutine check_condition_looks

    subroutine check_edits_keep_format()
        !! Text set, replaced and inserted through office_edit keeps the
        !! formatting of the text it replaces: red bold 14 pt in a Word
        !! document, 44 pt in a deck's title.
        use office_tools, only: tool_run
        type(docx_kind_t) :: k
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: failed, edited
        integer :: size0
        call write_file(dir // "/formatted.docx", docx('<w:p><w:r><w:rPr><w:b/><w:color w:val="FF0000"/>' // &
            '<w:sz w:val="28"/></w:rPr><w:t>Old words here</w:t></w:r></w:p>', "Mono"), st)
        call k%open(dir // "/formatted.docx", st)
        if (.not. st%ok()) return
        call tool_run(k, "office_edit", '{"edits":[{"op":"set_text","at":"p1","text":"New text"}]}', "", out, &
            failed, edited)
        call check(doc_para_text(k%doc, 1) == "New text" .and. styled(k, 1, "New"), &
            "set_text keeps red, bold, 14 pt: " // out)
        call tool_run(k, "office_edit", '{"edits":[{"op":"replace","find":"text","replace":"words"}]}', "", out, &
            failed, edited)
        call check(doc_para_text(k%doc, 1) == "New words" .and. styled(k, 1, "words"), "replace keeps them: " // out)
        call tool_run(k, "office_edit", '{"edits":[{"op":"insert","at":"p1","text":" more"}]}', "", out, &
            failed, edited)
        call check(index(doc_para_text(k%doc, 1), "more") > 0 .and. styled(k, 1, "more"), "insert keeps them: " // out)
        ! a deck's title (fortmsbin's test deck, 44 pt): its size kept
        call k%open("build/dependencies/fortmsbin/test/data/legacy.ppt", st)
        if (.not. st%ok()) return
        size0 = k%doc%runs(k%doc%paras(1)%first_run)%rp%size
        call tool_run(k, "office_edit", '{"edits":[{"op":"set_text","at":"p1","text":"Renamed deck"}]}', "", out, &
            failed, edited)
        call check(doc_para_text(k%doc, 1) == "Renamed deck" .and. sized(k, 1, "Renamed", size0), &
            "a slide title keeps its size: " // out)
    end subroutine check_edits_keep_format

    logical function styled(kk, para, word)
        type(docx_kind_t), intent(in) :: kk
        integer, intent(in) :: para
        character(*), intent(in) :: word
        integer :: j
        styled = .false.
        do j = kk%doc%paras(para)%first_run, kk%doc%paras(para)%first_run + kk%doc%paras(para)%n_runs - 1
            if (.not. allocated(kk%doc%runs(j)%text)) cycle
            if (index(kk%doc%runs(j)%text, word) == 0) cycle
            styled = kk%doc%runs(j)%rp%bold == 1 .and. kk%doc%runs(j)%rp%size == 28 .and. &
                kk%doc%runs(j)%rp%color == int(z'FF0000')
        end do
    end function styled

    logical function sized(kk, para, word, half_points)
        type(docx_kind_t), intent(in) :: kk
        integer, intent(in) :: para, half_points
        character(*), intent(in) :: word
        integer :: j
        sized = .false.
        do j = kk%doc%paras(para)%first_run, kk%doc%paras(para)%first_run + kk%doc%paras(para)%n_runs - 1
            if (.not. allocated(kk%doc%runs(j)%text)) cycle
            if (index(kk%doc%runs(j)%text, word) > 0) sized = kk%doc%runs(j)%rp%size == half_points
        end do
    end function sized

    logical function ends_with_text(s, tail)
        character(*), intent(in) :: s, tail
        ends_with_text = len(s) >= len(tail)
        if (ends_with_text) ends_with_text = s(len(s) - len(tail) + 1:) == tail
    end function ends_with_text

    subroutine check_render_blank()
        !! A document of one empty paragraph rendered to PNG: a white page,
        !! with no caret drawn at the text's start.
        use office_render, only: render_pages
        use fortimg, only: png_decode
        type(image_t) :: img
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:)
        integer :: n, ios
        call write_file(dir // "/blank_page.docx", docx(para(""), "Mono"), st)
        call execute_command_line("mkdir -p " // dir // "/blank_page", exitstat=ios)
        call render_pages(dir // "/blank_page.docx", dir // "/blank_page", 72.0, n, st)
        call check(st%ok() .and. n == 1, "an empty document renders: " // st%message)
        if (.not. st%ok()) return
        call read_file(dir // "/blank_page/page-1.png", bytes, st)
        call png_decode(bytes, img, ios)
        if (ios /= 0) return
        call check(all(img%pixels(1:3, :, :) == -1_int8), "an empty page renders white, without a caret")
    end subroutine check_render_blank

    subroutine check_render_ellipse()
        !! A red ellipse of 4 by 2 inches at (1, 1) inch, rendered at 72
        !! dpi: red at its centre and its ends, white in its frame's corners.
        use office_render, only: render_pages
        use fortimg, only: png_decode
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(image_t) :: img
        type(status_t) :: st
        integer :: n, ios
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree><p:sp>' // &
            '<p:nvSpPr><p:cNvPr id="2" name="E"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm><a:off ' // &
            'x="914400" y="914400"/><a:ext cx="3657600" cy="1828800"/></a:xfrm><a:prstGeom prst="ellipse">' // &
            '<a:avLst/></a:prstGeom><a:solidFill><a:srgbClr val="FF0000"/></a:solidFill></p:spPr></p:sp>' // &
            '</p:spTree></p:cSld></p:sld>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/ellipse.pptx", bytes, st)
        call execute_command_line("mkdir -p " // dir // "/ellipse", exitstat=ios)
        call render_pages(dir // "/ellipse.pptx", dir // "/ellipse", 72.0, n, st)
        call check(st%ok() .and. n == 1, "an ellipse renders")
        if (.not. st%ok()) return
        call read_file(dir // "/ellipse/page-1.png", bytes, st)
        call png_decode(bytes, img, ios)
        if (ios /= 0 .or. img%width /= 720) return
        call check(is_red(img, 72 + 144, 72 + 72) .and. is_red(img, 72 + 4, 72 + 72) .and. &
            is_red(img, 72 + 284, 72 + 72), "red at the ellipse's centre and its ends")
        call check(.not. is_red(img, 72 + 6, 72 + 6) .and. .not. is_red(img, 72 + 282, 72 + 138), &
            "white in its frame's corners")
    end subroutine check_render_ellipse

    integer function most_dashes(lay, colour) result(n)
        !! The most subpaths of any stroke in `colour` (a dashed outline has
        !! one a dash).
        use office_layout, only: ITEM_PATH
        type(layout_t), intent(in) :: lay
        integer, intent(in) :: colour
        integer :: i
        n = 0
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_PATH .or. lay%items(i)%line /= colour) cycle
            if (allocated(lay%items(i)%starts)) n = max(n, size(lay%items(i)%starts))
        end do
    end function most_dashes

    function arrowheads(lay) result(yes)
        !! Which items are closed triangles (arrowheads).
        use office_layout, only: ITEM_PATH
        type(layout_t), intent(in) :: lay
        logical, allocatable :: yes(:)
        integer :: i
        allocate (yes(lay%n_items))
        yes = .false.
        do i = 1, lay%n_items
            if (lay%items(i)%kind /= ITEM_PATH) cycle
            if (.not. allocated(lay%items(i)%pts)) cycle
            yes(i) = size(lay%items(i)%pts, 2) == 3 .and. lay%items(i)%line < 0
        end do
    end function arrowheads

    logical function is_red(img, x, y)
        type(image_t), intent(in) :: img
        integer, intent(in) :: x, y
        is_red = img%pixels(1, x, y) == -1_int8 .and. img%pixels(2, x, y) == 0_int8 .and. &
            img%pixels(3, x, y) == 0_int8
    end function is_red

    subroutine check_graph()
        !! Mermaid flowcharts read and laid out: shapes by brackets, labels
        !! both ways, chains, errors with their line; a chain straight down,
        !! siblings spread evenly under their parent without overlapping, a
        !! cycle on a ring.
        use office_graph, only: graph_t, graph_parse, graph_layout
        type(graph_t) :: g
        character(len=:), allocatable :: err
        character(*), parameter :: NL = achar(10)
        integer :: k
        real, parameter :: BOX(4) = [0.0, 0.0, 9.0e6, 6.0e6]
        call graph_parse("flowchart TD" // NL // "  a([Start]) --> b{OK?}" // NL // "  b -->|yes| c(Go) --> e[End]" &
            // NL // "  b -- no --> d[Stop]" // NL // "  d -.-> e" // NL // "%% a comment" // NL, g, err)
        call check(len(err) == 0 .and. g%n == 5 .and. g%m == 5, "a flowchart of five nodes and five edges read: " // err)
        if (g%n /= 5) return
        call check(g%nodes(1)%geometry == "flowChartTerminator" .and. g%nodes(2)%geometry == "flowChartDecision" .and. &
            g%nodes(3)%geometry == "roundRect" .and. g%nodes(4)%text == "End", "shapes and texts by their brackets")
        call check(g%edges(2)%label == "yes" .and. g%edges(4)%label == "no" .and. g%edges(5)%dashed .and. &
            g%edges(3)%from == 3 .and. g%edges(3)%to == 4, "labels written both ways, a chain, a dotted edge")
        call graph_parse("flowchart LR" // NL // "a:::warm --> b[B]:::cool --> c" // NL // "classDef warm fill:#f96" // &
            NL // "classDef cool fill:#4472C4,color:white" // NL // "style c fill:navy,stroke:#000" // NL, g, err)
        call check(len(err) == 0 .and. g%nodes(1)%fill == "FF9966" .and. g%nodes(2)%fill == "4472C4" .and. &
            g%nodes(2)%color == "FFFFFF" .and. g%nodes(3)%fill == "000080" .and. g%nodes(3)%stroke == "000000", &
            "colours from classDef, ::: and style: " // err)
        call graph_parse("flowchart TD" // NL // "a --> b[unclosed" // NL, g, err)
        call check(index(err, "line 2") == 1, "an error names its line: " // err)
        call graph_parse("pie" // NL, g, err)
        call check(index(err, "line 1") == 1, "only flowcharts")
        ! a chain with a fork: the chain's nodes centred on one line
        call graph_parse("flowchart TD" // NL // "a[One] --> b[Two] --> c[Three]" // NL // "c --> d[Left]" // NL // &
            "c --> e[Right]" // NL, g, err)
        call graph_layout(g, BOX, 18.0, 1.8 * 18 * 12700)
        call check(abs(node_cx(g, 1) - node_cx(g, 2)) < 1.0 .and. abs(node_cx(g, 2) - node_cx(g, 3)) < 1.0, &
            "a chain straight down")
        call check(abs((node_cx(g, 4) + node_cx(g, 5)) / 2 - node_cx(g, 3)) < 1.0 .and. &
            g%nodes(4)%x + g%nodes(4)%w < g%nodes(5)%x, &
            "two children spread evenly under their parent, apart")
        call check(all(g%nodes(:g%n)%y >= 0.0) .and. all(g%nodes(:g%n)%y + g%nodes(:g%n)%h <= 6.0e6 + 1.0), &
            "all inside the box")
        call graph_parse("flowchart LR" // NL // "p --> d --> c --> a --> p" // NL, g, err)
        call graph_layout(g, BOX, 18.0, 1.8 * 18 * 12700)
        call check(g%ring .and. node_cy(g, 1) < node_cy(g, 2) .and. node_cx(g, 2) > node_cx(g, 1) .and. &
            node_cy(g, 3) > node_cy(g, 2) .and. node_cx(g, 4) < node_cx(g, 3), &
            "a cycle on a ring, clockwise from the top")
    end subroutine check_graph

    real function node_cx(g, k)
        use office_graph, only: graph_t
        type(graph_t), intent(in) :: g
        integer, intent(in) :: k
        node_cx = g%nodes(k)%x + g%nodes(k)%w / 2
    end function node_cx

    real function node_cy(g, k)
        use office_graph, only: graph_t
        type(graph_t), intent(in) :: g
        integer, intent(in) :: k
        node_cy = g%nodes(k)%y + g%nodes(k)%h / 2
    end function node_cy

    subroutine check_slide_tools()
        !! A slide's text edited through office_edit: changed in the open
        !! deck, undone in one step, and saved when the tool opens the file.
        use office_tools, only: tool_run, tool_run_file
        character(*), parameter :: NSP = 'xmlns:p="http://schemas.openxmlformats.org/presentationml/2006/main" ' // &
            'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ' // &
            'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"'
        character(*), parameter :: RELS = 'http://schemas.openxmlformats.org/officeDocument/2006/relationships/'
        character(*), parameter :: PKG = '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/' // &
            'relationships">'
        character(*), parameter :: SET = '{"edits":[{"op":"set_text","at":"p1","text":"Hi there"}]}'
        type(zip_writer_t) :: z
        integer(int8), allocatable :: bytes(:)
        type(docx_kind_t) :: k, back
        type(status_t) :: st
        character(len=:), allocatable :: out
        logical :: is_error, edited
        call zip_add(z, "[Content_Types].xml", str_to_bytes('<?xml version="1.0"?><Types ' // &
            'xmlns="http://schemas.openxmlformats.org/package/2006/content-types"><Default Extension="xml" ' // &
            'ContentType="application/xml"/><Default Extension="rels" ContentType="application/' // &
            'vnd.openxmlformats-package.relationships+xml"/></Types>'))
        call zip_add(z, "_rels/.rels", str_to_bytes(PKG // '<Relationship Id="rId1" Type="' // RELS // &
            'officeDocument" Target="ppt/presentation.xml"/></Relationships>'))
        call zip_add(z, "ppt/_rels/presentation.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId2" ' // &
            'Type="' // RELS // 'slide" Target="slides/slide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/presentation.xml", str_to_bytes('<p:presentation ' // NSP // '><p:sldIdLst>' // &
            '<p:sldId id="256" r:id="rId2"/></p:sldIdLst><p:sldSz cx="9144000" cy="6858000"/></p:presentation>'))
        call zip_add(z, "ppt/slides/slide1.xml", str_to_bytes('<p:sld ' // NSP // '><p:cSld><p:spTree>' // &
            '<p:sp><p:nvSpPr><p:cNvPr id="2" name="Box"/><p:cNvSpPr/><p:nvPr/></p:nvSpPr><p:spPr><a:xfrm>' // &
            '<a:off x="914400" y="457200"/><a:ext cx="4572000" cy="914400"/></a:xfrm><a:prstGeom prst="rect"/>' // &
            '</p:spPr><p:txBody><a:bodyPr/><a:p><a:r><a:rPr lang="en-US" sz="2400"/><a:t>Hello</a:t>' // &
            '</a:r></a:p></p:txBody></p:sp></p:spTree></p:cSld></p:sld>'))
        call zip_add(z, "ppt/slides/_rels/slide1.xml.rels", str_to_bytes(PKG // '<Relationship Id="rId1" ' // &
            'Type="' // RELS // 'notesSlide" Target="../notesSlides/notesSlide1.xml"/></Relationships>'))
        call zip_add(z, "ppt/notesSlides/notesSlide1.xml", str_to_bytes('<p:notes ' // NSP // '><p:cSld>' // &
            '<p:spTree><p:sp><p:nvSpPr><p:cNvPr id="2" name="Notes"/><p:cNvSpPr/><p:nvPr><p:ph type="body" ' // &
            'idx="1"/></p:nvPr></p:nvSpPr><p:spPr/><p:txBody><a:bodyPr/><a:p><a:r><a:t>Say hi</a:t></a:r>' // &
            '</a:p></p:txBody></p:sp></p:spTree></p:cSld></p:notes>'))
        call zip_finish(z, bytes)
        call write_file(dir // "/text.pptx", bytes, st)
        call k%open(dir // "/text.pptx", st)
        call check(st%ok(), "a deck with text opens")
        if (.not. st%ok()) return
        call tool_run(k, "office_edit", SET, "Forty", out, is_error, edited)
        call check(.not. is_error .and. edited .and. k%modified, "a slide's text edited: " // out)
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "Hi there") > 0 .and. index(out, "Hello") == 0, "the slide reads as edited")
        call k%run("edit.undo", st)
        call tool_run(k, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(index(out, "Hello") > 0 .and. index(out, "Hi there") == 0, "the edit undone in one step")
        call check(index(out, "Notes") > 0 .and. index(out, "Say hi") > index(out, "Hello"), &
            "the speaker notes read after the slide's text")
        call tool_run_file("office_read", '{"file":"' // dir // '/dark.pptx","what":"text"}', out, is_error)
        call check(index(out, "Notes") == 0, "no notes heading without notes")
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx",' // SET(2:), out, is_error)
        call check(.not. is_error, "a deck edited by file: " // out)
        call back%open(dir // "/text.pptx", st)
        call tool_run(back, "office_read", '{"what":"text"}', "", out, is_error, edited)
        call check(st%ok() .and. index(out, "Hi there") > 0, "and saved")
        ! two boxes named in the call joined by an elbow with an arrowhead
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[' // &
            '{"op":"add_shape","slide":1,"name":"a","x":"1in","y":"3in","width":"2in","height":"1in",' // &
            '"fill":"4472C4","text":"A"},{"op":"add_shape","slide":1,"name":"b","geometry":"ellipse",' // &
            '"x":"5in","y":"4in","width":"2in","height":"1in","fill":"ED7D31"},{"op":"connect","slide":1,' // &
            '"from":"a","to":"b","route":"elbow","line":"000000"}]}', out, is_error)
        call check(.not. is_error .and. index(out, "connector 5 from shape a to shape b") > 0, &
            "shapes added by name and connected: " // out)
        call tool_run_file("office_read", '{"file":"' // dir // '/text.pptx","what":"shapes"}', out, is_error)
        call check(index(out, 'shape 3 shape "a" at 72.0, 216.0 pt, 144.0 x 72.0 pt, fill 4472C4') > 0 .and. &
            index(out, 'shape 4 shape "b"') > 0, "listed with ids, frames and fills")
        call back%open(dir // "/text.pptx", st)
        call check(st%ok() .and. count(arrowheads(back%lay)) == 1, "the connector's arrowhead drawn")
        ! a Mermaid flowchart drawn on the slide as named shapes and connectors
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[{"op":"add_diagram",' // &
            '"slide":1,"mermaid":"flowchart TD\n  s([Start]) --> q{Ready?}\n  q -->|yes| g[Go]\n' // &
            '  q -->|no| w[Wait]"}]}', out, is_error)
        call check(.not. is_error .and. index(out, "4 shapes and 3 connectors drawn") > 0, "a diagram drawn: " // out)
        call tool_run_file("office_read", '{"file":"' // dir // '/text.pptx","what":"shapes"}', out, is_error)
        call check(index(out, 'shape "q"') > 0 .and. index(out, '"Ready?"') > 0 .and. index(out, ': "yes"') > 0, &
            "its nodes named by their ids, its edge labels in text boxes")
        call check(index(out, '"q->g" from shape') > 0 .and. index(out, '"q" to shape') > 0, &
            "its connectors listed by the shapes they join")
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[{"op":"add_diagram",' // &
            '"slide":1,"mermaid":"flowchart TD\n  a --> b[open"}]}', out, is_error)
        call check(is_error .and. index(out, "line 2") > 0, "a Mermaid error named with its line")
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[{"op":"add_diagram",' // &
            '"slide":1}]}', out, is_error)
        call check(is_error .and. index(out, "needs `mermaid`") > 0, "a diagram without its text told what is missing")
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[{"op":"add_diagram",' // &
            '"slide":1,"look":"sparkly","mermaid":"flowchart TD\n  a --> b"}]}', out, is_error)
        call check(is_error .and. index(out, "look is clean, soft, bold or theme") > 0, "an unknown look refused")
        ! a dashed outline drawn as dashes
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[{"op":"add_shape",' // &
            '"slide":1,"name":"dashed","x":"1in","y":"6in","width":"2in","height":"1in","fill":"none",' // &
            '"line":"C00000","line_width":2,"dash":"dash"}]}', out, is_error)
        call back%open(dir // "/text.pptx", st)
        call check(st%ok() .and. most_dashes(back%lay, int(z'C00000')) > 10, "a dashed outline in dashes")
        ! a designer's problems reported after the edit
        call tool_run_file("office_edit", '{"file":"' // dir // '/text.pptx","edits":[' // &
            '{"op":"add_shape","slide":1,"name":"wide","x":"9in","y":"6in","width":"2in","height":"1in"},' // &
            '{"op":"add_shape","slide":1,"name":"tiny","x":"8in","y":"1in","width":"0.4in","height":"0.3in",' // &
            '"text":"far too much text for this","size":8}]}', out, is_error)
        call check(.not. is_error .and. index(out, '"wide" reaches off the slide') > 0 .and. &
            index(out, '"tiny" runs out of it') > 0 .and. index(out, "overlap") > 0 .and. &
            index(out, '"tiny" is 8 pt') > 0, &
            "off the slide, text running out or too small and overlaps reported: " // out)
    end subroutine check_slide_tools

    subroutine check_window()
        !! The app's frame offscreen on the CPU, with the sample open.
        use fortui, only: ui_init, ui_frame_begin, ui_present, ui_shutdown, ui_set_theme
        use fortui_gui, only: gui_backend_t, gui_read_pixels
        use fortui_context, only: fortui_context_t, get_default_context
        use office_app, only: app_setup, app_open, app_frame
        type(gui_backend_t) :: b
        type(fortui_context_t), pointer :: ctx
        integer(int8), allocatable :: px(:, :, :)
        integer :: stat, w, h, k, dark, white, x, y
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 700, 900, "fortoffice", stat=stat)
        call check(stat == 0, "offscreen window")
        if (stat /= 0) return
        call ui_set_theme("classic")
        call app_setup()
        call app_open(dir // "/sample.docx")
        do k = 1, 3
            call ui_frame_begin()
            call app_frame()
            call ui_present()
        end do
        ctx => get_default_context()
        call gui_read_pixels(ctx%backend, px, w, h)
        call ui_shutdown()
        dark = 0
        white = 0
        do y = 1, h
            do x = 1, w
                if (all(iand(int(px(1:3, x, y)), 255) > 250)) white = white + 1
                if (all(iand(int(px(1:3, x, y)), 255) < 100)) dark = dark + 1
            end do
        end do
        call check(white > w * h / 4, "a white page fills much of the window")
        call check(dark > 500, "text is drawn on the page")
        call check(count(all(iand(int(px(1:3, 1:w, h - 24:h)), 255) < 100, dim=1)) > 50, &
            "a status bar at the window's bottom")
        call check(count(all(iand(int(px(1:3, 1:w, 1:24)), 255) < 100, dim=1)) > 50, &
            "a menu bar at the window's top")
        ! Forty's cream card in the bottom right corner, above the status bar
        k = 0
        do y = h - 150, h - 30
            do x = w - 160, w - 10
                if (abs(iand(int(px(1, x, y)), 255) - 243) < 6 .and. abs(iand(int(px(2, x, y)), 255) - 231) < 6 &
                    .and. abs(iand(int(px(3, x, y)), 255) - 192) < 8) k = k + 1
            end do
        end do
        call check(k > 2000, "Forty stands in the bottom right corner")
        call dump(px, w, h, dir // "/window.ppm")
    end subroutine check_window

    subroutine check_forty()
        !! Forty in fortoffice: the help a text calls for, and the offer for
        !! it only when Forty may be playful.
        use forty_face, only: forty_t, forty_set_cheek, HINT_NONE
        use office_forty, only: office_hint_for, office_offer, HINT_LETTER, HINT_LIST, HINT_REPEAT, HINT_TABS
        type(forty_t) :: p
        call check(office_hint_for([character(40) :: "Dear Anna,", ""], [.false., .false.]) == HINT_LETTER, &
            "a letter just begun")
        call check(office_hint_for([character(40) :: "1. eggs", "2. milk"], [.false., .false.]) == HINT_LIST, &
            "a list typed by hand")
        call check(office_hint_for([character(40) :: "1. eggs", "2. milk"], [.true., .true.]) == HINT_NONE, &
            "not a list that is numbered already")
        call check(office_hint_for([character(40) :: "the cats and the cats with cats"], [.false.]) == HINT_REPEAT, &
            "one word three times")
        call check(office_hint_for([character(40) :: "a" // achar(9) // "b" // achar(9) // "c", &
            "d" // achar(9) // "e" // achar(9) // "f"], [.false., .false.]) == HINT_TABS, "a table made of tabs")
        call check(office_hint_for([character(40) :: "Plain text here."], [.false.]) == HINT_NONE, "plain text")
        call forty_set_cheek(p, 0)
        call office_offer(p, HINT_LIST, 3.0d0)
        call check(p%offer_kind == HINT_NONE, "calm: no hints")
        call forty_set_cheek(p, 1)
        call office_offer(p, HINT_LIST, 3.0d0)
        call check(p%offer_kind == HINT_LIST .and. len(p%bubble) > 0 .and. p%offer_cmd == "format.numbering", &
            "playful: a hint with the command it offers")
    end subroutine check_forty

    subroutine check_forty_model()
        !! A question to Forty against a scripted model: its tool call adds a
        !! paragraph, the answer streams in, one Undo takes the edit back, and
        !! the model saw the document and the tools.
        use iso_c_binding, only: c_int, c_char, c_null_char
        use fortui, only: ui_init, ui_frame_begin, ui_present, ui_shutdown
        use fortui_gui, only: gui_backend_t
        use office_app, only: app_setup, app_open, app_frame, app_ask, app_answer, app_text, app_command
        use office_prefs, only: setting_set
        interface
            integer(c_int) function model_server(log, pid) bind(C, name="fortoffice_model_server")
                import :: c_int, c_char
                character(kind=c_char), intent(in) :: log(*)
                integer(c_int), intent(out) :: pid
            end function model_server
            subroutine model_server_stop(pid) bind(C, name="fortoffice_model_server_stop")
                import :: c_int
                integer(c_int), value :: pid
            end subroutine model_server_stop
        end interface
        type(gui_backend_t) :: b
        type(status_t) :: st
        integer(c_int) :: port, pid
        integer(int8), allocatable :: bytes(:)
        character(len=:), allocatable :: said, text, asked
        logical :: busy
        integer :: stat, k
        call execute_command_line("rm -f " // dir // "/model.log")
        port = model_server(dir // "/model.log" // c_null_char, pid)
        call check(port > 0, "a scripted model listens")
        if (port <= 0) return
        call setting_set("forty.endpoint", "http://127.0.0.1:" // itoa_t(int(port)) // "/v1")
        call setting_set("forty.key_file", "")
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 700, 700, "forty", stat=stat)
        call check(stat == 0, "offscreen window for Forty")
        if (stat /= 0) return
        call app_setup()
        call app_open(dir // "/sample.docx")
        call app_frames(2)
        call app_ask("Sign the document")
        do k = 1, 400
            call app_frames(1)
            said = app_answer(busy)
            if (.not. busy) exit
            call execute_command_line("sleep 0.02")
        end do
        text = app_text()
        call check(.not. busy .and. said == "Done.", "the answer streamed in: [" // said // "]")
        call check(index(text, achar(10) // "Reviewed by Forty." // achar(10)) > 0, &
            "the tool call added a paragraph")
        call app_command("edit.undo", st)
        call check(index(app_text(), "Reviewed by Forty.") == 0 .and. len(app_text()) < len(text), &
            "one Undo takes Forty's edit back")
        call ui_shutdown()
        call model_server_stop(pid)
        call read_file(dir // "/model.log", bytes, st)
        asked = ""
        if (st%ok()) asked = transfer(bytes, repeat(" ", size(bytes)))
        call check(index(asked, '"stream":true') > 0 .and. index(asked, 'Coil design review') > 0 .and. &
            index(asked, '"name":"office_edit"') > 0 .and. index(asked, '"role":"tool"') > 0, &
            "the model got the document, the tools and the tool's result")
    end subroutine check_forty_model

    subroutine check_api()
        !! The window's API for outside agents: a tool call with the token
        !! edits the document and is logged, one without is refused, saving
        !! waits for the user's leave, and a C client (through the MCP code)
        !! reads the edit back while the window goes on drawing.
        use iso_c_binding, only: c_int, c_char, c_null_char
        use fortui, only: ui_init, ui_shutdown, net_request_t, net_fetch, NET_DONE
        use fortui_gui, only: gui_backend_t
        use office_app, only: app_setup, app_open, app_text
        use office_prefs, only: setting_set, settings_dir
        use office_api, only: api_address
        interface
            integer(c_int) function test_client(name, arguments, out) bind(C, name="fortoffice_test_client")
                import :: c_int, c_char
                character(kind=c_char), intent(in) :: name(*), arguments(*), out(*)
            end function test_client
        end interface
        type(gui_backend_t) :: b
        type(net_request_t) :: req
        type(status_t) :: st
        integer(int8), allocatable :: bytes(:), before(:)
        character(len=:), allocatable :: url, key, auth, got, log
        logical :: ok
        integer :: stat, k
        integer(c_int) :: pid
        call setting_set("api", "on")
        call execute_command_line("cp " // dir // "/sample.docx " // dir // "/api.docx")
        b%offscreen = .true.
        b%cpu_only = .true.
        call ui_init(b, 700, 700, "api", stat=stat)
        call check(stat == 0, "offscreen window for the API")
        if (stat /= 0) return
        call app_setup()
        call app_open(dir // "/api.docx")
        call app_frames(2)
        call api_address(url, key, ok)
        call check(ok .and. len(key) == 32, "the API's address and token in the settings folder")
        if (.not. ok) return
        auth = "Authorization: Bearer " // key // achar(13) // achar(10)
        call net_fetch(req, url // "/tool?name=office_edit", &
            body='{"edits":[{"op":"add_paragraph","at":"end","text":"From outside."}]}', &
            content_type="application/json", headers=auth)
        call api_wait(req)
        call check(req%status == NET_DONE .and. req%code == 200 .and. index(app_text(), "From outside.") > 0, &
            "a tool call with the token edits the document: " // itoa_t(req%status) // " " // itoa_t(req%code) // &
            " " // req%body(1:min(80, len(req%body))) // req%message)
        call net_fetch(req, url // "/text", headers="")
        call api_wait(req)
        call check(req%code == 401, "without the token: refused")
        call read_file(dir // "/api.docx", before, st)
        call net_fetch(req, url // "/tool?name=run_command", body='{"id":"file.save"}', &
            content_type="application/json", headers=auth)
        call api_wait(req)
        call read_file(dir // "/api.docx", bytes, st)
        call check(index(req%body, "Not done") > 0 .and. size(bytes) == size(before), &
            "saving waits for the user's leave")
        call execute_command_line("rm -f " // dir // "/client.out")
        pid = test_client("office_edit" // c_null_char, '{"edits":[{"op":"add_paragraph","at":"end",' // &
            '"text":"Via C."}],"track":true}' // c_null_char, &
            dir // "/client.out" // c_null_char)
        got = ""
        do k = 1, 300
            call app_frames(1)
            call read_file(dir // "/client.out", bytes, st)
            if (st%ok()) then
                if (size(bytes) > 0) then
                    got = transfer(bytes, repeat(" ", size(bytes)))
                    exit
                end if
            end if
            call execute_command_line("sleep 0.02")
        end do
        call check(index(got, "0 ") == 1 .and. index(got, "added as p") > 0 .and. &
            index(app_text(), achar(10) // "Via C." // achar(10)) > 0, &
            "a C client adds a paragraph through the window: " // got(1:min(len(got), 80)))
        call ui_shutdown()
        call setting_set("api", "off")
        call read_file(settings_dir() // "/actions.log", bytes, st)
        log = ""
        if (st%ok()) log = transfer(bytes, repeat(" ", size(bytes)))
        call check(index(log, "api" // achar(9) // "office_edit" // achar(9) // '{"edits":[{"op":"add_paragraph"') &
            > 0, &
            "every call is logged with its arguments")
    end subroutine check_api

    subroutine api_wait(r)
        !! Frames of the window until request r is answered.
        use fortui, only: net_request_t, net_poll
        type(net_request_t), intent(inout) :: r
        integer :: j
        do j = 1, 300
            call app_frames(1)
            if (net_poll(r)) return
            call execute_command_line("sleep 0.01")
        end do
    end subroutine api_wait

    subroutine app_frames(n)
        !! n frames of the app's window.
        use fortui, only: ui_frame_begin, ui_present
        use office_app, only: app_frame
        integer, intent(in) :: n
        integer :: j
        do j = 1, n
            call ui_frame_begin()
            call app_frame()
            call ui_present()
        end do
    end subroutine app_frames

    subroutine check_c_interface()
        use iso_c_binding, only: c_int, c_char, c_size_t, c_null_char
        interface
            integer(c_int) function c_client(path, first, cap) bind(C, name="fortoffice_c_client")
                import :: c_int, c_char, c_size_t
                character(kind=c_char), intent(in) :: path(*)
                character(kind=c_char), intent(out) :: first(*)
                integer(c_size_t), value :: cap
            end function c_client
            integer(c_int) function c_command(verb, path, arg, json, out, cap, needed) &
                    bind(C, name="fortoffice_docx_command")
                import :: c_int, c_char, c_size_t
                character(kind=c_char), intent(in) :: verb(*), path(*), arg(*)
                integer(c_int), value :: json
                character(kind=c_char), intent(out) :: out(*)
                integer(c_size_t), value :: cap
                integer(c_size_t), intent(out) :: needed
            end function c_command
        end interface
        character(kind=c_char, len=256) :: first
        character(kind=c_char, len=4096) :: outline
        integer(c_size_t) :: needed
        integer(c_int) :: rc
        ! the command as C calls it, from Fortran: this also links the C
        ! interface before the C client that needs it
        rc = c_command("outline" // c_null_char, dir // "/sample.docx" // c_null_char, c_null_char, 0_c_int, &
            outline, 4096_c_size_t, needed)
        call check(rc == 0 .and. index(outline(1:needed), "Coil design review") > 0, &
            "the C command interface gives the outline")
        first = ""
        rc = c_client(dir // "/sample.docx" // c_null_char, first, 256_c_size_t)
        if (rc /= 0) print '(a, i0)', "C client failed at step ", rc
        call check(rc == 0, "the C client's calls behave as documented")
        call check(first(1:index(first, c_null_char) - 1) == "Coil design review", &
            "the C client reads the first paragraph")
    end subroutine check_c_interface

    subroutine check_mcp()
        use office_mcp, only: office_mcp_action, window_gone
        use office_tools, only: tools_in_window
        character(len=:), allocatable :: response, bin, requests
        logical :: is_error
        type(status_t) :: st
        call check(window_gone("cannot connect to 127.0.0.1:34309"), &
            "a refused connection marks a window gone")
        call check(.not. window_gone("receiving from 127.0.0.1 failed or timed out"), &
            "a busy timeout does not forget a live window")
        call check(.not. window_gone(""), "no error does not mark a window gone")
        call office_mcp_action("office_read", '{"name":"office_read","arguments":{"file":"' // dir // &
            '/sample.docx","what":"outline"}}', response, is_error)
        call check(.not. is_error .and. index(response, "Coil design review") > 0, &
            "the MCP tool gives the outline")
        call office_mcp_action("office_read", '{"name":"office_read","arguments":{}}', response, is_error)
        call check(is_error .and. index(response, "file") > 0, "a missing file is an MCP error")
        ! pages to look at: images the agent sees, of the file as it stands
        tools_in_window = .false.
        call office_mcp_action("office_render", '{"name":"office_render","arguments":{"file":"' // dir // &
            '/sample.docx","pages":"1","dpi":48}}', response, is_error)
        call check(.not. is_error .and. index(response, '{"content":[{"type":"text"') == 1 .and. &
            index(response, '{"type":"image","data":"iVBORw0KGgo') > 0 .and. index(response, '"mimeType":' // &
            '"image/png"') > 0, "office_render gives the page as an image: " // response(1:min(120, len(response))))
        bin = binary()
        if (len(bin) == 0) return
        requests = '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":' // &
            '"2025-03-26"}}' // achar(10) // '{"jsonrpc":"2.0","id":2,"method":"tools/call",' // &
            '"params":{"name":"office_find","arguments":{"file":"' // dir // &
            '/sample.docx","query":"pears"}}}' // achar(10)
        call write_file(dir // "/mcp.in", str_to_bytes(requests), st)
        call check(run(bin // " mcp < " // dir // "/mcp.in > " // dir // "/mcp.out && grep -q Pears " // &
            dir // "/mcp.out"), "fortoffice mcp answers a tools/call over stdio")
    end subroutine check_mcp

    function binary() result(path)
        !! The fortoffice executable built next to this test.
        character(len=:), allocatable :: path
        character(len=512) :: line
        integer :: u, ios
        path = ""
        ! the newest: other build trees may hold older ones
        if (.not. run("ls -t $(find build -type f -name fortoffice -perm -u+x 2>/dev/null | grep -v " // &
            "dependencies) | head -1 > " // dir // "/bin.txt")) return
        open (newunit=u, file=dir // "/bin.txt", status="old", iostat=ios)
        if (ios /= 0) return
        read (u, '(a)', iostat=ios) line
        close (u)
        if (ios == 0 .and. len_trim(line) > 0) path = trim(line)
    end function binary

    subroutine dump(px, w, h, path)
        integer(int8), intent(in) :: px(:, :, :)
        integer, intent(in) :: w, h
        character(*), intent(in) :: path
        integer :: u, x, y
        character(len=32) :: head
        open (newunit=u, file=path, access="stream", form="unformatted", status="replace")
        write (head, '(a, i0, a, i0, a)') "P6 ", w, " ", h, " 255"
        write (u) trim(head) // achar(10)
        write (u) ((px(1:3, x, y), x = 1, w), y = 1, h)
        close (u)
    end subroutine dump

    logical function run(command)
        character(*), intent(in) :: command
        integer :: stat, cstat
        call execute_command_line(command, exitstat=stat, cmdstat=cstat)
        run = stat == 0 .and. cstat == 0
    end function run

    function itoa(i) result(s)
        integer, intent(in) :: i
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') i
        s = trim(buf)
    end function itoa

    function scratch_dir() result(d)
        character(len=:), allocatable :: d
        character(len=256) :: base
        integer :: n
        call get_environment_variable("FORTOFFICE_TEST_DIR", base, n)
        if (n == 0) then
            call get_environment_variable("TMPDIR", base, n)
            if (n == 0) base = "/tmp"
            base = trim(base) // "/fortoffice-test"
        end if
        d = trim(base)
        if (.not. run("mkdir -p " // d)) error stop "no scratch folder"
    end function scratch_dir

end program test_office
