module office_tools
    !! The office tools for agents: read, find, edit, render and export any
    !! document the window opens. One table gives their names, descriptions
    !! and input schemas to MCP, to Forty and to the window's HTTP API, and
    !! tool_run runs them on a window's document; tool_run_file opens a file,
    !! runs a tool and saves what it edited.
    !!
    !! Paragraphs are addressed as p12, their number in the document, and
    !! ranges as p12-p15. Reading lists every paragraph with its address, so
    !! an agent reads, then edits by address, and each edit answers with the
    !! paragraphs it changed as they read afterwards.
    use iso_fortran_env, only: int64
    use fortstd, only: status_t, read_file, base64_encode, utf8_next, utf8_count
    use fortdoc, only: document_t, editable_t, BLOCK_PARA, BLOCK_TABLE, edit_place_t, RUN_TEXT, doc_para_text, doc_place_at, PROP_BOLD, &
        PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, PROP_COLOR, PROP_HIGHLIGHT, PROP_FONT, PARA_ALIGN, &
        PARA_INDENT_LEFT, PARA_INDENT_RIGHT, PARA_INDENT_FIRST, PARA_SPACE_BEFORE, PARA_SPACE_AFTER, PARA_LINE, &
        CHANGE_INSERT, CHANGE_DELETE
    use office_docx, only: docx_kind_t, docx_kind_show_status, undo_t, docx_kind_begin, docx_kind_commit, sheet_set_cell, sheet_insert, &
        sheet_sort, sheet_filter, sheet_freeze
    use forty_brain, only: json_value, brain_images
    use fortooxml, only: pptx_t, shape_spec_t, SHAPE_UNSET, pptx_slide_new, pptx_slide_duplicate, pptx_slide_delete, &
        pptx_slide_move
    use office_graph, only: graph_t, graph_parse, graph_layout
    use office_layout, only: layout_builds, layout_t
    use office_pdf, only: export_pdf
    use office_render, only: render_pages
    implicit none
    private

    public :: N_TOOLS, tool_name, tool_description, tool_schema, tool_annotations, tool_run, tool_run_file, &
        tools_openai, tool_edits

    ! set by the window: rendering runs as a separate process, since the
    ! window's own frame cannot also draw offscreen
    logical, public, save :: tools_in_window = .false.

    integer, parameter :: N_TOOLS = 6
    character(len=*), parameter :: NL = achar(10)

contains

    ! --- the table ------------------------------------------------------------------------------

    function tool_name(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        select case (k)
        case (1); s = "office_read"
        case (2); s = "office_find"
        case (3); s = "office_edit"
        case (4); s = "office_render"
        case (6); s = "office_present"
        case default; s = "office_export"
        end select
    end function tool_name

    function tool_description(k) result(s)
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        select case (k)
        case (1)
            s = "Read a Word, OpenDocument, PowerPoint or Excel document. what=info gives its kind, pages, " // &
                "slides and paragraphs; what=outline its headings or slide titles; what=text its paragraphs, " // &
                "each with its address (p12) that office_edit takes, slides under their slide and shape " // &
                "with their speaker notes last; " // &
                "what=shapes a deck's shapes by slide with their ids, frames, colours and text (the ids office_edit's " // &
                "shape ops take); what=changes its tracked changes. Read text in pages with offset and limit (paragraphs); " // &
                "detailed=true adds styles, formatting and the click a slide paragraph appears on."
        case (2)
            s = "Find text in a document (ignoring case unless case_sensitive): each match with its paragraph's " // &
                "address and the words around it. Use it to locate what to edit instead of reading everything."
        case (3)
            s = "Edit a document with a list of edits applied in order as one step (one undo in the window). " // &
                "Each edit has an op and the paragraph `at` (p12, a range p12-p15, start or end of the main " // &
                "text): set_text (the " // &
                "paragraph's text becomes `text`), insert (`text` at `offset` characters, default the end), replace " // &
                "(`find` by `replace`, in `at` or everywhere), delete (the paragraphs, or only `find` in them), " // &
                "add_paragraph (`text` after `at`, or before it with before=true, optional `style`), format " // &
                "(bold, italic, underline, strike as true/false, size in points, color and highlight as RRGGBB, " // &
                "font, on the paragraphs or only on `find`), paragraph (align left|center|right|justify, " // &
                "style, space_before, space_after and indents in points, line as a multiple, list " // &
                "bullet|number|none), review (accept=true or false the tracked changes in `at`, all without " // &
                "`at`). track=true records the edits as tracked changes. The answer gives each edit's result " // &
                "and the changed paragraphs as they now read; check them, and after changes to formatting " // &
                "or layout look at the pages with office_render. Addresses after an added or deleted " // &
                "paragraph shift, so read again before further edits there. On slides the text in shapes is " // &
                "edited, without tracked changes and paragraph styles. Shapes on a slide (ids from office_read " // &
                "what=shapes): add_shape (`slide`, `geometry` a preset such as rect, roundRect, ellipse, diamond, " // &
                "rightArrow, chevron, flowChartDecision; `x`, `y`, `width`, `height` as 2in, 3cm, 72pt or 40% " // &
                "of the slide, plain numbers in points; `rotation` in degrees; `fill`, `line` and `text_color` as RRGGBB, " // &
                "accent1..accent6, tx1, bg1 or none, else the theme's; `line_width` in points; `dash` (dash, dot, " // &
                "sysDash, ...); `text` and its " // &
                "`size` in points; `name`), " // &
                "set_shape (`slide`, `shape` and what changes), delete_shape (`slide`, `shape`), " // &
                "add_slide (after `slide`, 0 first, the last by default; on that slide's layout), " // &
                "duplicate_slide and delete_slide (`slide`), move_slide (`slide` to place `to`), order " // &
                "(`slide`, `shape`, `to` front|back|forward|backward), align (`slide`, `shapes` a list, " // &
                "`edge` left|center|right|top|middle|bottom), distribute (`slide`, `shapes`, `direction` " // &
                "horizontal|vertical), connect " // &
                "(`slide`, `from` and `to` shapes, `route` straight|elbow|curved, `arrow` end|start|both|none, " // &
                "optionally `from_side` and `to_side` top|bottom|left|right, else the sides that give the " // &
                "shortest way without crossings), add_diagram (`slide`, `mermaid` a flowchart such as " // &
                "'flowchart TD; a[Start] --> b{OK?}; b -->|yes| c(Go); b -->|no| d[Stop]', laid out in " // &
                "layers into `x`, `y`, `width`, `height` (default the slide less 0.5in) as named shapes and " // &
                "glued connectors, its ids the shapes' names for later edits, colours from Mermaid's style, " // &
                "classDef, class and :::, otherwise from `look`: clean (default: white boxes outlined in the " // &
                "theme's accent, start and end filled), soft (light tints), bold (filled) or theme, all in " // &
                "theme colours; `size` the text in points, " // &
                "default 18, smaller where it must fit): " // &
                "connectors stay glued and follow their shapes when these move. After shape edits the answer " // &
                "lists the slide's problems (shapes off the slide or overlapping, text running out of its " // &
                "shape) for you to fix. A shape is named by its id or " // &
                "its `name`, so shapes added with names can be connected in the same call. Sheets are " // &
                "read-only for now."
        case (4)
            s = "Look at pages or slides as images, as they stand now (unsaved edits too), to judge their " // &
                "appearance: layout, fonts, overflowing or overlapping text, pictures, colours. Use it after " // &
                "formatting or layout edits and when asked how something looks. pages is a range like 2-3 " // &
                "(default the first three); dpi 72 to 150 (default 96)."
        case (6)
            s = "Present a deck that is open in a fortoffice window, live: action start (from the first " // &
                "slide), here (from the slide in view), presenter (the presenter's view), next and previous " // &
                "(a click: the next build or slide), go (`slide`), first, last, end, or status. Every answer " // &
                "says which slide and click the audience sees. office_edit on the same file changes the " // &
                "running show at once."
        case default
            s = "Export a document as PDF to `out` (default next to the file). builds=true prints a slide " // &
                "with builds as one page per click."
        end select
    end function tool_description

    function tool_schema(k, with_file) result(s)
        !! The JSON Schema of tool k's arguments; without `file` for a
        !! window's own document (Forty).
        integer, intent(in) :: k
        logical, intent(in) :: with_file
        character(len=:), allocatable :: s, props, req
        props = ""
        req = ""
        if (with_file) then
            props = '"file":{"type":"string","description":"Absolute path of a .docx, .odt, .pptx, .odp, ' // &
                '.xlsx or .ods file"},'
            req = '"file"'
        end if
        select case (k)
        case (1)
            props = props // '"what":{"type":"string","enum":["info","outline","text","shapes","changes"],' // &
                '"description":"What to read; default text"},' // &
                '"range":{"type":"string","description":"Only these paragraphs, as p10-p40"},' // &
                '"offset":{"type":"integer","description":"Paragraphs to skip; default 0"},' // &
                '"limit":{"type":"integer","description":"Paragraphs to read; default 200"},' // &
                '"detailed":{"type":"boolean","description":"Styles, formatting and builds too"}'
        case (2)
            props = props // '"query":{"type":"string","description":"The text to find"},' // &
                '"case_sensitive":{"type":"boolean"},' // &
                '"limit":{"type":"integer","description":"Matches to list; default 50"}'
            req = join(req, '"query"')
        case (3)
            props = props // '"edits":{"type":"array","minItems":1,"items":{"type":"object","properties":{' // &
                '"op":{"type":"string","enum":["set_text","insert","replace","delete","add_paragraph",' // &
                '"format","paragraph","review","add_shape","set_shape","delete_shape","connect","add_diagram",' // &
                '"add_slide","duplicate_slide","delete_slide","move_slide","order","align","distribute"]},' // &
                '"mermaid":{"type":"string","description":"add_diagram: a Mermaid flowchart"},' // &
                '"look":{"type":"string","enum":["clean","soft","bold","theme"]},' // &
                '"slide":{"type":"integer"},"shape":{"type":["integer","string"]},"geometry":{"type":"string"},' // &
                '"x":{"type":"string"},"y":{"type":"string"},"width":{"type":"string"},' // &
                '"height":{"type":"string"},"rotation":{"type":"number"},"fill":{"type":"string"},' // &
                '"line":{"type":"string"},"line_width":{"type":"number"},"name":{"type":"string"},' // &
                '"text_color":{"type":"string"},' // &
                '"dash":{"type":"string","enum":["solid","dash","dot","lgDash","dashDot","lgDashDot",' // &
                '"lgDashDotDot","sysDash","sysDot","sysDashDot","sysDashDotDot"]},' // &
                '"from":{"type":["integer","string"]},"to":{"type":["integer","string"]},' // &
                '"route":{"type":"string","enum":["straight","elbow","curved"]},' // &
                '"arrow":{"type":"string","enum":["end","start","both","none"]},' // &
                '"from_side":{"type":"string","enum":["top","bottom","left","right"]},' // &
                '"to_side":{"type":"string","enum":["top","bottom","left","right"]},' // &
                '"at":{"type":"string","description":"Paragraph address p12, range p12-p15, start or end"},' // &
                '"text":{"type":"string"},"offset":{"type":"integer"},' // &
                '"find":{"type":"string"},"replace":{"type":"string"},"before":{"type":"boolean"},' // &
                '"style":{"type":"string"},"bold":{"type":"boolean"},"italic":{"type":"boolean"},' // &
                '"underline":{"type":"boolean"},"strike":{"type":"boolean"},"size":{"type":"number"},' // &
                '"color":{"type":"string"},"highlight":{"type":"string"},"font":{"type":"string"},' // &
                '"align":{"type":"string","enum":["left","center","right","justify"]},' // &
                '"space_before":{"type":"number"},"space_after":{"type":"number"},"line":{"type":"number"},' // &
                '"indent_left":{"type":"number"},"indent_right":{"type":"number"},' // &
                '"indent_first":{"type":"number"},"list":{"type":"string","enum":["bullet","number","none"]},' // &
                '"accept":{"type":"boolean"}},"required":["op"]}},' // &
                '"track":{"type":"boolean","description":"Record the edits as tracked changes"}'
            if (with_file) props = props // ',"dry_run":{"type":"boolean","description":"Report the edits ' // &
                'without saving"}'
            req = join(req, '"edits"')
        case (4)
            props = props // '"pages":{"type":"string","description":"Pages or slides, as 1-3"},' // &
                '"dpi":{"type":"number","description":"Resolution; default 96"}'
        case (6)
            props = props // '"action":{"type":"string","enum":["start","here","presenter","next","previous",' // &
                '"go","first","last","end","status"]},"slide":{"type":"integer","description":"go: the slide"}'
            req = join(req, '"action"')
        case default
            props = props // '"to":{"type":"string","enum":["pdf"]},"out":{"type":"string"},' // &
                '"builds":{"type":"boolean","description":"A page per click of a slide'' builds"}'
        end select
        if (len(props) > 0) then
            if (props(len(props):len(props)) == ",") props = props(1:len(props) - 1)
        end if
        s = '{"type":"object","properties":{' // props // '},"required":[' // req // '],' // &
            '"additionalProperties":false}'
    contains
        function join(a, b) result(c)
            character(*), intent(in) :: a, b
            character(len=:), allocatable :: c
            if (len(a) == 0) then
                c = b
            else
                c = a // "," // b
            end if
        end function join
    end function tool_schema

    function tool_annotations(k) result(s)
        !! MCP's hints: reading, finding and rendering change nothing.
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        select case (k)
        case (1, 2, 4)
            s = '{"readOnlyHint":true,"openWorldHint":false}'
        case (6)
            s = '{"readOnlyHint":false,"destructiveHint":false,"idempotentHint":false,"openWorldHint":false}'
        case (3)
            s = '{"readOnlyHint":false,"destructiveHint":true,"idempotentHint":false,"openWorldHint":false}'
        case default
            s = '{"readOnlyHint":false,"destructiveHint":false,"idempotentHint":true,"openWorldHint":false}'
        end select
    end function tool_annotations

    function tools_openai() result(s)
        !! The tools for a window's own document as OpenAI-style function
        !! tools (Forty's model), without the file argument.
        character(len=:), allocatable :: s
        integer :: k
        s = ""
        do k = 1, N_TOOLS
            if (k > 1) s = s // ","
            s = s // '{"type":"function","function":{"name":"' // tool_name(k) // '","description":' // &
                quoted(tool_description(k)) // ',"parameters":' // tool_schema(k, .false.) // '}}'
        end do
    end function tools_openai

    ! --- running them -------------------------------------------------------------------------

    subroutine tool_run(d, name, args, author, out, is_error, edited)
        !! Tool `name` with JSON `args` on the opened document d; edits by
        !! `author` when tracked, one undo step. `edited` when d changed.
        type(docx_kind_t), intent(inout) :: d
        character(*), intent(in) :: name, args, author
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: is_error, edited
        type(undo_t), allocatable :: old(:)
        is_error = .false.
        edited = .false.
        select case (name)
        case ("office_read")
            out = read_doc(d, args)
        case ("office_find")
            out = find_in(d, args)
        case ("office_edit")
            if (d%book) then
                call sheet_edits(d, args, out, is_error, edited)
                return
            end if
            if (d%odf .or. .not. (d%slides .or. allocated(d%doc))) then
                out = "This document cannot be edited."
                is_error = .true.
                return
            end if
            call docx_kind_begin(d, old)
            if (d%slides) then
                call tool_edits(d%doc, args, author, out, is_error, edited)
            else
                call tool_edits(d%doc, args, author, out, is_error, edited)
            end if
            if (edited) call docx_kind_commit(d, old)
            ! what the edits left wrong on the slides they drew on
            if (edited .and. d%slides .and. index(args, '"slide"') > 0) out = out // slide_checks(d, args)
        case ("office_render")
            out = render(d, args, is_error)
        case ("office_export")
            out = export(d, args, is_error)
        case ("office_present")
            out = present(d, args, is_error)
        case default
            out = "No tool " // name // "; the tools are office_read, office_find, office_edit, office_render, " // &
                "office_export and office_present."
            is_error = .true.
        end select
    end subroutine tool_run

    subroutine tool_run_file(name, args, out, is_error)
        !! Tool `name` on the file its arguments name: opened, run, and
        !! saved when it edited (not on a dry run).
        character(*), intent(in) :: name, args
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: is_error
        type(docx_kind_t) :: d
        type(status_t) :: st
        character(len=:), allocatable :: path
        logical :: edited
        is_error = .true.
        path = json_value(args, "file")
        if (len_trim(path) == 0) then
            out = "Missing argument file: the absolute path of the document."
            return
        end if
        if (name == "office_present") then
            out = "No fortoffice window has " // path // " open; open it there (fortoffice " // path // &
                ") to present it."
            return
        end if
        call d%open(path, st)
        if (.not. st%ok()) then
            out = "Cannot open " // path // ": " // st%message
            return
        end if
        d%spelling = .false.
        call tool_run(d, name, args, "Agent", out, is_error, edited)
        if (.not. edited .or. is_error) return
        if (json_value(args, "dry_run") == "true") then
            out = out // NL // "(dry run: not saved)"
            return
        end if
        call d%save(path, st)
        if (.not. st%ok()) then
            out = out // NL // "Not saved: " // st%message
            is_error = .true.
        end if
    end subroutine tool_run_file

    ! --- presenting ---------------------------------------------------------------------------

    function present(d, args, is_error) result(out)
        !! A slide show driven from outside: started, stepped, moved and ended
        !! as its keys do, and where it stands.
        type(docx_kind_t), intent(inout) :: d
        character(*), intent(in) :: args
        logical, intent(out) :: is_error
        character(len=:), allocatable :: out, action, number
        type(status_t) :: st
        integer :: slide, ios
        is_error = .false.
        if (.not. (d%slides .or. d%odp)) then
            out = "Not a presentation."
            is_error = .true.
            return
        end if
        action = json_value(args, "action")
        select case (action)
        case ("start"); call d%run("view.slideshow", st)
        case ("here"); call d%run("view.slideshow_here", st)
        case ("presenter"); call d%run("view.presenter", st)
        case ("next", "previous", "first", "last", "end")
            if (.not. d%showing) then
                out = "No show is running; start one with action start."
                is_error = .true.
                return
            end if
            call d%run("show." // action, st)
        case ("go")
            number = json_value(args, "slide")
            read (number, *, iostat=ios) slide
            if (ios /= 0) then
                out = "go needs `slide`, a number."
                is_error = .true.
                return
            end if
            call d%run("show.goto:" // itoa(slide), st)
        case ("status", "")
        case default
            out = "Unknown action " // action // "."
            is_error = .true.
            return
        end select
        if (.not. st%ok()) then
            out = st%message
            is_error = .true.
            return
        end if
        out = docx_kind_show_status(d)
    end function present

    ! --- reading ------------------------------------------------------------------------------

    function read_doc(d, args) result(out)
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: args
        character(len=:), allocatable :: out, what
        what = json_value(args, "what")
        if (len(what) == 0) what = "text"
        if (d%slides .or. d%odp) then
            out = read_slides(d, args, what)
        else if (d%book) then
            if (d%odf) then
                out = read_sheets(d%odt%sheets, what)
            else
                out = read_sheets(d%xlsx%sheets, what)
            end if
        else if (d%odf .or. .not. allocated(d%doc)) then
            out = "Nothing to read."
        else
            out = read_text(d%doc, args, what, size(d%lay%pages))
        end if
    end function read_doc

    function read_sheets(sheets, what) result(out)
        !! A workbook's sheets: what=info their names and sizes; else every
        !! cell with a value as its address, shown text and formula.
        use fortdoc, only: sheet_t
        type(sheet_t), intent(in) :: sheets(:)
        character(*), intent(in) :: what
        character(len=:), allocatable :: out
        integer :: k, j
        out = ""
        do k = 1, size(sheets)
            out = out // "Sheet " // itoa(k) // ' "' // sheets(k)%name // '": ' // itoa(sheets(k)%n_cells) // &
                " cells" // NL
            if (what == "info") cycle
            do j = 1, sheets(k)%n_cells
                associate (c => sheets(k)%cells(j))
                    if (.not. allocated(c%text)) cycle
                    if (len(c%text) == 0) cycle
                    out = out // "  " // cell_address(c%row, c%col) // ": " // c%text
                    if (allocated(c%formula)) then
                        if (len(c%formula) > 0 .and. c%formula /= c%text) out = out // "  (formula " // c%formula // ")"
                    end if
                    out = out // NL
                end associate
            end do
        end do
    contains
        function cell_address(row, col) result(a)
            integer, intent(in) :: row, col
            character(len=:), allocatable :: a
            integer :: n
            a = ""
            n = col
            do while (n > 0)
                a = achar(iachar("A") + mod(n - 1, 26)) // a
                n = (n - 1) / 26
            end do
            a = a // itoa(row)
        end function cell_address
    end function read_sheets

    function read_text(e, args, what, pages) result(out)
        class(editable_t), intent(in) :: e
        character(*), intent(in) :: args, what
        integer, intent(in) :: pages
        character(len=:), allocatable :: out
        integer :: k, a, b, first, n, limit, shown, ins, del
        logical :: detailed
        detailed = json_value(args, "detailed") == "true"
        select case (what)
        case ("info")
            ins = 0
            del = 0
            do k = 1, e%n_runs
                if (e%runs(k)%change == CHANGE_INSERT) ins = ins + 1
                if (e%runs(k)%change == CHANGE_DELETE) del = del + 1
            end do
            out = "A text document of " // itoa(pages) // " pages and " // itoa(count_main(e)) // &
                " paragraphs (p1-p" // itoa(e%n_paras) // " with headers, notes and cells); " // &
                itoa(ins) // " tracked insertions and " // itoa(del) // " tracked deletions."
        case ("outline")
            out = ""
            do k = 1, e%n_paras
                if (e%paras(k)%part /= 1 .or. e%paras(k)%level < 0) cycle
                out = out // repeat("  ", e%paras(k)%level) // "p" // itoa(k) // ": " // &
                    clip(doc_para_text(e, k), 120) // NL
            end do
            if (len(out) == 0) out = "No headings."
        case ("changes")
            out = ""
            do k = 1, e%n_paras
                if (.not. any(e%runs(e%paras(k)%first_run:e%paras(k)%first_run + e%paras(k)%n_runs - 1)%change &
                    /= 0)) cycle
                out = out // "p" // itoa(k) // ": " // changes_of(e, k) // NL
            end do
            if (len(out) == 0) out = "No tracked changes."
        case default
            call range_of(json_value(args, "range"), e%n_paras, a, b)
            first = int_or(json_value(args, "offset"), 0)
            limit = int_or(json_value(args, "limit"), 200)
            out = ""
            n = 0
            shown = 0
            do k = a, b
                if (e%paras(k)%part /= 1 .and. len(json_value(args, "range")) == 0) cycle
                n = n + 1
                if (n <= first) cycle
                if (shown >= limit) then
                    out = out // "... more paragraphs: read on with offset=" // itoa(n - 1) // NL
                    exit
                end if
                shown = shown + 1
                out = out // "p" // itoa(k) // describe(e, k, detailed) // ": " // doc_para_text(e, k) // NL
            end do
            if (len(out) == 0) out = "No paragraphs there."
        end select
    end function read_text

    function describe(e, k, detailed) result(s)
        !! A paragraph's style, list label and formatting in brackets.
        class(document_t), intent(in) :: e
        integer, intent(in) :: k
        logical, intent(in) :: detailed
        character(len=:), allocatable :: s
        integer :: r
        s = ""
        if (e%paras(k)%level >= 0) s = s // " heading " // itoa(e%paras(k)%level + 1)
        if (allocated(e%paras(k)%label)) then
            if (len(e%paras(k)%label) > 0) s = s // " list " // e%paras(k)%label
        end if
        if (detailed) then
            if (len_trim(e%paras(k)%pp%style) > 0) s = s // " style " // trim(e%paras(k)%pp%style)
            r = e%paras(k)%first_run
            if (e%paras(k)%n_runs > 0) then
                s = s // " " // itoa(e%runs(r)%rp%size / 2) // " pt"
                if (e%runs(r)%rp%bold == 1) s = s // " bold"
                if (e%runs(r)%rp%italic == 1) s = s // " italic"
                if (len_trim(e%runs(r)%rp%font) > 0) s = s // " " // trim(e%runs(r)%rp%font)
            end if
            if (e%paras(k)%appear > 0) s = s // " click " // itoa(e%paras(k)%appear)
        end if
        if (len(s) > 0) s = " [" // s(2:) // "]"
    end function describe

    function read_slides(d, args, what) result(out)
        !! A deck's slides as office_read gives them, PowerPoint's or Impress's.
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: args, what
        character(len=:), allocatable :: out
        if (d%odp) then
            out = slides_read(d, d%doc, args, what)
        else
            out = slides_read(d, d%doc, args, what)
        end if
    end function read_slides

    function slides_read(d, p, args, what) result(out)
        type(docx_kind_t), intent(in) :: d
        class(document_t), intent(in) :: p
        character(*), intent(in) :: args, what
        character(len=:), allocatable :: out, title
        integer :: s, j, sh, b, q, steps
        logical :: detailed
        detailed = json_value(args, "detailed") == "true"
        out = ""
            if (.not. allocated(p%slides)) then
                out = "No slides."
                return
            end if
            select case (what)
            case ("info")
                steps = sum(p%slides(:)%steps)
                out = "A presentation of " // itoa(size(p%slides)) // " slides (" // &
                    itoa(count(p%slides(:)%hidden)) // " hidden), " // itoa(p%n_paras) // &
                    " paragraphs and " // itoa(steps) // " clicks of builds; " // &
                    itoa(nint(real(p%slide_w) / 12700.0)) // " by " // itoa(nint(real(p%slide_h) / 12700.0)) // " pt."
            case ("shapes")
                do s = 1, size(p%slides)
                    out = out // "Slide " // itoa(s) // NL
                    do j = 1, size(p%slides(s)%shapes)
                        out = out // "  " // shape_summary(p, p%slides(s)%shapes(j)) // NL
                    end do
                    out = out // problems(d, s)
                end do
            case ("outline", "text", "changes")
                do s = 1, size(p%slides)
                    title = ""
                    out = out // "Slide " // itoa(s)
                    if (p%slides(s)%hidden) out = out // " (hidden)"
                    if (p%slides(s)%steps > 0) out = out // ", " // itoa(p%slides(s)%steps) // " clicks"
                    if (what == "outline") then
                        do j = 1, size(p%slides(s)%shapes)
                            sh = p%slides(s)%shapes(j)
                            if (index(p%shapes(sh)%name, "Title") == 0 .and. index(p%shapes(sh)%name, "Titel") == 0) &
                                cycle
                            if (size(p%shapes(sh)%blocks) == 0) cycle
                            q = p%blocks(p%shapes(sh)%blocks(1))%index
                            title = doc_para_text(p, q)
                            exit
                        end do
                        out = out // ": " // clip(title, 120) // NL
                        cycle
                    end if
                    out = out // NL
                    do j = 1, size(p%slides(s)%shapes)
                        sh = p%slides(s)%shapes(j)
                        if (size(p%shapes(sh)%blocks) == 0) cycle
                        out = out // "  " // trim(p%shapes(sh)%name) // " [shape " // itoa(p%shapes(sh)%id) // "]"
                        if (detailed .and. p%shapes(sh)%appear > 0) out = out // " (click " // &
                            itoa(p%shapes(sh)%appear) // ")"
                        out = out // NL
                        do b = 1, size(p%shapes(sh)%blocks)
                            q = p%blocks(p%shapes(sh)%blocks(b))%index
                            ! a table's paragraphs cell by cell
                            if (p%blocks(p%shapes(sh)%blocks(b))%kind == BLOCK_TABLE) then
                                out = out // table_cells_text(p, q)
                                cycle
                            end if
                            if (len(doc_para_text(p, q)) == 0) cycle
                            out = out // "    p" // itoa(q) // describe(p, q, detailed) // ": " // &
                                doc_para_text(p, q) // NL
                        end do
                    end do
                    ! the speaker's notes
                    if (allocated(p%slides(s)%notes)) then
                        title = ""
                        do b = 1, size(p%slides(s)%notes)
                            q = p%blocks(p%slides(s)%notes(b))%index
                            if (len(doc_para_text(p, q)) == 0) cycle
                            title = title // "    p" // itoa(q) // ": " // doc_para_text(p, q) // NL
                        end do
                        ! empty notes left out
                        if (len(title) > 0) out = out // "  Notes" // NL // title
                    end if
                end do
            end select
    end function slides_read

    function table_cells_text(p, t) result(out)
        !! The paragraphs of table t with text, each with its row and column.
        class(document_t), intent(in) :: p
        integer, intent(in) :: t
        character(len=:), allocatable :: out
        integer :: r, c, k, q
        out = ""
        if (t < 1 .or. t > size(p%tables)) return
        do r = 1, size(p%tables(t)%rows)
            do c = 1, size(p%tables(t)%rows(r)%cells)
                associate (cell => p%tables(t)%rows(r)%cells(c))
                    if (.not. allocated(cell%blocks)) cycle
                    do k = 1, size(cell%blocks)
                        if (p%blocks(cell%blocks(k))%kind /= BLOCK_PARA) cycle
                        q = p%blocks(cell%blocks(k))%index
                        if (len(doc_para_text(p, q)) == 0) cycle
                        out = out // "    p" // itoa(q) // " [row " // itoa(r) // ", cell " // itoa(c) // "]: " // &
                            doc_para_text(p, q) // NL
                    end do
                end associate
            end do
        end do
    end function table_cells_text

    function find_in(d, args) result(out)
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: args
        character(len=:), allocatable :: out, q
        integer :: limit
        q = json_value(args, "query")
        if (len(q) == 0) then
            out = "Missing argument query."
            return
        end if
        limit = int_or(json_value(args, "limit"), 50)
        if (d%slides) then
            out = matches(d%doc, q, json_value(args, "case_sensitive") == "true", limit)
        else if (allocated(d%doc) .and. .not. (d%book .or. d%odf)) then
            out = matches(d%doc, q, json_value(args, "case_sensitive") == "true", limit)
        else
            out = "Finding in workbooks comes with the sheet editor."
        end if
    end function find_in

    function matches(e, q, exact, limit) result(out)
        class(document_t), intent(in) :: e
        character(*), intent(in) :: q
        logical, intent(in) :: exact
        integer, intent(in) :: limit
        character(len=:), allocatable :: out, t, tl, ql
        integer :: k, at, from, n
        out = ""
        n = 0
        ql = q
        if (.not. exact) ql = lower(q)
        do k = 1, e%n_paras
            t = doc_para_text(e, k)
            tl = t
            if (.not. exact) tl = lower(t)
            from = 1
            do
                at = index(tl(from:), ql)
                if (at == 0) exit
                at = at + from - 1
                n = n + 1
                if (n <= limit) out = out // "p" // itoa(k) // " at " // itoa(utf8_count(t(1:at - 1))) // ": ..." // &
                    t(char_start(t, max(1, at - 40)):char_end(t, min(len(t), at + len(q) + 39))) // "..." // NL
                from = at + max(1, len(q))
                if (from > len(tl)) exit
            end do
        end do
        if (n == 0) then
            out = "Not found: " // q
        else if (n > limit) then
            out = out // itoa(n - limit) // " more matches; narrow the query."
        end if
    end function matches

    ! --- editing ------------------------------------------------------------------------------

    subroutine sheet_edits(d, args, out, is_error, edited)
        !! A workbook's edits: set_cell ops, each one undo step; the first
        !! that fails stops the rest.
        type(docx_kind_t), intent(inout) :: d
        character(*), intent(in) :: args
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: is_error, edited
        character(len=:), allocatable :: pre, ref, sheet, op, word
        type(status_t) :: st
        integer :: j, n, row, col, sh, k, count, at, key
        out = ""
        is_error = .false.
        edited = .false.
        n = 0
        do while (len(json_value(args, "edits." // itoa(n) // ".op")) > 0)
            n = n + 1
        end do
        if (n == 0) then
            out = "No edits: pass edits as a list of objects with an op, as " // &
                '[{"op":"set_cell","sheet":"1","cell":"B2","text":"42"}].'
            is_error = .true.
            return
        end if
        do j = 0, n - 1
            pre = "edits." // itoa(j) // "."
            op = json_value(args, pre // "op")
            select case (op)
            case ("set_cell", "insert_rows", "delete_rows", "insert_columns", "delete_columns", "sort", "filter", &
                "freeze")
            case default
                out = out // itoa(j + 1) // ". " // op // ": a workbook takes set_cell, insert_rows, " // &
                    "delete_rows, insert_columns, delete_columns, sort, filter and freeze" // NL
                is_error = .true.
                exit
            end select
            ref = json_value(args, pre // "cell")
            call parse_ref(ref, row, col)
            ! the sheet by number or name, the first by default
            sheet = json_value(args, pre // "sheet")
            sh = 1
            if (len(sheet) > 0) then
                if (verify(sheet, "0123456789") == 0) then
                    read (sheet, *) sh
                else
                    sh = 0
                    associate (names => sheet_names(d))
                        do k = 1, size(names)
                            if (trim(names(k)) == sheet) sh = k
                        end do
                    end associate
                end if
            end if
            if (op == "freeze") then
                ! the rows above and the columns left of a cell
                if (row == 0 .or. sh == 0) then
                    out = out // itoa(j + 1) // ". freeze: give the cell below and right of what stays" // NL
                    is_error = .true.
                    exit
                end if
                call sheet_freeze(d, sh, row, col, st)
                if (.not. st%ok()) then
                    out = out // itoa(j + 1) // ". freeze: " // st%message // NL
                    is_error = .true.
                    exit
                end if
                edited = .true.
                out = out // itoa(j + 1) // ". freeze: above and left of " // ref // NL
                cycle
            end if
            if (op == "sort" .or. op == "filter") then
                ! a range's rows by one of its columns
                word = json_value(args, pre // "range")
                k = index(word, ":")
                if (k == 0 .or. sh == 0) then
                    out = out // itoa(j + 1) // ". " // op // ": give a range such as A2:C10 and a column" // NL
                    is_error = .true.
                    exit
                end if
                call parse_ref(word(:k - 1), row, col)
                call parse_ref(word(k + 1:), at, count)
                call parse_ref(json_value(args, pre // "by") // "1", k, key)
                if (row == 0 .or. at == 0 .or. key == 0) then
                    out = out // itoa(j + 1) // ". sort: no range " // word // " or column " // &
                        json_value(args, pre // "by") // NL
                    is_error = .true.
                    exit
                end if
                if (op == "sort") then
                    call sheet_sort(d, sh, row, col, at, count, key, json_value(args, pre // "descending") == "true", st)
                else
                    call sheet_filter(d, sh, row, col, at, count, key, json_value(args, pre // "criterion"), st)
                end if
                if (.not. st%ok()) then
                    out = out // itoa(j + 1) // ". " // op // ": " // st%message // NL
                    is_error = .true.
                    exit
                end if
                edited = .true.
                out = out // itoa(j + 1) // ". " // op // ": " // word // " by " // json_value(args, pre // "by") // NL
                cycle
            end if
            if (op /= "set_cell") then
                ! rows and columns: where (a cell, or row / column) and how many
                count = 1
                word = json_value(args, pre // "count")
                if (len(word) > 0) read (word, *, iostat=k) count
                word = json_value(args, pre // "row")
                if (len(word) > 0) read (word, *, iostat=k) row
                if (len(json_value(args, pre // "column")) > 0) call parse_ref(json_value(args, pre // "column") // "1", &
                    k, col)
                at = merge(row, col, index(op, "rows") > 0)
                if (at < 1 .or. sh == 0 .or. count < 1) then
                    out = out // itoa(j + 1) // ". " // op // ": give a cell, row or column and a count of 1 or more" // NL
                    is_error = .true.
                    exit
                end if
                call sheet_insert(d, sh, index(op, "rows") > 0, at, merge(count, -count, op(1:6) == "insert"), st)
                if (.not. st%ok()) then
                    out = out // itoa(j + 1) // ". " // op // ": " // st%message // NL
                    is_error = .true.
                    exit
                end if
                edited = .true.
                out = out // itoa(j + 1) // ". " // op // ": " // itoa(count) // " at " // itoa(at) // NL
                cycle
            end if
            if (row == 0 .or. sh == 0) then
                out = out // itoa(j + 1) // ". set_cell: no cell " // ref // " on sheet " // sheet // NL
                is_error = .true.
                exit
            end if
            call sheet_set_cell(d, sh, row, col, json_value(args, pre // "text"), st)
            if (.not. st%ok()) then
                out = out // itoa(j + 1) // ". set_cell: " // st%message // NL
                is_error = .true.
                exit
            end if
            edited = .true.
            out = out // itoa(j + 1) // ". set_cell: " // ref // " set" // NL
        end do
    contains
        subroutine parse_ref(r, row, col)
            !! "AB12" as row 12, column 28; 0, 0 for none.
            character(*), intent(in) :: r
            integer, intent(out) :: row, col
            integer :: i, ios
            row = 0
            col = 0
            i = 1
            do while (i <= len(r))
                if (scan(r(i:i), "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz") == 0) exit
                col = col * 26 + iachar(to_upper(r(i:i))) - iachar("A") + 1
                i = i + 1
            end do
            if (i > len(r) .or. col == 0) then
                col = 0
                return
            end if
            read (r(i:), *, iostat=ios) row
            if (ios /= 0 .or. row < 1) then
                row = 0
                col = 0
            end if
        end subroutine parse_ref

        function to_upper(c) result(u)
            character, intent(in) :: c
            character :: u
            u = c
            if (c >= "a" .and. c <= "z") u = achar(iachar(c) - 32)
        end function to_upper
    end subroutine sheet_edits

    function sheet_names(d) result(names)
        type(docx_kind_t), intent(in) :: d
        character(len=128), allocatable :: names(:)
        integer :: k
        if (d%odf) then
            allocate (names(size(d%odt%sheets)))
            do k = 1, size(names)
                names(k) = d%odt%sheets(k)%name
            end do
        else
            allocate (names(size(d%xlsx%sheets)))
            do k = 1, size(names)
                names(k) = d%xlsx%sheets(k)%name
            end do
        end if
    end function sheet_names

    subroutine tool_edits(e, args, author, out, is_error, edited)
        !! The edits of `args` on e in order; the first that fails stops the
        !! rest. `author` marks them when track=true.
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, author
        character(len=:), allocatable, intent(out) :: out
        logical, intent(out) :: is_error, edited
        character(len=:), allocatable :: op, pre, said, who
        logical, allocatable :: touched(:)
        integer :: j, k, n
        out = ""
        is_error = .false.
        edited = .false.
        who = ""
        if (json_value(args, "track") == "true") who = author
        n = 0
        do while (len(json_value(args, "edits." // itoa(n) // ".op")) > 0)
            n = n + 1
        end do
        if (n == 0) then
            out = "No edits: pass edits as a list of objects with an op, as " // &
                '[{"op":"set_text","at":"p3","text":"New text"}].'
            is_error = .true.
            return
        end if
        allocate (touched(0))
        do j = 0, n - 1
            pre = "edits." // itoa(j) // "."
            op = json_value(args, pre // "op")
            select case (op)
            case ("add_shape", "set_shape", "delete_shape", "connect")
                call shape_edit(e, args, pre, op, said, is_error)
            case ("add_slide", "duplicate_slide", "delete_slide", "move_slide")
                call slide_edit(e, args, pre, op, said, is_error)
            case ("order", "align", "distribute")
                call arrange_edit(e, args, pre, op, said, is_error)
            case ("add_diagram")
                call diagram_edit(e, args, pre, said, is_error)
            case default
                call one_edit(e, args, pre, op, who, said, touched, is_error)
            end select
            out = out // itoa(j + 1) // ". " // op // ": " // said // NL
            if (is_error) then
                if (j < n - 1) out = out // "The remaining " // itoa(n - 1 - j) // " edits were not made." // NL
                exit
            end if
            edited = .true.
        end do
        if (any(touched)) then
            out = out // "Now:" // NL
            do k = 1, min(size(touched), e%n_paras)
                if (touched(k)) out = out // "p" // itoa(k) // ": " // clip(doc_para_text(e, k), 300) // NL
            end do
        end if
    end subroutine tool_edits

    subroutine arrange_edit(e, args, pre, op, said, failed)
        !! Shapes of a slide arranged: order (`shape` to front, back,
        !! forward or backward), align (`shapes` along their left, center,
        !! right, top, middle or bottom), distribute (`shapes` spaced
        !! evenly, horizontal or vertical).
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre, op
        character(len=:), allocatable, intent(out) :: said
        logical, intent(out) :: failed
        type(status_t) :: st
        type(shape_spec_t) :: spec
        integer, allocatable :: ids(:), order(:)
        integer(int64), allocatable :: x(:), y(:), w(:), h(:)
        integer(int64) :: lo, hi, span, used, at
        integer :: slide, k, j, n, t
        character(len=:), allocatable :: how
        failed = .true.
        select type (e)
        type is (pptx_t)
            slide = int_or(json_value(args, pre // "slide"), 0)
            how = json_value(args, pre // "to")
            if (op == "align") how = json_value(args, pre // "edge")
            if (op == "distribute") how = json_value(args, pre // "direction")
            if (op == "order") then
                k = shape_ref(e, slide, json_value(args, pre // "shape"))
                call e%shape_order(slide, k, how, st)
                failed = .not. st%ok()
                if (failed) then
                    said = st%message
                else
                    said = "shape " // itoa(k) // " " // how
                end if
                return
            end if
            ! the shapes listed, by id or name
            allocate (ids(0))
            n = 0
            do while (len(json_value(args, pre // "shapes." // itoa(n))) > 0)
                k = shape_ref(e, slide, json_value(args, pre // "shapes." // itoa(n)))
                if (k > 0) ids = [ids, k]
                n = n + 1
            end do
            if (size(ids) < 2 .or. (op == "distribute" .and. size(ids) < 3)) then
                said = "give `shapes`, a list of at least two shapes on the slide (three to distribute)"
                return
            end if
            allocate (x(size(ids)), y(size(ids)), w(size(ids)), h(size(ids)))
            do j = 1, size(ids)
                do k = 1, size(e%slides(slide)%shapes)
                    associate (sh => e%shapes(e%slides(slide)%shapes(k)))
                        if (sh%id /= ids(j)) cycle
                        x(j) = sh%x
                        y(j) = sh%y
                        w(j) = sh%cx
                        h(j) = sh%cy
                    end associate
                end do
            end do
            do j = 1, size(ids)
                spec = shape_spec_t()
                select case (how)
                case ("left"); spec%x = minval(x)
                case ("right"); spec%x = maxval(x + w) - w(j)
                case ("center"); spec%x = (minval(x) + maxval(x + w)) / 2 - w(j) / 2
                case ("top"); spec%y = minval(y)
                case ("bottom"); spec%y = maxval(y + h) - h(j)
                case ("middle"); spec%y = (minval(y) + maxval(y + h)) / 2 - h(j) / 2
                case ("horizontal", "vertical")
                    exit
                case default
                    said = "align along left, center, right, top, middle or bottom; distribute horizontal or vertical"
                    return
                end select
                call e%shape_set(slide, ids(j), spec, st)
                if (.not. st%ok()) then
                    said = st%message
                    return
                end if
            end do
            if (how == "horizontal" .or. how == "vertical") then
                ! equal gaps between the shapes, the outer two in place
                order = [(j, j = 1, size(ids))]
                do j = 2, size(order)
                    t = order(j)
                    k = j - 1
                    do while (k >= 1)
                        if (merge(x(order(k)), y(order(k)), how == "horizontal") <= merge(x(t), y(t), &
                            how == "horizontal")) exit
                        order(k + 1) = order(k)
                        k = k - 1
                    end do
                    order(k + 1) = t
                end do
                if (how == "horizontal") then
                    lo = x(order(1))
                    hi = x(order(size(order))) + w(order(size(order)))
                    used = sum(w)
                else
                    lo = y(order(1))
                    hi = y(order(size(order))) + h(order(size(order)))
                    used = sum(h)
                end if
                span = hi - lo
                at = lo
                do j = 1, size(order)
                    spec = shape_spec_t()
                    if (how == "horizontal") then
                        spec%x = at
                        at = at + w(order(j)) + (span - used) / (size(order) - 1)
                    else
                        spec%y = at
                        at = at + h(order(j)) + (span - used) / (size(order) - 1)
                    end if
                    call e%shape_set(slide, ids(order(j)), spec, st)
                    if (.not. st%ok()) then
                        said = st%message
                        return
                    end if
                end do
            end if
            failed = .false.
            said = itoa(size(ids)) // " shapes " // trim(merge("aligned    ", "distributed", op == "align")) // " " // how
        class default
            said = "shapes are arranged on PowerPoint slides"
        end select
    end subroutine arrange_edit

    subroutine slide_edit(e, args, pre, op, said, failed)
        !! A slide op on a deck: add_slide (after `slide`, 0 first),
        !! duplicate_slide, delete_slide (`slide`), move_slide (`slide`
        !! to place `to`).
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre, op
        character(len=:), allocatable, intent(out) :: said
        logical, intent(out) :: failed
        type(status_t) :: st
        integer :: slide, to
        failed = .true.
        select type (e)
        type is (pptx_t)
            slide = int_or(json_value(args, pre // "slide"), -1)
            to = int_or(json_value(args, pre // "to"), 0)
            select case (op)
            case ("add_slide")
                if (slide < 0) slide = size(e%slides)
                call pptx_slide_new(e, slide, st)
                said = "a new slide after slide " // itoa(slide)
            case ("duplicate_slide")
                call pptx_slide_duplicate(e, slide, st)
                said = "slide " // itoa(slide) // " copied after it"
            case ("delete_slide")
                call pptx_slide_delete(e, slide, st)
                said = "slide " // itoa(slide) // " deleted"
            case default
                call pptx_slide_move(e, slide, to, st)
                said = "slide " // itoa(slide) // " moved to place " // itoa(to)
            end select
            failed = .not. st%ok()
            if (failed) said = st%message
        class default
            said = "slides are added, copied, deleted and moved in PowerPoint decks"
        end select
    end subroutine slide_edit

    subroutine shape_edit(e, args, pre, op, said, failed)
        !! A shape op on a deck's slide: what it made or changed, or why not.
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre, op
        character(len=:), allocatable, intent(out) :: said
        logical, intent(out) :: failed
        type(shape_spec_t) :: spec
        type(status_t) :: st
        integer :: slide, id, made
        character(len=:), allocatable :: v
        failed = .true.
        select type (e)
        type is (pptx_t)
            slide = int_or(json_value(args, pre // "slide"), 0)
            id = shape_ref(e, slide, json_value(args, pre // "shape"))
            spec%x = length_emu(json_value(args, pre // "x"), e%slide_w)
            spec%y = length_emu(json_value(args, pre // "y"), e%slide_h)
            spec%cx = length_emu(json_value(args, pre // "width"), e%slide_w)
            spec%cy = length_emu(json_value(args, pre // "height"), e%slide_h)
            v = json_value(args, pre // "rotation")
            if (len(v) > 0) spec%rotation = real_or(v, 0.0)
            v = json_value(args, pre // "line_width")
            if (len(v) > 0) spec%line_w = nint(real_or(v, 0.0) * 12700.0, int64)
            spec%text_size = real_or(json_value(args, pre // "size"), 0.0)
            call optional_text("text_color", spec%text_color)
            call optional_text("geometry", spec%geometry)
            call optional_text("fill", spec%fill)
            call optional_text("line", spec%line)
            call optional_text("name", spec%name)
            call optional_text("route", spec%route)
            call optional_text("dash", spec%dash)
            call optional_text("from_side", spec%from_side)
            call optional_text("to_side", spec%to_side)
            if (len(json_value(args, pre // "text")) > 0 .or. index(args, '"text":""') > 0) &
                spec%text = json_value(args, pre // "text")
            v = json_value(args, pre // "arrow")
            if (len(v) > 0) then
                spec%head = v == "start" .or. v == "both"
                spec%tail = v == "end" .or. v == "both"
            end if
            select case (op)
            case ("add_shape")
                call e%shape_add(slide, spec, made, st)
                said = "shape " // itoa(made) // " added on slide " // itoa(slide)
            case ("set_shape")
                call e%shape_set(slide, id, spec, st)
                said = "shape " // itoa(id) // " changed"
            case ("delete_shape")
                call e%shape_delete(slide, id, st)
                said = "shape " // itoa(id) // " deleted"
            case ("connect")
                call e%shape_connect(slide, shape_ref(e, slide, json_value(args, pre // "from")), &
                    shape_ref(e, slide, json_value(args, pre // "to")), spec, made, st)
                said = "connector " // itoa(made) // " from shape " // json_value(args, pre // "from") // &
                    " to shape " // json_value(args, pre // "to")
            end select
            if (.not. st%ok()) then
                said = "not done: " // st%message
                return
            end if
            failed = .false.
        class default
            said = "shapes are edited on slides only"
        end select
    contains
        subroutine optional_text(key, field)
            character(*), intent(in) :: key
            character(len=:), allocatable, intent(inout) :: field
            if (len(json_value(args, pre // key)) > 0) field = json_value(args, pre // key)
        end subroutine optional_text
    end subroutine shape_edit

    subroutine diagram_edit(e, args, pre, said, failed)
        !! A Mermaid flowchart laid out and drawn on a slide: a shape per
        !! node named by its id, a glued connector per edge (out of and into
        !! the sides facing the flow, fanning out as in an org chart), a
        !! text box beside each labelled edge.
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre
        character(len=:), allocatable, intent(out) :: said
        logical, intent(out) :: failed
        type(graph_t) :: g
        type(shape_spec_t) :: spec
        type(status_t) :: st
        character(len=:), allocatable :: error, out_side, in_side, look
        integer :: slide, k, j, f, t, made, shapes, links
        integer(int64) :: bx, by, bw, bh, margin
        real :: font, scale, lx, ly, lw, em
        failed = .true.
        select type (e)
        type is (pptx_t)
            slide = int_or(json_value(args, pre // "slide"), 0)
            if (len_trim(json_value(args, pre // "mermaid")) == 0) then
                said = "not drawn: add_diagram needs `mermaid`, the flowchart as text, for example " // &
                    '"mermaid":"flowchart TD\n  a[Idea] --> b{Works?}\n  b -->|yes| c[Ship]\n  b -->|no| a"'
                return
            end if
            call graph_parse(json_value(args, pre // "mermaid"), g, error)
            if (len(error) > 0) then
                said = "not drawn, the Mermaid text has an error: " // error
                return
            end if
            margin = 457200
            bx = length_emu(json_value(args, pre // "x"), e%slide_w)
            by = length_emu(json_value(args, pre // "y"), e%slide_h)
            bw = length_emu(json_value(args, pre // "width"), e%slide_w)
            bh = length_emu(json_value(args, pre // "height"), e%slide_h)
            if (bx == SHAPE_UNSET) bx = margin
            if (by == SHAPE_UNSET) by = margin
            if (bw == SHAPE_UNSET) bw = e%slide_w - bx - margin
            if (bh == SHAPE_UNSET) bh = e%slide_h - by - margin
            font = real_or(json_value(args, pre // "size"), 18.0)
            look = json_value(args, pre // "look")
            if (len(look) == 0) look = "clean"
            if (all(look /= [character(5) :: "clean", "soft", "bold", "theme"])) then
                said = "not drawn: look is clean, soft, bold or theme, not " // look
                return
            end if
            ! the gap a third of the text's line, to scale with it
            call graph_layout(g, [real(bx), real(by), real(bw), real(bh)], font, 1.8 * font * 12700.0)
            scale = 1.0
            do k = 1, g%n
                if (.not. g%nodes(k)%dummy) then
                    scale = g%nodes(k)%w / max(1.0, natural_width(g, k, font))
                    exit
                end if
            end do
            shapes = 0
            do k = 1, g%n
                if (g%nodes(k)%dummy) cycle
                spec = shape_spec_t(x=nint(g%nodes(k)%x, int64), y=nint(g%nodes(k)%y, int64), &
                    cx=nint(g%nodes(k)%w, int64), cy=nint(g%nodes(k)%h, int64), text_size=max(8.0, font * scale))
                spec%geometry = trim(g%nodes(k)%geometry)
                spec%name = g%nodes(k)%id
                call node_look(look, trim(g%nodes(k)%geometry), spec)
                if (len_trim(g%nodes(k)%fill) > 0) spec%fill = g%nodes(k)%fill
                if (len_trim(g%nodes(k)%stroke) > 0) spec%line = g%nodes(k)%stroke
                if (len_trim(g%nodes(k)%color) > 0) spec%text_color = g%nodes(k)%color
                spec%text = g%nodes(k)%text
                call e%shape_add(slide, spec, made, st)
                if (.not. st%ok()) then
                    said = "not drawn: " // st%message
                    return
                end if
                shapes = shapes + 1
            end do
            links = 0
            do j = 1, g%m
                f = g%edges(j)%from
                t = g%edges(j)%to
                if (f == t) cycle
                spec = shape_spec_t()
                spec%route = "elbow"
                if (g%ring) spec%route = "curved"
                if (look /= "theme") then
                    spec%line = "tx1:50"
                    spec%line_w = 12700
                end if
                spec%tail = g%edges(j)%arrow
                if (g%edges(j)%thick) spec%line_w = 28575
                if (g%edges(j)%dashed) spec%dash = "dash"
                call flow_sides(g%direction, out_side, in_side)
                ! along the flow between neighbouring layers; an edge over
                ! more finds its own way in
                if (g%ring) then
                    ! along the ring's turn: out and in along its tangents
                    spec%from_side = tangent_side(g%nodes(f)%order, g%n, .true.)
                    spec%to_side = tangent_side(g%nodes(t)%order, g%n, .false.)
                end if
                if (.not. g%edges(j)%back .and. .not. g%ring) then
                    spec%from_side = out_side
                    if (abs(g%nodes(t)%layer - g%nodes(f)%layer) == 1) spec%to_side = in_side
                end if
                spec%name = g%nodes(f)%id // "->" // g%nodes(t)%id
                call e%shape_connect(slide, node_id(e, slide, g%nodes(f)%id), node_id(e, slide, g%nodes(t)%id), &
                    spec, made, st)
                if (.not. st%ok()) then
                    said = "not drawn: " // st%message
                    return
                end if
                links = links + 1
                if (len(g%edges(j)%label) == 0) cycle
                ! the label beside the way just before it enters its node
                em = font * scale * 12700
                lw = len(g%edges(j)%label) * 0.6 * em + 1.6 * em
                select case (g%direction)
                case ("LR")
                    lx = g%nodes(t)%x - lw - 0.2 * em
                    ly = g%nodes(t)%y + g%nodes(t)%h / 2 - 1.7 * em
                case ("RL")
                    lx = g%nodes(t)%x + g%nodes(t)%w + 0.2 * em
                    ly = g%nodes(t)%y + g%nodes(t)%h / 2 - 1.7 * em
                case ("BT")
                    lx = g%nodes(t)%x + g%nodes(t)%w / 2 + 0.1 * em
                    ly = g%nodes(t)%y + g%nodes(t)%h + 0.1 * em
                case default
                    lx = g%nodes(t)%x + g%nodes(t)%w / 2 + 0.1 * em
                    ly = g%nodes(t)%y - 1.7 * em
                end select
                spec = shape_spec_t(x=nint(lx, int64), y=nint(ly, int64), cx=nint(lw, int64), cy=nint(1.6 * em, int64), &
                    text_size=max(8.0, 0.8 * font * scale), text_box=.true.)
                if (look /= "theme") spec%text_color = "tx1:35"
                spec%text = g%edges(j)%label
                ! named after its connector, so that it moves with it
                spec%name = g%nodes(f)%id // "->" // g%nodes(t)%id // " label"
                spec%geometry = "rect"
                call e%shape_add(slide, spec, made, st)
            end do
            said = itoa(shapes) // " shapes and " // itoa(links) // " connectors drawn, named by their Mermaid ids"
            failed = .false.
        class default
            said = "diagrams are drawn on slides only"
        end select
    contains
        subroutine node_look(look, geometry, spec)
            !! A node's colours in a look, all the deck's theme colours so a
            !! new theme restyles the diagram: clean (white boxes outlined in
            !! accent 1, start and end filled), soft (light tints, no
            !! outlines), bold (filled accent 1, decisions accent 2), theme
            !! (PowerPoint's default shape style).
            character(*), intent(in) :: look, geometry
            type(shape_spec_t), intent(inout) :: spec
            logical :: ends
            ends = any(geometry == [character(20) :: "flowChartTerminator", "ellipse"])
            select case (look)
            case ("clean")
                spec%fill = "bg1"
                spec%line = "accent1"
                spec%line_w = 19050
                spec%text_color = "tx1"
                if (geometry == "flowChartDecision") spec%fill = "accent1:90"
                if (ends) then
                    spec%fill = "accent1"
                    spec%text_color = "bg1"
                end if
            case ("soft")
                spec%fill = "accent1:80"
                spec%line = "none"
                spec%text_color = "tx1"
                if (geometry == "flowChartDecision") spec%fill = "accent2:80"
                if (ends) then
                    spec%fill = "accent1"
                    spec%text_color = "bg1"
                end if
            case ("bold")
                spec%fill = "accent1"
                spec%line = "none"
                spec%text_color = "bg1"
                if (geometry == "flowChartDecision") spec%fill = "accent2"
                if (ends) spec%fill = "accent1:-25"
            end select
        end subroutine node_look

        subroutine flow_sides(direction, out_side, in_side)
            character(*), intent(in) :: direction
            character(len=:), allocatable, intent(out) :: out_side, in_side
            select case (direction)
            case ("LR"); out_side = "right"; in_side = "left"
            case ("RL"); out_side = "left"; in_side = "right"
            case ("BT"); out_side = "top"; in_side = "bottom"
            case default; out_side = "bottom"; in_side = "top"
            end select
        end subroutine flow_sides

        function tangent_side(order, n, leaving) result(side)
            !! The side of the ring's node `order` (of n, clockwise from
            !! the top) that its clockwise tangent leaves by, or that a way
            !! along the tangent enters by.
            integer, intent(in) :: order, n
            logical, intent(in) :: leaving
            character(len=:), allocatable :: side
            real :: a, tx, ty
            a = -acos(-1.0) / 2 + 2 * acos(-1.0) * (order - 1) / n
            tx = -sin(a)
            ty = cos(a)
            if (.not. leaving) then
                tx = -tx
                ty = -ty
            end if
            if (abs(tx) >= abs(ty)) then
                side = merge("right", "left ", tx > 0)
            else
                side = merge("bottom", "top   ", ty > 0)
            end if
            side = trim(side)
        end function tangent_side

        real function natural_width(g, k, font) result(w)
            use office_graph, only: graph_layout
            type(graph_t), intent(in) :: g
            integer, intent(in) :: k
            real, intent(in) :: font
            type(graph_t) :: one
            one%direction = "TD"
            allocate (one%nodes(1), one%edges(1))
            one%n = 1
            one%nodes(1) = g%nodes(k)
            one%nodes(1)%dummy = .false.
            call graph_layout(one, [0.0, 0.0, 1.0e12, 1.0e12], font, 1.0)
            w = one%nodes(1)%w
        end function natural_width

        integer function node_id(p, slide, name) result(id)
            !! The last shape on the slide named `name` (by name only: a
            !! Mermaid id may be a number).
            type(pptx_t), intent(in) :: p
            integer, intent(in) :: slide
            character(*), intent(in) :: name
            integer :: q
            id = 0
            if (slide < 1 .or. slide > size(p%slides)) return
            do q = 1, size(p%slides(slide)%shapes)
                if (trim(p%shapes(p%slides(slide)%shapes(q))%name) == name) id = p%shapes(p%slides(slide)%shapes(q))%id
            end do
        end function node_id
    end subroutine diagram_edit

    integer function shape_ref(p, slide, t) result(id)
        !! A shape named by its id or its name on the slide, 0 if none.
        type(pptx_t), intent(in) :: p
        integer, intent(in) :: slide
        character(*), intent(in) :: t
        integer :: j, ios
        id = 0
        if (len_trim(t) == 0) return
        read (t, *, iostat=ios) id
        if (ios == 0 .and. verify(trim(t), "0123456789") == 0) return
        id = 0
        if (slide < 1 .or. slide > size(p%slides)) return
        do j = 1, size(p%slides(slide)%shapes)
            if (trim(p%shapes(p%slides(slide)%shapes(j))%name) == trim(t)) then
                id = p%shapes(p%slides(slide)%shapes(j))%id
                return
            end if
        end do
    end function shape_ref

    integer(int64) function length_emu(t, whole) result(v)
        !! A length as an agent writes it (2in, 3cm, 20mm, 72pt, 40% of
        !! `whole`, 914400emu, a plain number in points) in EMU; unset for "".
        character(*), intent(in) :: t
        integer(int64), intent(in) :: whole
        character(len=:), allocatable :: s
        real :: x, unit
        integer :: ios
        v = SHAPE_UNSET
        s = trim(adjustl(t))
        if (len(s) == 0) return
        unit = 12700.0
        if (ends_with(s, "in")) then
            unit = 914400.0
            s = s(:len(s) - 2)
        else if (ends_with(s, "cm")) then
            unit = 360000.0
            s = s(:len(s) - 2)
        else if (ends_with(s, "mm")) then
            unit = 36000.0
            s = s(:len(s) - 2)
        else if (ends_with(s, "pt")) then
            s = s(:len(s) - 2)
        else if (ends_with(s, "emu")) then
            unit = 1.0
            s = s(:len(s) - 3)
        else if (ends_with(s, "%")) then
            unit = real(whole) / 100.0
            s = s(:len(s) - 1)
        end if
        read (s, *, iostat=ios) x
        if (ios /= 0) return
        v = nint(x * unit, int64)
    contains
        logical function ends_with(a, b)
            character(*), intent(in) :: a, b
            ends_with = .false.
            if (len(a) >= len(b)) ends_with = a(len(a) - len(b) + 1:) == b
        end function ends_with
    end function length_emu

    subroutine one_edit(e, args, pre, op, who, said, touched, failed)
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre, op, who
        character(len=:), allocatable, intent(out) :: said
        logical, allocatable, intent(inout) :: touched(:)
        logical, intent(out) :: failed
        type(status_t) :: st
        character(len=:), allocatable :: at, text, find
        integer :: a, b, k, n, off, j
        failed = .true.
        at = json_value(args, pre // "at")
        text = json_value(args, pre // "text")
        find = json_value(args, pre // "find")
        a = 0
        b = 0
        ! the main text's first and last paragraphs by name
        if (at == "start" .or. at == "end") then
            do k = 1, e%n_paras
                if (e%paras(k)%part /= 1) cycle
                if (a == 0) a = k
                b = k
            end do
            if (at == "start") b = a
            if (at == "end") a = b
            at = "p" // itoa(a)
        end if
        if (len(at) > 0) then
            call range_of(at, e%n_paras, a, b)
            if (a < 1 .or. b < a) then
                said = "no paragraph " // at // "; the paragraphs are p1-p" // itoa(e%n_paras)
                return
            end if
        else if (op /= "review" .and. op /= "replace") then
            said = "missing at, the paragraph as p12 (office_read or office_find give addresses)"
            return
        end if
        select case (op)
        case ("set_text")
            do k = a, b
                if (k == a) then
                    call replace_span(e, k, 0, len(doc_para_text(e, k)), text, who, st)
                else
                    call replace_span(e, k, 0, len(doc_para_text(e, k)), "", who, st)
                end if
                if (.not. st%ok()) exit
                call mark(k)
            end do
            said = "done"
        case ("insert")
            off = int_or(json_value(args, pre // "offset"), -1)
            off = byte_offset(doc_para_text(e, a), off)
            call replace_span(e, a, off, off, text, who, st)
            call mark(a)
            said = "done"
        case ("replace")
            if (len(find) == 0) then
                said = "missing find, the text to replace"
                return
            end if
            if (a == 0) then
                a = 1
                b = e%n_paras
            end if
            n = 0
            do k = a, b
                j = n
                call replace_all(e, k, find, json_value(args, pre // "replace"), who, n, st)
                if (n > j) call mark(k)
                if (.not. st%ok()) exit
            end do
            said = itoa(n) // " replaced"
            if (n == 0) said = "not found: " // find
        case ("delete")
            if (len(find) > 0) then
                n = 0
                do k = a, b
                    call replace_all(e, k, find, "", who, n, st)
                    if (.not. st%ok()) exit
                end do
                said = itoa(n) // " deleted"
            else
                call delete_paras(e, a, b, who, st)
                said = "deleted p" // itoa(a)
                if (b > a) said = said // "-p" // itoa(b)
                said = said // "; later paragraphs moved up by " // itoa(b - a + 1)
            end if
        case ("add_paragraph")
            if (json_value(args, pre // "before") == "true") then
                k = a
                call split_at(e, a, 0, who, st)
            else
                k = b + 1
                call split_at(e, b, len(doc_para_text(e, b)), who, st)
            end if
            if (st%ok() .and. len(text) > 0) call replace_span(e, k, 0, len(doc_para_text(e, k)), text, who, st)
            if (st%ok() .and. len(json_value(args, pre // "style")) > 0) &
                call e%para_style(k, json_value(args, pre // "style"), st)
            call mark(k)
            said = "added as p" // itoa(k) // "; later paragraphs moved down by 1"
        case ("format")
            call format_paras(e, args, pre, a, b, find, st, n)
            do k = a, b
                call mark(k)
            end do
            said = "done"
            if (n == 0 .and. len(find) > 0) said = "not found: " // find
        case ("paragraph")
            call paragraph_props(e, args, pre, a, b, st)
            do k = a, b
                call mark(k)
            end do
            said = "done"
        case ("review")
            if (a == 0) then
                call e%review(json_value(args, pre // "accept") /= "false", 0, 0, st)
            else
                call e%review(json_value(args, pre // "accept") /= "false", a, b, st)
            end if
            said = merge("accepted", "rejected", json_value(args, pre // "accept") /= "false")
        case default
            said = "no op " // op // "; the ops are set_text, insert, replace, delete, add_paragraph, " // &
                "format, paragraph and review"
            return
        end select
        if (.not. st%ok()) then
            said = "failed: " // st%message
            return
        end if
        failed = .false.
    contains
        subroutine mark(k)
            integer, intent(in) :: k
            logical, allocatable :: grown(:)
            if (k < 1) return
            if (k > size(touched)) then
                allocate (grown(max(k, e%n_paras)))
                grown = .false.
                grown(1:size(touched)) = touched
                call move_alloc(grown, touched)
            end if
            touched(k) = .true.
        end subroutine mark
    end subroutine one_edit

    subroutine replace_span(e, k, i0, i1, text, who, st)
        !! Bytes i0..i1 of paragraph k's text replaced by `text`.
        class(editable_t), intent(inout) :: e
        integer, intent(in) :: k, i0, i1
        character(*), intent(in) :: text, who
        type(status_t), intent(out) :: st
        type(edit_place_t) :: at
        st = status_t()
        ! the new text first, in the formatting of the first character it
        ! replaces (its colour, bold, size ...), then the old text after it:
        ! deleted first, an emptied paragraph would give it its mark's
        if (len(text) > 0) then
            at = doc_place_at(e, k, i0)
            if (i1 > i0) then
                at = doc_place_at(e, k, i0 + 1)
                if (at%run > 0) then
                    if (e%runs(at%run)%kind == RUN_TEXT .and. at%offset >= 1) then
                        at%offset = at%offset - 1
                    else
                        at = doc_place_at(e, k, i0)
                    end if
                end if
            end if
            if (len(who) > 0) then
                call e%insert(at, text, st, author=who)
            else
                call e%insert(at, text, st)
            end if
            if (.not. st%ok()) return
        end if
        if (i1 > i0) then
            if (len(who) > 0) then
                call e%delete(doc_place_at(e, k, i0 + len(text)), doc_place_at(e, k, i1 + len(text)), st, &
                    author=who)
            else
                call e%delete(doc_place_at(e, k, i0 + len(text)), doc_place_at(e, k, i1 + len(text)), st)
            end if
        end if
    end subroutine replace_span

    pure integer function byte_offset(t, chars) result(b)
        !! The byte offset of `chars` characters into t; the end of t for a
        !! negative or too large count.
        character(*), intent(in) :: t
        integer, intent(in) :: chars
        integer :: n, k, cp
        b = len(t)
        if (chars < 0) return
        k = 1
        n = 0
        do while (k <= len(t) .and. n < chars)
            call utf8_next(t, k, cp)
            n = n + 1
        end do
        b = min(len(t), k - 1)
    end function byte_offset

    pure integer function char_start(t, i) result(k)
        !! Byte i moved back to the first byte of its character.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        k = i
        do while (k > 1)
            if (iand(iachar(t(k:k)), 192) /= 128) exit
            k = k - 1
        end do
    end function char_start

    pure integer function char_end(t, i) result(k)
        !! Byte i moved on to the last byte of its character.
        character(*), intent(in) :: t
        integer, intent(in) :: i
        k = i
        do while (k < len(t))
            if (iand(iachar(t(k + 1:k + 1)), 192) /= 128) exit
            k = k + 1
        end do
    end function char_end

    subroutine replace_all(e, k, find, by, who, n, st)
        !! Every `find` in paragraph k replaced by `by`, from the end so that
        !! the earlier places stay; n counts them.
        class(editable_t), intent(inout) :: e
        integer, intent(in) :: k
        character(*), intent(in) :: find, by, who
        integer, intent(inout) :: n
        type(status_t), intent(out) :: st
        character(len=:), allocatable :: t
        integer, allocatable :: at(:)
        integer :: from, p, j
        st = status_t()
        t = doc_para_text(e, k)
        allocate (at(0))
        from = 1
        do
            p = index(t(from:), find)
            if (p == 0) exit
            at = [at, from + p - 1]
            from = from + p - 1 + len(find)
            if (from > len(t)) exit
        end do
        do j = size(at), 1, -1
            call replace_span(e, k, at(j) - 1, at(j) - 1 + len(find), by, who, st)
            if (.not. st%ok()) return
            n = n + 1
        end do
    end subroutine replace_all

    subroutine split_at(e, k, i, who, st)
        class(editable_t), intent(inout) :: e
        integer, intent(in) :: k, i
        character(*), intent(in) :: who
        type(status_t), intent(out) :: st
        if (len(who) > 0) then
            call e%split(doc_place_at(e, k, i), st, author=who)
        else
            call e%split(doc_place_at(e, k, i), st)
        end if
    end subroutine split_at

    subroutine delete_paras(e, a, b, who, st)
        !! Paragraphs a..b with their marks: from a's start to the next
        !! paragraph's start, or from the previous one's end for the last.
        class(editable_t), intent(inout) :: e
        integer, intent(in) :: a, b
        character(*), intent(in) :: who
        type(status_t), intent(out) :: st
        type(edit_place_t) :: from, to
        if (b < e%n_paras .and. e%paras(min(b + 1, e%n_paras))%part == e%paras(a)%part) then
            from = doc_place_at(e, a, 0)
            to = doc_place_at(e, b + 1, 0)
        else if (a > 1) then
            from = doc_place_at(e, a - 1, len(doc_para_text(e, a - 1)))
            to = doc_place_at(e, b, len(doc_para_text(e, b)))
        else
            from = doc_place_at(e, a, 0)
            to = doc_place_at(e, b, len(doc_para_text(e, b)))
        end if
        if (len(who) > 0) then
            call e%delete(from, to, st, author=who)
        else
            call e%delete(from, to, st)
        end if
    end subroutine delete_paras

    subroutine format_paras(e, args, pre, a, b, find, st, n)
        !! The run properties an edit names on paragraphs a..b, or on the
        !! places of `find` in them; n counts those places.
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre, find
        integer, intent(in) :: a, b
        type(status_t), intent(out) :: st
        integer, intent(out) :: n
        character(len=16), parameter :: NAMES(8) = [character(16) :: "bold", "italic", "underline", "strike", &
            "size", "color", "highlight", "font"]
        integer, parameter :: PROPS(8) = [PROP_BOLD, PROP_ITALIC, PROP_UNDERLINE, PROP_STRIKE, PROP_SIZE, &
            PROP_COLOR, PROP_HIGHLIGHT, PROP_FONT]
        character(len=:), allocatable :: v, t
        integer :: j, k, p, from
        st = status_t()
        n = 0
        do j = 1, size(NAMES)
            v = json_value(args, pre // trim(NAMES(j)))
            if (len(v) == 0) cycle
            if (j <= 4) v = merge("   ", "off", v == "true")
            if (j == 6 .or. j == 7) then
                if (v(1:1) == "#") v = v(2:)
            end if
            v = trim(v)
            do k = a, b
                t = doc_para_text(e, k)
                if (len(find) == 0) then
                    if (len(t) == 0) cycle
                    call e%format(doc_place_at(e, k, 0), doc_place_at(e, k, len(t)), PROPS(j), v, st)
                    if (.not. st%ok()) return
                    cycle
                end if
                from = 1
                do
                    p = index(t(from:), find)
                    if (p == 0) exit
                    p = from + p - 1
                    call e%format(doc_place_at(e, k, p - 1), doc_place_at(e, k, p - 1 + len(find)), PROPS(j), &
                        v, st)
                    if (.not. st%ok()) return
                    if (j == 1 .or. len(find) > 0) n = n + 1
                    from = p + len(find)
                    if (from > len(t)) exit
                end do
            end do
        end do
    end subroutine format_paras

    subroutine paragraph_props(e, args, pre, a, b, st)
        class(editable_t), intent(inout) :: e
        character(*), intent(in) :: args, pre
        integer, intent(in) :: a, b
        type(status_t), intent(out) :: st
        character(len=16), parameter :: NAMES(7) = [character(16) :: "align", "indent_left", "indent_right", &
            "indent_first", "space_before", "space_after", "line"]
        integer, parameter :: PROPS(7) = [PARA_ALIGN, PARA_INDENT_LEFT, PARA_INDENT_RIGHT, PARA_INDENT_FIRST, &
            PARA_SPACE_BEFORE, PARA_SPACE_AFTER, PARA_LINE]
        character(len=:), allocatable :: v
        integer :: j, k
        st = status_t()
        v = json_value(args, pre // "style")
        if (len(v) > 0) then
            do k = a, b
                call e%para_style(k, v, st)
                if (.not. st%ok()) return
            end do
        end if
        do j = 1, size(NAMES)
            v = json_value(args, pre // trim(NAMES(j)))
            if (len(v) == 0) cycle
            do k = a, b
                call e%para_prop(k, PROPS(j), v, st)
                if (.not. st%ok()) return
            end do
        end do
        v = json_value(args, pre // "list")
        if (v == "none") then
            call e%list(a, b, "", st)
        else if (len(v) > 0) then
            call e%list(a, b, v, st)
        end if
    end subroutine paragraph_props

    ! --- looking and exporting ----------------------------------------------------------------

    function render(d, args, failed) result(out)
        !! Pages of the document as it stands, unsaved edits too: a text
        !! document through a copy written from the window's model, a deck or
        !! workbook (not edited here) from its file.
        type(docx_kind_t), intent(inout) :: d
        character(*), intent(in) :: args
        logical, intent(out) :: failed
        character(len=:), allocatable :: out, dir, src, v
        character(len=512) :: exe
        type(status_t) :: st
        real :: dpi
        integer :: a, b, n, k, ios, dot
        failed = .true.
        if (.not. allocated(d%path)) then
            out = "The document has no file yet; save it first."
            return
        end if
        dpi = 96.0
        v = json_value(args, "dpi")
        if (len(v) > 0) read (v, *, iostat=ios) dpi
        if (dpi < 36.0 .or. dpi > 300.0) dpi = 96.0
        call range_of(json_value(args, "pages"), size(d%lay%pages), a, b)
        if (len(json_value(args, "pages")) == 0) b = min(size(d%lay%pages), 3)
        if (a < 1 .or. b < a) then
            out = "No pages " // json_value(args, "pages") // "; there are " // itoa(size(d%lay%pages)) // "."
            return
        end if
        dir = temp_dir()
        src = d%path
        if ((d%slides .and. d%modified) .or. (allocated(d%doc) .and. .not. (d%slides .or. d%book .or. d%odf))) then
            dot = index(d%path, ".", back=.true.)
            src = dir // "/snapshot" // d%path(dot:)
            if (d%slides) then
                call d%doc%save(src, st)
            else
                call d%doc%save(src, st)
            end if
            if (.not. st%ok()) then
                out = "Not rendered: " // st%message
                return
            end if
        end if
        if (tools_in_window) then
            ! fortoffice itself, unless another program (a test) hosts the
            ! window: then $FORTOFFICE or fortoffice on the PATH
            call get_command_argument(0, exe)
            if (index(exe, "/", back=.true.) > 0) then
                v = trim(exe(index(exe, "/", back=.true.) + 1:))
            else
                v = trim(exe)
            end if
            if (v /= "fortoffice" .and. v /= "fortoffice.exe") then
                call get_environment_variable("FORTOFFICE", exe, n)
                if (n == 0) exe = "fortoffice"
            end if
            call execute_command_line("'" // trim(exe) // "' docx render '" // src // "' '" // dir // "' " // &
                itoa(nint(dpi)) // " " // itoa(a) // "-" // itoa(b) // " > /dev/null 2>&1", exitstat=ios)
            n = b
            if (ios /= 0) then
                out = "Not rendered: the renderer failed."
                return
            end if
        else
            call render_pages(src, dir, dpi, n, st, a, b)
            if (.not. st%ok()) then
                out = "Not rendered: " // st%message
                return
            end if
        end if
        out = "Pages " // itoa(a) // "-" // itoa(min(b, n)) // " of " // itoa(size(d%lay%pages)) // &
            " as PNG images; look at them:"
        do k = a, min(b, n)
            out = out // NL // dir // "/page-" // itoa(k) // ".png"
        end do
        failed = .false.
    end function render

    function export(d, args, failed) result(out)
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: args
        logical, intent(out) :: failed
        character(len=:), allocatable :: out, path
        type(layout_t) :: lay
        type(status_t) :: st
        integer :: dot
        failed = .true.
        path = json_value(args, "out")
        if (len(path) == 0) then
            if (.not. allocated(d%path)) then
                out = "Missing out, the PDF's path."
                return
            end if
            path = d%path
            dot = index(path, ".", back=.true.)
            if (dot > index(path, "/", back=.true.)) path = path(1:dot - 1)
            path = path // ".pdf"
        end if
        lay = d%lay
        if (json_value(args, "builds") == "true") lay = layout_builds(lay)
        if (d%slides) then
            call export_pdf(d%doc, lay, path, st)
        else if (d%book) then
            call export_pdf(d%xlsx, lay, path, st)
        else if (d%odf) then
            call export_pdf(d%odt, lay, path, st)
        else
            call export_pdf(d%doc, lay, path, st)
        end if
        if (.not. st%ok()) then
            out = "Not exported: " // st%message
            return
        end if
        out = itoa(size(lay%pages)) // " pages to " // path
        failed = .false.
    end function export

    ! --- small helpers ------------------------------------------------------------------------

    subroutine range_of(text, n, a, b)
        !! "p12" or "p12-p15" (p optional) as paragraphs a..b; all 1..n for "".
        character(*), intent(in) :: text
        integer, intent(in) :: n
        integer, intent(out) :: a, b
        character(len=:), allocatable :: t
        integer :: dash
        t = ""
        do dash = 1, len(text)
            if (index("pP ", text(dash:dash)) == 0) t = t // text(dash:dash)
        end do
        a = 1
        b = n
        if (len(t) == 0) return
        dash = index(t, "-")
        if (dash == 0) then
            a = int_or(t, 0)
            b = a
        else
            a = int_or(t(1:dash - 1), 0)
            b = int_or(t(dash + 1:), 0)
        end if
        if (a > n .or. b > n) then
            a = 0
            b = -1
        end if
    end subroutine range_of

    integer function count_main(e) result(n)
        class(document_t), intent(in) :: e
        integer :: k
        n = 0
        do k = 1, e%n_paras
            if (e%paras(k)%part == 1) n = n + 1
        end do
    end function count_main

    function changes_of(e, k) result(s)
        !! Paragraph k's tracked insertions and deletions with their authors.
        class(document_t), intent(in) :: e
        integer, intent(in) :: k
        character(len=:), allocatable :: s
        integer :: r
        s = ""
        do r = e%paras(k)%first_run, e%paras(k)%first_run + e%paras(k)%n_runs - 1
            if (e%runs(r)%change == 0 .or. .not. allocated(e%runs(r)%text)) cycle
            if (e%runs(r)%change == CHANGE_INSERT) then
                s = s // "+" // quoted(e%runs(r)%text)
            else if (e%runs(r)%change == CHANGE_DELETE) then
                s = s // "-" // quoted(e%runs(r)%text)
            else
                cycle
            end if
            if (len_trim(e%runs(r)%author) > 0) s = s // " by " // trim(e%runs(r)%author)
            s = s // "; "
        end do
    end function changes_of

    function temp_dir() result(dir)
        !! A new directory for rendered pages.
        character(len=:), allocatable :: dir
        character(len=256) :: base
        integer :: n, k
        call get_environment_variable("TMPDIR", base, n)
        if (n == 0) base = "/tmp"
        call system_clock(k)
        dir = trim(base) // "/fortoffice-render-" // itoa(abs(k))
        call execute_command_line("mkdir -p '" // dir // "'")
    end function temp_dir

    function clip(s, n) result(c)
        character(*), intent(in) :: s
        integer, intent(in) :: n
        character(len=:), allocatable :: c
        c = s
        if (len(c) > n) c = c(1:n) // "..."
    end function clip

    integer function int_or(s, default) result(v)
        character(*), intent(in) :: s
        integer, intent(in) :: default
        integer :: ios
        v = default
        if (len_trim(s) == 0) return
        read (s, *, iostat=ios) v
        if (ios /= 0) v = default
    end function int_or

    function slide_checks(d, args) result(out)
        !! The problems on each slide the edits of `args` name.
        type(docx_kind_t), intent(in) :: d
        character(*), intent(in) :: args
        character(len=:), allocatable :: out
        logical, allocatable :: seen(:)
        integer :: j, s
        out = ""
        allocate (seen(size(d%doc%slides)))
        seen = .false.
        j = 0
        do while (len(json_value(args, "edits." // itoa(j) // ".op")) > 0)
            s = int_or(json_value(args, "edits." // itoa(j) // ".slide"), 0)
            if (s >= 1 .and. s <= size(seen)) seen(s) = .true.
            j = j + 1
        end do
        do s = 1, size(seen)
            if (seen(s)) out = out // problems(d, s)
        end do
    end function slide_checks

    function problems(d, s) result(out)
        !! A slide's shapes checked as a designer would: off the slide,
        !! overlapping one another, text running out of its shape; "" when
        !! all is well.
        use fortdoc, only: SHAPE_LINE, SHAPE_GROUP
        use office_layout, only: ITEM_TEXT
        type(docx_kind_t), intent(in) :: d
        integer, intent(in) :: s
        character(len=:), allocatable :: out
        integer :: i, j, a, b, page, q, k, blk
        integer, allocatable :: owner(:)
        real :: f(4), g(4), w, h, top, bottom, right, left
        character(len=:), allocatable :: found
        found = ""
        associate (p => d%doc)
            if (s < 1 .or. s > size(p%slides)) then
                out = ""
                return
            end if
            w = real(p%slide_w) / 12700.0
            h = real(p%slide_h) / 12700.0
            do i = 1, size(p%slides(s)%shapes)
                a = p%slides(s)%shapes(i)
                if (glued(a)) cycle
                f = frame(a)
                if (f(1) < -0.5 .or. f(2) < -0.5 .or. f(3) > w + 0.5 .or. f(4) > h + 0.5) &
                    found = found // "  shape " // itoa(p%shapes(a)%id) // ' "' // trim(p%shapes(a)%name) // &
                    '" reaches off the slide' // NL
                do j = i + 1, size(p%slides(s)%shapes)
                    b = p%slides(s)%shapes(j)
                    if (glued(b) .or. p%shapes(a)%kind == SHAPE_GROUP .or. p%shapes(b)%kind == SHAPE_GROUP) cycle
                    g = frame(b)
                    if (min(f(3), g(3)) - max(f(1), g(1)) > 1.0 .and. min(f(4), g(4)) - max(f(2), g(2)) > 1.0) then
                        ! a shape inside another (a label on a box) is meant
                        if (inside(f, g) .or. inside(g, f)) cycle
                        found = found // "  shapes " // itoa(p%shapes(a)%id) // ' "' // trim(p%shapes(a)%name) // &
                            '" and ' // itoa(p%shapes(b)%id) // ' "' // trim(p%shapes(b)%name) // '" overlap' // NL
                    end if
                end do
            end do
            ! text beyond its shape: the laid-out runs of each shape's
            ! paragraphs against its frame
            page = s
            allocate (owner(p%n_paras))
            owner = 0
            do i = 1, size(p%slides(s)%shapes)
                a = p%slides(s)%shapes(i)
                if (.not. allocated(p%shapes(a)%blocks)) cycle
                do blk = 1, size(p%shapes(a)%blocks)
                    q = p%blocks(p%shapes(a)%blocks(blk))%index
                    if (q >= 1 .and. q <= p%n_paras) owner(q) = a
                end do
            end do
            do i = 1, size(p%slides(s)%shapes)
                a = p%slides(s)%shapes(i)
                f = frame(a)
                top = huge(1.0)
                bottom = -huge(1.0)
                left = huge(1.0)
                right = -huge(1.0)
                do k = 1, d%lay%n_items
                    associate (it => d%lay%items(k))
                        if (it%kind /= ITEM_TEXT .or. it%page /= page) cycle
                        if (it%para < 1 .or. it%para > p%n_paras) cycle
                        if (owner(it%para) /= a .or. len_trim(it%text) == 0) cycle
                        top = min(top, it%y - 0.8 * it%size)
                        bottom = max(bottom, it%y + 0.2 * it%size)
                        left = min(left, it%x)
                        right = max(right, it%x + it%w)
                    end associate
                end do
                if (top > bottom) cycle
                if (smallest(a) < 11.5) found = found // "  the text of shape " // itoa(p%shapes(a)%id) // ' "' // &
                    trim(p%shapes(a)%name) // '" is ' // itoa(nint(smallest(a))) // &
                    " pt; text on slides reads well from 12 pt" // NL
                if (top < f(2) - 1.0 .or. bottom > f(4) + 1.0 .or. left < f(1) - 1.0 .or. right > f(3) + 1.0) &
                    found = found // "  the text of shape " // itoa(p%shapes(a)%id) // ' "' // &
                    trim(p%shapes(a)%name) // '" runs out of it; make it larger or the text smaller' // NL
            end do
        end associate
        ! a few shapes huddled in a corner of a large slide
        call spread(s, found)
        out = ""
        if (len(found) > 0) out = "Not finished: fix these problems on slide " // itoa(s) // &
            " before you say it is done:" // NL // found
    contains
        real function smallest(k)
            !! The smallest text size in shape k on the slide's page.
            integer, intent(in) :: k
            integer :: q
            smallest = huge(1.0)
            do q = 1, d%lay%n_items
                associate (it => d%lay%items(q))
                    if (it%kind /= ITEM_TEXT .or. it%page /= page) cycle
                    if (it%para < 1 .or. it%para > d%doc%n_paras) cycle
                    if (owner(it%para) /= k .or. len_trim(it%text) == 0) cycle
                    smallest = min(smallest, it%size)
                end associate
            end do
        end function smallest

        subroutine spread(s, found)
            !! Shapes of a drawing (three or more, no placeholder text) that
            !! take less than a third of the slide.
            integer, intent(in) :: s
            character(len=:), allocatable, intent(inout) :: found
            real :: box(4), r(4), share
            integer :: q, n
            box = [huge(1.0), huge(1.0), -huge(1.0), -huge(1.0)]
            n = 0
            do q = 1, size(d%doc%slides(s)%shapes)
                if (glued(d%doc%slides(s)%shapes(q))) cycle
                r = frame(d%doc%slides(s)%shapes(q))
                box = [min(box(1), r(1)), min(box(2), r(2)), max(box(3), r(3)), max(box(4), r(4))]
                n = n + 1
            end do
            if (n < 3) return
            share = (box(3) - box(1)) * (box(4) - box(2)) / (w * h)
            if (share < 0.33) found = found // "  the shapes take only " // itoa(nint(100 * share)) // &
                " % of the slide; make them larger or spread them out" // NL
        end subroutine spread

        logical function glued(k)
            !! A connector or a line, which may cross shapes' frames.
            integer, intent(in) :: k
            glued = d%doc%shapes(k)%glued_from > 0 .or. d%doc%shapes(k)%glued_to > 0 .or. &
                d%doc%shapes(k)%kind == SHAPE_LINE
            if (allocated(d%doc%shapes(k)%paths)) then
                if (size(d%doc%shapes(k)%paths) > 0) glued = glued .or. d%doc%shapes(k)%paths(1)%fill == 0
            end if
        end function glued

        function frame(k) result(r)
            integer, intent(in) :: k
            real :: r(4)
            r = [real(d%doc%shapes(k)%x), real(d%doc%shapes(k)%y), real(d%doc%shapes(k)%x + &
                d%doc%shapes(k)%cx), real(d%doc%shapes(k)%y + d%doc%shapes(k)%cy)] / 12700.0
        end function frame

        logical function inside(r, t)
            real, intent(in) :: r(4), t(4)
            inside = r(1) >= t(1) - 0.5 .and. r(2) >= t(2) - 0.5 .and. r(3) <= t(3) + 0.5 .and. r(4) <= t(4) + 0.5
        end function inside
    end function problems

    function shape_summary(p, sh) result(s)
        !! A shape as office_read lists it: id, name, kind, frame in points,
        !! fill and outline, its text's first words.
        use fortdoc, only: SHAPE_PICTURE, SHAPE_GROUP, SHAPE_TABLE, SHAPE_CHART, SHAPE_LINE
        class(document_t), intent(in) :: p
        integer, intent(in) :: sh
        character(len=:), allocatable :: s, sort, words
        character(len=80) :: frame
        integer :: b, q
        associate (x => p%shapes(sh))
            select case (x%kind)
            case (SHAPE_PICTURE); sort = "picture"
            case (SHAPE_GROUP); sort = "group"
            case (SHAPE_TABLE); sort = "table"
            case (SHAPE_CHART); sort = "chart"
            case (SHAPE_LINE); sort = "line"
            case default; sort = "shape"
            end select
            write (frame, '(f0.1, ", ", f0.1, " pt, ", f0.1, " x ", f0.1, " pt")') real(x%x) / 12700.0, &
                real(x%y) / 12700.0, real(x%cx) / 12700.0, real(x%cy) / 12700.0
            s = "shape " // itoa(x%id) // " " // sort // ' "' // trim(x%name) // '" at ' // trim(frame)
            if (x%glued_from > 0 .or. x%glued_to > 0) then
                s = "connector " // itoa(x%id) // ' "' // trim(x%name) // '" from ' // end_name(x%glued_from) // &
                    " to " // end_name(x%glued_to)
                if (len_trim(x%tail) > 0) s = s // ", arrow at its end"
                if (len_trim(x%head) > 0) s = s // ", arrow at its start"
                return
            end if
            if (abs(x%rotation) > 0.01) s = s // ", turned " // itoa(nint(x%rotation)) // " degrees"
            if (x%fill >= 0) s = s // ", fill " // hex6(x%fill)
            if (x%line >= 0) s = s // ", line " // hex6(x%line)
            words = ""
            if (allocated(x%blocks)) then
                do b = 1, size(x%blocks)
                    q = p%blocks(x%blocks(b))%index
                    if (len(doc_para_text(p, q)) == 0) cycle
                    if (len(words) > 0) words = words // " / "
                    words = words // doc_para_text(p, q)
                end do
            end if
            if (len(words) > 0) s = s // ': "' // clip(words, 80) // '"'
        end associate
    contains
        function end_name(id) result(n)
            !! A glued end by its shape's name and id, or "nothing".
            integer, intent(in) :: id
            character(len=:), allocatable :: n
            integer :: q
            n = "nothing (loose)"
            if (id == 0) return
            do q = 1, p%n_shapes
                if (p%shapes(q)%id == id) then
                    n = 'shape ' // itoa(id) // ' "' // trim(p%shapes(q)%name) // '"'
                    return
                end if
            end do
        end function end_name

        function hex6(c) result(h)
            integer, intent(in) :: c
            character(len=6) :: h
            write (h, '(z6.6)') c
        end function hex6
    end function shape_summary

    real function real_or(s, default) result(v)
        character(*), intent(in) :: s
        real, intent(in) :: default
        integer :: ios
        v = default
        if (len_trim(s) == 0) return
        read (s, *, iostat=ios) v
        if (ios /= 0) v = default
    end function real_or

    function lower(s) result(l)
        character(*), intent(in) :: s
        character(len=len(s)) :: l
        integer :: i
        l = s
        do i = 1, len(s)
            if (s(i:i) >= "A" .and. s(i:i) <= "Z") l(i:i) = achar(iachar(s(i:i)) + 32)
        end do
    end function lower

    function quoted(s) result(q)
        !! s as a JSON string.
        character(*), intent(in) :: s
        character(len=:), allocatable :: q
        integer :: i
        q = '"'
        do i = 1, len(s)
            select case (s(i:i))
            case ('"'); q = q // '\"'
            case ('\'); q = q // '\\'
            case (achar(10)); q = q // '\n'
            case (achar(9)); q = q // '\t'
            case (achar(13)); q = q // '\r'
            case default
                if (iachar(s(i:i)) < 32) cycle
                q = q // s(i:i)
            end select
        end do
        q = q // '"'
    end function quoted

    pure function itoa(v) result(s)
        integer, intent(in) :: v
        character(len=:), allocatable :: s
        character(len=16) :: buf
        write (buf, '(i0)') v
        s = trim(buf)
    end function itoa

end module office_tools
