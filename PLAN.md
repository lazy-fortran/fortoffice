# fortoffice delivery plan

Status: O0 and O1 are done apart from the shared undo history. Word,
Excel, PowerPoint, OpenDocument text and OpenDocument spreadsheet files are
shown, printed and exported. Word and OpenDocument texts are edited through
one format-independent interface and converted into each other by Save as.

[DESIGN.md](DESIGN.md) describes the kinds. Each milestone lands with headless
tests, offscreen renders in the classic and Fluent themes, and a desktop check
on Linux and macOS.

## O0: Word reader

Critical path: fortplate P1, fortstd D1 and D2, fortzip Z1 (reading),
fortooxml X1 and X2, then the layout below, drawn through FortUI U3 and U5.
FortUI U3 and U5 run alongside the engine work. forthost H1 comes before the
window, so the reader is a kind from the start. FortUI U1, U2 and U4 and
fortfont F1 follow the first readable version.

- [x] Layout of the docx content tree into pages of FortUI runs, rules and
      images, each anchored to its paragraph and run: greedy line breaking
      with widths from `ui_text_advance`, styles, lists, tables, inline
      images and page size and margins from the sections. Headers, footers,
      footnotes, comments, floating and EMF/WMF images first show as marked
      boxes.
- [x] The docx kind on forthost's interface, shown in FortUI's `page_view`.
- [x] `fortoffice FILE`: a window with the page view, opened through the
      native file dialog, with menu bar, toolbar and status bar from the
      kind's commands.
- [x] `fortoffice docx info|read|outline|find FILE [--json]`, and
      `fortoffice docx render FILE DIR [DPI]` with the pages as PNG files,
      drawn offscreen as the window draws them.
- [x] C interface for open, read and outline, and `fortoffice mcp` with
      `docx_info`, `docx_read`, `docx_outline` and `docx_find`.

Acceptance of the first readable version: a generated document with headings,
bold and italic runs, lists, a table and a PNG and a JPEG image shows all its
text in order in a window on Linux (X11 with Vulkan and without a GPU) and on
macOS, and `fortoffice docx read --json` gives the same text as helpy's
`docx_read`. Acceptance of O0: page counts equal LibreOffice's for generated
documents in Carlito and Liberation fonts, the browser build breaks the same
lines as the desktop, and a C program and an MCP client read the same text as
the command line.

## O1: Word editor with PDF export

Joins PDF export, Word editing and the rest of O0, since they share the
layout, the fonts and the command registry. Depends on fortstd D3 and D4,
fortfont F1, fortpdf D1 and the page part of D3, fortooxml X3 and FortUI U1,
U2 and U4.

- [x] fortoffice drops fx: JSON from fortstd D3, MCP from fortmcp.
- [x] The C interface on fortstd D4's handle tables.
- [x] Office font substitution and macOS discovery move from FortUI's
      measuring into fortfont F1.
- [x] `fortoffice docx pdf FILE -o OUT.pdf` and an export command in the
      window: the pages of the layout written by fortpdf, fonts embedded as
      subsets with `ToUnicode`, images passed through.
- [x] Cursor, selection and typing in the page view: edits of paragraphs,
      runs and table cells through fortooxml X3, with undo and redo.
- [ ] One undo history in FortUI U2's command registry, shared later with
      fortedit.
- [x] Proposals as Word tracked changes.
- [x] Icons, menu bar, toolbars and the application shell (FortUI U1, U2,
      U4): FortUI's editing icons, menus with shortcuts, check marks and
      access keys (the system menu bar on macOS), a right-click menu with
      the spelling's suggestions, an icon toolbar and a status bar built
      from the kind's commands, New, Save as, Print, a question before
      closing with unsaved changes, one running instance that opens the
      documents of later starts, `fortoffice --install` for Open With, an
      outline of the headings beside the pages, and copy and paste with
      HTML that keeps paragraphs and emphasis.
- [x] Footnote texts and floating images laid out, EMF and WMF drawn.
- [x] Comment texts laid out in the margin.
- [x] Spelling marked by the installed Hunspell dictionaries of each run's
      language, compounds of German, Dutch and the Nordic languages included.

References are PDFs exported by Word, Excel and PowerPoint, and by
LibreOffice and OnlyOffice in headless mode, from the same documents with the
same fonts installed. The application that wrote a file decides: Office for
Office files, LibreOffice for OpenDocument files. Layouts are compared with
the references page by page as images. Confidential documents used for checks stay
outside every repository, and no detail of them appears in issues, pull
requests or logs.

Acceptance:

1. Page counts and line breaks equal LibreOffice's and OnlyOffice's for the
   generated documents in Carlito, Liberation and Aptos.
2. The exported PDF passes `qpdf --check`, its pages and line breaks equal
   fortoffice's own layout, and its text can be selected and searched.
3. Editing one paragraph changes only that paragraph's XML, and LibreOffice
   shows undecided proposals as tracked changes.
4. The O0 checks on Linux and macOS, the C interface and the MCP server still
   pass.

Browser line breaks stay with FortUI U3 in browsers.

## O2: WYSIWYM pages for LaTeX, Typst and Markdown

Depends on O0's page view, forthost H1, fortedit M0 (buffer and code view) and
tx or the Typst compiler emitting pages of FortUI runs with source anchors.
`fortoffice paper.tex` opens source and editable page side by side, as LyX
does, while the source file stays canonical. FortShell shows the same kind.

- [ ] Pages from the typesetter's glyph runs with source spans in FortUI's
      `page_view`, Typst compiler first and tx once it runs FortShell's Typst
      slide decks.
- [ ] Click in the page moves the source cursor, and typing in the page patches
      the source.
- [ ] Only the changed paragraph is typeset again.

Acceptance: typing a word in the page changes the source at the right span,
and the page shows it in the next frame for a paragraph of ordinary length.

## O3: slide kind

Depends on O2 and fortink.

- [ ] Slides by label, ink per slide label, and live regions (regions a deck
      declares and FortShell fills with interactive content).

Acceptance: ink stays on its slide after the deck is reordered and rebuilt.

## O4: sheet kind

Depends on fortsheet S3.

- [ ] Grid view, cell editing, formula bar, cell diff proposals.

Acceptance: a proposal that changes three cells applies only the accepted
cells, and the saved workbook differs only in those cells and the cached
values of their dependents.

## O5: PowerPoint decks

Showing and printing come first and depend on nothing else. Editing depends
on fortooxml X5, and slide labels and ink on O3.
Each step lands with its score against PowerPoint's PDF from the Windows
reference VM over the public deck set and the private decks, which stay
outside every repository.

Order of work, by what a talk needs:

1. Text as PowerPoint sets it: fonts and their substitutes, line pitch,
   paragraph spacing, autofit (`normAutofit` scale and line reduction),
   insets, anchoring, columns and vertical text.
2. Bullets and numbering: characters in their fonts and sizes, every
   `autoNum` scheme with its start, picture bullets, indents and the
   level's inheritance from placeholder, layout, master and
   `presentation.xml`.
3. Builds: the click steps of `p:timing` (appear, fade and the paragraph
   builds of a text body) shown one after another in the slideshow, and
   exported as one PDF page per step on request.
4. Backgrounds, tables, pictures (crop, tile, alpha, duotone), preset
   and custom geometry, gradients, lines with dashes and arrows, groups.
5. Slide editing through the common API (O9): text and its formatting,
   shapes, slides, notes, tables and pictures, saved by patching only the
   touched parts.
6. Later: other animation effects, motion paths, transitions, media,
   sections, comments, OpenDocument presentations (`.odp`) through the
   same model, and decks exported as HTML slides (reveal.js style) next
   to PDF.

Not planned: VBA, OLE editing, 3D models and ink from PowerPoint.

- [x] Slides laid out from the masters, layouts and placeholders: text,
      pictures, shapes, SmartArt and charts, shown and printed as pages.
- [ ] Text and bullets as PowerPoint sets them (steps 1 and 2).
- [ ] Builds in the slideshow and in PDF (step 3).
- [ ] Tables (`a:tbl` in graphic frames), backgrounds and picture fills.
- [ ] Preset geometry for all ECMA-376 preset shapes, from the
      standard's `presetShapeDefinitions.xml`.
- [ ] Editing of slides (step 5): text done, shapes in O11.

Acceptance: on the reference decks the mean ink score against PowerPoint's
PDF exceeds OnlyOffice's 0.952 (fortoffice 0.770, LibreOffice 0.906 on
2026-12-19), and text baselines of every slide lie within 1 pt of
PowerPoint's.

## O6: common model and OpenDocument

Word, OpenDocument, Excel and PowerPoint readers fill fortdoc's model
(paragraphs, tables, sheets, slides, shapes, charts), and one layout serves
them all. tx's document model joins the same model, so LaTeX and Typst pages
share the layout's types.

- [x] Layout of fortdoc's model, with Word files read into it.
- [x] OpenDocument texts (`.odt`) shown and printed, with LibreOffice's font
      fallback.
- [x] One chart model, filled from DrawingML charts and from OpenDocument
      chart objects, drawn by one chart renderer in documents, sheets and
      slides.
- [ ] OpenDocument presentations (`.odp`).
- [x] Editing through fortdoc's `editable_t`: typing, deleting, splitting
      and joining paragraphs, run and paragraph properties and styles, saved
      by patching only the edited elements, for Word and OpenDocument texts.
- [x] OpenDocument editing of tracked changes, lists, tables, rows,
      pictures and page breaks.
- [x] Writers from the model for Save as and conversion between Word and
      OpenDocument: Save as in the other format writes the text anew and goes
      on editing the new file.
- [x] Equations written (Office Math and MathML from fortmath's lists, and
      OpenDocument formula objects read), page and column breaks inside a
      paragraph, note number formats and marks, and lists nested by level in
      both formats.
- [x] Writers keep character spacing, width, kerning, languages and fonts per
      script, links, tab stops, borders, cell margins and alignment, row
      heights, comments, first-page and even-page headers and footers, and
      sections (OpenDocument page styles and `text:section`s).
- [x] Editing inside table cells, notes and headers.
- [x] Word opens the written and edited files.
- [x] Comments whose ranges overlap, and comments on no text at a
      paragraph's end.
- [x] Writers keep tracked changes: inserted and deleted text, equations and
      paragraph marks. OpenDocument joins paragraphs at a deleted mark as
      LibreOffice does, and the reader splits them again.
- [ ] A paragraph that holds only an inserted page break: OpenDocument has
      no page-break character, so its insertion is lost.
- [ ] Editing a paragraph that a deleted mark joins in OpenDocument: both
      paragraphs share one element, and edits refuse them.
- [ ] tx's model on fortdoc's.

Acceptance: a document's layout does not depend on whether its content came
from Office XML or OpenDocument. Every Word and OpenDocument text of the
reference corpora that opens saves unchanged byte for byte, and after typing,
formatting, splitting and joining a paragraph only that paragraph's element
and its styles change and the file reads back as edited. A file written from
the model in either format reads back as the same model.

## O7: workbooks printed as Excel and LibreOffice print them

Precedes O4: the sheet kind's grid view reuses this layout.

- [x] Excel and OpenDocument workbooks laid out into printed pages: print
      areas, page order, scaling, headers and footers, merged cells, borders,
      text that runs into empty neighbours, charts and pictures across page
      breaks, and the application's column and row metrics in print.
- [x] Numbers formatted in the locale's separators.
- [ ] Excel tables (table styles of `ListObject`s).
- [ ] Conditional formats.
- [ ] Accounting formats with fill characters, and built-in date formats in
      the locale's order.
- [ ] Automatic row heights for fonts other than Calibri.
- [ ] Chart gradients, data labels and scatter axes as Excel draws them.

Acceptance: printed pages match Excel's PDF for Excel workbooks and
LibreOffice's PDF for OpenDocument workbooks.

## O8: Forty, the assistant

Forty (formerly Forty, now in its own library [forty](https://github.com/lazy-fortran/forty)) is a punch card with a face that sits in the corner of the window,
reacts to what the user does, offers help and does any task through a local
model. Outside agents get the same commands through MCP and a local API.

- [x] The character: an 80-column card with punched holes as eyes and mouth,
      in poses (idle, blink, wave, think, point, celebrate, sleep, puzzled)
      drawn once into a texture and animated as GPU sprites on the window's
      timer only while it moves.
- [ ] Still where the system asks for reduced motion (FortUI does not report
      that setting yet).
- [x] Idle antics every 20 to 60 seconds, and reactions to saving, printing,
      large deletions, undo, spelling errors, pauses and closing.
- [x] Menus, toolbar, keys, Forty and outside agents run the document's one
      list of commands; Forty's edits for one request undo as one step.
- [x] `fortoffice mcp` in the running window (`app_*` actions): its commands,
      its text, and Forty's tools; the same over HTTP on 127.0.0.1 with a
      token, and as `fortoffice_app_tool` in C.
- [ ] Page images and the list of open documents for agents, and requests
      routed to the window that holds a document when several are open.
- [x] Forty's model: any OpenAI-compatible local endpoint with tool calls,
      set in the preferences, with the selection, outline and page as context
      and the command list as tools; answers stream into the bubble.
- [x] Safety: Forty's edits are tracked changes by "Forty" and one undo
      step per request; reading is free; saving and exporting ask once per
      document; there are no tools to open files, run programs or reach the
      network; a log of every command run.
- [x] Help nobody asked for: a letter, a hand-typed list, a repeated word, a
      table made of tabs; an ignored hint returns once, then stops. A
      cheekiness setting: calm (reactions only), playful (default), full card.
- [x] Hiding files Forty away in the card drawer; the Help menu brings it
      back.

Acceptance: a headless test drives each command through Forty, MCP, HTTP
and C with the same result; a denied permission blocks every path; a
scripted model server runs the reference tasks deterministically, and a local
model completes them on the desktop.

## O9: one office API for agents

Five tools, the same for every format (Word, OpenDocument text, PowerPoint,
OpenDocument presentation, Excel, OpenDocument spreadsheet), generated from
one table that also feeds Forty, the HTTP API, the C interface, the command
line and the window's commands:

| Tool | Does |
|---|---|
| `office_read` | outline, text, a slide, a range, notes, tables, changes, comments, styles; concise or detailed, paged |
| `office_find` | matches with their addresses and surrounding text |
| `office_edit` | a list of edits applied as one step: text, formatting, paragraphs, shapes, slides, tables, cells, pictures, notes, comments, changes, page setup; optionally as tracked changes; a dry run |
| `office_render` | pages, slides or build steps as images for the agent to look at |
| `office_export` | PDF, PNG and conversions between the formats |

Addresses are readable and stable within a version: `p12` (paragraph),
`s3/Title 1/p2` (slide, shape, paragraph), `Sheet1!B2:D9`. Errors name the
valid choices. Read-only tools carry `readOnlyHint`, results also come as
`structuredContent`.

- [x] The table, and all five tools on files without a window: reading,
      finding, rendering and exporting every format, editing Word and
      OpenDocument texts.
- [x] Editing slide text through `office_edit`, in a window undone as one step.
- [x] Requests for a file open in a window go to that window, so the edit
      shows at once and undoes as one step. The API is on by default,
      bound to 127.0.0.1 with a token readable only by the user.
- [x] Forty's tools are the same table without the file argument.
- [x] Rendered pages as MCP image content, and as images in Forty's next
      request, of the document as it stands, unsaved edits included.
- [ ] Commands with typed arguments (font, size, colour) for menus, Forty
      and agents.
- [ ] `fortoffice mcp` registered for Claude Code, Codex, Pi, Antigravity
      and hackl from the shared MCP catalog.

Acceptance: a scripted evaluation of multi-step tasks (restyle a deck's
titles, add a slide with three builds, fill a table, accept a reviewer's
changes) passes through MCP, Forty with the local model, HTTP and C with
the same result.

## O11: shapes, diagrams and vector art for agents

Agents and Forty draw and edit shapes as a designer does in PowerPoint, in
every format, through `office_edit`. The model is one element tree that
every format maps to: shape, connector, picture, group, table, chart.

| Part | Semantics |
|---|---|
| Geometry | an ECMA-376 preset with its adjustments (`roundRect`, `rightArrow`, ...), a custom path in SVG path syntax written as DrawingML `custGeom`, or SVG art, kept as a picture (`svgBlip` with a rendered PNG fallback) or turned into editable paths in a group |
| Style | fill and line solid, gradient or none, in theme colours (`accent1`) or hex; line width, dash, arrowheads; shadow and glow; text in the shape with insets, anchor and autofit |
| Place | x, y, width, height, rotation and flips in EMU, written by agents as `2.5in`, `18pt` or `40%` of the slide |
| Address | the shape's id on its slide (`p:cNvPr`), its name as an alias; every answer gives the ids it made |

- [x] `add_shape`, `set_shape` (frame, rotation, geometry, fill, outline,
      text, name) and `delete_shape`, shapes named by id or name.
- [ ] `group`, `ungroup`, `z_order`, `align` and `distribute` (to the
      selection, the slide or a shape).
- [x] `connect`: a connector glued to connection sites (`stCxn`, `endCxn`),
      straight, elbow or curved, with arrowheads; connectors are routed
      again when a shape they join moves, without crossings where sites
      allow.
- [x] `add_diagram`: a Mermaid flowchart laid out in layers (or on a ring
      for a cycle) and written as native preset shapes and glued
      connectors, editable like any other shapes.
- [ ] Subgraphs, DOT input, and the diagram kept as a group with its
      source for later regeneration.
- [x] All ECMA preset geometries drawn (from the standard's
      `presetShapeDefinitions.xml`), custom paths and line ends.
- [ ] Gradients.
- [ ] Checks before an answer: shapes off the slide, overlaps, text that
      overflows its shape, loose connector ends, connectors over labels,
      low contrast; then the changed slides rendered for the agent to look
      at, with at most two repair passes.

Acceptance: through `fortoffice mcp` and Forty, a six-node flowchart with a
decision, the same chart after one node moved (connectors still attached),
an aligned and distributed row of icons, a cycle diagram of custom paths and
"draw a pelican riding a bicycle on slide 3" (presets only, then with
paths and SVG) pass the checks and look right in their renders. The drivers
are Forty on the local model through its endpoint, Pi on the local model
for MCP, and Codex with the Luna model only to confirm that the MCP tools
work.

## O10: Helpy's office actions retired

Helpy's 77 office actions (`docx_*`, `pptx_*`, `sheet_*`) are each mapped to
O9's tools with a test. When a family passes, Helpy stops offering it, its
MCP discovery no longer lists it, and the skills that name it point to
fortoffice, so an agent never has to choose between the two.

- [ ] Word actions mapped, tested and retired in Helpy.
- [ ] PowerPoint actions mapped, tested and retired in Helpy.
- [ ] Sheet actions mapped, tested and retired in Helpy (needs O4).

