# fortoffice delivery plan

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
- [ ] `fortoffice FILE`: a window with the page view, opened through the
      native file dialog, later with menu bar, toolbar and status bar from
      the kind's commands and the application shell. Delivered: the window
      with a toolbar of the kind's commands and the page view.
- [x] `fortoffice docx info|read|outline|find FILE [--json]`.
- [ ] C interface for open, read and outline, and `fortoffice mcp` with
      `docx_info`, `docx_read`, `docx_outline` and `docx_find`.

Acceptance of the first readable version: a generated document with headings,
bold and italic runs, lists, a table and a PNG and a JPEG image shows all its
text in order in a window on Linux (X11 with Vulkan and without a GPU) and on
macOS, and `fortoffice docx read --json` gives the same text as helpy's
`docx_read`. Acceptance of O0: page counts equal LibreOffice's for generated
documents in Carlito and Liberation fonts, the browser build breaks the same
lines as the desktop, and a C program and an MCP client read the same text as
the command line.

## O1: WYSIWYM pages for LaTeX, Typst and Markdown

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

## O2: slide kind

Depends on O1 and fortink.

- [ ] Slides by label, ink per slide label, and live regions (regions a deck
      declares and FortShell fills with interactive content).

Acceptance: ink stays on its slide after the deck is reordered and rebuilt.

## O3: sheet kind

Depends on fortsheet S3.

- [ ] Grid view, cell editing, formula bar, cell diff proposals.

Acceptance: a proposal that changes three cells applies only the accepted
cells, and the saved workbook differs only in those cells and the cached
values of their dependents.

## O4: Word editing

Depends on O0, fortooxml X3 and one undo history shared with fortedit and
FortUI's `fortui_commands`.

- [ ] Paragraph and run editing in the page view.
- [ ] Proposals as Word tracked changes.

Acceptance: a docx file edited in one paragraph differs from the original only
in that paragraph's XML, and LibreOffice shows undecided proposals as
tracked changes.

## O5: PowerPoint decks

Depends on O2 and fortooxml X5.
