# fortoffice delivery plan

[DESIGN.md](DESIGN.md) describes the kinds. Each milestone lands with headless
tests, offscreen renders in the classic and Fluent themes, and a desktop check
on Linux and macOS.

## O0: Word reader

Depends on fortooxml X2, fortfont F1 and FortUI U1 and U2.

- [ ] Layout of the docx content tree into pages: greedy line breaking, styles,
      lists, tables, images, headers, footers, footnotes, page size and
      margins from the sections.
- [ ] Page view on a FortUI canvas: scrolling, zoom, fit width, page numbers,
      find, text selection and copy.
- [ ] Window: menu bar, toolbar and status bar from FortUI commands, open
      through the native file dialog, recent files, print over IPP.
- [ ] `fortoffice docx info|read|outline|find FILE [--json]`.
- [ ] C interface for open, read and outline, and `fortoffice mcp` with
      `docx_info`, `docx_read`, `docx_outline` and `docx_find`.

Acceptance: generated documents with every element of fortooxml X2 show all
their text in order, with headings, lists, tables and images visible. Their
page count equals LibreOffice's for documents in Carlito and Liberation fonts.
A C program and an MCP client read the same text as the command line.

## O1: page kind for Typst

Depends on forthost H1 and fortedit M0 (code view).

- [ ] Page view from the typesetter's pages and source spans, Typst compiler
      first and tx once it runs FortShell's Typst slide decks.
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

Depends on O0 and fortooxml X3.

- [ ] Paragraph and run editing in the page view.
- [ ] Proposals as Word tracked changes.

Acceptance: a docx file edited in one paragraph differs from the original only
in that paragraph's XML, and LibreOffice shows undecided proposals as
tracked changes.

## O5: PowerPoint decks

Depends on O2 and fortooxml X5.
