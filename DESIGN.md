# fortoffice design

## Kinds

| Kind | Files | Engine | Canonical form |
|---|---|---|---|
| Page | `.typ` | the Typst compiler, later tx | Source. The page is derived. |
| Page | `.tex`, `.md` | [tx](https://github.com/lazy-fortran/tx), the lazy-fortran typesetter for LaTeX, Markdown and Typst | Source. The page is derived. |
| Page | `.docx` | [fortooxml](https://github.com/lazy-fortran/fortooxml) | The file |
| Page | `.odt` | [fortodf](https://github.com/lazy-fortran/fortodf) | The file |
| Sheet | `.xlsx` | fortooxml for printing, [fortsheet](https://github.com/lazy-fortran/fortsheet) for editing and formulas | The file |
| Sheet | `.ods` | fortodf for printing | The file |
| Sheet | `.csv` | fortsheet | The file |
| Slide | `.pptx` | fortooxml | The file |
| Slide | Typst decks with labelled slides | as for pages, plus [fortink](https://github.com/lazy-fortran/fortink) (strokes and ink layers) | Source, ink stored per slide label |

## Editing in the page

WYSIWYM (what you see is what you mean) editing changes the rendered page while
the source stays canonical.

1. The typesetter reports for each page its boxes with their source spans.
2. A click in the page puts the cursor at the matching source position.
3. Typing patches that source span, and only the changed paragraph is set
   again, so the page follows within a frame.
4. A formula is edited in its rendered form and written back as LaTeX or Typst
   math.

The page view shows fortedit's code view as its source pane, so source and page
are two views of one buffer.

## Common model

Every reader fills [fortdoc](https://github.com/lazy-fortran/fortdoc)'s model:
paragraphs and runs, tables, sections, sheets with cells and print settings,
slides, shapes and charts. The layout reads only this model, so a feature
lands once for all formats, and a chart is drawn by the same code in a
document, on a sheet and on a slide. tx's document model joins the same types.

## Pages, kinds and hosts

Word layout and the typesetters produce the same thing: pages of FortUI runs,
rules and images, each anchored to a paragraph and run or to a source span.
FortUI's `page_view` shows them for every kind, so the docx reader, WYSIWYM
pages, fortedit's read-only preview and fortphoto's print preview share one
view. Each kind registers with [forthost](https://github.com/lazy-fortran/forthost)
and declares its commands in FortUI's registry without binding keys or
gestures. The `fortoffice` window binds them to menus, toolbars and the usual
shortcuts. FortShell binds the same commands to its document-centric grammar
of typing, voice and pen.

## Office and OpenDocument files

A docx or xlsx file stays canonical, and only the parts a user or a model
touches change. Every other XML part stays byte-identical, so collaborators get
their file back intact. Proposal hunks not yet decided are saved as Word
tracked changes (`w:ins`, `w:del`), which a collaborator can accept in Word.
Pages print as the application that wrote the file prints them: Office for
Office files, LibreOffice for OpenDocument files. Their exported PDFs serve as
test references and never as a dependency.

Word breaks lines greedily, so the docx layout does too, and keeps Word's
paragraph spacing, line pitch and table widths, so that pages break where
Word breaks them. Knuth-Plass breaking stays with tx. Fonts a document names
but the system lacks are replaced by metric-compatible ones (Carlito for
Calibri, Caladea for Cambria, Liberation for Arial, Times New Roman and Courier
New), so line breaks stay where they were.

## Window

`fortoffice FILE` opens one window per document on FortUI's application shell,
with a menu bar, a toolbar of FortUI commands with icons, the page view and a
status bar. The classic theme
shows a Windows 95 menu bar and toolbar, the Fluent themes a command bar.
Both come from the same command list.

## AI context

Anchors of `context` per kind: a source span with its heading path, a cell
range with its formulas, a slide with its label.
