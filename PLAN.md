# fortoffice delivery plan

[DESIGN.md](DESIGN.md) describes the kinds. Each milestone lands with headless
tests and a check inside FortShell.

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

## O4: Word documents

Depends on fortooxml X2.

- [ ] Page view of the docx content tree, paragraph and run editing.
- [ ] Proposals as Word tracked changes.

Acceptance: a docx file edited in one paragraph differs from the original only
in that paragraph's XML, and LibreOffice shows undecided proposals as
tracked changes.
