# fortoffice

<a href="https://github.com/lazy-fortran/forty"><img src="https://raw.githubusercontent.com/lazy-fortran/forty/main/doc/forty.png" alt="Forty, the assistant" width="200" align="right"></a>

fortoffice is a WYSIWYG office suite like
[LibreOffice](https://www.libreoffice.org/) and
[ONLYOFFICE](https://www.onlyoffice.com/) for documents, spreadsheets and
presentations, with slide shows and PDF export. It reads and writes `.docx`,
`.xlsx`, `.pptx`, `.odt`, `.ods` and `.odp`. Forty, the punch card on the
right, does the work for you when you ask in plain words, and everything also
runs from the command line and as MCP tools for AI agents. WYSIWYM editing of
LaTeX, Typst and Markdown, as in [LyX](https://www.lyx.org/) and
[TeXmacs](https://www.texmacs.org/), is planned.

<a href="https://fortran-lang.org/"><img src="https://raw.githubusercontent.com/fortran-lang/assets/cc6fafc67918ea2daef46b965dcec67ed19ef585/powered_by_fortran/wide/powered_by_Fortran_wide.svg" alt="Powered by Fortran" width="240"></a>
<a href="https://github.com/lazy-fortran/fortui"><img src="https://img.shields.io/badge/powered%20by-FortUI-734f96" alt="Powered by FortUI" height="28"></a>

## What it does

- **Documents** (`.docx`, `.odt`): read, edit with spell checking, and save
  in either format.
- **Presentations** (`.pptx`, `.odp`): view, edit text and shapes, add, copy,
  move and delete slides (`.pptx`), and
  present them with their animations, transitions, timings, videos and
  sounds, full screen or in a presenter view with the next slide, the notes
  and the time ([keys](doc/USAGE.md#slide-shows)).
- **Spreadsheets** (`.xlsx`, `.ods`): view, edit cells (text, numbers and
  formulas, calculated as you type with
  [fortsheet](https://github.com/lazy-fortran/fortsheet)), and print.
- **Office 97-2003 files** (`.doc`, `.ppt`, `.xls`): open as their newer
  counterparts through [fortmsbin](https://github.com/lazy-fortran/fortmsbin)
  and save as `.docx`, `.pptx` or `.xlsx` next to the original.
- **Every format**: print and export to PDF.
- **Looks**: a classic and a modern theme.
- **Forty**: ask in plain words, and Forty finds, edits and checks for you.
  Its edits show as tracked changes you can undo at once, and it saves or
  exports only with your consent.

## Getting started

Build it with [fpm](https://fpm.fortran-lang.org/) and open a file:

```sh
fpm install
fortoffice report.docx
```

On macOS, with [Homebrew](https://brew.sh/), this builds the app into
`/Applications`:

```sh
brew install gcc fpm
packaging/macos/build_app.sh --install
```

For 64-bit Windows, this cross-compiles one static `fortoffice.exe` on Linux
with MinGW-w64 (Arch: `mingw-w64-gcc`). It opens its own window and uses the
fonts installed in Windows:

```sh
packaging/windows/build_exe.sh
```

Documents in Calibri or Cambria need those fonts, which come with Microsoft
Office, or the free fonts of the same widths:

```sh
brew install --cask font-carlito font-caladea
```

Videos and sounds play through the [FFmpeg](https://ffmpeg.org/) programs
`ffmpeg` and `ffplay` where they are installed; without them a video shows its
poster picture. The codecs most presentations use (H.264, AAC) are covered by
patent pools, so fortoffice decodes them only through these programs, which
carry their own licences, via [fortav](https://github.com/lazy-fortran/fortav).

## Command line and AI agents

Everything the window does also works without it:

```sh
fortoffice mcp                              # read, find, edit, render, export over MCP
fortoffice docx read report.docx --json     # the text
fortoffice docx pdf slides.pptx -o out.pdf  # pages as PDF
fortoffice docx render report.docx pages/   # pages as PNG images
```

Agents that work with several apps use
[forty](https://github.com/lazy-fortran/forty) (`forty mcp`), which hands each
file to its app. [doc/USAGE.md](doc/USAGE.md) lists all commands, the C and
Fortran interfaces and the settings.

## Forty and your data

Forty uses a language model, which can be wrong, so review its changes. It
sends the text it works on to the model endpoint you set. With the default
local endpoint nothing leaves your computer. With a remote one, the text goes
to that service under its terms.

## Before you rely on it

fortoffice is young and under active development. It reads only part of each
file format, so pages can differ from the original program's, and some
features (for example 3D rotation) are not shown yet. fortoffice calculates the
common spreadsheet functions; a formula with a function it does not know keeps
the result the file had until another spreadsheet program calculates it.
Saving writes only what fortoffice understands, so content it does not read can
be changed or lost. Work on copies and keep backups.

fortoffice ships no fonts. It uses the fonts installed on your system and
similar ones where a document's font is missing, so text can run differently.

The software is provided "as is", without warranty of any kind, as stated in
the [LICENSE](LICENSE). The authors are not liable for lost, damaged or
altered documents or for any other damage arising from its use.

## More

[DESIGN.md](DESIGN.md) describes how it is built and [PLAN.md](PLAN.md) what
comes next.

Microsoft, Word, Excel, PowerPoint and Windows are trademarks of the Microsoft
group of companies, and other names are trademarks of their owners. fortoffice
is an independent project, not affiliated with, sponsored or endorsed by
Microsoft or any other office software vendor.

fortoffice is MIT licensed ([LICENSE](LICENSE)).
