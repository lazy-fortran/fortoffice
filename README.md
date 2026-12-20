# fortoffice

<a href="https://github.com/lazy-fortran/forty"><img src="https://raw.githubusercontent.com/lazy-fortran/forty/main/doc/forty.png" alt="Forty, the assistant" width="200" align="right"></a>

An office suite for your desktop. fortoffice opens Word, Excel, PowerPoint and
OpenDocument files and shows their pages as they print. It edits documents,
plays slide shows, prints and exports PDF. Forty, the punch card in the
corner, helps you along.

<a href="https://fortran-lang.org/"><img src="https://raw.githubusercontent.com/fortran-lang/assets/cc6fafc67918ea2daef46b965dcec67ed19ef585/powered_by_fortran/wide/powered_by_Fortran_wide.svg" alt="Powered by Fortran" width="240"></a>

## What it does

- **Documents** (`.docx`, `.odt`): read, edit with spell checking, and save
  in either format.
- **Presentations** (`.pptx`): view, present with their builds, and edit
  slide text.
- **Spreadsheets** (`.xlsx`, `.ods`): view and print.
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

On macOS, `packaging/macos/build_app.sh --install` builds an app bundle.

fortoffice also works without its window, from the command line, from
programs and for AI agents: see [doc/USAGE.md](doc/USAGE.md).

## Forty and your data

Forty uses a language model, which can be wrong, so review its changes. It
sends the text it works on to the model endpoint you set. With the default
local endpoint nothing leaves your computer. With a remote one, the text goes
to that service under its terms.

## Before you rely on it

fortoffice is young and under active development. It reads only part of each
file format, so pages can differ from the original program's, and some
features (for example shadows, SmartArt, speaker notes and embedded video) are
not shown yet. Saving writes only what fortoffice understands, so content it
does not read can be changed or lost. Work on copies and keep backups.

fortoffice ships no fonts. It uses the fonts installed on your system and
similar ones where a document's font is missing, so text can run differently.

The software is provided "as is", without warranty of any kind, as stated in
the [LICENSE](LICENSE). The authors are not liable for lost, damaged or
altered documents or for any other damage arising from its use.

## More

[DESIGN.md](DESIGN.md) describes how it is built and [PLAN.md](PLAN.md) what
comes next.

Microsoft, Word, Excel, PowerPoint and Windows are trademarks of the Microsoft
group of companies, and other names are trademarks of their owners. They are
used here only to name file formats and programs fortoffice works with.
fortoffice is an independent project, not affiliated with, sponsored or
endorsed by Microsoft or any other office software vendor.

fortoffice is MIT licensed ([LICENSE](LICENSE)).
