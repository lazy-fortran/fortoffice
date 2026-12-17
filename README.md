# fortoffice

Office documents in Fortran: page views for Word, LaTeX, Typst and Markdown
documents, a sheet view for spreadsheets and a slide view for decks, drawn
with [FortUI](https://github.com/lazy-fortran/fortui) in its classic (Windows
95) and Fluent themes. The engines below have no UI, so every operation is also
available without a window:

| Access | Form |
|---|---|
| Fortran | The engine packages [fortooxml](https://github.com/lazy-fortran/fortooxml) and [fortsheet](https://github.com/lazy-fortran/fortsheet), and fortoffice's layout and views |
| C | `libfortoffice` with a header and pkg-config file, for C, C++, Python, Go, Julia and Rust |
| Command line | `fortoffice docx read report.docx --json`, and the same verbs as [helpy](https://github.com/sloppy-org/helpy) |
| AI agents | `fortoffice mcp`, MCP over stdio, with helpy's tool names |
| Desktop | `fortoffice report.docx` opens a window |

The same views serve as document kinds in
[FortShell](https://github.com/lazy-fortran/fortshell) through
[forthost](https://github.com/lazy-fortran/forthost)'s kind interface.

```sh
fortoffice report.docx                        # the document in a window
fortoffice report.odt                         # OpenDocument texts too (shown, printed, not yet edited)
fortoffice talk.pptx                          # PowerPoint slides as pages (shown, printed)
fortoffice data.xlsx                          # Excel sheets as Excel prints them (shown, printed)
fortoffice docx read report.docx [--json]     # body paragraphs, as helpy prints them
fortoffice docx outline|info report.docx [--json]
fortoffice docx find report.docx "coil" [--json]
fortoffice mcp                                # one MCP tool, actions docx_read, docx_outline, ...
```

C programs include [include/fortoffice.h](include/fortoffice.h): documents
behind integer handles, paragraph texts and the command outputs as UTF-8.

Status: the first readable version of the Word reader (O0): headings, styles
and theme fonts, lists, tables, inline images, headers, fields and tracked
changes, laid out into pages and shown with FortUI on Linux and macOS, with
the command line, the C interface and the MCP server. [DESIGN.md](DESIGN.md) describes the
kinds and [PLAN.md](PLAN.md) the delivery order.

Hyphenation uses the system's Hunspell dictionaries where they exist. Release
builds compile in the [hyph-utf8](https://github.com/hyphenation/tex-hyphen)
patterns for German, English, French, Spanish, Dutch and Polish, fetched at
build time and not stored here; `fortoffice notices` prints their licences:

```sh
packaging/fetch_hyphen.sh build/hyphen
fpm build --flag "-DFORTOFFICE_HYPHEN -Ibuild/hyphen"
```

fortoffice is MIT licensed ([LICENSE](LICENSE)).
