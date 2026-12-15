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

Status: design. [DESIGN.md](DESIGN.md) describes the kinds and
[PLAN.md](PLAN.md) the delivery order. There is no code yet.

fortoffice is MIT licensed ([LICENSE](LICENSE)).
