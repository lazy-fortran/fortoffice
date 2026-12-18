# fortoffice

Office documents in Fortran. fortoffice reads Word, Excel and PowerPoint files
and OpenDocument files into the common document model of
[fortdoc](https://github.com/lazy-fortran/fortdoc), lays them out into pages as
the application that wrote them prints them, and shows, edits, prints and
exports them. Windows are drawn with
[FortUI](https://github.com/lazy-fortran/fortui) in its classic (Windows 95)
and Fluent themes. The engines have no UI, so every operation is also
available without a window:

| Access | Form |
|---|---|
| Fortran | The reader packages [fortooxml](https://github.com/lazy-fortran/fortooxml) and [fortodf](https://github.com/lazy-fortran/fortodf), the model in [fortdoc](https://github.com/lazy-fortran/fortdoc), and fortoffice's layout and views |
| C | `libfortoffice` with a header and pkg-config file, for C, C++, Python, Go, Julia and Rust |
| Command line | `fortoffice docx read report.docx --json`, and the same verbs as [helpy](https://github.com/sloppy-org/helpy) |
| AI agents | `fortoffice mcp`, MCP over stdio, with helpy's tool names |
| Desktop | `fortoffice report.docx` opens a window |

The same views serve as document kinds in
[FortShell](https://github.com/lazy-fortran/fortshell) through
[forthost](https://github.com/lazy-fortran/forthost)'s kind interface.

```sh
fortoffice FILE                               # the document in a window
fortoffice docx read FILE [--json]            # body paragraphs, as helpy prints them
fortoffice docx outline|info FILE [--json]
fortoffice docx find FILE "coil" [--json]
fortoffice docx render FILE DIR [DPI]         # pages as PNG files
fortoffice docx pdf FILE [-o OUT.pdf]         # pages as PDF
fortoffice mcp                                # one MCP tool, actions docx_read, docx_outline, ...
```

C programs include [include/fortoffice.h](include/fortoffice.h): documents
behind integer handles, paragraph texts and the command outputs as UTF-8.

[DESIGN.md](DESIGN.md) describes the kinds and the layout, and
[PLAN.md](PLAN.md) the milestones, which file types each one covers and what
is open.

Hyphenation uses the system's Hunspell dictionaries where they exist. Release
builds compile in the [hyph-utf8](https://github.com/hyphenation/tex-hyphen)
patterns for German, English, French, Spanish, Dutch and Polish, fetched at
build time and not stored here. `fortoffice notices` prints their licences:

```sh
packaging/fetch_hyphen.sh build/hyphen
fpm build --flag "-DFORTOFFICE_HYPHEN -Ibuild/hyphen"
```

fortoffice is MIT licensed ([LICENSE](LICENSE)).
