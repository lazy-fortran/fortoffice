# fortoffice

Office documents in Fortran. fortoffice reads Office Open XML files (`.docx`,
`.xlsx`, `.pptx`) and OpenDocument files into the common document model of
[fortdoc](https://github.com/lazy-fortran/fortdoc), lays them out into pages,
and shows, edits, prints and exports them. Windows are drawn with
[FortUI](https://github.com/lazy-fortran/fortui). The engines have no UI, so
every operation is also available without a window:

| Access | Form |
|---|---|
| Fortran | The reader packages [fortooxml](https://github.com/lazy-fortran/fortooxml) and [fortodf](https://github.com/lazy-fortran/fortodf), the model in [fortdoc](https://github.com/lazy-fortran/fortdoc), and fortoffice's layout and views |
| C | `libfortoffice` with a header and pkg-config file, for C, C++, Python, Go, Julia and Rust |
| Command line | `fortoffice docx read report.docx --json`, and the same verbs as [helpy](https://github.com/sloppy-org/helpy) |
| AI agents | `fortoffice mcp`, MCP over stdio: `office_read`, `office_find`, `office_edit`, `office_render` and `office_export` for every format |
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
fortoffice docx pdf FILE [-o OUT.pdf] [--builds]  # pages as PDF; --builds: a page per click of a slide
fortoffice mcp                                # the office tools over MCP
```

C programs include [include/fortoffice.h](include/fortoffice.h): documents
behind integer handles, paragraph texts and the command outputs as UTF-8.

## Status and limits

fortoffice is experimental software under active development. It reads only
part of each file format, and its pages can differ from those of the program
that wrote the file: text may break at other places, and features it does not
support (for example shadows, SmartArt, speaker notes, transitions and
embedded media) are not shown. Do not rely on it where the exact appearance of
a document matters without checking the result.

Saving writes only what fortoffice understands. Content it does not read can
be changed or lost in the saved file. Work on copies and keep backups of
documents you care about.

The software is provided "as is", without warranty of any kind, as stated in
the [LICENSE](LICENSE). The authors are not liable for lost, damaged or
altered documents or for any other damage arising from its use.

## Forty

Forty ([forty](https://github.com/lazy-fortran/forty)), the assistant of the
lazy-fortran apps, sits in the window's corner and answers questions through
a language model with the office tools and the window's commands. Its edits
are tracked changes marked as Forty's, which can be undone at once. Saving and
exporting need your consent per document. A language model can be wrong, so
review its changes before you keep them.

Forty sends the document text it works on to the model endpoint you
configure. With the default local endpoint nothing leaves your computer. With
a remote endpoint the text goes to that service under its terms.

The window also serves outside agents (`fortoffice mcp`, `fortoffice tool` for
the `forty` command, `fortoffice_app_tool` in C, HTTP on 127.0.0.1 with the
token from the `api` file) with the same tools and rules: a tool call on a
file an open window holds goes to that window. Every call is logged in
`actions.log`. The settings live in `~/.config/fortoffice/settings` (macOS:
`~/Library/Application Support/fortoffice/settings`), one `name=value` a line:

| Setting | Meaning | Default |
|---|---|---|
| `forty.endpoint` | an OpenAI-compatible endpoint (llama.cpp, vLLM, Ollama, a gateway) | `http://127.0.0.1:8080/v1` |
| `forty.model` | the model name it takes | `qwen` |
| `forty.key_file` | a file holding its API key | none |
| `api` | `on` serves outside agents | `on` |

Settings saved as `punchy.*`, Forty's former name, are read until the
`forty.*` ones are set.

## Design

[DESIGN.md](DESIGN.md) describes the kinds and the layout, and
[PLAN.md](PLAN.md) the milestones, which file types each one covers and what
is open.

## Fonts and hyphenation

fortoffice ships no fonts. It draws with the fonts installed on the system
and, where a document names a font that is missing, with an installed
substitute of similar metrics, so text can run wider or narrower than in the
original.

Hyphenation uses the system's Hunspell dictionaries where they exist. Release
builds compile in the [hyph-utf8](https://github.com/hyphenation/tex-hyphen)
patterns for German, English, French, Spanish, Dutch and Polish, fetched at
build time and not stored here. `fortoffice notices` prints their licences:

```sh
packaging/fetch_hyphen.sh build/hyphen
fpm build --flag "-DFORTOFFICE_HYPHEN -Ibuild/hyphen"
```

## Trademarks

Microsoft, Word, Excel, PowerPoint and Windows are trademarks of the Microsoft
group of companies. OpenDocument and other names are trademarks of their
owners. They are used here only to name file formats and programs fortoffice
works with. fortoffice is an independent project and is not affiliated with,
sponsored or endorsed by Microsoft or any other office software vendor.

## Licence

fortoffice is MIT licensed ([LICENSE](LICENSE)).
