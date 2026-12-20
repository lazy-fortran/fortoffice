# Using fortoffice from scripts, programs and AI agents

Everything the window does is also available without it, through the same
engines.

| Access | Form |
|---|---|
| Command line | `fortoffice docx read report.docx --json`, and the same verbs as [helpy](https://github.com/sloppy-org/helpy) |
| AI agents | `fortoffice mcp`, MCP over stdio: `office_read`, `office_find`, `office_edit`, `office_render` and `office_export` for every format |
| C | `libfortoffice` with a header and pkg-config file, for C, C++, Python, Go, Julia and Rust |
| Fortran | The reader packages [fortooxml](https://github.com/lazy-fortran/fortooxml) and [fortodf](https://github.com/lazy-fortran/fortodf), the model in [fortdoc](https://github.com/lazy-fortran/fortdoc), and fortoffice's layout and views |

The same views serve as document kinds in
[FortShell](https://github.com/lazy-fortran/fortshell) through
[forthost](https://github.com/lazy-fortran/forthost)'s kind interface.

## Command line

```sh
fortoffice FILE                               # the document in a window
fortoffice docx read FILE [--json]            # body paragraphs, as helpy prints them
fortoffice docx outline|info FILE [--json]
fortoffice docx find FILE "coil" [--json]
fortoffice docx render FILE DIR [DPI]         # pages as PNG files
fortoffice docx pdf FILE [-o OUT.pdf] [--builds]  # pages as PDF; --builds: a page per click of a slide
fortoffice mcp                                # the office tools over MCP
fortoffice notices                            # licences of compiled-in data
```

## C

C programs include [include/fortoffice.h](../include/fortoffice.h):
documents behind integer handles, paragraph texts and the command outputs as
UTF-8.

## Agents and the open window

An open window serves outside agents (`fortoffice mcp`, `fortoffice tool` for
the `forty` command, `fortoffice_app_tool` in C, HTTP on 127.0.0.1 with the
token from the `api` file) with the same tools and rules as Forty: a tool call
on a file an open window holds goes to that window. Every call is logged in
`actions.log`.

In a workbook, `office_edit` takes these edits (sheet by number or name, the
first by default):

| op | arguments | does |
|---|---|---|
| `set_cell` | `cell`, `text` | sets a number, a text or `=formula` |
| `insert_rows`, `delete_rows` | `row` or `cell`, `count` | inserts rows before it, or deletes them from it |
| `insert_columns`, `delete_columns` | `column` (letters) or `cell`, `count` | the same for columns |
| `sort` | `range` (such as `A2:C10`), `by` (a column's letters), `descending` | sorts the range's rows by that column |
| `filter` | `range` (its first row the header), `by`, `criterion` (such as `>100` or `ap*`, empty to clear) | hides the rows whose cell does not meet it |
| `freeze` | `cell` | keeps the rows above and the columns left of it in place when scrolling |

Formulas follow inserted and deleted cells and are calculated again.

## Slide shows

| Key | Action |
|---|---|
| F5, Shift+F5 | show from the first slide, from the slide in view |
| Alt+F5 | presenter view: the slide, the next one, the notes and the time; the audience's slide opens in a second window, which F puts over the screen it is on |
| Click, Space, Enter, Right, Down, Page Down, N | next animation or slide |
| Left, Up, Page Up, Backspace, P | back |
| Home, End | first, last slide |
| a number, then Enter | that slide |
| B or `.`, W or `,` | black or white screen, again to go back |
| Ctrl+P, Ctrl+L, Ctrl+A | pen, laser pointer, arrow (Ctrl held on the slide: laser) |
| E | erase the pen's strokes on the slide |
| Escape | put the pen or laser away, then end the show |

## Settings

The settings live in `~/.config/fortoffice/settings` (macOS:
`~/Library/Application Support/fortoffice/settings`), one `name=value` a line:

| Setting | Meaning | Default |
|---|---|---|
| `forty.endpoint` | an OpenAI-compatible endpoint (llama.cpp, vLLM, Ollama, a gateway) | `http://127.0.0.1:8080/v1` |
| `forty.model` | the model name it takes | `qwen` |
| `forty.key_file` | a file holding its API key | none |
| `api` | `on` serves outside agents | `on` |

Settings saved as `punchy.*`, Forty's former name, are read until the
`forty.*` ones are set.

## Hyphenation

Hyphenation uses the system's Hunspell dictionaries where they exist. Release
builds compile in the [hyph-utf8](https://github.com/hyphenation/tex-hyphen)
patterns for German, English, French, Spanish, Dutch and Polish, fetched at
build time and not stored here. `fortoffice notices` prints their licences:

```sh
packaging/fetch_hyphen.sh build/hyphen
fpm build --flag "-DFORTOFFICE_HYPHEN -Ibuild/hyphen"
```
