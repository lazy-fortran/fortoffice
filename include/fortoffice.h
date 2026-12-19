/* fortoffice C interface: Word documents read by fortoffice.
 *
 * Functions return 0 on success, else 1 (bad handle), 2 (cannot open),
 * 3 (index out of range) or 4 (bad command); fortoffice_last_error explains.
 * Text comes back as NUL-terminated UTF-8 cut to `cap` bytes; `needed` is
 * the size that holds all of it, so a second call with a larger buffer gets
 * the rest. Link with libfortoffice and the Fortran runtime (gfortran). */
#ifndef FORTOFFICE_H
#define FORTOFFICE_H
#include <stddef.h>
#ifdef __cplusplus
extern "C" {
#endif

int fortoffice_docx_open(const char *path, int *handle);
int fortoffice_docx_close(int handle);
int fortoffice_docx_paragraph_count(int handle, int *count);
int fortoffice_docx_paragraph_text(int handle, int index, char *out, size_t cap, size_t *needed);
/* verb: "read", "outline", "info" or "find" (arg: the text to find). */
int fortoffice_docx_command(const char *verb, const char *path, const char *arg, int json,
                            char *out, size_t cap, size_t *needed);
/* An office tool as `fortoffice mcp` runs it: name office_read, office_find,
 * office_edit, office_render or office_export, arguments a JSON object. On
 * the file its "file" names (in the window that holds it, if one does), or
 * without one on the running window's document; its answer into out. */
int fortoffice_app_tool(const char *name, const char *arguments, char *out, size_t cap, size_t *needed);
size_t fortoffice_last_error(char *out, size_t cap);

#ifdef __cplusplus
}
#endif
#endif
