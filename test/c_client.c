/* A C program of the kind that uses libfortoffice, called by test_office. */
#include <stdlib.h>
#include <string.h>
#include "../include/fortoffice.h"

/* 0 when every call behaves as documented, else the number of the failing step. */
int fortoffice_c_client(const char *path, char *first, size_t cap)
{
    int h = 0, n = 0;
    size_t needed = 0;
    char small[4], err[256];
    if (fortoffice_docx_open(path, &h) != 0 || h <= 0) return 1;
    if (fortoffice_docx_paragraph_count(h, &n) != 0 || n != 15) return 2;
    if (fortoffice_docx_paragraph_text(h, 0, first, cap, &needed) != 0) return 3;
    if (fortoffice_docx_paragraph_text(h, 0, small, sizeof small, &needed) != 0) return 4;
    if (needed != strlen(first) + 1 || strlen(small) != 3) return 5;
    if (fortoffice_docx_paragraph_text(h, 99, small, sizeof small, &needed) != 3) return 6;
    if (fortoffice_docx_close(h) != 0) return 7;
    if (fortoffice_docx_paragraph_count(h, &n) != 1) return 8;
    if (fortoffice_last_error(err, sizeof err) == 0 || strlen(err) == 0) return 9;
    {
        /* the closed handle's slot reused: the new handle differs, the old stays refused */
        int h2 = 0, stale = h;
        if (fortoffice_docx_open(path, &h2) != 0 || h2 == stale) return 12;
        if (fortoffice_docx_paragraph_count(stale, &n) != 1) return 13;
        if (fortoffice_docx_paragraph_count(12345, &n) != 1) return 14;
        if (fortoffice_docx_close(h2) != 0) return 15;
    }
    if (fortoffice_docx_open("/nonexistent.docx", &h) != 2) return 10;
    {
        char *json = malloc(65536);
        int rc = fortoffice_docx_command("outline", path, "", 1, json, 65536, &needed);
        int found = rc == 0 && strstr(json, "\"Coil design review\"") != NULL;
        free(json);
        if (!found) return 11;
    }
    return 0;
}
