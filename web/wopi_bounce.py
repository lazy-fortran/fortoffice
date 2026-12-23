#!/usr/bin/env python3
"""Minimal WOPI form-POST -> 303 GET redirect shim for static fortoffice WASM.

OpenCloud launches WOPI apps with an HTML POST form containing access_token
in the body and WOPISrc in the query string. This bounces that POST to a GET
so the pure-Fortran WASM client reads all parameters via fortui_web_url_param.
"""
import http.server
import urllib.parse

HOST = "127.0.0.1"
PORT = 9210


class Handler(http.server.BaseHTTPRequestHandler):
    def do_POST(self):
        length = int(self.headers.get("Content-Length", "0"))
        raw = self.rfile.read(min(length, 65536)).decode("utf-8", errors="replace")
        form = urllib.parse.parse_qs(raw, keep_blank_values=False)
        parsed = urllib.parse.urlsplit(self.path)
        query = urllib.parse.parse_qs(parsed.query, keep_blank_values=False)
        for key in ("access_token", "access_token_ttl", "WOPISrc", "ext"):
            if key in form and key not in query:
                query[key] = form[key]
        dest = urllib.parse.urlunsplit(("", "", parsed.path, urllib.parse.urlencode(query, doseq=True), ""))
        self.send_response(303)
        self.send_header("Location", dest)
        self.send_header("Cache-Control", "no-store")
        self.send_header("Content-Length", "0")
        self.end_headers()

    def log_message(self, fmt, *args):
        pass


if __name__ == "__main__":
    http.server.ThreadingHTTPServer((HOST, PORT), Handler).serve_forever()
