#!/bin/sh
# fortoffice for browsers: every module the window needs, preprocessed for
# Emscripten, compiled by LFortran file by file in dependency order,
# linked by emcc with FortUI's web host, documents and fonts preloaded.
#   web/build.sh [OUTDIR]          (default build/web)
# Needs lfortran (with its Emscripten runtime), emcc (EMSDK_PATH or EMCC),
# gfortran for preprocessing, and the dependencies fpm fetched (fpm build).
set -eu
here=$(cd "$(dirname "$0")" && pwd)
top=$(dirname "$here")
out=${1:-$top/build/web}
lf=${LFORTRAN:-lfortran}
emcc=${EMCC:-${EMSDK_PATH:?set EMSDK_PATH or EMCC}/upstream/emscripten/emcc}
runtime=$(dirname "$(command -v "$lf")")/../lib/lfortran_runtime_wasm_emcc.o
ui=$top/build/dependencies/fortui
[ -d "$ui" ] || (cd "$top" && fpm build >/dev/null)
mkdir -p "$out/obj"
obj=$out/obj
python3 "$here/order.py" "$top" office_app,fortui_web > "$obj/sources.txt"
fobjs=""
n=0
compile() {
    n=$((n + 1))
    o="$obj/$n-$(basename "$1" | sed 's/\.[fF]90$//').o"
    (cd "$obj" && "$lf" -c --target=wasm32-unknown-emscripten --realloc-lhs-arrays \
        ${FORTOFFICE_WEB_FFLAGS:-} "$2" -o "$o") > "$o.log" 2>&1 || { cat "$o.log"; exit 1; }
    fobjs="$fobjs $o"
}
while read -r f; do
    gfortran -E -cpp -P -D__EMSCRIPTEN__ -DFORTSTD_POSIX -DFORTSTD_WEB "$f" > "$obj/pre.f90"
    compile "$f" "$obj/pre.f90"
done < "$obj/sources.txt"
compile office_web.f90 "$here/office_web.f90"
# C of the libraries taken; what Emscripten cannot build is left out
cs=""
for d in $(sed -n 's|.*/build/dependencies/\([^/]*\)/.*|\1|p' "$obj/sources.txt" | sort -u); do
    for c in "$top/build/dependencies/$d"/src/*.c "$top/build/dependencies/$d"/src/c/*.c; do
        [ -f "$c" ] || continue
        o="$obj/$(basename "$c" .c)_c.o"
        if "$emcc" -c "$c" -o "$o" 2>/dev/null; then cs="$cs $o"; else echo "skipped $c"; fi
    done
done
for c in "$top"/src/*.c "$here"/*.c; do
    [ -f "$c" ] || continue
    o="$obj/$(basename "$c" .c)_c.o"
    if "$emcc" -c "$c" -o "$o" 2>/dev/null; then cs="$cs $o"; else echo "skipped $c"; fi
done
mkdir -p "$obj/fs/documents" "$obj/fs/usr/share/fonts"
# Welcome.docx is the synthetic sample of fortooxml (ooxml_sample).
cp "$here/Welcome.docx" "$obj/fs/documents/Welcome.docx"
# The page is public: only openly licensed families may go into it, never
# fonts installed under a Windows or Office licence.
for f in ${FORTOFFICE_WEB_FONTS:-}; do
    fam=$(fc-scan --format '%{family[0]}' "$f" 2>/dev/null)
    case "$fam" in
        Carlito | Caladea | Liberation* | DejaVu* | Noto* | STIX* | "Latin Modern"* | "TeX Gyre"* | Gelasio | "Source "*) ;;
        *)
            echo "build.sh: $f (family '$fam') is not on the list of openly licensed fonts" >&2
            exit 1
            ;;
    esac
    cp "$f" "$obj/fs/usr/share/fonts/"
done
"$emcc" --target=wasm32-unknown-emscripten -O2 -sALLOW_MEMORY_GROWTH -sSTACK_SIZE=16mb \
    -sEXPORTED_FUNCTIONS=_main,_fortui_web_step,_fortui_web_key,_fortui_web_layer_ptr,_fortui_web_net_deliver \
    -sEXPORTED_RUNTIME_METHODS=HEAPU8,FS \
    --js-library "$ui/web/fortui_web.js" --preload-file "$obj/fs@/" \
    -o "$out/office_web.js" $fobjs $cs "$runtime"
cp "$here/index.html" "$out/index.html"
cp "$ui/web/fortui.css" "$out/fortui.css"
if [ -f "$here/discovery.xml" ]; then
    mkdir -p "$out/hosting"
    cp "$here/discovery.xml" "$out/hosting/discovery"
fi
echo "$out/index.html"
