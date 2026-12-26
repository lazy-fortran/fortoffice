#!/usr/bin/env bash
set -euo pipefail

# Cross-compile a static fortoffice.exe for 64-bit Windows with MinGW-w64.
# Usage: packaging/windows/build_exe.sh [OUT]   (default build/windows/fortoffice.exe)
# Needs x86_64-w64-mingw32-gfortran and -gcc (Arch: mingw-w64-gcc).

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
OUT="${1:-$ROOT/build/windows/fortoffice.exe}"
FC=x86_64-w64-mingw32-gfortran
CC=x86_64-w64-mingw32-gcc
cd "$ROOT"

# fpm sets the dependencies' platform.windows macros only on a Windows host,
# so a cross build defines _WIN32 for the Fortran sources itself. fpm's own
# link puts the Windows libraries before the archive, so the link is done here.
LOG=$(mktemp)
if ! fpm build --compiler "$FC" --c-compiler "$CC" --flag "-O2 -D_WIN32 -DFORTSTD_WINDOWS" --c-flag "-O2" > "$LOG" 2>&1; then
    # only fpm's own link of the executables may fail
    if grep -q "Error:" "$LOG"; then grep -m5 -B2 -A3 "Error:" "$LOG"; exit 1; fi
fi
rm -f "$LOG"
LIB=$(ls -t build/"$FC"_*/fortoffice/libfortoffice.a | head -1)
mkdir -p "$(dirname "$OUT")"
"$FC" -O2 -static "$(dirname "$LIB")/app_main.f90.o" "$LIB" \
    -lws2_32 -lgdi32 -luser32 -lcomdlg32 -lshell32 -lole32 -o "$OUT"
echo "$OUT"
