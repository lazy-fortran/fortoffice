#!/usr/bin/env bash
set -euo pipefail

# Build a self-contained macOS FortOffice.app bundle (no binary assets in git).
# Usage: packaging/macos/build_app.sh [--theme fluent|classic] [--install [DIR]]

ROOT="$(cd "$(dirname "$0")/../.." && pwd)"
PKG="$ROOT/packaging/macos"
THEME="fluent"
INSTALL_DIR=""

while [[ $# -gt 0 ]]; do
    case "$1" in
        --theme)
            THEME="${2:?missing theme name (fluent|classic)}"
            shift 2
            ;;
        --install)
            if [[ $# -ge 2 && "$2" != --* ]]; then
                INSTALL_DIR="$2"
                shift 2
            else
                INSTALL_DIR="/Applications"
                shift
            fi
            ;;
        -h|--help)
            echo "usage: $0 [--theme fluent|classic] [--install [DIR]]"
            exit 0
            ;;
        *)
            echo "unknown option: $1" >&2
            exit 2
            ;;
    esac
done

echo "==> Fetching hyphenation patterns"
"$ROOT/packaging/fetch_hyphen.sh" "$ROOT/build/hyphen"

# fpm keeps a fetched dependency at its old revision when a manifest other
# than ours moves its pin, so after a pull the build mixes old and new
# libraries; fetch them all again when one is not at any pinned revision
stale=""
for dir in "$ROOT"/build/dependencies/*/; do
    [[ -d "$dir/.git" ]] || continue
    name="$(basename "$dir")"
    head="$(git -C "$dir" rev-parse HEAD 2>/dev/null || true)"
    pins="$(cat "$ROOT/fpm.toml" "$ROOT"/build/dependencies/*/fpm.toml 2>/dev/null |
        sed -n "s/^$name *= *{.*rev *= *\"\([0-9a-f]*\)\".*/\1/p")"
    [[ -z "$pins" ]] && continue
    if ! grep -qx "$head" <<< "$pins"; then
        stale="$stale $name"
    fi
done
if [[ -n "$stale" ]]; then
    echo "==> Fetching dependencies again (behind their pins:$stale)"
    rm -rf "$ROOT/build/dependencies" "$ROOT/build/cache.toml"
fi

echo "==> Building fortoffice (-O3 -fopenmp)"
(cd "$ROOT" && fpm build --flag "-O3 -fopenmp -DFORTOFFICE_HYPHEN -Ibuild/hyphen" --link-flag "-fopenmp")
BIN="$(ls -t "$ROOT"/build/*/app/fortoffice | head -1)"
test -x "$BIN"

OUT="$ROOT/build/macos"
APP="$OUT/FortOffice.app"
rm -rf "$APP" "$OUT/AppIcon.iconset" "$OUT/icon_1024.png" "$OUT/make_icon"
mkdir -p "$APP/Contents/MacOS" "$APP/Contents/Resources" "$APP/Contents/Frameworks"

echo "==> Generating AppIcon.icns (theme: $THEME)"
clang -O2 "$PKG/make_icon.c" -framework CoreGraphics -framework ImageIO -framework CoreFoundation -o "$OUT/make_icon"
"$OUT/make_icon" "$OUT/icon_1024.png" "$THEME"
ICONSET="$OUT/AppIcon.iconset"
mkdir -p "$ICONSET"
for sz in 16 32 128 256 512; do
    sips -z "$sz" "$sz" "$OUT/icon_1024.png" --out "$ICONSET/icon_${sz}x${sz}.png" >/dev/null
    sz2=$((sz * 2))
    sips -z "$sz2" "$sz2" "$OUT/icon_1024.png" --out "$ICONSET/icon_${sz}x${sz}@2x.png" >/dev/null
done
iconutil -c icns "$ICONSET" -o "$APP/Contents/Resources/AppIcon.icns"

echo "==> Assembling FortOffice.app"
cp "$PKG/Info.plist" "$APP/Contents/Info.plist"
cp "$BIN" "$APP/Contents/MacOS/fortoffice"
chmod +x "$APP/Contents/MacOS/fortoffice"

echo "==> Bundling Fortran runtime dylibs"
bundle_deps() {
    local target="$1"
    local prefix="$2"
    local origin_dir="$3"
    local deps dep
    deps="$(otool -L "$target" | tail -n +2 | awk '{print $1}' | grep -E '^(/opt/homebrew/|/usr/local/|@rpath/)' || true)"
    for dep in $deps; do
        local base src
        base="$(basename "$dep")"
        if [[ "$dep" == @rpath/* ]]; then
            src="$origin_dir/$base"
        else
            src="$dep"
        fi
        [[ -f "$src" ]] || continue
        local dest="$APP/Contents/Frameworks/$base"
        if [[ ! -f "$dest" ]]; then
            cp -L "$src" "$dest"
            chmod 755 "$dest"
            install_name_tool -id "@loader_path/$base" "$dest"
            bundle_deps "$dest" "@loader_path" "$(dirname "$src")"
        fi
        install_name_tool -change "$dep" "${prefix}/${base}" "$target"
    done
}
bundle_deps "$APP/Contents/MacOS/fortoffice" "@executable_path/../Frameworks" ""

echo "==> Ad-hoc code signing FortOffice.app"
codesign --force --deep --sign - "$APP"

echo "==> Built: $APP"
if [[ -n "$INSTALL_DIR" ]]; then
    mkdir -p "$INSTALL_DIR"
    rm -rf "$INSTALL_DIR/FortOffice.app"
    cp -R "$APP" "$INSTALL_DIR/FortOffice.app"
    /System/Library/Frameworks/CoreServices.framework/Frameworks/LaunchServices.framework/Support/lsregister \
        -f "$INSTALL_DIR/FortOffice.app" >/dev/null 2>&1 || true
    echo "==> Installed: $INSTALL_DIR/FortOffice.app"
fi
