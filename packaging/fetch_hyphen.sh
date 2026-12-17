#!/usr/bin/env bash
# Fetch the hyphenation patterns of hyph-utf8 (tex-hyphen, MIT and similar
# licences) at a pinned commit, check them, and write them as Fortran that
# a build compiles into fortoffice:
#
#     packaging/fetch_hyphen.sh build/hyphen
#     fpm build --flag "-DFORTOFFICE_HYPHEN -I$PWD/build/hyphen"
#
# The patterns stay out of the repository; the binary carries them and
# `fortoffice notices` prints their licences. A system's own dictionaries
# (LibreOffice, hyphen) still come first.
set -euo pipefail
OUT=${1:?usage: fetch_hyphen.sh OUTDIR}
COMMIT=5684c0f51c0b81133db2efbe60a408b4155a3ff5
BASE=https://raw.githubusercontent.com/hyphenation/tex-hyphen/$COMMIT/hyph-utf8/tex/generic/hyph-utf8/patterns
# language tag, hyph-utf8 name, left and right minimum, sha256 of the patterns
# and of the TeX file whose header holds their licence
LANGS="
de de-1996 2 2 0570839683e4843a6210b188e2a586fe06f2b6b73952ec8106a634209d735adb 374ad1ce3263f8a2791ec070ef9b516c532dae64456f3fb656e617e8ae53a9d3
en-US en-us 2 3 0f57318b878b132547ae92db39a6e1d1cf2a05d9008874955d6ecb910007a463 f4ffcd96c5cbc886bdad23f95dcae8edc3cd3620eae62f7946eceda97c4e68f8
en-GB en-gb 2 3 651b89b4a0d4051995db8586e81ab109a4c7395d7706c06483893ebab5af013b e95bb4ab350f620c41c231c4785d7bdb4f91949d3e631b30e08b3ead3c340a52
fr fr 2 2 fd40a89e9e8eb0784a0919e50378814843e44afa41c5beaf0a85f6562820f6c2 526cad6fe8f52fcd3caa3fcaf667cb1740cfc14bca198680e00dc343a84594de
es es 2 2 7ae8fa8d6a61ea4111c4a0412d019b62e7c07a62673121d0b711c5bc08d8e00c 6a2e5f39a991a23d1cd8a23dbd0f6fe96a9f07561a6695f4f3320f47030e236c
nl nl 2 2 ac5795c1d6cd7027e6ec3a9e58e173789f999669e40ffd81755a4db7d3214165 d21499bfbee53e4d50e867ef92a41fd28b65725d7c91c980e4f8f02889bf6b2a
pl pl 2 2 4b9c3583f176efb76dccee7e630ac7516567abd96dcbc3ebaa2388e795774b48 83ddbbd21bc06a44bc4f4a4c49c38782e809cff5f026b764c044daa29e818843
"
mkdir -p "$OUT/src"
check() { echo "$2  $1" | sha256sum -c --quiet - || { echo "checksum of $1 differs" >&2; exit 1; }; }
inc="$OUT/hyphen_data.inc"
not="$OUT/hyphen_notices.inc"
: > "$inc"; : > "$not"
# Fortran string chunks of at most 80 characters, patterns separated by spaces
chunks() { awk -v call="$1" '{ if (length(buf) + length($0) + 1 > 80) { print call "\"" buf "\")"; buf = "" } buf = (buf == "" ? $0 : buf " " $0) } END { if (buf != "") print call "\"" buf "\")" }'; }
echo "$LANGS" | while read -r tag name left right sum texsum; do
  [ -n "$tag" ] || continue
  curl -sfL -o "$OUT/src/hyph-$name.pat.txt" "$BASE/txt/hyph-$name.pat.txt"
  curl -sfL -o "$OUT/src/hyph-$name.tex" "$BASE/tex/hyph-$name.tex"
  check "$OUT/src/hyph-$name.pat.txt" "$sum"
  check "$OUT/src/hyph-$name.tex" "$texsum"
  {
    echo "case (\"$tag\")"
    echo "    left = $left"
    echo "    right = $right"
    sed 's/"/""/g' "$OUT/src/hyph-$name.pat.txt" | chunks "    call add("
  } >> "$inc"
  # the TeX file's header up to its first rule: title, copyright, licence
  awk '/^% =====/ || !/^%/ { exit } { print }' "$OUT/src/hyph-$name.tex" | sed 's/^% \{0,1\}//' | fold -w 90 -s \
    | sed 's/"/""/g' | awk '{ printf "call note(\"%s\")\n", $0 }' >> "$not"
  echo 'call note("")' >> "$not"
done
echo "patterns written to $OUT"
