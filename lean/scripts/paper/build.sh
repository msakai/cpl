#!/usr/bin/env bash
# Build the local reference copy of the thesis in docs/paper/ (git-ignored):
#
#   Tatsuya Hagino, A Categorical Programming Language, PhD thesis,
#   University of Edinburgh, 1987.
#
# Source: the LaTeX source on arXiv (arXiv:2010.05167v1), pinned by SHA-256.
# It is typeset with TeX Live (pdflatex) in the page layout of the 1992 DVI
# on the author's home page (see layout.tex), and the text is extracted from
# the resulting PDF with pdftotext. Outputs, in $OUT (default docs/paper):
#
#   cpl.pdf     the thesis, 140 pages, page breaks as in thesis.dvi
#   *.md        its text by chapter, with <!-- pdf page N --> markers
#   INDEX.md    every section and numbered item: text file:line, PDF page,
#               TeX source file:line
#   tex/        the LaTeX source (exact formulas)
#
# Usage: scripts/paper/build.sh [--check-dvi]
#   --check-dvi  also fetch thesis.dvi (pinned by SHA-256) and compare its
#                pages and words with the generated PDF.
#
# Requires: curl, shasum or sha256sum, tar, TeX Live (pdflatex; dvipdfmx for
# --check-dvi), poppler (pdftotext, pdfinfo), python3. Downloads are cached in
# $CACHE (default docs/paper/.cache). Needs a LaTeX kernel of 2021-06 or
# later (TeX Live 2021+; layout.tex checks). Tested with TeX Live 2025,
# poppler 25. Not run in CI: it needs TeX Live and the network.
set -euo pipefail

ARXIV_URL=https://arxiv.org/src/2010.05167v1
ARXIV_SHA256=e15f8de48b736ec91d6282ec224125f5b307ace8c5255a92f9bda47555811f8d
DVI_URL=https://web.sfc.keio.ac.jp/~hagino/thesis.dvi
DVI_SHA256=19e6911b1c26454932db8412d41c166f2b7c76fbe9a3c3775ca4f8fb757406d7

here=$(cd "$(dirname "$0")" && pwd)
lean=$(cd "$here/../.." && pwd)
out=${OUT:-$lean/docs/paper}
cache=${CACHE:-$out/.cache}

check_dvi=false
for arg in "$@"; do
  case $arg in
    --check-dvi) check_dvi=true ;;
    *) echo "usage: $0 [--check-dvi]" >&2; exit 2 ;;
  esac
done

for tool in curl tar pdflatex pdftotext pdfinfo python3; do
  command -v "$tool" >/dev/null || { echo "missing: $tool" >&2; exit 1; }
done
if $check_dvi && ! command -v dvipdfmx >/dev/null; then
  echo "missing: dvipdfmx" >&2; exit 1
fi

sha256() {
  if command -v sha256sum >/dev/null; then sha256sum "$1" | cut -d' ' -f1
  else shasum -a 256 "$1" | cut -d' ' -f1; fi
}

# fetch URL SHA256 FILE: download into the cache once, then verify.
fetch() {
  if [ ! -f "$3" ]; then
    echo "fetching $1"
    curl -sSfL -o "$3.part" "$1"
    mv "$3.part" "$3"
  fi
  local got; got=$(sha256 "$3")
  if [ "$got" != "$2" ]; then
    rm -f "$3"
    echo "checksum mismatch for $1: $got (expected $2); removed the cached file, run again to refetch" >&2
    exit 1
  fi
}

mkdir -p "$cache" "$out"
fetch "$ARXIV_URL" "$ARXIV_SHA256" "$cache/2010.05167v1.tar.gz"

build=$(mktemp -d)
trap 'rm -rf "$build"' EXIT
mkdir "$build/src"
tar -xzf "$cache/2010.05167v1.tar.gz" -C "$build/src"
cp "$here/layout.tex" "$build/src/"
rm -f "$build/src/ms.toc"   # stale, from arXiv's own build

# Fixed timestamps and IDs in the PDF, so that a rebuild gives the same bytes.
export SOURCE_DATE_EPOCH=1602374400 FORCE_SOURCE_DATE=1   # 2020-10-11, arXiv v1

echo "typesetting (pdflatex, 3 runs)"
(
  cd "$build/src"
  for _ in 1 2 3; do
    pdflatex -no-shell-escape -interaction=batchmode -jobname=cpl \
      '\input{layout}\input{ms}' >/dev/null || true
  done
  if [ ! -f cpl.log ]; then
    echo "pdflatex wrote no log: is TeX Live installed correctly?" >&2
    exit 1
  fi
  if grep -q '^!' cpl.log; then
    grep -A3 '^!' cpl.log >&2
    exit 1
  fi
)

python3 -I "$here/extract.py" --build "$build/src" --out "$out"

cp "$build/src/cpl.pdf" "$out/cpl.pdf"
rm -rf "$out/tex"
mkdir "$out/tex"
cp "$build/src"/*.tex "$out/tex/"
rm "$out/tex/layout.tex"

if $check_dvi; then
  fetch "$DVI_URL" "$DVI_SHA256" "$cache/thesis.dvi"
  dvipdfmx -q -o "$build/thesis-dvi.pdf" "$cache/thesis.dvi" 2>/dev/null
  python3 -I "$here/compare.py" "$build/thesis-dvi.pdf" "$out/cpl.pdf"
fi

echo "done: $out"
