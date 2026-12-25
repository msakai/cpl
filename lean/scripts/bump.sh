#!/usr/bin/env bash
# Bump Lean and Mathlib together, to the newest stable Mathlib release tag.
#
#   scripts/bump.sh detect          print current=, latest= and needs_update= (key=value lines)
#   scripts/bump.sh current         print the Mathlib tag pinned in lakefile.toml
#   scripts/bump.sh latest          print the newest stable Mathlib tag (vN.M.P, no -rc)
#   scripts/bump.sh apply <tag>     pin Mathlib to <tag>, run `lake update mathlib`,
#                                   sync lean-toolchain with Mathlib's, fetch the cache
#   scripts/bump.sh check [log]     the checks of lean.yaml that decide whether a bump works:
#                                   no sorry/admit, then `lake build --wfail` (output also to [log])
#
# Lean and Mathlib release together: Mathlib's tag v4.N.0 needs the toolchain
# leanprover/lean4:v4.N.0. `detect` needs only git and network access; `apply` needs
# elan/lake. `apply` does not build: run `lake build --wfail` afterwards.
# Used by .github/workflows/lean-bump.yaml; see docs/auto-bump.md.
set -euo pipefail

SELF="$(cd "$(dirname "$0")" && pwd)/$(basename "$0")"
cd "$(dirname "$SELF")/.."

MATHLIB_REPO="${MATHLIB_REPO:-https://github.com/leanprover-community/mathlib4.git}"
STABLE_RE='^v[0-9]+\.[0-9]+\.[0-9]+$'

# The `rev` of the `mathlib` entry in the [[require]] tables of lakefile.toml.
current_rev() {
  awk '
    /^\[\[/ { name = ""; next }
    /^name[ \t]*=/ { gsub(/^name[ \t]*=[ \t]*"|"[ \t]*$/, ""); name = $0; next }
    /^rev[ \t]*=/ && name == "mathlib" { gsub(/^rev[ \t]*=[ \t]*"|"[ \t]*$/, ""); print; exit }
  ' lakefile.toml
}

# Replace the `rev` of the `mathlib` entry, leaving the rest of the file as it is.
set_rev() {
  local tag="$1" tmp
  tmp="$(mktemp)"
  awk -v tag="$tag" '
    /^\[\[/ { name = "" }
    /^name[ \t]*=/ { n = $0; gsub(/^name[ \t]*=[ \t]*"|"[ \t]*$/, "", n); name = n }
    /^rev[ \t]*=/ && name == "mathlib" { print "rev = \"" tag "\""; done = 1; next }
    { print }
    END { if (!done) exit 1 }
  ' lakefile.toml > "$tmp" || { rm -f "$tmp"; echo "no mathlib rev in lakefile.toml" >&2; exit 1; }
  cat "$tmp" > lakefile.toml
  rm -f "$tmp"
}

latest_tag() {
  git ls-remote --tags --refs "$MATHLIB_REPO" \
    | sed -n 's|.*refs/tags/||p' \
    | grep -E "$STABLE_RE" \
    | sort -V \
    | tail -n 1
}

newer() { # newer A B: A is strictly newer than B
  [ "$1" != "$2" ] && [ "$(printf '%s\n%s\n' "$1" "$2" | sort -V | tail -n 1)" = "$1" ]
}

cmd="${1:-}"
case "$cmd" in
  current)
    current_rev
    ;;
  latest)
    latest_tag
    ;;
  detect)
    cur="$(current_rev)"
    lat="$(latest_tag)"
    [ -n "$lat" ] || { echo "could not determine the latest Mathlib tag" >&2; exit 1; }
    need=false
    if ! [[ "$cur" =~ $STABLE_RE ]]; then
      echo "warning: lakefile.toml pins Mathlib to '$cur', not a release tag; not bumping" >&2
    elif newer "$lat" "$cur"; then
      need=true
    fi
    echo "current=$cur"
    echo "latest=$lat"
    echo "needs_update=$need"
    ;;
  apply)
    tag="${2:?usage: bump.sh apply <tag>}"
    [[ "$tag" =~ $STABLE_RE ]] || { echo "not a stable release tag: $tag" >&2; exit 1; }
    set_rev "$tag"
    # Do not download the cache for a Mathlib that is about to be re-resolved anyway.
    MATHLIB_NO_CACHE_ON_UPDATE=1 lake update mathlib
    # Mathlib's own update hook normally does this too; make sure.
    if [ -f .lake/packages/mathlib/lean-toolchain ]; then
      cp .lake/packages/mathlib/lean-toolchain lean-toolchain
    fi
    lake exe cache get
    echo "Pinned Mathlib $tag; toolchain: $(cat lean-toolchain)"
    ;;
  check)
    if grep -rnw -e sorry -e admit CPL CPL.lean; then
      echo "sorry/admit found in the Lean sources" >&2
      exit 1
    fi
    if [ -n "${2:-}" ]; then
      lake build --wfail 2>&1 | tee "$2"   # pipefail: the exit status is lake's
    else
      lake build --wfail
    fi
    ;;
  *)
    sed -n '2,15p' "$SELF" >&2
    exit 2
    ;;
esac
