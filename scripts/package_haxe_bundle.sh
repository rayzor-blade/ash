#!/usr/bin/env bash
# Pack the Haxe compiler, which has the ash_tast exporter linked in, into
# dist/ash-haxe-<target>.tar.gz, the bundle `ash run build.hxml` fetches.
#
# Usage: scripts/package_haxe_bundle.sh [--local] <target-name> <haxe-src> [out-dir]
#   e.g. scripts/package_haxe_bundle.sh macos-aarch64 ~/Vibranium/haxe-src dist
#
# <haxe-src> is a Haxe 4.3.6 tree that scripts/build_haxe_bundle.sh has patched and built with
# `make haxe`. Bundle layout:
#   haxe  std/
# plus lib/ on macOS, for the dylibs the compiler needs.
#
# Libraries the compiler needs that a stock machine lacks (Homebrew's pcre2 and mbedtls) go in
# lib/ on macOS with their load commands rewritten. On Linux the compiler must be linked
# statically (`make STATICLINK=1`): the script stops if it is not. --local skips both and
# produces a bundle that only runs on this machine, for testing the CLI.
set -euo pipefail

LOCAL=0
if [[ "${1:-}" == "--local" ]]; then LOCAL=1; shift; fi
TARGET="${1:?usage: package_haxe_bundle.sh [--local] <target-name> <haxe-src> [out-dir]}"
SRC="${2:?usage: package_haxe_bundle.sh [--local] <target-name> <haxe-src> [out-dir]}"
OUT="${3:-dist}"
HERE="$(cd "$(dirname "$0")/.." && pwd)"

case "$(uname -s)" in
  Darwin) SYSTEM=Mac ;;
  Linux) SYSTEM=Linux ;;
  *) echo "error: no bundle for $(uname -s)" >&2; exit 1 ;;
esac

test -x "$SRC/haxe" || { echo "error: $SRC/haxe is not built" >&2; exit 1; }
test -d "$SRC/std" || { echo "error: $SRC/std is missing" >&2; exit 1; }
# a compiler built without the patch has no exporter
# (the help goes to a variable first: grep -q ending the pipe early fails it under pipefail)
HELP="$("$SRC/haxe" --help 2>&1 || true)"
grep -q -e "--ash-tast" <<<"$HELP" || { echo "error: $SRC/haxe has no --ash-tast flag; build it with scripts/build_haxe_bundle.sh" >&2; exit 1; }

DIST="$OUT/ash-haxe-$TARGET"
rm -rf "$DIST"
mkdir -p "$DIST"
cp "$SRC/haxe" "$DIST/haxe"
chmod u+w "$DIST/haxe"
cp -R "$SRC/std" "$DIST/std"

if [[ "$LOCAL" == 0 ]]; then
  if [[ "$SYSTEM" == "Mac" ]]; then
    # walk the dependencies of what is bundled, since each library has its own
    mkdir -p "$DIST/lib"
    queue=("$DIST/haxe")
    while ((${#queue[@]})); do
      macho="${queue[0]}"
      queue=("${queue[@]:1}")
      while read -r dep; do
        case "$dep" in
          /usr/lib/*|/System/*|@*) continue ;;
        esac
        name="$(basename "$dep")"
        if [[ ! -f "$DIST/lib/$name" ]]; then
          cp "$dep" "$DIST/lib/$name"
          chmod u+w "$DIST/lib/$name"
          install_name_tool -id "@executable_path/lib/$name" "$DIST/lib/$name"
          queue+=("$DIST/lib/$name")
        fi
        install_name_tool -change "$dep" "@executable_path/lib/$name" "$macho"
      done < <(otool -L "$macho" | awk 'NR>1 {print $1}')
    done
    # a compiler linked statically has nothing to bundle
    rmdir "$DIST/lib" 2>/dev/null || true
    # rewriting load commands invalidates the signature
    for macho in "$DIST/haxe" "$DIST"/lib/*; do
      if [[ -e "$macho" ]]; then codesign --force -s - "$macho"; fi
    done
  else
    if ldd "$DIST/haxe" | grep -E "libpcre2|libmbedtls|libmbedx509|libmbedcrypto" >&2; then
      echo "error: the compiler links libraries a stock machine lacks; build it with STATICLINK=1" >&2
      exit 1
    fi
  fi
fi

# the bundle has to work: compile a program with the exporter and read what it wrote
ABS="$(cd "$DIST" && pwd)"
CHECK="$(mktemp -d)"
trap 'rm -rf "$CHECK"' EXIT
printf 'class Main {\n\tstatic function main() {}\n}\n' > "$CHECK/Main.hx"
printf -- '-main Main\n-hl out.hl\n' > "$CHECK/build.hxml"
(
  cd "$CHECK"
  HAXE_STD_PATH="$ABS/std" "$ABS/haxe" build.hxml --ash-tast "$CHECK/out.tast"
)
test -s "$CHECK/out.tast" || { echo "error: the bundle wrote no TAST file" >&2; exit 1; }
echo "checked: the compiler writes a TAST file"

mkdir -p "$OUT"
tar -czf "$OUT/ash-haxe-$TARGET.tar.gz" -C "$DIST" .
( cd "$OUT" && if command -v sha256sum >/dev/null; then sha256sum "ash-haxe-$TARGET.tar.gz"; else shasum -a 256 "ash-haxe-$TARGET.tar.gz"; fi > "ash-haxe-$TARGET.tar.gz.sha256" )
echo "wrote $OUT/ash-haxe-$TARGET.tar.gz"
