#!/usr/bin/env bash
# Pack the Haxe compiler and the ash_tast plugin into dist/ash-haxe-<target>.tar.gz, the bundle
# `ash run build.hxml` fetches. The compiler and the plugin are one pair: the plugin is native
# code loaded into this exact binary.
#
# Usage: scripts/package_haxe_bundle.sh [--local] <target-name> <haxe-src> [out-dir]
#   e.g. scripts/package_haxe_bundle.sh macos-aarch64 ~/Vibranium/haxe-src dist
#
# <haxe-src> is a Haxe 4.3.6 tree where `make plugin PLUGIN=ash_tast` has run, with
# plugins/ash_tast linked to crates/ash_tast/ocaml/ash_tast. Bundle layout:
#   haxe  std/  ash_tast/hx/AshTastNative.macro.hx  ash_tast/cmxs/<System>/plugin.cmxs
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

PLUGIN="$SRC/plugins/ash_tast/cmxs/$SYSTEM/plugin.cmxs"
MACRO="$HERE/crates/ash_tast/ocaml/ash_tast/hx/AshTastNative.macro.hx"
test -x "$SRC/haxe" || { echo "error: $SRC/haxe is not built" >&2; exit 1; }
test -d "$SRC/std" || { echo "error: $SRC/std is missing" >&2; exit 1; }
test -f "$PLUGIN" || { echo "error: $PLUGIN is not built (make plugin PLUGIN=ash_tast)" >&2; exit 1; }
# the plugin has to be at least as new as the compiler, or it was built for an older binary
if [[ "$PLUGIN" -ot "$SRC/haxe" ]]; then
  echo "error: $PLUGIN is older than $SRC/haxe; rebuild the plugin" >&2
  exit 1
fi

DIST="$OUT/ash-haxe-$TARGET"
rm -rf "$DIST"
mkdir -p "$DIST/ash_tast/hx" "$DIST/ash_tast/cmxs/$SYSTEM"
cp "$SRC/haxe" "$DIST/haxe"
chmod u+w "$DIST/haxe"
cp -R "$SRC/std" "$DIST/std"
cp "$MACRO" "$DIST/ash_tast/hx/"
cp "$PLUGIN" "$DIST/ash_tast/cmxs/$SYSTEM/plugin.cmxs"
chmod u+w "$DIST/ash_tast/cmxs/$SYSTEM/plugin.cmxs"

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

# the pair has to work: load the plugin into this compiler and write a TAST file
ABS="$(cd "$DIST" && pwd)"
CHECK="$(mktemp -d)"
trap 'rm -rf "$CHECK"' EXIT
printf 'class Main {\n\tstatic function main() {}\n}\n' > "$CHECK/Main.hx"
printf -- '-main Main\n-hl out.hl\n' > "$CHECK/build.hxml"
(
  cd "$CHECK"
  HAXE_STD_PATH="$ABS/std" "$ABS/haxe" build.hxml -cp "$ABS/ash_tast/hx" -D retain-untyped-meta \
    --macro "AshTastNative.exportFinal(\"$CHECK/out.tast\")" --no-output
)
test -s "$CHECK/out.tast" || { echo "error: the bundle wrote no TAST file" >&2; exit 1; }
echo "checked: the compiler loads the plugin and writes a TAST file"

mkdir -p "$OUT"
tar -czf "$OUT/ash-haxe-$TARGET.tar.gz" -C "$DIST" .
( cd "$OUT" && if command -v sha256sum >/dev/null; then sha256sum "ash-haxe-$TARGET.tar.gz"; else shasum -a 256 "ash-haxe-$TARGET.tar.gz"; fi > "ash-haxe-$TARGET.tar.gz.sha256" )
echo "wrote $OUT/ash-haxe-$TARGET.tar.gz"
