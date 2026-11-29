#!/usr/bin/env bash
# Package the release `ash` binary and stock-HashLink `simd.hdll` into
# dist/ash-<target>.tar.gz, and publish the HDLL separately by platform.
#
# The binary embeds ash_std and links LLVM statically, but on macOS a few
# Homebrew dylibs (zstd, libxml2, ...) remain dynamic and live at paths only
# a machine with Homebrew has. Those get bundled next to the binary with
# their load commands rewritten to @executable_path, then the binary is
# ad-hoc re-signed (rewriting load commands invalidates the signature).
# On Linux the equivalents are distro packages present on any desktop
# install; they stay dynamic and the installer prints the apt line if one
# is missing.
#
# Usage: scripts/package_release.sh <target-name> [wasm-assets-dir [mobile-assets-dir]]
#   e.g. scripts/package_release.sh macos-aarch64 wasm-assets mobile-assets
#
# The first directory holds the wasm runtime objects (release.yml's
# wasm-assets job); its contents go beside the binary, where
# `ash --build x.wasm` looks for them. The second holds one directory per
# target, each with that target's libash_std.a (the ios-assets, android-assets
# and desktop-assets jobs), and for some Android ones libash_vm.a. They go
# beside the binary the same way, for `ash --build --target <triple>` and
# `ash --dev`. iOS ones are packaged on macOS only, the one host that can link
# for iOS. A macOS tarball carries the runtime of the
# other macOS architecture, never its own: the binary already bundles that.
set -euo pipefail

TARGET="${1:?usage: package_release.sh <target-name> [wasm-assets-dir [mobile-assets-dir]]}"
WASM_ASSETS="${2:-}"
MOBILE_ASSETS="${3:-}"
BIN="target/release/ash"
test -x "$BIN" || { echo "error: $BIN not built" >&2; exit 1; }

DIST="dist/ash-${TARGET}"
rm -rf "$DIST"
mkdir -p "$DIST"
cp "$BIN" "$DIST/ash"
cp LICENSE "$DIST/" 2>/dev/null || true

# Stock HashLink loads the ash-simd primitives from simd.hdll. Rename the
# host cdylib in the same archive as ash so each platform release supplies
# the matching native implementation.
if [[ "$(uname -s)" == "Darwin" ]]; then
  SIMD_LIB="libash_hdll_simd.dylib"
else
  SIMD_LIB="libash_hdll_simd.so"
fi
SIMD_SRC="target/release/$SIMD_LIB"
test -s "$SIMD_SRC" || { echo "error: $SIMD_SRC not built" >&2; exit 1; }
cp "$SIMD_SRC" "$DIST/simd.hdll"
chmod u+w "$DIST/simd.hdll"
if [[ "$(uname -s)" == "Darwin" ]]; then
  install_name_tool -id "@loader_path/simd.hdll" "$DIST/simd.hdll"
fi

# Ship the runtime beside the binary, for the diagnostic path only.
#
# ash_std is linked into `ash` now, so a normal run never loads this file —
# that change is what took startup from 189ms to 17ms, by removing the temp
# write and codesign an installed binary used to pay on every launch.
# ASH_STD_LINKAGE=dynamic still dlopens, for A/B comparison against the
# linked-in copy, and without a sibling here that falls back to extracting
# the embedded copy to a temp file. Two megabytes to keep the comparison
# honest is worth it; drop this block if the escape hatch ever goes away.
if [[ "$(uname -s)" == "Darwin" ]]; then
  STD_LIB="libash_std.dylib"
else
  STD_LIB="libash_std.so"
fi
STD_SRC=""
for c in "target/release/$STD_LIB" target/*/release/"$STD_LIB"; do
  if [[ -f "$c" ]]; then STD_SRC="$c"; break; fi
done
if [[ -n "$STD_SRC" ]]; then
  cp "$STD_SRC" "$DIST/$STD_LIB"
  chmod u+w "$DIST/$STD_LIB"
  if [[ "$(uname -s)" == "Darwin" ]]; then
    # Mach-O HDLLs carry a two-level import of @rpath/libhl.dylib. Keep a
    # compatibility-named copy beside ash; the runtime deliberately selects
    # this same image whenever the bytecode directory contains an HDLL, so
    # native extensions and std@ calls share one GC.
    cp "$STD_SRC" "$DIST/libhl.dylib"
    chmod u+w "$DIST/libhl.dylib"
    install_name_tool -id "@executable_path/libhl.dylib" "$DIST/libhl.dylib"
    # HashLink 1.x CMake builds import @rpath/libhl.1.dylib. Keep that name as
    # a symlink to the exact same Ash runtime so old and new HDLLs cannot make
    # dyld load two independent GC states.
    ln -s libhl.dylib "$DIST/libhl.1.dylib"
  fi
  # Local symbols only: the exported hl_*/hlp_* names HDLLs and dlsym resolve
  # stay. Costs internal function names in crash traces and profiles of the
  # shipped runtime. Before signing, which must come last.
  if [[ "$(uname -s)" == "Darwin" ]]; then
    strip -x "$DIST/$STD_LIB" "$DIST/libhl.dylib"
  else
    strip --strip-unneeded "$DIST/$STD_LIB"
  fi
  echo "bundled runtime: $STD_SRC"
else
  # Not fatal — the binary still has the embedded copy and will fall back to
  # extracting it. But that is the slow path this bundling exists to avoid,
  # so it must not pass unremarked.
  echo "warning: $STD_LIB not found; installed ash will extract its runtime on every run" >&2
fi

# The static runtime, which `ash --build` links a program that loads no HDLL
# against. It is not embedded in the binary, so without it an installed ash
# can build nothing. Debug info is most of the archive and is stripped.
STATIC_SRC=""
for c in target/release/libash_std.a target/*/release/libash_std.a; do
  if [[ -f "$c" ]]; then STATIC_SRC="$c"; break; fi
done
if [[ -z "$STATIC_SRC" ]]; then
  echo "error: libash_std.a not built; ash --build would fail from this archive" >&2
  exit 1
fi
cp "$STATIC_SRC" "$DIST/libash_std.a"
chmod u+w "$DIST/libash_std.a"
if [[ "$(uname -s)" == "Darwin" ]]; then
  strip -S "$DIST/libash_std.a"
else
  strip --strip-debug "$DIST/libash_std.a"
fi
echo "bundled static runtime: $STATIC_SRC"

if [[ "$(uname -s)" == "Darwin" ]]; then
  # Bundle every non-system dylib the binary references. The runtime dylib is
  # walked too: it is a separate Mach-O with its own dependency list, and
  # rewriting only the executable's would leave it pointing at Homebrew paths
  # that exist on no user's machine.
  for macho in "$DIST/ash" "$DIST/simd.hdll" ${STD_SRC:+"$DIST/$STD_LIB"} ${STD_SRC:+"$DIST/libhl.dylib"}; do
  otool -L "$macho" | awk 'NR>1 {print $1}' | while read -r dep; do
    case "$dep" in
      /usr/lib/*|/System/*|@*) continue ;;
    esac
    name="$(basename "$dep")"
    cp "$dep" "$DIST/$name"
    chmod u+w "$DIST/$name"
    install_name_tool -change "$dep" "@executable_path/$name" "$macho"
    install_name_tool -id "@executable_path/$name" "$DIST/$name"
    # A bundled dylib can itself reference other Homebrew dylibs.
    otool -L "$DIST/$name" | awk 'NR>1 {print $1}' | while read -r sub; do
      case "$sub" in
        /usr/lib/*|/System/*|@*) continue ;;
      esac
      subname="$(basename "$sub")"
      [[ -f "$DIST/$subname" ]] || cp "$sub" "$DIST/$subname"
      install_name_tool -change "$sub" "@executable_path/$subname" "$DIST/$name"
    done
    codesign --force -s - "$DIST/$name"
  done
  done
  # Signing comes last: rewriting load commands invalidates any signature, and
  # an unsigned dylib makes dlopen register a fresh signature in the kernel on
  # first open, which is the stall this whole path exists to avoid.
  if [[ -n "$STD_SRC" ]]; then
    codesign --force -s - "$DIST/$STD_LIB"
    codesign --force -s - "$DIST/libhl.dylib"
  fi
  codesign --force -s - "$DIST/simd.hdll"
  codesign --force -s - "$DIST/ash"
  echo "bundled dylibs:"
  otool -L "$DIST/ash" | sed -n '2,20p'
else
  echo "dynamic dependencies (expected to come from distro packages):"
  ldd "$DIST/ash" | grep -v "linux-vdso\|ld-linux\|libc\.\|libm\.\|libgcc\|libpthread\|libdl" || true
fi

if [[ -n "$WASM_ASSETS" ]]; then
  test -f "$WASM_ASSETS/wasm32-wasip1/ash_runtime.o" \
    || { echo "error: $WASM_ASSETS holds no wasm32-wasip1/ash_runtime.o" >&2; exit 1; }
  cp -R "$WASM_ASSETS/." "$DIST/"
  echo "bundled the wasm runtime from $WASM_ASSETS"
fi

# A missing or empty directory is fine: a runtime that failed to build leaves
# its target out, and the rest of the release goes ahead.
if [[ -n "$MOBILE_ASSETS" && -d "$MOBILE_ASSETS" ]]; then
  for dir in "$MOBILE_ASSETS"/*/; do
    [[ -f "${dir}libash_std.a" ]] || continue
    triple="$(basename "$dir")"
    case "$triple" in
      *apple-ios*) [[ "$(uname -s)" == "Darwin" ]] || continue ;;
      *apple-darwin)
        [[ "$(uname -s)" == "Darwin" ]] || continue
        [[ "$triple" != "$(uname -m | sed 's/^arm64$/aarch64/')-apple-darwin" ]] || continue ;;
    esac
    mkdir -p "$DIST/$triple"
    cp "${dir}libash_std.a" "$DIST/$triple/"
    echo "bundled the $triple runtime"
    # The VM library `ash --dev` links, for the targets that have one.
    if [[ -f "${dir}libash_vm.a" ]]; then
      cp "${dir}libash_vm.a" "$DIST/$triple/"
      echo "bundled the $triple VM library"
    fi
  done
fi

mkdir -p dist
tar czf "dist/ash-${TARGET}.tar.gz" -C "$DIST" .
echo "wrote dist/ash-${TARGET}.tar.gz"
cp "$DIST/simd.hdll" "dist/simd-${TARGET}.hdll"
echo "wrote dist/simd-${TARGET}.hdll"
