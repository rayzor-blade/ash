#!/usr/bin/env bash
# Build the Haxe compiler, with the ash_tast exporter linked into it, from source and pack it into
# <out-dir>/ash-haxe-<target>.tar.gz, the bundle `ash run build.hxml` fetches.
#
# Usage: scripts/build_haxe_bundle.sh <target-name> [out-dir]
#   e.g. scripts/build_haxe_bundle.sh linux-x86_64 dist
#
# Needs an OCaml environment (`eval $(opam env)`), a C toolchain, cmake, neko and zlib. With
# ASH_HAXE_CI=1, as the release workflow runs it, the script also installs Haxe's OCaml
# dependencies and builds pcre2 and mbedtls 2 from pinned sources into a private prefix as static
# libraries. Without it the libraries come from the system, and Haxe needs mbedtls 2, which
# Homebrew no longer ships.
#
# HAXE_SRC names a Haxe tree to build in. Without it the pinned release is cloned into
# $TMPDIR. The compiler is pinned because the exporter reads its internals: a new Haxe means a
# new patch and a new bundle.
set -euo pipefail

HAXE_TAG=4.3.6
HAXE_SHA=760c0dd9972abadceba4e72edb1db13b2a4fb315

# Library versions the compiler builds with. Its opam file leaves most of them open, and a
# newer extlib changes the labels the compiler calls it with.
OPAM_PINS=(extlib.1.7.9 camlp5.8.03.00 sedlex.3.7 ptmap.2.0.5 sha.1.15.4 xml-light.2.5)

MBEDTLS_URL=https://github.com/Mbed-TLS/mbedtls/releases/download/mbedtls-2.28.10/mbedtls-2.28.10.tar.bz2
MBEDTLS_SHA256=19e5b81fdac0fe22009b9e2bdcd52d7dcafbf62bc67fc59cf0a76b5b5540d149
PCRE2_URL=https://github.com/PCRE2Project/pcre2/releases/download/pcre2-10.44/pcre2-10.44.tar.gz
PCRE2_SHA256=86b9cb0aa3bcb7994faa88018292bc704cdbb708e785f7c74352ff6ea7d3175b

TARGET="${1:?usage: build_haxe_bundle.sh <target-name> [out-dir]}"
OUT="${2:-dist}"
HERE="$(cd "$(dirname "$0")/.." && pwd)"
JOBS="$( (nproc 2>/dev/null || sysctl -n hw.ncpu) )"

sha256_of() {
  if command -v sha256sum >/dev/null; then sha256sum "$1" | cut -d' ' -f1; else shasum -a 256 "$1" | cut -d' ' -f1; fi
}

# Downloads $2 to $1 and checks it against the digest $3.
fetch() {
  curl --fail --silent --show-error --location --output "$1" "$2"
  local got
  got="$(sha256_of "$1")"
  if [[ "$got" != "$3" ]]; then
    echo "error: $2 has digest $got, expected $3" >&2
    exit 1
  fi
}

# Static libraries of pcre2 and mbedtls 2 in $1, which the compiler's link line then finds first.
# CMAKE_POLICY_VERSION_MINIMUM: mbedtls 2 asks for CMake 2.8, which CMake 4 no longer accepts.
build_c_libraries() {
  local prefix="$1" work
  work="$(mktemp -d)"
  if [[ ! -f "$prefix/lib/libmbedtls.a" ]]; then
    fetch "$work/mbedtls.tar.bz2" "$MBEDTLS_URL" "$MBEDTLS_SHA256"
    tar -xjf "$work/mbedtls.tar.bz2" -C "$work"
    cmake -S "$work/mbedtls-2.28.10" -B "$work/mbedtls-build" -DCMAKE_INSTALL_PREFIX="$prefix" \
      -DCMAKE_BUILD_TYPE=Release -DENABLE_TESTING=OFF -DENABLE_PROGRAMS=OFF -DGEN_FILES=OFF \
      -DUSE_SHARED_MBEDTLS_LIBRARY=OFF -DUSE_STATIC_MBEDTLS_LIBRARY=ON \
      -DCMAKE_POSITION_INDEPENDENT_CODE=ON -DCMAKE_POLICY_VERSION_MINIMUM=3.5 >/dev/null
    cmake --build "$work/mbedtls-build" -j"$JOBS" >/dev/null
    cmake --install "$work/mbedtls-build" >/dev/null
  fi
  if [[ ! -f "$prefix/lib/libpcre2-8.a" ]]; then
    fetch "$work/pcre2.tar.gz" "$PCRE2_URL" "$PCRE2_SHA256"
    tar -xzf "$work/pcre2.tar.gz" -C "$work"
    cmake -S "$work/pcre2-10.44" -B "$work/pcre2-build" -DCMAKE_INSTALL_PREFIX="$prefix" \
      -DCMAKE_BUILD_TYPE=Release -DBUILD_SHARED_LIBS=OFF -DPCRE2_BUILD_PCRE2GREP=OFF \
      -DPCRE2_BUILD_TESTS=OFF -DCMAKE_POSITION_INDEPENDENT_CODE=ON \
      -DCMAKE_POLICY_VERSION_MINIMUM=3.5 >/dev/null
    cmake --build "$work/pcre2-build" -j"$JOBS" >/dev/null
    cmake --install "$work/pcre2-build" >/dev/null
  fi
  rm -rf "$work"
}

if [[ -z "${HAXE_SRC:-}" ]]; then
  HAXE_SRC="${TMPDIR:-/tmp}/ash-haxe-src"
  if [[ ! -d "$HAXE_SRC/.git" ]]; then
    rm -rf "$HAXE_SRC"
    git clone --quiet --depth 1 --branch "$HAXE_TAG" https://github.com/HaxeFoundation/haxe.git "$HAXE_SRC"
  fi
fi
HAVE="$(git -C "$HAXE_SRC" rev-parse HEAD)"
if [[ "$HAVE" != "$HAXE_SHA" ]]; then
  echo "error: $HAXE_SRC is at $HAVE; the exporter is for Haxe $HAXE_TAG ($HAXE_SHA)" >&2
  exit 1
fi

if [[ -n "${ASH_HAXE_CI:-}" ]]; then
  # --no-depexts: the system packages (neko, zlib) are installed before this runs
  opam install --yes --no-depexts "${OPAM_PINS[@]}"
  ( cd "$HAXE_SRC" && opam install . --yes --deps-only --no-depexts )
  eval "$(opam env)"
  PREFIX="${ASH_HAXE_LIBS:-${TMPDIR:-/tmp}/ash-haxe-libs}"
  build_c_libraries "$PREFIX"
  export CPATH="$PREFIX/include${CPATH:+:$CPATH}"
  export LIBRARY_PATH="$PREFIX/lib${LIBRARY_PATH:+:$LIBRARY_PATH}"
elif [[ "$(uname -s)" == "Darwin" ]]; then
  # The link line names the libraries without a path. Haxe 4.3.6 needs mbedtls 2, which
  # Homebrew keeps out of the default paths, so it comes first: Homebrew's mbedtls 3 headers
  # are in the default include directory and do not compile against the compiler's stubs.
  BREW="$(brew --prefix)"
  export LIBRARY_PATH="$BREW/opt/mbedtls@2/lib:$BREW/lib${LIBRARY_PATH:+:$LIBRARY_PATH}"
  export CPATH="$BREW/opt/mbedtls@2/include:$BREW/include${CPATH:+:$CPATH}"
fi

# The exporter is part of the compiler: its two sources go into the tree, and the patch adds the
# --ash-tast flags that call it. A tree that already has the patch is left as it is.
OCAML_DIR="$HERE/crates/ash_tast/ocaml"
rm -rf "$HAXE_SRC/src/ash_tast"
mkdir -p "$HAXE_SRC/src/ash_tast"
cp "$OCAML_DIR/ash_tast/ml/tast_export.ml" "$OCAML_DIR/ash_tast/ml/tast_format.ml" "$HAXE_SRC/src/ash_tast/"
if ! ( cd "$HAXE_SRC" && patch -p1 -R --dry-run -s -f < "$OCAML_DIR/haxe-ash-tast.patch" >/dev/null 2>&1 ); then
  ( cd "$HAXE_SRC" && patch -p1 -s < "$OCAML_DIR/haxe-ash-tast.patch" )
fi

FLAGS=()
# on Linux, pcre2 and mbedtls go into the binary, so the bundle needs only glibc
if [[ "$(uname -s)" == "Linux" ]]; then FLAGS+=(STATICLINK=1); fi
# ${FLAGS[@]+...}: an empty array is an unbound variable to the bash 3.2 macOS ships
( cd "$HAXE_SRC" && make -s -j"$JOBS" ${FLAGS[@]+"${FLAGS[@]}"} haxe )

"$HERE/scripts/package_haxe_bundle.sh" "$TARGET" "$HAXE_SRC" "$OUT"
