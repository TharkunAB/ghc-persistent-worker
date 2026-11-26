#!/usr/bin/env bash
# Build ghc-shim (pure C) and ghc-worker-daemon (boot-packages-only Haskell)
# against any target GHC installation without requiring Hackage packages.
#
# Usage:
#   ./cli-worker/build.sh <real-ghc-path> <output-dir>
set -euo pipefail

if [ "$#" -ne 2 ]; then
  echo "Usage: $0 <real-ghc-path> <output-dir>" >&2
  exit 2
fi

REAL_GHC=$(realpath "$1")
OUT_DIR=$(mkdir -p "$2" && realpath "$2")
SRC_DIR=$(realpath "$(dirname "$0")")
BUILD_TMP=$(mktemp -d "${TMPDIR:-/tmp}/ghc-cli-worker-build.XXXXXX")
trap 'rm -rf "$BUILD_TMP"' EXIT

LIBDIR=$("$REAL_GHC" --print-libdir)
GHC_NUM_VER=$("$REAL_GHC" --numeric-version)

echo "[build.sh] Building pure-C ghc-shim -> $OUT_DIR/ghc-shim"
cc -O2 -Wall -Wextra -Werror "$SRC_DIR/cbits/ghc_shim.c" -o "$OUT_DIR/ghc-shim"
cc -O2 -Wall -Wextra -Werror -fPIC -c "$SRC_DIR/cbits/unix_socket.c" -o "$BUILD_TMP/unix_socket.o"

echo "[build.sh] Building ghc-worker-daemon with $REAL_GHC ($GHC_NUM_VER)"
"$REAL_GHC" \
  --make \
  -O2 \
  -dynamic \
  -threaded \
  -rtsopts \
  "-with-rtsopts=-N -A64m -I2" \
  -XGHC2021 \
  -XBlockArguments \
  -XDerivingStrategies \
  -XLambdaCase \
  -XNamedFieldPuns \
  -XOverloadedRecordDot \
  -XRecordWildCards \
  -XStrictData \
  -Wall \
  -Widentities \
  -Wincomplete-uni-patterns \
  -Wmissing-deriving-strategies \
  -Wredundant-constraints \
  -hide-all-packages \
  -package base \
  -package bytestring \
  -package containers \
  -package directory \
  -package exceptions \
  -package filepath \
  -package ghc \
  -package ghc-boot \
  -package process \
  -package stm \
  -package time \
  -package transformers \
  -package unix \
  -i"$SRC_DIR/src" \
  -i"$SRC_DIR/app/daemon" \
  -odir "$BUILD_TMP/obj" \
  -hidir "$BUILD_TMP/hi" \
  "$BUILD_TMP/unix_socket.o" \
  "$SRC_DIR/app/daemon/Main.hs" \
  -o "$OUT_DIR/ghc-worker-daemon"

# Create drop-in `ghc` binary + companion config files so TEST_HC=$OUT_DIR/ghc
# and Hadrian system-ghc=$OUT_DIR/ghc work even when callers scrub env vars.
cp -f "$OUT_DIR/ghc-shim" "$OUT_DIR/ghc"
printf '%s\n' "$REAL_GHC" > "$OUT_DIR/ghc.real-ghc"
printf '%s\n' "$OUT_DIR/ghc-worker-daemon" > "$OUT_DIR/ghc.daemon"
printf '%s\n' "$LIBDIR" > "$OUT_DIR/ghc.libdir"

printf '%s\n' "$REAL_GHC" > "$OUT_DIR/ghc-shim.real-ghc"
printf '%s\n' "$OUT_DIR/ghc-worker-daemon" > "$OUT_DIR/ghc-shim.daemon"
printf '%s\n' "$LIBDIR" > "$OUT_DIR/ghc-shim.libdir"

# Symlink companion toolchain binaries (ghc-pkg, hsc2hs, hpc, hp2ps, haddock, runghc)
# so TEST_HC=$OUT_DIR/ghc, Hadrian, and `cabal --with-compiler=$OUT_DIR/ghc`
# discover matching tools in the same directory without extra flags.
ORIG_BIN_DIR=$(dirname "$1")
for tool in ghc-pkg hsc2hs hpc hp2ps haddock runghc runhaskell unlit; do
  if [ -x "$ORIG_BIN_DIR/$tool" ] && [ ! -e "$OUT_DIR/$tool" ]; then
    ln -s "$(realpath "$ORIG_BIN_DIR/$tool")" "$OUT_DIR/$tool"
  fi
done

echo "[build.sh] Ready: $OUT_DIR/ghc (real_ghc=$REAL_GHC, libdir=$LIBDIR)"
