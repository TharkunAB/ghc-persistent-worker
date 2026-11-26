#!/usr/bin/env bash
# Build ghc-shim and ghc-worker-daemon from pure Haskell + CApiFFI using only
# GHC boot libraries against any Stage 0 or Stage 1 GHC binary.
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

COMMON_GHC_FLAGS=(
  -XGHC2021
  -XBlockArguments
  -XDerivingStrategies
  -XLambdaCase
  -XNamedFieldPuns
  -XOverloadedRecordDot
  -XRecordWildCards
  -XStrictData
  -Wall
  -Widentities
  -Wincomplete-uni-patterns
  -Wmissing-deriving-strategies
  -Wredundant-constraints
  -Werror
  -hide-all-packages
)

echo "[build.sh] Building ghc-shim with $REAL_GHC ($GHC_NUM_VER)"
"$REAL_GHC" \
  --make \
  -O2 \
  -rtsopts=ignoreAll \
  "${COMMON_GHC_FLAGS[@]}" \
  -package base \
  -package bytestring \
  -package containers \
  -package directory \
  -package filepath \
  -package process \
  -package unix \
  -i"$SRC_DIR/src-ipc" \
  -i"$SRC_DIR/app/shim" \
  -odir "$BUILD_TMP/shim-obj" \
  -hidir "$BUILD_TMP/shim-hi" \
  "$SRC_DIR/app/shim/Main.hs" \
  -o "$BUILD_TMP/ghc-shim"

echo "[build.sh] Building ghc-worker-daemon with $REAL_GHC ($GHC_NUM_VER)"
"$REAL_GHC" \
  --make \
  -O2 \
  -dynamic \
  -threaded \
  -rtsopts \
  "-with-rtsopts=-N -A64m -I2" \
  "${COMMON_GHC_FLAGS[@]}" \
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
  -i"$SRC_DIR/src-ipc" \
  -i"$SRC_DIR/src" \
  -i"$SRC_DIR/app/daemon" \
  -odir "$BUILD_TMP/daemon-obj" \
  -hidir "$BUILD_TMP/daemon-hi" \
  "$SRC_DIR/app/daemon/Main.hs" \
  -o "$BUILD_TMP/ghc-worker-daemon"

# Install binaries via atomic rename in $OUT_DIR so active processes never hit ETXTBSY.
install_atomic() {
  local src="$1"
  local dst="$2"
  local tmp="$dst.tmp.$$"
  cp -f "$src" "$tmp"
  chmod +x "$tmp"
  mv -f "$tmp" "$dst"
}

write_cfg_atomic() {
  local val="$1"
  local dst="$2"
  local tmp="$dst.tmp.$$"
  printf '%s\n' "$val" > "$tmp"
  mv -f "$tmp" "$dst"
}

install_atomic "$BUILD_TMP/ghc-shim" "$OUT_DIR/ghc-shim"
install_atomic "$BUILD_TMP/ghc-shim" "$OUT_DIR/ghc"
install_atomic "$BUILD_TMP/ghc-worker-daemon" "$OUT_DIR/ghc-worker-daemon"

write_cfg_atomic "$REAL_GHC" "$OUT_DIR/ghc.real-ghc"
write_cfg_atomic "$OUT_DIR/ghc-worker-daemon" "$OUT_DIR/ghc.daemon"
write_cfg_atomic "$LIBDIR" "$OUT_DIR/ghc.libdir"

write_cfg_atomic "$REAL_GHC" "$OUT_DIR/ghc-shim.real-ghc"
write_cfg_atomic "$OUT_DIR/ghc-worker-daemon" "$OUT_DIR/ghc-shim.daemon"
write_cfg_atomic "$LIBDIR" "$OUT_DIR/ghc-shim.libdir"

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
