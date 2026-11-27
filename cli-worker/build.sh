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
TOPDIR=$LIBDIR
# Hadrian can put the target libraries in the next stage. The executable
# still reads its settings from the lib directory in its own stage.
if [[ $REAL_GHC == */stage[0-3]/bin/ghc && -f ${REAL_GHC%/bin/ghc}/lib/settings ]]; then
  TOPDIR=${REAL_GHC%/bin/ghc}/lib
fi
GLOBAL_PACKAGE_DB=$("$REAL_GHC" --print-global-package-db 2>/dev/null) || GLOBAL_PACKAGE_DB=
if [[ $GLOBAL_PACKAGE_DB != /* || $GLOBAL_PACKAGE_DB == *$'\n'* ]]; then
  GLOBAL_PACKAGE_DB=
fi
GHC_NUM_VER=$("$REAL_GHC" --numeric-version)
"$REAL_GHC" --info > "$BUILD_TMP/target-info"
TARGET_ARCH=$(sed -n 's/.*("target arch string","\([[:alnum:]_]*\)").*/\1/p' "$BUILD_TMP/target-info")
TARGET_OS=$(sed -n 's/.*("target os string","\([[:alnum:]_]*\)").*/\1/p' "$BUILD_TMP/target-info")
PKG_SUBDIR=
if [[ $TARGET_ARCH =~ ^[[:alnum:]_]+$ && $TARGET_OS =~ ^[[:alnum:]_]+$ && $GHC_NUM_VER =~ ^[0-9.]+$ ]]; then
  PKG_SUBDIR="$TARGET_ARCH-$TARGET_OS-$GHC_NUM_VER"
fi


DAEMON_GHC=$REAL_GHC
DAEMON_MODE=dynamic
DAEMON_FLAGS=(-dynamic -package ghc)
SHIM_FLAGS=()

# The Stage0 executable uses the bootstrap RTS. Its libdir provides the
# package database with the API archive compiled by the bootstrap compiler.
if [[ -n ${GHC_WORKER_STAGE0_BOOTSTRAP:-} ]]; then
  if [[ $(uname -s) != Linux || ( $GHC_NUM_VER != 10.1 && $GHC_NUM_VER != 10.1.* ) ]]; then
    echo "The static daemon build requires a Linux GHC 10.1 Stage0 target" >&2
    exit 1
  fi
  DAEMON_GHC=$(realpath "$GHC_WORKER_STAGE0_BOOTSTRAP")
  DAEMON_MODE=stage0-static
  SHIM_FLAGS=(-DGHC_WORKER_STAGE0_STATIC)
  PACKAGE_DB=$(realpath "$TOPDIR/package.conf.d")
  BOOT_PKG="$(dirname "$DAEMON_GHC")/ghc-pkg"
  "$REAL_GHC" +RTS --info -RTS > "$BUILD_TMP/target-rts-info"
  if ! python3 - "$BUILD_TMP/target-rts-info" "$("$DAEMON_GHC" --numeric-version)" <<'PYRTS'
import ast
from pathlib import Path
import sys

target = dict(ast.literal_eval(Path(sys.argv[1]).read_text().strip()))
sys.exit(target.get("GHC version") != sys.argv[2] or target.get("RTS way") != "rts_thr")
PYRTS
  then
    echo "The Stage0 target must use the specified bootstrap version's static threaded RTS" >&2
    exit 1
  fi
  package_field() {
    "$BOOT_PKG" --no-user-package-db --global-package-db="$PACKAGE_DB"       field --unit-id ghc-10.1-inplace "$1" --simple-output
  }
  if [[ $(package_field version) != 10.1 || $(package_field hs-libraries) != HSghc-10.1-inplace ]]; then
    echo "Expected the ghc-10.1-inplace library in $PACKAGE_DB" >&2
    exit 1
  fi
  DAEMON_ARCHIVE=$(realpath "$(package_field library-dirs)/libHSghc-10.1-inplace.a")
  archive_digest() {
    local line
    line=$(sha256sum -- "$DAEMON_ARCHIVE") || return
    printf '%s\n' "${line%% *}"
  }
  DAEMON_ARCHIVE_SHA256=$(archive_digest)
  DAEMON_FLAGS=(
    -static -optl-fuse-ld=gold -package-env - -clear-package-db
    -package-db "$PACKAGE_DB" -package-id ghc-10.1-inplace
  )
fi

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
  "${SHIM_FLAGS[@]}" \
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

echo "[build.sh] Building ghc-worker-daemon with $DAEMON_GHC (target: $REAL_GHC)"
# The fork and stock GHC have the same version. Probe the API used by the daemon.
iface_cache_hook=no
iface_capability=no
if [[ $GHC_NUM_VER == 10.1 || $GHC_NUM_VER == 10.1.* ]]; then
  cat > "$BUILD_TMP/CheckIfaceHook.hs" <<'HS'
{-# LANGUAGE NoImplicitPrelude #-}
module CheckIfaceHook (readIfaceHook) where
import GHC.Driver.Hooks (readIfaceHook)
HS
  if "$DAEMON_GHC" "${DAEMON_FLAGS[@]}" -fno-code -v0 "$BUILD_TMP/CheckIfaceHook.hs" \
      > "$BUILD_TMP/check-iface-hook.log" 2>&1; then
    DAEMON_FLAGS+=(-DGHC_WORKER_IFACE_CACHE)
    iface_cache_hook=yes
  fi
  cat > "$BUILD_TMP/CheckIfaceCapability.hs" <<'HS'
{-# LANGUAGE NoImplicitPrelude #-}
module CheckIfaceCapability (normalized, consistency) where
import GHC.Iface.Binary (fingerprintNormalizedIface)
import GHC.Unit.Module.ModIface (ModIface, computeIfaceHash)
import GHC.Utils.Fingerprint (Fingerprint)
import Prelude (IO, Maybe)

normalized :: ModIface -> IO (Maybe Fingerprint)
normalized = fingerprintNormalizedIface

consistency :: Fingerprint -> ModIface -> Fingerprint
consistency = computeIfaceHash
HS
  if "$DAEMON_GHC" "${DAEMON_FLAGS[@]}" -fno-code -v0 "$BUILD_TMP/CheckIfaceCapability.hs" \
      > "$BUILD_TMP/check-iface-capability.log" 2>&1; then
    DAEMON_FLAGS+=(-DGHC_WORKER_IFACE_CAPABILITY)
    iface_capability=yes
  fi
  cat > "$BUILD_TMP/CheckMkDependOutput.hs" <<'HS'
{-# LANGUAGE NoImplicitPrelude #-}
module CheckMkDependOutput (MkDependOutput (MkDepend_None)) where
import GHC.Driver.DynFlags (MkDependOutput (MkDepend_None))
HS
  if "$DAEMON_GHC" "${DAEMON_FLAGS[@]}" -fno-code -v0 "$BUILD_TMP/CheckMkDependOutput.hs" \
      > "$BUILD_TMP/check-mkdepend-output.log" 2>&1; then
    DAEMON_FLAGS+=(-DGHC_WORKER_MKDEPEND_OUTPUT)
  fi
fi
"$DAEMON_GHC" \
  --make \
  -O2 \
  "${DAEMON_FLAGS[@]}" \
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

if [[ $DAEMON_MODE == stage0-static ]]; then
  if [[ $("$BUILD_TMP/ghc-worker-daemon" --ghc-api-version) != "$GHC_NUM_VER" ]]; then
    echo "The daemon's linked GHC API version differs from target $GHC_NUM_VER" >&2
    exit 1
  fi
  "$BUILD_TMP/ghc-worker-daemon" +RTS --info -RTS > "$BUILD_TMP/daemon-rts-info"
  python3 - "$BUILD_TMP/target-rts-info" "$BUILD_TMP/daemon-rts-info" <<'PYRTS'
import ast
from pathlib import Path
import sys

target, daemon = [dict(ast.literal_eval(Path(path).read_text().strip())) for path in sys.argv[1:]]
fields = ("GHC version", "RTS way", "Host platform", "Word size",
          "Compiler unregisterised", "Tables next to code")
for key in fields:
    if key not in target or key not in daemon or target[key] != daemon[key]:
        sys.exit(f"Stage0 daemon RTS ABI mismatch for {key}: target={target.get(key)}, daemon={daemon.get(key)}")
PYRTS
  if [[ $(archive_digest) != "$DAEMON_ARCHIVE_SHA256" ]]; then
    echo "The Stage0 API archive changed during the build: $DAEMON_ARCHIVE" >&2
    exit 1
  fi
fi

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
write_cfg_atomic "$TOPDIR" "$OUT_DIR/ghc.libdir"
write_cfg_atomic "$PKG_SUBDIR" "$OUT_DIR/ghc.pkg-subdir"
write_cfg_atomic "$GLOBAL_PACKAGE_DB" "$OUT_DIR/ghc.global-package-db"

write_cfg_atomic "$REAL_GHC" "$OUT_DIR/ghc-shim.real-ghc"
write_cfg_atomic "$OUT_DIR/ghc-worker-daemon" "$OUT_DIR/ghc-shim.daemon"
write_cfg_atomic "$TOPDIR" "$OUT_DIR/ghc-shim.libdir"
write_cfg_atomic "$PKG_SUBDIR" "$OUT_DIR/ghc-shim.pkg-subdir"
write_cfg_atomic "$GLOBAL_PACKAGE_DB" "$OUT_DIR/ghc-shim.global-package-db"

{
  printf 'daemon_build_mode=%s\n' "$DAEMON_MODE"
  printf 'compiler_libdir=%s\n' "$LIBDIR"
  printf 'iface_cache_hook=%s\n' "$iface_cache_hook"
  printf 'iface_capability=%s\n' "$iface_capability"
  printf 'daemon_build_compiler=%s\n' "$DAEMON_GHC"
  printf 'daemon_build_compiler_version=%s\n' "$("$DAEMON_GHC" --numeric-version)"
  if [[ $DAEMON_MODE == stage0-static ]]; then
    printf 'daemon_ghc_package_db=%s\n' "$PACKAGE_DB"
    printf 'daemon_ghc_archive=%s\n' "$DAEMON_ARCHIVE"
    printf 'daemon_ghc_archive_sha256=%s\n' "$DAEMON_ARCHIVE_SHA256"
  fi
} > "$OUT_DIR/worker-build-metadata"

# Symlink companion toolchain binaries (ghc-pkg, hsc2hs, hpc, hp2ps, haddock, runghc)
# so TEST_HC=$OUT_DIR/ghc, Hadrian, and `cabal --with-compiler=$OUT_DIR/ghc`
# discover matching tools in the same directory without extra flags.
ORIG_BIN_DIR=$(dirname "$1")
for tool in ghc-pkg hsc2hs hpc hp2ps haddock runghc runhaskell unlit; do
  if [ -x "$ORIG_BIN_DIR/$tool" ] && [ ! -e "$OUT_DIR/$tool" ]; then
    ln -s "$(realpath "$ORIG_BIN_DIR/$tool")" "$OUT_DIR/$tool"
  fi
done

echo "[build.sh] Ready: $OUT_DIR/ghc (real_ghc=$REAL_GHC, topdir=$TOPDIR)"
