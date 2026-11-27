#!/usr/bin/env bash
# Prepare an isolated CLI worker release or activate a verified release.
set -euo pipefail

if [[ $# != 4 || $2 != --build-root || ( $1 != prepare && $1 != promote ) ]]; then
  echo "Usage: $0 prepare --build-root ROOT REAL_GHC" >&2
  echo "       $0 promote --build-root ROOT RELEASE" >&2
  exit 2
fi

action=$1
build_root=$3
input=$4
script_dir=$(realpath "$(dirname "$0")")

if [[ $action == prepare ]]; then
  real_ghc=$(realpath "$input")
  compiler_digest() {
    python3 - "$real_ghc" <<'PYHASH'
import hashlib
import sys

digest = hashlib.sha256()
with open(sys.argv[1], "rb") as compiler:
    for block in iter(lambda: compiler.read(1024 * 1024), b""):
        digest.update(block)
print(digest.hexdigest())
PYHASH
  }
  compiler_sha256=$(compiler_digest)
  version=$("$real_ghc" --numeric-version)
  mkdir -p "$build_root/releases"
  build_root=$(realpath "$build_root")
  release=$(mktemp -d "$build_root/releases/ghc-$version-$(date -u +%Y%m%dT%H%M%SZ).XXXXXX")
  # Unix-domain socket paths have a small length limit.
  smoke=$(mktemp -d /tmp/gw.XXXXXX)
  trap 'rm -rf -- "$smoke"' EXIT

  "$script_dir/build.sh" "$real_ghc" "$release" >&2
  cat > "$smoke/SmokeDep.hs" <<'HS'
module SmokeDep where
{- An example pragma in documentation: {-# OPTIONS_GHC -optP-DTEST #-}. -}
HS
  printf 'module Smoke where\nimport SmokeDep\n' > "$smoke/Smoke.hs"
  (
    cd "$smoke"
    unset GHC_WORKER_REAL_GHC GHC_WORKER_DAEMON GHC_WORKER_LIBDIR
    unset GHC_WORKER_STRICT GHC_WORKER_DEPS_ONLY GHC_WORKER_CHECK_ONLY GHC_WORKER_TRACE_DEPS GHC_WORKER_CPP_CACHE
    unset GHC_WORKER_CHECK_IFACE_CACHE GHC_WORKER_POSITIVE_CPP_CACHE
    unset GHC_ENVIRONMENT GHC_PACKAGE_PATH GHCRTS
    export GHC_WORKER_SOCKET_DIR="$smoke/socket"
    export GHC_WORKER_IDLE_TIMEOUT=15
    scan_flags=(-M -no-user-package-db -package-env - -dep-suffix '' -dep-makefile deps Smoke.hs)

    "$real_ghc" "${scan_flags[@]}" >&2
    grep -Eq '^Smoke\.o[[:space:]]*: .*SmokeDep\.hi([[:space:]]|$)' deps
    mv deps stock-dependencies

    worker_scan() {
      local trace_file=$1
      if ! "$release/ghc" "${scan_flags[@]}" >&2 2>"$trace_file"; then
        cat "$trace_file" >&2
        return 1
      fi
    }

    if [[ $(uname -s) == Linux && ( $version == 10.1 || $version == 10.1.* ) ]]; then
      export GHC_WORKER_TRACE_DEPS=1 GHC_WORKER_STRICT=1
    fi
    worker_scan first.trace
    cmp stock-dependencies deps
    mv deps initial-dependencies

    python3 "$script_dir/release-timing.py" \
      "$real_ghc" "$release" "$version" "${scan_flags[@]}"

    if [[ ${GHC_WORKER_TRACE_DEPS:-} == 1 ]]; then
      check_trace() {
        local pattern=$1
        local file=$2
        if ! grep -Eq "^ghc-worker-deps: ($pattern)([[:space:]]|$)" "$file"; then
          echo "Expected a dependency scan trace for $pattern in $file" >&2
          cat "$file" >&2
          return 1
        fi
      }

      check_trace full first.trace
      worker_scan warm.trace
      check_trace hit warm.trace
      cmp initial-dependencies deps
      rm deps

      "$real_ghc" "${scan_flags[@]}" +RTS -O64M -RTS >&2
      cmp initial-dependencies deps
      rm deps
      "$release/ghc" "${scan_flags[@]}" +RTS -O64M -RTS 2>first-rts.trace
      check_trace full first-rts.trace
      cmp initial-dependencies deps
      "$release/ghc" "${scan_flags[@]}" +RTS -O64M -RTS 2>warm-rts.trace
      check_trace hit warm-rts.trace
      cmp initial-dependencies deps
      rm deps

      # Hadrian supplies each of these options as one argument.
      global_package_db=$(<"$release/ghc.global-package-db")
      [[ -n $global_package_db ]]
      joined_scan=("-package-env -" "-package-db $global_package_db" -M -no-user-package-db -dep-suffix '' -dep-makefile deps Smoke.hs)
      "$real_ghc" "${joined_scan[@]}" +RTS -O64M -RTS >&2
      mv deps stock-joined-dependencies
      "$release/ghc" "${joined_scan[@]}" +RTS -O64M -RTS 2>joined-full.trace
      check_trace full joined-full.trace
      cmp stock-joined-dependencies deps
      "$release/ghc" "${joined_scan[@]}" +RTS -O64M -RTS 2>joined-hit.trace
      check_trace hit joined-hit.trace
      cmp stock-joined-dependencies deps
      rm deps

      printf 'module Smoke where\n' > Smoke.hs
      "$real_ghc" "${scan_flags[@]}" >&2
      if cmp -s initial-dependencies deps; then
        echo "The import edit did not change stock GHC's dependencies" >&2
        exit 1
      fi
      mv deps stock-edited-dependencies
      worker_scan edit.trace
      check_trace 'partial|full' edit.trace
      cmp stock-edited-dependencies deps
      cp deps "$release/smoke-edited-dependencies"
      cat first.trace warm.trace edit.trace > "$release/smoke-trace"

      # GHC records a LINE target only while the named file exists.
      printf 'module Smoke where\n{-# LINE 42 "generated.inc" #-}\nx = True\n' > Smoke.hs
      scan_flags+=(-include-cpp-deps)
      worker_scan missing.trace
      cp deps missing-dependencies
      touch generated.inc
      "$real_ghc" "${scan_flags[@]}" >&2
      grep -Fq 'generated.inc' deps
      mv deps stock-present-dependencies
      worker_scan present.trace
      check_trace partial present.trace
      cmp stock-present-dependencies deps
      rm generated.inc
      worker_scan removed.trace
      check_trace partial removed.trace
      cmp missing-dependencies deps

      # GHC also accepts a noncanonical UTF-8 encoding of the opening brace.
      # Both a resident worker and a restarted worker must see a new LINE target.
      (
        printf 'module Smoke where\n\301\273-# LINE 8 "late.inc" #-}\nx = ()\n' > Smoke.hs
        mkdir -m 700 "$smoke/cpp-cache"
        export GHC_WORKER_CPP_CACHE="$smoke/cpp-cache"
        export GHC_WORKER_SOCKET_DIR="$smoke/invalid-utf8"
        "$release/ghc" "${scan_flags[@]}"
        "$real_ghc" "${scan_flags[@]}"
        if grep -Fq 'late.inc' deps; then exit 1; fi
        touch late.inc
        "$real_ghc" "${scan_flags[@]}"
        grep -Fq 'late.inc' deps
        mv deps stock-late
        "$release/ghc" "${scan_flags[@]}"
        cmp stock-late deps
        GHC_WORKER_SOCKET_DIR="$smoke/invalid-restart" "$release/ghc" "${scan_flags[@]}"
        cmp stock-late deps
      ) >&2
    fi

    # Check a home instance in a second one-shot request.
    printf 'module Instance where\ndata T = T deriving Show\n' > Instance.hs
    printf 'module Client where\nimport Instance\nvalue :: String\nvalue = show T\n' > Client.hs
    for module in Instance Client; do
      "$real_ghc" -package-env - -O2 -fforce-recomp -c "$module.hs" >&2
      cp "$module.hi" "$module.stock-hi"
      cp "$module.o" "$module.stock-o"
    done
    for module in Instance Client; do
      GHC_WORKER_STRICT=1 "$release/ghc" -package-env - -O2 -fforce-recomp -c "$module.hs" >&2
      cmp "$module.stock-hi" "$module.hi"
      cmp "$module.stock-o" "$module.o"
    done

    if [[ $version == 10.1 || $version == 10.1.* ]]; then
      # Count calls to the real compiler on the fallback path.
      mkdir check-worker
      cp "$release/ghc" "$release/ghc".{daemon,libdir,global-package-db,pkg-subdir} check-worker/
      export check_stock="$real_ghc" check_log="$smoke/stock-calls"
      printf '%s\n' "$smoke/record-stock" > check-worker/ghc.real-ghc
      cat > record-stock <<'SH'
#!/bin/sh
echo stock >> "$check_log"
exec "$check_stock" "$@"
SH
      chmod +x record-stock
      export GHC_WORKER_CHECK_ONLY=1 GHC_WORKER_STRICT=1
      flags=(-c -package-env - -no-user-package-db -fobject-determinism Check.hs)
      printf 'module Check where\nvalue :: Int\nvalue = 1\n' > Check.hs
      "$real_ghc" "${flags[@]}"
      "$real_ghc" "${flags[@]}" > expected.out 2> expected.err
      cp -p Check.o initial.o
      cp -p Check.hi initial.hi
      if grep -Fxq 'iface_cache_hook=yes' "$release/worker-build-metadata"; then
        export GHC_WORKER_CHECK_IFACE_CACHE=1
        check-worker/ghc "${flags[@]}" > check.out 2> check.err
        cmp expected.out check.out
        cmp expected.err check.err
      fi
      check-worker/ghc "${flags[@]}" > check.out 2> check.err
      cmp expected.out check.out
      cmp expected.err check.err
      cmp initial.o Check.o
      cmp initial.hi Check.hi
      [[ ! -e $check_log ]]
      printf 'module Check where\nvalue :: Int\nvalue = 2\n' > Check.hs
      "$real_ghc" "${flags[@]}" > expected.out 2> expected.err
      mv Check.o expected.o
      mv Check.hi expected.hi
      if cmp -s initial.o expected.o; then
        echo "The source edit did not change stock GHC's object" >&2
        exit 1
      fi
      mv initial.o Check.o
      mv initial.hi Check.hi
      check-worker/ghc "${flags[@]}" > check.out 2> check.err
      cmp expected.out check.out
      cmp expected.err check.err
      cmp expected.o Check.o
      cmp expected.hi Check.hi
      [[ $(cat "$check_log") == stock ]]
      touch compile-check-verified
    fi
    capability=("$release/ghc-worker-daemon" +RTS -N1 -RTS)
    capability_version=$("${capability[@]}" --iface-capability-version)
    if grep -Fxq 'iface_capability=yes' "$release/worker-build-metadata"; then
      [[ $capability_version == 2 ]]
      printf 'module CapabilityProvider where\nvalue :: Int\nvalue = 5\n' > CapabilityProvider.hs
      printf 'module CapabilityConsumer where\nimport CapabilityProvider\nanswer :: Int\nanswer = value\n' > CapabilityConsumer.hs
      capability_flags=(-O1 -dynamic-too -no-user-package-db -package-env -)
      "$real_ghc" "${capability_flags[@]}" -c CapabilityProvider.hs >&2
      "$real_ghc" "${capability_flags[@]}" -c CapabilityConsumer.hs >&2
      topdir=$(cat "$release/ghc.libdir")
      "${capability[@]}" fingerprint --evidence "$topdir" CapabilityProvider.hi CapabilityProvider.dyn_hi > capability-provider
      grep -Eq '^normalized-iface-v1 [0-9a-f]{32} [0-9a-f]{32}$' capability-provider
      grep -Eq '^provider[[:space:]]+main[[:space:]]+main[[:space:]]+CapabilityProvider[[:space:]]' capability-provider
      certify=("${capability[@]}" certify --evidence "$topdir" CapabilityConsumer.hs CapabilityConsumer.hi CapabilityConsumer.dyn_hi -- "${capability_flags[@]}" -c CapabilityConsumer.hs)
      "${certify[@]}" > capability-consumer
      grep -Fxq 'iface-evidence-v2' capability-consumer
      grep -Eq '^static[[:space:]]+home[[:space:]]+main[[:space:]]+CapabilityProvider[[:space:]]' capability-consumer
      grep -Eq '^dynamic[[:space:]]+home[[:space:]]+main[[:space:]]+CapabilityProvider[[:space:]]' capability-consumer
      [[ $("${certify[@]}" -this-unit-id mismatched-unit 2>capability-unit.err) == ineligible ]]
      printf '{-# LANGUAGE TemplateHaskellQuotes #-}\nmodule CapabilityConsumer where\n' > CapabilityConsumer.hs
      [[ $("${certify[@]}" 2>capability-opaque.err) == ineligible ]]
    else
      [[ $capability_version == 0 ]]
      [[ $("${capability[@]}" fingerprint --evidence /missing Missing.hi Missing.dyn_hi) == ineligible ]]
    fi

    cp initial-dependencies "$release/smoke-dependencies"
  )
  if [[ $(compiler_digest) != "$compiler_sha256" ]]; then
    echo "Compiler changed while preparing the worker: $real_ghc" >&2
    exit 1
  fi
  {
    printf 'compiler_sha256=%s\n' "$compiler_sha256"
    printf 'compiler=%s\nversion=%s\n' "$real_ghc" "$version"
    printf 'libdir=%s\n' "$(cat "$release/ghc.libdir")"
    cat "$release/worker-build-metadata"
    if [[ -f $smoke/compile-check-verified ]]; then
      printf 'compile_check_only=yes\n'
    fi
    printf 'worker_revision=%s\n' "$(git -C "$script_dir" rev-parse HEAD)"
    if [[ -n $(git -C "$script_dir" status --porcelain --untracked-files=normal) ]]; then
      printf 'worker_source_modified=yes\n'
    else
      printf 'worker_source_modified=no\n'
    fi
  } > "$release/metadata"
  if grep -q '^daemon_api_companion_manifest_sha256=' "$release/metadata"; then
    (
      cd "$release"
      sha256sum -- "$real_ghc" ghc ghc-shim ghc-worker-daemon \
        ghc.real-ghc ghc.daemon ghc.libdir ghc.global-package-db ghc.pkg-subdir \
        stage0-api-inputs.json metadata > stage0-api-release.sha256
    )
  fi
  touch "$release/verified"
  printf '%s\n' "$release"
  exit
fi

build_root=$(realpath "$build_root")
if [[ $input != */* ]]; then
  input="$build_root/releases/$input"
fi
release=$(realpath "$input")
if [[ $(dirname "$release") != "$build_root/releases" || ! -f $release/verified ||
      ! -f $release/metadata || ! -s $release/smoke-dependencies ||
      ! -x $release/ghc || ! -x $release/ghc-worker-daemon ||
      $(cat "$release/ghc.daemon") != "$release/ghc-worker-daemon" ||
      ! -x $(cat "$release/ghc.real-ghc") || ! -d $(cat "$release/ghc.libdir") ]]; then
  echo "Not a verified release under $build_root/releases: $input" >&2
  exit 1
fi

if [[ -f $release/stage0-api-inputs.json ]] ||
    grep -q '^daemon_api_companion_manifest_sha256=' "$release/metadata"; then
  (cd "$release" && sha256sum --check --strict --quiet stage0-api-release.sha256)
fi

# os.replace replaces the symlink itself on Linux and macOS. A unique temporary
# directory keeps concurrent promotions from renaming each other's links.
python3 - "$build_root" "$release" <<'PY'
import os
import sys
import tempfile
from pathlib import Path

root, release = map(Path, sys.argv[1:])
report_path = release / "PERFORMANCE.md"
try:
    report = report_path.read_text(encoding="utf-8")
except (OSError, UnicodeError) as exc:
    sys.exit(f"Cannot read performance report {report_path}: {exc}")
if not report.strip():
    sys.exit(f"Empty performance report: {report_path}")

with tempfile.TemporaryDirectory(prefix=".promote-", dir=root) as temporary:
    link = Path(temporary) / "current"
    link.symlink_to(release.relative_to(root), target_is_directory=True)
    os.replace(link, root / "current")

sys.stderr.write(report if report.endswith("\n") else report + "\n")
PY
printf '%s\n' "$build_root/current/ghc"
