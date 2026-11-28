# ghc-cli-worker

`ghc-cli-worker` provides a drop-in `ghc` command-line shim (`ghc-shim`) and a persistent
Unix-socket compiler daemon (`ghc-worker-daemon`), implemented in Haskell with `CApiFFI` and
`unix` (zero C source files).

The package depends only on GHC boot libraries (`base`, `bytestring`, `containers`, `directory`,
`exceptions`, `filepath`, `ghc`, `ghc-boot`, `process`, `stm`, `time`, `transformers`, `unix`).
You can build it directly against an unreleased Stage 1 GHC tree without Hackage packages.

## Components

- `ghc-shim`: Single-threaded Haskell executable (`CliWorker.Shim`), linked without `package ghc`
  and compiled with `-O2 -rtsopts=ignoreAll` so `+RTS ... -RTS` and `GHCRTS` pass through
  untouched. It expands `@response` files and intercepts supported `-M` dependency scans,
  single-file Haskell `-c` compilations, and opt-in `--make` requests. Interactive mode,
  mixed-language inputs, and standalone linking run the configured GHC directly.
- `ghc-worker-daemon`: Persistent GHC API server (`CliWorker.*`). It reuses the
  name and package database caches across requests. Each `-c` request runs
  GHC's one-shot pipeline with fresh interface state, finder cache, temporary
  file state, and diagnostic logger.
- `CliWorker.Socket`: Portable Linux and macOS `AF_UNIX` stream socket framing, `flock`
  coordination, and concurrent pipe output capture via `CApiFFI` and `System.Posix`.

## Incremental dependency scans

On the supported GHC 10.1 API, repeat the same `ghc -M` command from the same
working directory. The daemon keeps module graphs and Makefile rows for its two most recent
scans. It can also keep one older graph that has more modules than both recent graphs
combined. This lets small package scans run between edits to the compiler package.
Before reusing rows, the worker checks source files, CPP includes, source line
markers, include search paths and package configuration. The first scan after a daemon
restart populates the cache again. Other GHC versions use their ordinary
dependency scanner.

Hadrian supplies `+RTS -O64M -RTS` on its GHC command line. A dependency scan
with this block uses a separate daemon started with the same old-generation
heap setting. A scan with other RTS options or a nonempty `GHCRTS` uses
the underlying GHC.

Set `GHC_WORKER_TRACE_DEPS=1` to inspect reuse. A `partial 1/4` result means
that the worker regenerated one of four modules. Source warnings can require
a module to be checked on every scan. Active package environment files, custom
preprocessors and unsupported compiler settings run through the underlying GHC.

For an experimental disk cache, create a private directory and set
`GHC_WORKER_CPP_CACHE` to its absolute path. Use the directory with an
immutable worker release and its matching GHC libraries. The worker can
skip a full parse for an unchanged module previously parsed without
diagnostics or CPP prerequisites. It still discovers the graph and
resolves imports through GHC on a fresh scan. A trace such as
`full 10 cpp-cache 4/6` reports four hits among six eligible modules.
The disk cache requires Linux and a verified fingerprint of the worker and
its mapped libraries. The worker skips the disk cache if a mapping cannot
be verified. It ignores a damaged cache file and leaves it in place.

A worker built with `positive_cpp_cache=yes` can also reuse validated
non-empty CPP dependency lists across scans. Set
`GHC_WORKER_POSITIVE_CPP_CACHE` to the absolute path of an existing,
user-owned directory with mode `0700`. Use a trusted path. The worker
runs normal preprocessing and verifies the current buffer and selected
header paths before reuse. The worker uses stock parsing for ineligible
inputs and leaves invalid cache files intact. This option is off by
default and independent of the empty CPP cache. The positive cache uses
`positive-cpp-v4.cache`. When the store reaches 1 MiB, a write gives the
current scan's records priority. An older store uses a separate file.

Single-module compilation uses a new daemon when the ordered database stack
or a package registration changes. The wrapper checks the default user
database even when its directory does not exist yet. A `GHC_PACKAGE_PATH`
override or an active package environment sends the command to stock GHC.

## Incremental recompilation checks

On GHC 10.1, set `GHC_WORKER_CHECK_ONLY=1` to let the daemon check whether
an ordinary `.hs` file needs recompilation. The daemon uses GHC's own
one-shot recompilation check and completes an up-to-date request. When an
object needs recompilation, the shim runs the original command with the
configured GHC. This also applies to commands that require CPP, Template
Haskell, a plugin, or a custom preprocessor. The configured GHC produces
each new object. Use ordinary GHC for final builds.

For Hadrian development builds, set `HADRIAN_COMPILE_CHECK_WORKER` to the
absolute path of a prepared worker shim that matches the stage compiler.
The dependency scan option `HADRIAN_DEPENDENCY_WORKER` is independent.
Release preparation checks an up-to-date module and a source edit before
it writes `compile_check_only=yes` to the release metadata.

If the stage compiler provides `GHC.Driver.Hooks.readIfaceHook`, set
`GHC_WORKER_CHECK_IFACE_CACHE=1` to retain decoded interfaces between
check-only requests. GHC reads the file and checks its header each time.
The daemon reuses an interface only when the complete file bytes, profile,
requested module and path match a previous decode in the same name cache.
Each daemon retains at most 512 interfaces and 32 MiB of input bytes.
Decoded objects also use heap space.

`build.sh` detects the hook in the target GHC API package and records
`iface_cache_hook=yes` or `no` in the build metadata. When building
with Cabal against a compiler that has the hook, pass `-fiface-cache-hook`.
For a GHC 10.1 snapshot that exports `MkDependOutput` from
`GHC.Driver.DynFlags`, also select `-fmkdepend-output` when using Cabal.
The direct build script detects both APIs independently. Dependency scans
that request JSON or a stream run the ordinary compiler.

## Resident code generation

Set `GHC_WORKER_RESIDENT_COMPILE=1` on GHC 10.1 to let the daemon also
produce object and interface files for eligible one-shot compiles. The
request must compile one ordinary `.hs` file with
`-fobject-determinism`. The daemon accepts stock CPP. Requests with
Template Haskell, quasiquotes, annotations, plugins, or a custom
Haskell preprocessor use the configured GHC for recompilation. An
IPC error during a request fails the compile because it might
already have written outputs.

Set `GHC_WORKER_CHECK_IFACE_CACHE=1` to retain decoded interfaces
when the compiler provides the interface hook. The same bounds and
byte validation apply as for recompilation checks. Check-only mode
takes precedence when both modes are enabled. Use ordinary GHC for
final builds.

## Multimodule tests

Set `GHC_WORKER_MAKE=1` to run supported explicit `--make` requests in
the GHC 10.1 daemon. The mode supports quiet single-unit `-v0` builds
with Haskell module names or source paths, including compile-and-link
tests. Each request makes its own module graph and recompilation
decisions. Requests that need CPP, a custom preprocessor, plugins,
Template Haskell, annotations, or multiple home units use the
configured GHC.

For parallel tests, set `GHC_WORKER_MAKE` to the number of worker
processes to use per compiler and package database configuration.
Values from 1 through 16 enable the mode. Test directories select a
worker by path. Tests assigned to the same worker run in sequence.
An IPC error during compilation fails the request. Use ordinary GHC
for final builds.

## Build

Build both executables and a ready-to-use toolchain wrapper directory against any GHC binary:

```sh
./cli-worker/build.sh /path/to/ghc /path/to/out-bindir
```

`build.sh` writes `/path/to/out-bindir/ghc` alongside `.real-ghc`, `.daemon`, and `.libdir`
companion files, and symlinks sibling tools (`ghc-pkg`, `hsc2hs`, `hpc`, `hp2ps`, `haddock`,
`runghc`, `unlit`).

To build a Stage0 worker against the same static GHC API as a retained GHC
10.1 compiler on Linux, set `GHC_WORKER_STAGE0_BOOTSTRAP` to the compiler that
built the Stage0 package database. The build requires GNU gold and checks
the API version and RTS ABI.

```bash
GHC_WORKER_STAGE0_BOOTSTRAP=/path/to/ghc-9.14.1 \
  ./cli-worker/release.sh prepare --build-root /path/to/private-releases \
  /path/to/hadrian/_build/stage0/bin/ghc
```

The release metadata records the daemon build compiler, archive path, and
archive SHA-256 digest. The wrapper targets the supplied Stage0 compiler.
For a Hadrian stage executable, the worker uses the directory that contains
that stage's settings. The `compiler_libdir` field records the target library
directory reported by GHC. These directories can belong to different stages.
Leave the variable unset to use the standard dynamic build.

### Stage0 CPP API companion

Use the companion only with a retained Linux GHC 10.1 toolchain and the
bootstrap compiler that built its Stage0 archive. Use a matching GHC
source checkout with the CPP cache hooks. The builder needs Python 3.11
and GNU ar. Give it an output directory that does not exist yet.

```sh
./cli-worker/stage0-api.py build "$companion" "$stage0" "$bootstrap" "$ghc_source"
GHC_WORKER_STAGE0_BOOTSTRAP="$bootstrap" \
GHC_WORKER_STAGE0_API_COMPANION="$companion" \
  ./cli-worker/release.sh prepare --build-root "$build_root" "$stage0"
```

The companion recompiles three API modules and puts them in a private
copy of the Stage0 archive. Its manifest records the input compiler,
bootstrap and original archive digests, plus source and output hashes.
Preparation checks the manifest before and after linking. It records the
manifest with the release and continues to use the retained GHC executable
for ordinary compilation. The worker uses the companion at link time only.
Promotion checks the recorded executable and configuration hashes.
To use the CPP cache, set `GHC_WORKER_POSITIVE_CPP_CACHE` as described above.

## Local releases

Use a common build root when building from several worktrees. Prepare a release
with the real GHC executable, then promote it after any additional checks.

```sh
build_root=/path/to/ghc-persistent-worker/_build
release=$(./cli-worker/release.sh prepare --build-root "$build_root" /path/to/ghc)
./cli-worker/release.sh promote --build-root "$build_root" "$release"
```

Preparation builds in `$build_root/releases/`, records the compiler version,
path and libdir, and compares the shim's `ghc -M` output byte for byte with
stock GHC on two modules. The check uses a private worker socket. On Linux with
GHC 10.1, preparation also checks for a full scan, a warm cache hit, and
matching dependency output after an import edit. Other toolchains can pass
through to stock GHC. An unsuccessful preparation leaves the current release
in service.

Preparation requires Python 3. It writes `PERFORMANCE.md` and `performance.json`
in the release directory after timing five alternating pairs on the original
two-module fixture. The report gives the stock compiler and version, median
latencies, and the scope of the result.

Promotion requires a nonempty `PERFORMANCE.md` for the verified release. It
atomically switches `$build_root/current`, prints the report to standard error,
and returns `$build_root/current/ghc` on standard output. To roll back, promote
a previous verified release directory with its own report. Install any report
with additional measurements before promoting that release. Concurrent
promotions each switch the complete link and the last completed switch wins. To
keep all invocations in a build on the same release during a promotion, point
that build at the versioned directory. Keep release directories and their
underlying GHC toolchains at their original paths because the worker
configuration records absolute paths.
Release metadata also records the SHA-256 digest of the real compiler
executable. Prepare a new release if you replace its shared libraries.

For a native GHC or RTS change, compare against stock GHC at the same revision
with matching build settings and inputs. Record latency and peak memory for
both compilers, including any trade-off. The worker fixture times dependency
scans and does not measure native compilation or memory.

## Integration

- GHC `.T` testsuite (`runtests.py` or `make`):
  - `make -C testsuite/tests/dependent TEST_HC=/path/to/out-bindir/ghc`
  - `hadrian/build test --test-compiler=/path/to/out-bindir/ghc --test-have-intree-files`
- Hadrian Stage 0 bootstrap compiler (`hadrian/cfg/system.config`):
  - `system-ghc = /path/to/out-bindir/ghc`
  - Set `GHC_WORKER_DEPS_ONLY=1` to restrict the worker to dependency scans.
    Leave it unset to use the one-shot worker for supported Haskell `-c` requests.
    In-tree build stages need a worker built with that stage's compiler.
- Cabal:
  - `cabal build --with-compiler=/path/to/out-bindir/ghc`

## Environment Variables

- `GHC_WORKER_REAL_GHC`: Override `<shim>.real-ghc`.
- `GHC_WORKER_DAEMON`: Override `<shim>.daemon`.
- `GHC_WORKER_LIBDIR`: Override `<shim>.libdir`.
- `GHC_WORKER_SOCKET_DIR`: Directory for worker sockets (default: `/tmp/ghc-cli-worker-<uid>`).
- `GHC_WORKER_IDLE_TIMEOUT`: Idle shutdown timeout in seconds (default: `900`).
- `GHC_WORKER_STRICT`: Set to `1` to fail instead of falling back to `real_ghc` on IPC errors.
- `GHC_WORKER_DEPS_ONLY`: Set to `1` to send compilation requests directly to the
  configured GHC. Supported `-M` scans use the worker by default in either mode.
- `GHC_WORKER_CHECK_ONLY`: Set to `1` to use the daemon for recompilation
  checks on GHC 10.1. `GHC_WORKER_DEPS_ONLY=1` takes precedence.
- `GHC_WORKER_RESIDENT_COMPILE`: Set to `1` to enable guarded resident
  code generation on GHC 10.1.
- `GHC_WORKER_MAKE`: Set to 1 through 16 to enable resident `--make` and set
  the size of its worker pool. `GHC_WORKER_DEPS_ONLY=1` takes precedence.
- `GHC_WORKER_CHECK_IFACE_CACHE`: Set to `1` to reuse decoded interfaces
  in guarded compilation modes when the compiler provides the interface hook.
- `GHC_WORKER_TRACE_DEPS`: Set to `1` to report the dependency scan decision.
  Trace lines start with `ghc-worker-deps:` and report `full`, `partial`, `hit`,
  or `bypass`.

## Interface fingerprints and certificates

Use `ghc-worker-daemon --iface-capability-version` to check support.
Version `2` supports the commands below. Version `0` returns
`ineligible` for both commands.

```text
ghc-worker-daemon fingerprint --evidence LIBDIR STATIC.hi DYNAMIC.dyn_hi
ghc-worker-daemon certify --evidence LIBDIR SOURCE STATIC.hi DYNAMIC.dyn_hi -- GHC_ARGUMENTS
```

`fingerprint` prints `normalized-iface-v1 STATIC_HEX DYNAMIC_HEX`
followed by a tab-separated provider record:

```text
provider    HOME_UNIT_ID    FULL_UNIT_ID    MODULE    STATIC_ABI    DYNAMIC_ABI
```

Run `certify` after successful compilation in the compiler's working
directory. Pass the exact compiler arguments without the executable,
including `-package-env -` and `-no-user-package-db`. Supply the actual
interface outputs and bind any cached evidence to these outputs, the
compiler, and the build inputs.

A successful response starts with `iface-evidence-v2`, followed by
tab-separated usage rows:

```text
WAY    KIND    UNIT_ID    MODULE    ABI
```

`WAY` is `static` or `dynamic` and `KIND` is `home` or `package`.
Match each way against the corresponding provider ABI and use its home
or full unit ID according to the row kind. Require a match in both ways.
An unsupported or unproven request prints `ineligible`.
