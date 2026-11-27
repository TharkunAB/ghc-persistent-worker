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
  untouched. It expands `@response` files and intercepts supported `-M` dependency scans
  and single-file Haskell `-c` compilations (`.hs`, `.lhs`, `.hs-boot`, `.lhs-boot`). Other
  invocations, such as `--make`, `--interactive`, `--info`, C/Cmm/Asm inputs, and linking,
  run the configured GHC directly.
- `ghc-worker-daemon`: Persistent GHC API server (`CliWorker.*`). It keeps external package
  interfaces warm in `ExternalPackageState` (`EPS`) across requests while giving each request
  an isolated `HomePackageTable`, `FinderCache`, `TmpFs`, and pipe-backed diagnostic logger.
- `CliWorker.Socket`: Portable Linux and macOS `AF_UNIX` stream socket framing, `flock`
  coordination, and concurrent pipe output capture via `CApiFFI` and `System.Posix`.

## Incremental dependency scans

On the supported GHC 10.1 API, repeat the same `ghc -M` command from the same
working directory. The daemon keeps the latest scan's module graph and Makefile
rows in memory. It checks source files, CPP includes, include search paths and
package configuration before it reuses rows. The first scan after a daemon
restart populates the cache again. Other GHC versions use their ordinary
dependency scanner.

Set `GHC_WORKER_TRACE_DEPS=1` to inspect reuse. A `partial 1/4` result means
that the worker regenerated one of four modules. Source warnings can require
a module to be checked on every scan. Active package environment files, custom
preprocessors and unsupported compiler settings run through the underlying GHC.

## Build

Build both executables and a ready-to-use toolchain wrapper directory against any GHC binary:

```sh
./cli-worker/build.sh /path/to/ghc /path/to/out-bindir
```

`build.sh` writes `/path/to/out-bindir/ghc` alongside `.real-ghc`, `.daemon`, and `.libdir`
companion files, and symlinks sibling tools (`ghc-pkg`, `hsc2hs`, `hpc`, `hp2ps`, `haddock`,
`runghc`, `unlit`).

## Integration

- GHC `.T` testsuite (`runtests.py` or `make`):
  - `make -C testsuite/tests/dependent TEST_HC=/path/to/out-bindir/ghc`
  - `hadrian/build test --test-compiler=/path/to/out-bindir/ghc --test-have-intree-files`
- Hadrian Stage 0 bootstrap compiler (`hadrian/cfg/system.config`):
  - `system-ghc = /path/to/out-bindir/ghc`
  - Run Hadrian with `GHC_WORKER_DEPS_ONLY=1` while the worker's handling of
    home-unit instances in `-c` requests is incomplete. This keeps dependency
    scanning enabled and compiles modules with the configured GHC.
- Cabal:
  - `cabal build --with-compiler=/path/to/out-bindir/ghc`

## Environment Variables

- `GHC_WORKER_REAL_GHC`: Override `<shim>.real-ghc`.
- `GHC_WORKER_DAEMON`: Override `<shim>.daemon`.
- `GHC_WORKER_LIBDIR`: Override `<shim>.libdir`.
- `GHC_WORKER_SOCKET_DIR`: Directory for worker sockets (default: `/tmp/ghc-cli-worker-<uid>`).
- `GHC_WORKER_IDLE_TIMEOUT`: Idle shutdown timeout in seconds (default: `900`).
- `GHC_WORKER_STRICT`: Set to `1` to fail instead of falling back to `real_ghc` on IPC errors.
- `GHC_WORKER_DEPS_ONLY`: Set to `1` to send `-c` invocations directly to the
  configured GHC. Supported `-M` scans use the worker by default in either mode.
- `GHC_WORKER_TRACE_DEPS`: Set to `1` to report the dependency scan decision.
  Trace lines start with `ghc-worker-deps:` and report `full`, `partial`, `hit`,
  or `bypass`.
