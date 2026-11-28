# Changelog

## 2026-11-28

- Add opt-in GHC 10.1 `--make` support for quiet single-unit Haskell
  tests, including linking. Four serial batches of five test cases
  took a median 0.568 s versus 0.806 s with ordinary GHC. Four batches
  of 15 requests at four-way concurrency took 0.883 s with four
  daemons versus 0.958 s with ordinary GHC and 1.396 s with one daemon.
  The four daemons retained up to 987 MiB RSS in total. Pueue 7823
  traced routing and verified stock output, diagnostics and fallback.
  Pueue 7824 measured the exact private package. The feature is off
  by default.

- Add opt-in resident code generation for deterministic one-shot GHC 10.1
  compiles. Three Stage0 `-O2 -dynamic-too` Hadrian commands took 4.624 s
  versus 6.051 s with the check-only worker and 6.352 s with ordinary
  GHC. These are medians over four matched batches. The decoded interface
  cache took 4.771 s and increased retained daemon RSS from 707 to
  782 MiB, so it stays opt-in. Static and dynamic artifacts matched
  ordinary GHC byte for byte. Pueue 7719 measured the modes. Jobs 7722
  and 7723 checked output parity, routing and fallback on the final
  default. Hadrian keeps its check-only route.

## 2026-11-27

- Activate `94c0f01` on shared Stage0 GHC 10.1.20261127
  (`cafe7121a8e6`). Median first admission on the 943-module command
  took 5.787 s versus 6.327 s with `7d77754` and 10.646 s with
  ordinary GHC. The new worker won all four admission pairs. A fresh
  daemon after admission took 3.964 s versus 4.308 s. Normal populated
  restarts took 4.422 s versus 5.362 s across two pairs with split
  results. Pueue 7471 verified that the packaged shim and daemon matched
  the measured hashes and passed stock fallback and dependency smoke.
  The opt-in v4 store starts in a separate file.

- Write positive CPP dependency records to a bounded binary v4
  store. Keep the checksum, atomic writer and exact snapshot
  check. The v4 file is separate from v3. On the 943-module
  workload, v4 retained all 5,195 old records and admitted
  104 current records. Median first admission took 5.787 s
  versus 6.327 s in four alternating pairs. Fresh restarts took
  3.964 s versus 4.308 s. Stock outputs matched. Jobs 7460 and
  7461 verified capacity, corruption and concurrent writes.

- Activate `7d77754` on shared Stage0 GHC 10.1.20261127
  (`cafe7121a8e6`). The exact packaged worker took 5.138 s versus
  5.338 s on `3c6ed41` for the first 943-module request against a
  nearly full store. It won three of four alternating pairs.
  Median daemon CPU fell from 5.35 s to 5.05 s. A fresh restart
  after admission took 3.787 s versus 3.950 s. Normal populated
  controls took 3.838 s versus 4.013 s over two pairs. Stock GHC
  took 8.278 s at the median of two controls. Outputs matched,
  and normal release smoke passed. The cache remains version 3.

- Reuse the validated positive CPP cache decode if the bytes read
  under the writer lock match the request's snapshot. Decode and merge
  from the latest bytes when another writer replaces the file. On the
  exact 943-module scan with a nearly full store, the median admission
  took 6.396 s versus 6.887 s on the shared v3 release in four
  alternating pairs. Daemon CPU fell from 6.91 s to 6.35 s. The
  candidate passed stock parity, capacity, concurrent-writer and
  valid-store replacement checks in jobs 7384 and 7385.

- Activate worker `3c6ed41` on shared Stage0 GHC 10.1.20261127
  (`cafe7121a8e6`). After a request against a nearly full positive CPP
  store, the median 943-module restart took 4.981 s versus 7.871 s on
  `8a03b68` across four alternating pairs. Stock took 14.969 s at the
  median of two runs. First requests took 7.924 s versus 7.773 s.
  Normal populated-store controls took 5.479 s versus 5.575 s across
  two pairs. Outputs matched stock in every run. Use the opt-in
  version-3 cache for capacity recovery and concurrent writes.

- Keep accepting positive CPP dependency records when the disk store
  reaches 1 MiB. The version-3 format retains current scan records
  first and merges concurrent writes under a lock. Hits leave the
  store intact. On the packaged Stage0 toolchain, a 3,460-record
  store accepted a new record and a fresh daemon reused it. Two
  independent writers preserved both updates with exact stock GHC
  output. Pueue job 7317 verified the candidate.

- Activate the cross-`TMPDIR` worker `8a03b68` for shared Stage0
  GHC 10.1.20261127 (`cafe7121a8e6`). The packaged worker took 3.886 s
  versus 5.373 s for `ad8a24f` across four alternating fresh-daemon
  pairs in different directories. Stock GHC took 10.144 s and
  12.847 s in two controls. A single same-directory control took
  4.756 s versus 4.626 s for the previous worker. Outputs and
  diagnostics matched. The feature uses the opt-in version-2 store.

- Reuse CPP dependency records when the same command restarts with a
  different `TMPDIR` or a different-width process ID. Hash the bytes
  around the verified macro-header marker and keep the current ordinary
  marker selection and existence checks in the key. The new format uses
  a separate disk file. In four pairs on the exact 943-module command,
  cross-directory restarts took 3.943 s versus 5.371 s on the released
  worker. Both matched stock. The private build passed warning, CPP error,
  escaped-path, and temporary-prefix filtering controls.

- Activate `ad8a24f` for shared Stage0 GHC 10.1.20261127
  (`cafe7121a8e6`). With the optional CPP cache populated, the
  943-module fresh-daemon scan took 4.067 s versus 5.548 s with
  `2baf1e8` and 8.727 s stock. The worker medians use four alternating
  pairs. Warm edits took 0.447 s versus 0.459 s on the preceding
  worker and 8.461 s in one stock control. Outputs and diagnostics
  matched, and the packaged release passed compile-check fallback.
  Set `GHC_WORKER_POSITIVE_CPP_CACHE` to enable the new cache.

- Add the optional CPP dependency cache for compatible GHC 10.1 builds.
  A separate Stage0 API companion can supply the two required API hooks
  for a retained compiler. With the matching source and bootstrap,
  two independent companion builds produced the same archive and
  interfaces. Normal release preparation passed for the companion.
  The cache still requires an explicit private cache directory.

- Qualify the private CPP dependency cache against the installed Stage0
  GHC 10.1.20261127 CLI (`cafe7121a8e6`). On the exact 943-module scan,
  four alternating fresh-daemon pairs took medians of 4.793 s with the
  existing disk cache and 3.466 s with CPP dependency reuse added. Both
  reused 835 empty certificates. The opt-in reused all 104 CPP records.
  Makefiles, backups and diagnostics matched stock. Ordinary GHC took
  7.582 s in one control. A separate ordinary-toolchain worker build
  passed dependency, compile-check and fallback smoke with the new
  capability omitted. The shared selector stayed on `2baf1e8` during
  private overlay qualification.

- Qualify a private positive CPP dependency cache with a native GHC
  API overlay. On the exact 943-module dependency command, four fresh
  daemon pairs reduced the median from 5.258 s to 4.050 s with the
  same 835 empty certificates already seeded in both modes. The
  positive cache reused all 104 CPP dependency lists and skipped
  104 emitter parse calls. Stock dependency outputs and diagnostics
  matched, and separate controls covered header edits, shadowing,
  diagnostics, and corrupt or disabled cache input.

- Activate worker `2baf1e8` on the shared Stage0 GHC 10.1.20261127
  toolchain (executable SHA-256 prefix `cafe7121a8e6`). On the
  943-module command with populated disk caches, fresh daemons took
  4.865 s versus 8.322 s with `df96e32` across four alternating pairs.
  The stock median across the two source states was 7.648 s. The
  new worker's warm edits took 0.465 s across eight samples. All
  dependency files, backups and diagnostics matched stock. The
  installed compile-check and ordinary fallback also passed.

- Skip parsing in the Makefile emitter for modules with a validated
  empty CPP dependency certificate. GHC reads the dependency flag from
  each module summary, so the worker clears it on the certified copies
  sent to the emitter. On a 943-module Stage0 scan with a populated disk
  cache, the restart median fell from 11.42 s to 7.08 s across four
  alternating pairs. Each restart reused 835 certificates, and all
  dependency files, backups and diagnostics matched ordinary GHC.

- Qualify a private check-only CPP handoff to fresh GHC. The original and
  edited `GHC.Utils.Misc` states and their unchanged repeats matched
  ordinary GHC diagnostics and all 24 artifact comparisons. CPP ran
  once per request. Fresh GHC resumed the three required compiles.
  A separate fixture verified header shadowing that changed an import,
  a mapped type error, and direct stock fallback for custom CPP.
  A CPP warning or error still ran CPP twice. This was a correctness
  replay with a private worker and fresh CLI. No release was cut.

- Verify full-codegen CPP replays on the Stage0 toolchain. A real
  `GHC.Utils.Misc` edit and revert and two compile orders for three
  other compiler modules produced matching static and dynamic artifacts
  with the captured `-fobject-determinism` option. Each compile ran CPP
  once. The three `GHC.Driver.Session.Lint` compiles without that option
  produced different object bytes, with matching interfaces. The
  driver control used one stock compile and two worker compiles.

  The 45-command unchanged compiler-library cohort took a median
  2.311 s versus 2.735 s with ordinary GHC across four balanced
  three-client pairs. Diagnostics and all 180 artifact hashes matched.
  A separate trace counted one CPP per request and zero stock calls.

- Restore the shared Stage0 selector against an installed GHC
  10.1.20261127 pair (Stage0 executable SHA-256 prefix `cafe7121a8e6`).
  Worker `df96e32` reduced the 943-module import-edit scan from the
  9.784 s ordinary GHC reference median to a 0.476 s warm median.
  Six edited and six unchanged worker runs matched ordinary GHC. A
  tuned single-file warm compile check took 6.1 ms versus 21.6 ms
  in six alternating pairs. A required compile delegated once and
  all four outputs matched. The toolchain lives outside `/tmp`.

- Support the exact RTS block `+RTS -O64M -A64m -RTS` for check-only
  compilation. The tuned checks use a separate resident daemon. When a
  source needs compilation, the shim passes the original command and its
  RTS block to GHC.

  Activate `fd8d51d` on the shared Stage1 compiler (GHC 10.1.20261115.1,
  executable SHA-256 prefix `aac58b24`). On a single-file tuned check,
  six warm samples per executable gave medians of 19.6 ms for the new
  worker, 209.4 ms for `2a5a1d0` and 210.1 ms for ordinary GHC. A required
  compile passed its original arguments to GHC and reproduced all four
  outputs byte for byte. In the 956-module dependency replay, the new
  worker took 0.577 s unchanged and 0.617 s after a one-import edit. The
  preceding worker took 0.589 and 0.608 s. The ordinary GHC reference
  took 23.284 and 23.498 s. Makefiles, backups and diagnostics matched.

- Retain the `-M` dependency graph when GHC disables both the installed
  global and user package databases and the installed global cache changes.
  The worker keeps checking explicitly selected database paths, including
  aliases of the installed database. In one replay of Hadrian's 943-module
  scan on GHC 10.1.20261127, the old worker delegated after the cache was
  reordered and took 22.32 s. The new worker regenerated one row in
  0.89 s. The Makefile, backup and diagnostics matched ordinary GHC.
  The replay shared the machine with other jobs.

- Add optional interface fingerprint and certificate commands to
  `ghc-worker-daemon`. The commands require a GHC API that provides
  `fingerprintNormalizedIface` and `computeIfaceHash`. The build probes
  for both functions.
  Without it, the daemon reports capability version 0 and returns
  `ineligible` for either command.

- Reuse the Stage0 check-only daemon when Hadrian recaches a global
  package database that the compile command disables. In two replays of
  302 GHC commands, the old worker started an extra daemon after each
  recache. The new worker reused its daemon both times. The timings went
  in opposite directions. Recaching the active in-place database still
  selected a new daemon.

- Measure the opt-in decoded-interface cache on a linked GHC 10.1.20261127
  self-build at `-O2`. With the same stage-matched worker, the forward edit
  to `GHC.Utils.Misc` took 49.35 s with the cache off and 43.25 s with it on.
  The reverse edit took 57.22 s and 36.04 s. Each direction ran once per
  configuration with one dependency row regenerated out of 943. Times use
  Hadrian’s build timer. A separate job verified the final linked build
  after the timing job expired during its post-build checks. All four
  runs compiled one module, skipped code generation for 302 others, and
  produced the stock compiler and consumer. In two warmed serial replays
  of those 302 checks, the median fell from 20.23 s to 14.50 s. Maximum
  sampled compiler-daemon RSS rose from 419 MiB to 799 MiB. This option
  requires `iface_cache_hook=yes` in the worker release metadata.

- Rebuild and activate the Stage1 worker at `2a5a1d0` for the new
  GHC installation (compiler SHA-256 prefix `aac58b24`). The 956-module
  import edit took 0.552 s with the worker and 22.294 s with ordinary
  GHC. Six warm repeats took 0.563 s at the median. Edited and unchanged
  outputs matched stock. The previous release used a different compiler
  and GHC library.

  A separate verified Stage0 worker targets the producing checkout. The
  published Stage0 binary has matching bytes but lacks its settings and
  development libraries. On the producer, the 956-module import edit
  took 0.500 s with the worker and 9.595 s with ordinary GHC across four
  matched pairs. This qualification applies to the producer compiler path.

- Activate `1784b7a` for Stage0 and Stage1. The 956-module import edit
  took 0.556 s with the Stage0 worker and 10.184 s with ordinary GHC.
  At Stage1 the medians were 0.613 s and 23.123 s. The previous workers
  took 0.535 s and 0.619 s on the same workload, with four paired
  samples per stage. Both stages now report the correct dependency path
  after an interface moves between registered directories. Stage0 also
  retains its graph after a byte-identical recache. Stage1 starts a
  fresh daemon in that case.

  On GHC 10.1.20261127, rebuilding and linking the compiler after a
  `GHC.Utils.Misc` edit took 34.44 s with the warm worker and Hadrian's
  dependency grouping, versus 67.43 s with ordinary GHC. The reverse edit took
  37.74 s versus 45.28 s. Each direction ran once per configuration at
  `-O2`. The worker started with a prepared graph and a byte-identical
  package recache. The linked compiler, libraries, checked artifacts for
  295 modules and a runnable GHC API consumer matched stock.

- Reuse a prepared dependency graph after `ghc-pkg recache` replaces the
  global package cache with identical bytes. The worker compares complete
  files up to 1 MiB and checks physical file stamps throughout each scan.
  Changed package data or a replacement during a scan delegates to ordinary
  GHC. Both linked edits in the GHC 10 self-build replaced the 219,248-byte
  cache without changing its contents. On the 943-module Hadrian dependency
  target after a verified identical recache, adding an import took 6.19 s
  against 17.16 s with worker `aa03a00`. Removing it took 8.08 s against
  13.65 s. Each direction ran once per worker on GHC 10.1.20261127. The
  candidate recomputed one module each time and matched ordinary GHC.

- Delegate dependency scans to ordinary GHC when a registered package can
  resolve a module from multiple interface directories. Moving an interface
  to an earlier directory changed stock `-M -include-pkg-deps` output while
  the package database stayed unchanged. The worker now reports the same
  dependency path. The Stage1 compiler package database still supports warm
  scans.

- Activate `928ff33` for Stage0 and Stage1 to apply the source/header
  validation fix. On the 956-module import edit, the previous and new
  workers took 0.739 and 0.679 s at Stage0 and 0.697 and 0.711 s at
  Stage1. The corresponding ordinary GHC medians were 16.462 and
  34.257 s. Four alternating pairs per stage showed mixed timing changes
  between worker versions. Both releases matched stock output and
  diagnostics during role changes and repeated scans.

- Validate dependency inputs separately when a Haskell source also serves
  as a CPP header. If an unchanged file becomes a header, the worker now
  applies the header pragma check and watches the header itself. Both roles
  can reuse their own include lists on a later scan. The worker sorts and
  deduplicates each list when it creates the cached entry and checks the
  watched files on every input snapshot.

- Activate `aa03a00` for the refreshed GHC 10 Stage0 and Stage1 workers.
  The previous releases had different compiler hashes, so Hadrian used
  ordinary GHC. On the 956-module dependency scan, ordinary GHC took a
  median 11.670 s at Stage0 and 28.719 s at Stage1 across the two source
  versions. After one import edit, the warm workers took 0.619 s and
  0.720 s, respectively (four runs per stage). Each release includes the
  timings and ten checks against ordinary GHC. These measurements cover
  dependency generation only.

- Check each module's cached dependency row once per scan. Rendering and
  Makefile assembly reuse that decision. In eight paired runs on the
  956-module GHC graph, median warm scan time fell from 517 to 488 ms
  with no edits and from 518 to 484 ms after an import edit. Each case
  improved in six of eight pairs. Ordinary GHC took 9.99 and 9.64 s
  on the two source versions. The Makefile, backup and diagnostics
  matched ordinary GHC in every pair.

- Keep the decoded-interface cache opt-in. On the linked GHC rebuild one
  edit fell from 29.45 s to 25.63 s and the reverse edit rose from 24.74 s
  to 26.89 s. The cache added 199 MiB of proportional memory across three
  warm daemons. In five batches of checks on five unchanged optimized GHC
  modules, the median fell from 38.89 ms to 30.33 ms with the cache.
  An edited module still ran the stock compiler once.
- Support GHC snapshots with different dependency output APIs. Cache file
  output when GHC selects a Makefile. Delegate JSON and stream output to
  the compiler.

- Find the in-tree compiler's settings and bootstrap API in its own stage
  when GHC reports a target library directory in the next stage.

- Add opt-in reuse of decoded interfaces in check-only requests with the
  GHC interface read hook. Each lookup compares the complete file contents.
  A changed interface goes through the ordinary decoder.

- Activate `ae823a7` for the local GHC 10 Stage0 and Stage1 workers.
  On a linked GHC rebuild after an edit to `GHC.Utils.Misc`, using the
  worker to check up-to-date modules reduced median wall time from
  32.050 s to 25.985 s (18.9%) over two matched edits. Both arms used
  the same dependency scanner. Stock GHC produced byte-identical objects,
  interfaces, libraries and compiler executables. Each immediate no-op ran
  zero compile, scan or link actions.

  On a warm 956-module dependency scan after one import edit, Stage0 took
  0.591 s versus 10.595 s stock (three runs), and Stage1 took 0.624 s
  versus 24.455 s stock (two runs). The previous workers took 0.592 s
  and 0.610 s, respectively, with one previous-worker sample at Stage1.
  Each versioned release contains its timings and qualification results.

- Add opt-in check-only compilation on GHC 10.1. The worker completes
  up-to-date single-file checks. Stock GHC compiles every changed object.
  Release preparation verifies both paths before advertising the capability
  to Hadrian.

- Activate `8ad5a4d` for the local GHC 10 Stage0 and Stage1 development
  workers. On a 956-module dependency scan, a warm one-import edit took
  0.582 s versus 10.438 s stock at Stage0 and 0.619 s versus 23.379 s
  stock at Stage1. A fresh daemon with a populated disk cache took
  6.586 s versus 11.845 s stock at Stage0 and 10.929 s versus 23.586 s
  stock at Stage1. Both versioned releases include their qualification data.

- Clear request environment values that are absent in the next single-file
  compile. Template Haskell now distinguishes unset, empty and present
  values across a daemon lifetime. Compilation daemons use a fingerprint
  of inherited settings. Known per-job values can change on the same
  daemon after concurrent requests finish.

- Accept Hadrian's joined package flags for worker scans and compilation.
  Track the global database reported by the target compiler. At Stage0
  this can differ from the database under the worker build libdir.

- Select a fresh compilation daemon when the package registration, database
  order, active user database root or XDG data home changes. This prevents
  a hidden or removed package from remaining visible across requests.
  Delegate custom package paths, active package environments and untracked
  attached package options to GHC. Bare single-file compilation still uses
  the worker when the wrapper can identify its package inputs.

- Reuse a cached module's first Makefile row when GHC resolves the same
  source and object paths. A change to either path regenerates the row.
  In eight alternating pairs on a 956-module graph this saved a median
  97 ms on a warm repeat and 62 ms on a one-module edit.

- Activate `c33551f` for both local GHC 10 development workers. On the
  956-module dependency scan, a fresh daemon reused 848 parses from disk.
  Stage0 took 6.15 s versus 9.98 s stock (1.62×). Stage1 took 11.68 s
  versus 25.65 s stock (2.20×). Each versioned release contains its
  measurements and checks for creating and removing a marker target.

- Use GHC's parser for noncanonical UTF-8 before caching dependency
  information. A file named by an encoded line marker now appears in the
  Makefile when it is created after a previous scan.
- Check an ordinary module's line markers once during a dependency scan.
  Hash lines without a quoted filename, including issue references in
  comments, can qualify for the opt-in restart cache.

- Activate `fa68e89` for the local GHC 10 Stage0 and Stage1 development
  workers. Set `GHC_WORKER_STAGE0_BOOTSTRAP` during a Stage0 worker build
  to link the GHC API archive that the target compiler uses. The release
  metadata records the bootstrap compiler and archive digest. Stage1 keeps
  its dynamic worker. On the 956-module scan, a prefilled restart took
  7.77 s versus 10.88 s stock at Stage0, and 14.99 s versus 26.81 s
  stock at Stage1. Each release includes its own benchmark report.

- Opt in with `GHC_WORKER_CPP_CACHE=/absolute/cache-directory` to retain empty
  CPP dependency results across daemon restarts. Use a private, existing directory
  for an immutable worker release and its matching GHC libraries. GHC still
  discovers modules and resolves imports during a fresh scan. The cache
  skips parsing only for certified marker-free buffers.

- Track whether files named by source line markers exist. Creating or removing
  such a file refreshes its dependency rows even if the Haskell source and
  its CPP includes have not changed.

- Cache Hadrian dependency scans that pass `+RTS -O64M -RTS`. Start a
  separate daemon with that RTS setting. Previously these scans ran through
  stock GHC on every source edit.
- Record the real compiler executable's SHA-256 digest in release metadata.
  Hadrian can check it before using a worker for a particular build stage.

- Run Haskell `-c` requests through GHC's one-shot pipeline and give each
  request fresh interface state. This fixes missing home instances, boot-only
  imports and diagnostics that could write to a previous request's closed
  handle. Package configuration and compiler startup are still shared.

- Retain the two most recent dependency scans. Keep one older graph when its
  module count exceeds both recent graphs combined. A compiler edit can reuse
  its large graph after Hadrian scans several small packages.
- Compare file metadata directly during dependency validation. Reuse the
  post-scan snapshot when the source and header sets are unchanged.

- Cache GHC 10.1 Makefile dependency scans in the CLI worker. Compatible
  requests reuse module summaries and dependency rows in memory. Source and
  CPP header edits regenerate the affected rows. GHC handles requests whose
  inputs the worker cannot validate. Documentation examples of compiler options
  do not disable caching.
- Set `GHC_WORKER_TRACE_DEPS=1` to see cache decisions. Set
  `GHC_WORKER_DEPS_ONLY=1` to use the worker for dependency scans and the
  underlying GHC for compilation.
- Add a two-step local release workflow for the CLI worker. It prepares each
  release in its own directory and compares `ghc -M` output with stock GHC.
  On Linux with GHC 10.1, it also checks warm dependency scans and import edits.
  Promotion switches a stable compiler path and retains previous releases.
- Record raw stock and candidate dependency-scan timings and a performance
  report in every new release. Promotion and rollback require and print the
  selected release's report.
