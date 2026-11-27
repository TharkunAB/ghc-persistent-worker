# Changelog

## 2026-11-27

- Cache GHC 10.1 Makefile dependency scans in the CLI worker. Compatible
  requests reuse module summaries and dependency rows in memory. Source and
  CPP header edits regenerate the affected rows. GHC handles requests whose
  inputs the worker cannot validate.
- Set `GHC_WORKER_TRACE_DEPS=1` to see cache decisions. Set
  `GHC_WORKER_DEPS_ONLY=1` to use the worker for dependency scans and the
  underlying GHC for compilation.
