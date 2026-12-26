# ripple

[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](LICENSE)

Multi-repository workspace status matrix and topological parallel `hlc` ripple-test orchestrator written in Haskell (GHC boot libraries only, zero external Hackage dependencies).

## Overview

`ripple` scans a multi-repository developer workspace (top-level Git repositories and depth-2 nested H packages inside monorepos), inspects Git and `CHANGELOG.md` state concurrently, resolves local and workspace dependency graphs from `h.toml` manifests, and executes test suites in topological wave order.

### Capabilities

- **Workspace status matrix (`ripple status`)**: Parallel STM-backed Git inspection reporting repository kind, branch, staged/unstaged/untracked counts, ahead/behind upstream status, commits since latest tag, `CHANGELOG.md` `[Unreleased]` drift detection, and last commit age.
- **Dependency graph & scheduling (`ripple graph`)**: Parses `[package]`, flat top-level, `[build]`, `[dependencies]`, and `[dev-dependencies]` sections in `h.toml`, handles monorepo subpackage membership and optional H compiler toolchain roots (`--include-compiler`), detects dependency cycles with exact cycle paths, computes Kahn's topological execution waves, queries transitive dependents (`--downstream`), and exports Graphviz `.dot` or JSON.
- **Parallel topological test runner (`ripple test`)**: Runs tests wave by wave with a bounded `Control.Concurrent.STM` worker pool (`--jobs`), per-repository timeouts with POSIX process-group or Windows `taskkill /T /F /PID` teardown (`--timeout`), upstream-failure propagation, `--fail-fast`, `--dry-run`, `--only`/`--skip`, `--h-only`/`--dirty-only`, failure output excerpts, `--keep-logs`, and `--json`.
- **Workspace diagnostics (`ripple doctor`)**: Checks `hlc`, `hlpkg`, `git`, and `make`, and flags broken local `h.toml` path dependencies, dependency cycles, detached `HEAD` repositories, missing manifest entries, and non-main changelog drift.
- **Zero-config with optional `.ripple.conf`**: Works out of the box against `--root DIR`, `$RIPPLE_ROOT`, or `.`, while supporting an optional `.ripple.conf` file in the workspace root (`jobs`, `timeout`, `include_compiler`, `skip`, or `[skip]`).

## Build & Usage

```sh
# Build with GHC (zero external dependencies; or use ripple.cabal / scripts/build.ps1 on Windows)
make build

# Run unit and temporary-workspace integration tests
make test

# Install symlink to ~/.local/bin/ripple
make install

# Show workspace status table
ripple status --root /path/to/workspace

# Inspect topological waves or downstream dependents
ripple graph --root /path/to/workspace
ripple graph --root /path/to/workspace --downstream hllibs
ripple graph --root /path/to/workspace --dot > deps.dot

# Dry-run or execute H repository tests in parallel topological waves
ripple test --root /path/to/workspace --h-only --dry-run
ripple test --root /path/to/workspace --downstream h-lang --jobs 4 --timeout 120

# Audit toolchain binaries and workspace hygiene
ripple doctor --root /path/to/workspace
```
