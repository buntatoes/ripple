# ripple

[![License: MIT-CMU](https://img.shields.io/badge/License-MIT--CMU-yellow.svg)](LICENSE)

Multi-repository workspace status matrix, dependency graph, hygiene doctor, and streaming topological parallel test runner written in Haskell (GHC boot libraries only, zero external Hackage dependencies).

## Overview

`ripple` scans any developer workspace (top-level Git repositories and depth-2 nested packages across Rust, Go, Node.js, Python, Haskell, Zig, Make, and H), inspects Git and `CHANGELOG.md` state concurrently, resolves local and configured dependency graphs, and executes tests in topological wave order.

### Capabilities

- **Workspace status matrix (`ripple status`)**: Parallel STM-backed Git inspection reporting repository kind, branch, staged/unstaged/untracked counts, ahead/behind upstream status, commits since latest tag, `CHANGELOG.md` `[Unreleased]` drift detection, and last commit age. Filter with `--kind LIST`, `--h-only`, `--dirty-only`, or `--nested`.
- **Multi-ecosystem manifests & dependency graph (`ripple graph`)**: Parses local dependencies from `Cargo.toml`, `go.mod` (`replace`), `package.json` (`file:`/`link:`), `build.zig.zon`, and `h.toml` (plus metadata from `pyproject.toml` and `*.cabal`), merges manual edges from `.ripple.conf`, detects dependency cycles with exact cycle paths, computes Kahn's topological execution waves, queries transitive dependents (`--downstream`), and exports Graphviz `.dot` or JSON.
- **Parallel topological test runner (`ripple test`)**: Auto-detects `make test`, `cargo test`, `go test ./...`, `npm test`, `pytest`, `cabal test`, `zig build test`, and `hlc test tests/`, with custom per-repo overrides in `.ripple.conf`. Runs wave by wave with a bounded `Control.Concurrent.STM` worker pool (`--jobs`), per-repository timeouts with POSIX process-group or Windows `taskkill /T /F /PID` teardown (`--timeout` or `.ripple.conf` overrides), live line-by-line output streaming (`--stream`/`--verbose`/`-v`), upstream-failure propagation, `--fail-fast`, `--dry-run`, `--only`/`--skip`, `--kind`, failure excerpts, `--keep-logs`, and `--json`.
- **Workspace diagnostics (`ripple doctor`)**: Automatically checks `git`, conditional `make`/`gmake`, and the toolchains matching ecosystems discovered in the workspace (or an explicit `tools` list in `.ripple.conf`), and flags broken local path dependencies, dependency cycles, detached `HEAD` repositories, missing manifest entries, and optional changelog drift.

## Configuration (`.ripple.conf`)

Zero configuration is required. To customize any workspace, place an optional `.ripple.conf` in the workspace root:

```toml
jobs = 4
timeout = 120
nested = true
check_changelog = false
ignore = scratch, archive
tools = git, cargo, go, make

[skip]
legacy-repo

[timeout]
slow-suite = 300

[deps]
app = core, shared-lib

[commands]
app = "cargo test --workspace"
web = "npm run test:ci"
```

Flat dotted keys (`timeout.<repo>`, `cmd.<repo>` / `command.<repo>`, `deps.<repo>` / `depends.<repo>`) and sections (`[ignore]`, `[tools]`, `[skip]`, `[timeout]` / `[timeouts]`, `[deps]` / `[depends]`, `[commands]` / `[command]` / `[test]`) are supported. Commands execute directly via argv splitting with no shell invocation (use `sh -c "..."` explicitly if shell features are needed).

## Install

### Homebrew (Linux & macOS)

```sh
brew tap buntatoes/tap
brew install buntatoes/tap/ripple
```

### Installer Script (Linux, FreeBSD & macOS)

Builds from source (requires GHC and `make`/`gmake`), installs `ripple` to `~/.local/bin`, and creates Applications and Desktop launchers:

```sh
curl -fsSL https://raw.githubusercontent.com/buntatoes/ripple/main/scripts/install.sh | sh
```

### Windows (PowerShell)

Builds from source (requires GHC), installs `ripple.exe` to `%LOCALAPPDATA%\Programs\ripple\bin`, adds it to your user `PATH`, and creates Start Menu and Desktop shortcuts:

```powershell
irm https://raw.githubusercontent.com/buntatoes/ripple/main/scripts/install.ps1 | iex
```

## Build & Usage

```sh
# Build with GHC (zero external dependencies; or use ripple.cabal / scripts/build.ps1 on Windows)
make build

# Run unit and temporary-workspace integration tests
make test

# Install symlink to ~/.local/bin/ripple
make install

# Show workspace status table (optionally filtered by ecosystem)
ripple status --root /path/to/workspace
ripple status --root /path/to/workspace --kind rust,go

# Inspect topological waves or downstream dependents
ripple graph --root /path/to/workspace
ripple graph --root /path/to/workspace --downstream core
ripple graph --root /path/to/workspace --dot > deps.dot

# Dry-run or execute tests in parallel topological waves with live output
ripple test --root /path/to/workspace --dry-run
ripple test --root /path/to/workspace --downstream core --jobs 4 --stream

# Audit toolchain binaries and workspace hygiene
ripple doctor --root /path/to/workspace
```
