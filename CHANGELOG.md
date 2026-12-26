# Changelog

All notable changes to `ripple` are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

### Added
- Cross-platform OS abstraction layer (`src/Ripple/Platform.hs`) supporting Linux, FreeBSD, macOS, and Windows with conditional `unix` usage only on POSIX targets.
- Platform-aware Make resolution (`gmake` preferred on FreeBSD/BSDs, `make` / `mingw32-make` / `gmake` probing on Windows, `make` / `gmake` on Linux and macOS) wired into both the parallel test runner and `ripple doctor`.
- Native Windows timeout process-tree teardown via `taskkill /T /F /PID` with `terminateProcess` fallback, alongside POSIX process-group `SIGTERM`/`SIGKILL` teardown.
- Portable `ripple.cabal` package definition (zero external Hackage dependencies, `if !os(windows)` conditional `unix` dependency) and Windows PowerShell build script (`scripts/build.ps1`).
- Unit tests in `src/Ripple/Tests.hs` covering CRLF and UTF-8 BOM parsing, Windows/POSIX path normalization, Make selection per host OS, and terminal color auto-detection.

### Changed
- Updated `src/Ripple/Manifest.hs`, `src/Ripple/Git.hs`, `src/Ripple/Discovery.hs`, `src/Ripple/Graph.hs`, `src/Ripple/Runner.hs`, `src/Ripple/Render.hs`, and `src/Ripple/Cli.hs` to handle CRLF (`\r\n`) inputs, UTF-8 BOMs, backslash/forward-slash path normalization, Windows drive and UNC paths, and `NO_COLOR` / `TERM=dumb` / TTY detection.
- Updated `ripple doctor` to report host `os/arch` alongside the resolved platform Make tool.
- Made `Makefile` portable across GNU `make` and FreeBSD BSD `make` with automatic Windows `.exe` suffix detection, `-Wall -Werror`, and portable `rm -f && ln -s` install/uninstall rules.

## [0.1.0] - 2026-12-17

### Added
- Initial Haskell implementation built strictly on GHC boot libraries (`base`, `containers`, `directory`, `filepath`, `process`, `stm`, `text`, `time`, `unix`, `bytestring`, `mtl`).
- Workspace discovery (`src/Ripple/Discovery.hs`) for depth-1 Git repositories and depth-2 nested H packages with parallel STM Git telemetry collection.
- Parsers (`src/Ripple/Manifest.hs`) for `h.toml` manifests (table, flat, inline path/GitHub dependencies), `Makefile` `test:` targets, `CHANGELOG.md` `[Unreleased]` drift checks, and optional `.ripple.conf` files.
- Directed dependency graph (`src/Ripple/Graph.hs`) supporting compiler root linking (`--include-compiler`), monorepo membership, Kahn's topological wave scheduling, cycle path extraction, transitive `--downstream` queries, Graphviz DOT output, and workspace hygiene auditing.
- Bounded STM parallel test runner (`src/Ripple/Runner.hs`) with per-repository timeout process-group cleanup, combined stdout/stderr capture, upstream-failure skipping, `--fail-fast`, `--dry-run`, `--keep-logs`, and JSON output.
- Terminal table/report renderer and RFC-8259 JSON encoder (`src/Ripple/Render.hs`), CLI interface (`src/Ripple/Cli.hs`), and unit + temporary-workspace integration self-test suite (`src/Ripple/Tests.hs`).
