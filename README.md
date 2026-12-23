# FBR Agent Gates

A single CLI for static code checks in FBR repositories and agent workflows. It combines ast-grep structural rules (Shape), JavaLint semantic and architectural rules, and Error Prone compiler-backed checks. The rule corpus and engines are distributed together; consumers do not build them locally.

## Quick start

Requires Git, Bash, a compatible JDK (JDK 25 is the release build and validation target), and standard download/checksum tools. On Windows use Git for Windows Bash on PATH, not WSL Bash.

From the FBR checkout:

```bash
bash lint.sh --help
bash lint.sh doctor
bash lint.sh rules list
bash lint.sh shape path/to/File.java
bash lint.sh java-lint path/to/File.java
bash lint.sh error-prone path/to/File.java
bash lint.sh all path/to/File.java
```

Use subcommand `--help` for exact options, rule selection, JSON output, module overrides and exit codes. The CLI help is the canonical usage reference.

## Agent workflow

The unified acceptance gate is `bash lint.sh all --changed` (PRD-5 delivery target). It selects applicable staged, unstaged and nonignored untracked files relative to HEAD, including Java test sources, and dispatches Error Prone by owning Gradle module and source set. Run before committing. For a narrower task in a dirty checkout, pass explicit file paths instead. Use targeted Shape or JavaLint checks during edits when useful; run the combined acceptance gate once after edits, alongside the relevant build/test gate.

For a harness with a Commands table and declarative gates, register `lint` as `bash lint.sh all --changed` and make it a required fast gate before `test`. No separate PowerShell bootstrap or harness-specific wrapper is needed. The published v0.1.0 release supports explicit file lists; the changed selector and mixed-module/test-classpath improvements are delivered together in the next release.

## Installation and cache

The tracked FBR root `lint.sh` pins only `GATE_VERSION` and downloads public [GitHub release assets](https://github.com/miueon/fbr-agent-gates/releases). No GitHub token, GH CLI, Node, Bleep or consumer-side build is required for the gate distribution itself. Error Prone needs the target project's Gradle compile classpath.

The bootstrap installs the main jar, current-platform native jar and release manifest in `$FBR_GATES_HOME/releases/<version>` (default `~/.cache/fbr-gates/releases/<version>`). This is a user-level cache shared across checkouts and worktrees, including Git Bash's Windows user home. Cold installation verifies checksums and activates the directory under an installation lock. Warm dispatch reuses the files without shell rehashing; runtime verification remains in place.

| Override | Purpose |
|---|---|
| `FBR_GATES_HOME` | Alternate cache root |
| `FBR_GATES_RELEASE_DIR` | Local release asset directory |
| `FBR_GATES_DOWNLOAD_BASE_URL` | Alternate release download URL |
| `FBR_GATES_OFFLINE=1` | Disable downloads |

Upgrade by changing only `GATE_VERSION`; revert the pin to roll back. Delete the cached version directory to reinstall. Published versions must never be replaced; use a separate cache root for development candidates.

Standalone usage is also supported: place the main jar, matching native jar and manifest together, then run `java -jar fbr-gates-<version>.jar --help`.

## Platforms and artifacts

Release assets support `linux-x64-gnu`, `linux-arm64-gnu`, `darwin-x64`, `darwin-arm64`, and `windows-x64`. Musl Linux is not supported. Windows Git Bash end-to-end runtime validation is pending.

| Asset | Purpose |
|---|---|
| `fbr-gates-<version>.jar` | Platform-independent CLI and engines |
| `fbr-gates-native-<version>-<platform>.jar` | Platform-specific ast-grep 0.45.3 binary and license |
| `release-manifest` | Version, corpus and artifact hashes, canonical digest |
| `SHA256SUMS` | Release asset checksums |
| `NOTICE` | Third-party notices |

Native selection uses `FBR_GATES_NATIVE_JAR`, the matching sibling jar, or embedded development assets, in that order. Runtime checks verify the selected archive and sibling manifest. Commands that do not use ast-grep do not require a native archive.

## Development

The project uses Scala 3, Kyo and Bleep. `modules/engine`, `modules/rules` and `modules/cli` own the runtime, rule implementation and command interface; `rules/` and `fixtures/` hold the rule corpus and verification inputs. `lint/` and `scripts/` own repository tooling. Legacy FBR lint sources remain read-only references in the consumer repository, not an alternative runtime.

```bash
just compile
just lint
just rules-test
just package
just release-assets
```

`just lint` is non-mutating and requires zero diagnostics across owned sources, including carrier/import rules, formatting, Java/JS checks and dependency checks. `just fmt` applies formatting only. Run focused tests for the owning change; do not introduce baselines, suppressions or severity demotion. Local maintainers additionally run `just check` against the private documentation tracker.

Release builds use JDK 25, Just 1.34.0, Bleep 1.0.0-RC2 and Coursier 2.1.24. CI validates lint, CLI tests, checksums and a clean JDK-only container smoke before publication. Build outputs in `dist/` and downloaded native assets are not committed. Bump `VERSION` and `GateVersion.scala` together and publish a matching `v*` tag only with release approval. Immutable releases are enabled for future releases.

Code commits use one issue-number prefix or `MAINT`, with Worker-Session and Maintainer-Session trailers. Planning documents and local agent instructions live in a separate, ignored documentation repository; public clones do not require them.
