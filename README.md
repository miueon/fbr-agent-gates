# fbr-agent-gates

This repository owns the lint gates, their rule corpus, and their distribution.
It is not an application and holds no product code.
The CLI is installable from release assets (see Release artifact policy) and through the version-pinned `fbr-project` bootstrap described below.
Current state is wave 4: repository contract, tracker tooling, local maintainer provisioning, the wave 3 CLI, and release/consumer hardening.

## Target layout

```csv
path,role
rules/,ast-grep rule corpus and rule ledger
engine/,imported engine sources (pre-absorption layout)
modules/,absorbed engines and the CLI
native/,downloaded engine assets; gitignored, never committed
scripts/, JDK-only tooling
docs/,local-only documentation repository; excluded from this repository and never committed here
```

## Ownership boundary

Before the wave 3 cutover, `fbr-project` was the runtime consumer of these gates and the source of the pinned, frozen reference revision.
After the wave 3 cutover (issue 015), `fbr-project` keeps its original lint sources in place as a long-term read-only reference and adds only a version-pinned bootstrap as the default entrypoint; those originals are never deleted, moved or overwritten.
The Gates repository is the distribution authority after the cutover.

## Gate

Every change runs the gate named by its owning issue plus these permanent gates: `just check` (tracker consistency, maintainer-local), `just lint` and `just rules-test`.
`just lint` is non-mutating and strict: it compiles every owned project, then runs the Scalafix carrier and import rules, Scalafmt `--check`, `javac -Xlint:all` and `node --check` over owned sources, and the resolved dependency-graph check; the default mode is full coverage, and any diagnostic (warning or error) or tool failure exits nonzero (`1` diagnostics, `2` tool failure or refusal).
Owned code carries no baseline file, no allowlist of existing findings, no severity demotion, no suppression and no skipped code: a diagnostic is never recorded and then ignored.
`just fmt` is the only mutating front, and it applies formatting only.
The release workflow runs `just lint` and the `cli` suite before producing any asset, so neither a landing nor a release can carry a new diagnostic.
A change that cannot run a gate reports that gate as not run, with the reason.

## Commit convention

Code commits carry exactly one issue-number subject prefix, or the MAINT maintenance prefix for bounded owner-directed maintenance, plus Worker-Session and Maintainer-Session trailers.
Application-repository tracker keys never appear in this repository's commits.

## Release artifact policy

Build outputs are release assets and are never committed. `just release-assets` produces the `dist/` directory (gitignored) from a clean checkout with pinned tools (just 1.34.0, Bleep 1.0.0-RC2, coursier 2.1.24, JDK 25). The release workflow (`.github/workflows/release.yml`) runs the same verb on pull requests as a dry run and publishes only on a `v*` tag whose number matches the repository `VERSION` file (`0.1.0`, tag `v0.1.0`); a mismatched tag fails before any asset is produced. The tag gate lives in `.github/workflows/scripts/check-tag-version.sh` and every consumer-facing jar reference in the workflow is derived from the manifest, so a VERSION bump is the only edit a release needs. Every release also runs a tag-mismatch negative control and a clean JDK-only container smoke (`eclipse-temurin:25-jdk`, no npm/sg/bleep/scala-cli/node on PATH) that verifies `SHA256SUMS` and the manifest digest before exercising `version`, `doctor`, `shape`, `java-lint`, `error-prone` and `rules`.

```csv
asset,role
"fbr-gates-<version>.jar","platform-independent main jar; embeds checksums.properties with the per-platform engine-binary and native-jar sha256 values, but no native binaries"
"fbr-gates-native-<version>-<os>-<arch>.jar","per-platform native jar holding native/<platform>/ast-grep (ast-grep.exe on windows), its LICENSE and checksums.properties"
SHA256SUMS,"sha256 of every asset above plus NOTICE and release-manifest; verify with sha256sum -c"
release-manifest,"canonical digest record: gate version, main jar sha256, native sha256 per platform, corpus hash and embedded engine hashes, plus the release-manifest digest computed over that canonical serialization"
NOTICE,"ast-grep 0.45.3 MIT license text and third-party notice"
```

The supported platform matrix is `linux-x64-gnu, linux-arm64-gnu, darwin-x64, darwin-arm64, windows-x64`, matching the official `@ast-grep/cli-*` 0.45.3 packages (Windows ships as `cli-win32-x64-msvc`). A platform outside the matrix fails closed with exit 3 naming the platform and the matrix; musl Linux is unsupported because no musl asset is pinned.

At runtime the main jar selects the native archive explicitly: `FBR_GATES_NATIVE_JAR` when set, otherwise the sibling `fbr-gates-native-<version>-<platform>.jar` next to the main jar, otherwise the embedded asset (development `just package` jars). The selected archive sha256 is verified against the embedded checksums, and a sibling `release-manifest` is verified (digest, gate version, main jar sha256, corpus hash, native and engine hashes) before activation. Commands that do not consume the native engine (`version`, `java-lint`, `error-prone`, `rules list`) run without any native jar. A failed selection or verification preserves the last verified cache untouched. Published assets are available at https://github.com/miueon/fbr-agent-gates/releases. Published versions must never be replaced; repository immutable releases are enabled for future releases.

## Consumer bootstrap and version upgrade

The tracked FBR `lint.sh` pins only `GATE_VERSION`. Change that value and commit to upgrade; revert to roll back. No latest lookup, GH CLI, token, or consumer build is required. The public release URL is derived from the version.

The bootstrap installs the main jar, current-platform native jar and release manifest under `$FBR_GATES_HOME/releases/<version>` (default `~/.cache/fbr-gates/releases/<version>`). Cold installation verifies the manifest version and asset checksums before atomic activation under a concurrent installation lock. Warm dispatch uses the installed files without shell rehashing; runtime verification remains unchanged. Delete the version directory to reinstall. Never reuse a published version for a different candidate; use a separate cache root for local development.

Overrides: `FBR_GATES_HOME`, `FBR_GATES_RELEASE_DIR` (local release copy), `FBR_GATES_DOWNLOAD_BASE_URL`, `FBR_GATES_OFFLINE=1`. The local `tools/lint.sh` forwarder resolves the invoking worktree's tracked root bootstrap.

To publish, bump VERSION and GateVersion.scala together, commit, then push the matching new tag. CI builds and publishes the verified assets once. Consumers upgrade by editing only `GATE_VERSION`.

```bash
# operator-published release assets
java -jar fbr-gates-<version>.jar doctor
java -jar fbr-gates-<version>.jar shape <files>

# or entirely through the pinned bootstrap (recommended for consumers)
<fbr-project>/lint.sh doctor
<fbr-project>/tools/lint.sh shape <files>
```

## Documentation boundary

Planning and execution contracts for this project live in a separate local-only documentation repository that a public clone of this repository does not contain.
That documentation tree is excluded from this repository and its paths never land in code commits.
Maintainers additionally keep a local, gitignored root instruction file; it is never tracked and a clean public clone works without it.
