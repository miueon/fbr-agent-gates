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

At runtime the main jar selects the native archive explicitly: `FBR_GATES_NATIVE_JAR` when set, otherwise the sibling `fbr-gates-native-<version>-<platform>.jar` next to the main jar, otherwise the embedded asset (development `just package` jars). The selected archive sha256 is verified against the embedded checksums, and a sibling `release-manifest` is verified (digest, gate version, main jar sha256, corpus hash, native and engine hashes) before activation. Commands that do not consume the native engine (`version`, `java-lint`, `error-prone`, `rules list`) run without any native jar. A failed selection or verification preserves the last verified cache untouched. The download URL is an operator decision: this repository currently has no git remote, so no URL is advertised yet; once published, assets land at the GitHub Release for the tag and `sha256sum -c SHA256SUMS` must pass before use.

## Consumer bootstrap and pin upgrade

`fbr-project` carries a tracked `lint.sh` bootstrap plus a local (gitignored) `tools/lint.sh` forwarder. The bootstrap requires only a JDK, `sha256sum`/`shasum`/`openssl`, and curl or wget. Its whole trust surface is two constants at the top of the file:

```sh
GATE_VERSION="0.1.0"
MANIFEST_DIGEST="<sha256 of the release-manifest canonical serialization>"
```

Everything else is verified against those two values: a release copy is the pinned release exactly when its `release-manifest` hashes to `MANIFEST_DIGEST`; the manifest then binds the main jar and every platform native jar by sha256. There is no latest-version resolution and no untrusted manifest. The legacy multi-hash pin block (one `MAIN_SHA256` plus per-platform `NATIVE_SHA256_*` constants) is gone; upgrading never rewrites hashes by hand.

Behavior:

- **Cache identity.** Verified release files are cached once per immutable release identity under `$FBR_GATES_HOME` (default `~/.cache/fbr-gates`) at `releases/<version>-<manifest digest>`. Two builds sharing a version string never share or collide on a cache entry; a new release identity is a new directory.
- **Concurrent first use.** The first process wins an exclusive `mkdir` lock (`.lock.<identity>` with a pid file, stale-lock takeover when the owning pid is gone), populates a sibling staging directory (`.staging.<identity>.<pid>`), verifies the trio there, removes any stale or partial entry, and atomically renames the staging directory into place; concurrent launches either wait for a verified entry or take over a dead process's lock, and a corrupt or partial entry is replaced wholesale, never partially activated.
- **Fail closed.** Any missing, mixed, corrupt or mismatched asset exits 3 before `java` runs, printing expected vs actual sha256. Nothing falls back to a PATH binary.
- **No consumer-side build.** The bootstrap never compiles anything; it only verifies and dispatches.
- **Selective native resolution.** The shell resolves the complete release trio (main jar, this platform's native jar, manifest) and the JVM still runs non-native commands (`version`, `java-lint`, `error-prone`, `rules list`) without opening the native archive; per-command selective download in shell would duplicate the CLI's command grammar (`AssetResolver.nativeAssetCommands`) in a second language for one download of a few MB, so the simpler complete-bundle-per-identity choice is deliberate.

Environment variables: `FBR_GATES_HOME` (cache root), `FBR_GATES_RELEASE_DIR` (local release copy to install from), `FBR_GATES_DOWNLOAD_BASE_URL` (operator-set release base URL; refused when unset rather than guessed), `FBR_GATES_OFFLINE=1` (never download).

Invocation: run `<repo>/lint.sh` from the repository root or `<repo>/tools/lint.sh` from anywhere; the forwarder resolves the logical invoking directory (without dereferencing a symlinked `tools/`), verifies the physical match and the tracked root `lint.sh`, and dispatches the calling checkout's own pin, so in a linked worktree whose `tools/` is a symlink to the canonical checkout the calling worktree's pin is what runs.

### Upgrading the pin

```bash
# from a verified release copy (local dist/ or an unpacked release download)
node /path/to/fbr-agent-gates/scripts/pin-upgrade.mjs \
  --release /path/to/release-dir \
  --lint-sh /path/to/fbr-project/lint.sh
```

The tool verifies the release copy itself (manifest digest, main jar and every platform native jar sha256) before touching the pin, then rewrites exactly the two pin lines. Review the one-line diff and commit; reverting that commit rolls back. A URL argument is refused by design: downloading is the bootstrap's job, and the tool never resolves a latest version. The upgrade tool is deterministic: the same release directory always produces the same two-line diff.

### First hosted release (operator)

```bash
# 1. bump VERSION and GateVersion.scala together (root-bleep refuses a mismatch)
# 2. commit, then tag exactly once; the workflow builds and publishes
git tag v<new-version> && git push origin v<new-version>
# 3. the GitHub Release for the tag carries: main jar, 5 native jars,
#    SHA256SUMS, NOTICE, release-manifest
# 4. set the consumer-facing base once, operator-approved:
#    FBR_GATES_DOWNLOAD_BASE_URL=https://github.com/<org>/<repo>/releases/download/v<new-version>
```

Then every consumer upgrades by running `scripts/pin-upgrade.mjs` as above and committing the two-line pin change in `fbr-project`. Until the operator publishes, consumers use `FBR_GATES_RELEASE_DIR` pointing at a local `dist/`.

```bash
# operator-published release assets (URL pending operator decision)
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
