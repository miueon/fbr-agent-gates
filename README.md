# fbr-agent-gates

This repository owns the lint gates, their rule corpus, and their distribution.
It is not an application and holds no product code.
Nothing in this repository is installable yet: the CLI consumer experience lands in wave 3, and this README describes no installation that does not exist.
Current state is wave 1: repository contract, tracker tooling, and local maintainer provisioning.

## Target layout

```csv
path,role
rules/,ast-grep rule corpus and rule ledger
engine/,imported engine sources during wave 2
modules/,absorbed engines and the CLI from wave 3
native/,downloaded engine assets; gitignored, never committed
scripts/,JDK-only tooling
docs/,local-only documentation repository; excluded from this repository and never committed here
```

## Ownership boundary

During waves 1 and 2, `fbr-project` remains the runtime consumer of these gates and the source of the pinned, frozen reference revision.
After the wave 3 cutover (issue 015), `fbr-project` keeps its original lint sources in place as a long-term read-only reference and adds only a version-pinned bootstrap as the default entrypoint; those originals are never deleted, moved or overwritten.
The Gates repository is the distribution authority after the cutover.

## Gate

Every change runs the gate named by its owning issue, and `java scripts/tracker.java check` once issue 003 lands it.
`just rules-test` joins the gate set once issue 007 lands it.
A change that cannot run a gate reports that gate as not run, with the reason.

## Commit convention

Code commits carry exactly one issue-number subject prefix, or the MAINT maintenance prefix for bounded owner-directed maintenance, plus Worker-Session and Maintainer-Session trailers.
Application-repository tracker keys never appear in this repository's commits.

## Release artifact policy

Build outputs are release assets and are never committed. `just release-assets` produces the `dist/` directory (gitignored) from a clean checkout with pinned tools (just 1.34.0, Bleep 1.0.0-RC2, coursier 2.1.24, JDK 25). The release workflow (`.github/workflows/release.yml`) runs the same verb on pull requests as a dry run and publishes only on a `v*` tag whose number matches the repository `VERSION` file (`0.1.0`, tag `v0.1.0`); a mismatched tag fails before any asset is produced.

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

```bash
# operator-published release assets (URL pending operator decision)
java -jar fbr-gates-<version>.jar doctor
java -jar fbr-gates-<version>.jar shape <files>
```

## Documentation boundary

Planning and execution contracts for this project live in a separate local-only documentation repository that a public clone of this repository does not contain.
That documentation tree is excluded from this repository and its paths never land in code commits.
Maintainers additionally keep a local, gitignored root instruction file; it is never tracked and a clean public clone works without it.
