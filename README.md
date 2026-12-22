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

Build outputs are release assets and are never committed.
Versioning is `vMAJOR.MINOR.PATCH`, and every release asset carries a sha256 checksum.
An embedded third-party engine ships with its license notice.
The supported release platform matrix is stated per release, not assumed.

## Documentation boundary

Planning and execution contracts for this project live in a separate local-only documentation repository that a public clone of this repository does not contain.
That documentation tree is excluded from this repository and its paths never land in code commits.
Maintainers additionally keep a local, gitignored root instruction file; it is never tracked and a clean public clone works without it.
