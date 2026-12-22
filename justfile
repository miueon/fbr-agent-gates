check:
    java scripts/tracker.java check

tracker-check: check

issue-next slug wave:
    java scripts/tracker.java next {{slug}} {{wave}}

roadmap:
    java scripts/tracker.java roadmap

rules-test:
    java scripts/rules-test.java

compile:
    node scripts/root-bleep.mjs compile engine rules cli

test-suite project suite:
    node scripts/root-bleep.mjs test {{project}} --only {{suite}}

package:
    node scripts/root-bleep.mjs package

release-assets:
    node scripts/root-bleep.mjs release-assets

# Non-mutating strict self-lint (any diagnostic or tool failure exits nonzero).
# Usage: just lint [full] | just lint changed --base <ref> | just lint <path>...
lint *args="full":
    node scripts/lint.mjs lint {{args}}

# Mutating: format owned Scala sources only (scalafmt write). No rewrites.
fmt:
    node scripts/lint.mjs fmt
