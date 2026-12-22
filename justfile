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
