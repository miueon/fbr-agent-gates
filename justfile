check:
    java scripts/tracker.java check

tracker-check: check

issue-next slug wave:
    java scripts/tracker.java next {{slug}} {{wave}}

roadmap:
    java scripts/tracker.java roadmap

rules-test:
    java scripts/rules-test.java
