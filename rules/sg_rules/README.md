# AST-Grep FP Anti-Pattern Rules

Enforces FP-NATIVE DIRECTIVE from `/CLAUDE.md`: pure functional programming paradigm, imperative logic forbidden.

**Pragmatic**: `while`/`do-while` stay WARNING because a conventional loop is sometimes the honest shape where a Stream encoding would obscure genuinely sequential or effectful control flow. That exception is narrow and argued per site. Stream (`map`/`flatMap`/`reduce`/`collect`/`Stream.iterate`) and `IntStream` remain the default for transformations, folds, recurrence, and bounded indexed iteration. Recursion is not an alternative to a loop: Java has no TCO, and the Error Prone rule `no-production-recursion` fails it outright.

## Relationship to CLAUDE.md FP Constraints

CLAUDE.md qualifies FP constraints with "in non-trivial logic." These sg rules are intentionally strict because
ast-grep cannot distinguish trivial from non-trivial. When sg flags a trivial loop, use
`sg scan --rule <rule>.sg.yaml <file> --update-all` to auto-fix it. The CLAUDE.md qualifier is for human judgment in
review; sg enforces mechanically.

## Rules

### FP + exception policy rules (6 ERROR / 4 WARNING / 2 HINT / 1 DISABLED)

1. **no-traditional-for-loop** ERROR - Use `Stream`/`IntStream.range()` not `for(int i=0;...)`
2. **no-while-loop** WARNING - Prefer `Stream.iterate(seed, next)` / `Stream.iterate(seed, hasNext, next)` for recurrence and state progression; a conventional loop only for genuinely sequential/effectful control flow
3. **no-do-while-loop** WARNING - Same preference; a guaranteed first iteration is the `Stream.iterate` seed, not a reason to keep the loop
4. **no-increment-decrement** ERROR - Use `i + 1` not `i++`
5. **no-null-return** ERROR - Use `Optional<T>` not `return null;` (has auto-fix)
6. **no-mutable-accumulator** ERROR - Use `stream().collect()` not mutable list in loop
7. **no-boolean-flag-state** ERROR - Use sealed types/enums not boolean state machines
8. **no-early-return-control-flow** WARNING - Flag `if/else` return trees; ordinary guard clauses are OK
9. **no-early-return-in-stream-lambda** WARNING - Flag `if/return` control flow inside Stream callback block lambdas
10. **no-adjacent-stream-map** HINT - Advisory smell rule for adjacent `.map(...).map(...)` in pipelines clearly rooted in `stream()` / `Stream.*`; syntax-only and intentionally excludes `Optional`
11. **no-adjacent-stream-filter** HINT - Advisory smell rule for adjacent `.filter(...).filter(...)` in pipelines clearly rooted in `stream()` / `Stream.*`; syntax-only and intentionally excludes `Optional`
12. **no-instinct-fallback-exception** ERROR - Forbid instinctive JDK fallback exceptions in production `src/main`; use core-ng or local coded exceptions instead
13. **no-exception-control-flow** DISABLED - ast-grep cannot parse multi-line catch patterns; keep this separate from `no-instinct-fallback-exception`, which bans direct `throw new RuntimeException/IllegalStateException/IllegalArgumentException/UnsupportedOperationException`

### Parameter mutation is not an ast-grep rule

`no-parameter-mutation` is symbol-aware and lives in Error Prone local (`tools/ErrorProneLocal.scala`, `NoParameterMutation`), because reassigning a formal parameter and reassigning an ordinary local are the same syntax to ast-grep. The coarse ast-grep twin was retired: it rejected normal local reassignment and pushed production code into lint-evasion holder classes.

The rule remains: formal parameter reassignment and mutator calls on a parameter receiver are forbidden. Ordinary local reassignment is not parameter mutation and stays legal, especially where it makes genuinely sequential or effectful control flow clearer. Pure collection transformation still prefers Stream/`collect`/`reduce`. See `tools/ERROR_PRONE_QUICKREF.md`.

### Production recursion is not an ast-grep rule

`no-production-recursion` is symbol-aware and lives in Error Prone local (`tools/ErrorProneLocal.scala`), because recursion is a call-graph property ast-grep cannot resolve. It fails direct and tail recursion; it never flags `map`/`flatMap`/`reduce`/`collect`/`Stream.iterate`/`IntStream`. See `tools/ERROR_PRONE_QUICKREF.md`.

### Current motivating hits for `no-instinct-fallback-exception`

- `backend/configuration-service/src/main/java/app/configuration/service/agent/AgentConverter.java:163` - `IllegalStateException` in an enum/default branch
- `library/map-library/src/main/java/app/map/mapbox/service/MapBoxBaseClient.java:33` - `RuntimeException(e)` checked-exception wrapper
- `integration/deliverect-crawler-service/src/main/java/app/deliverectcrawler/service/LoginService.java:56` - `UnsupportedOperationException` used for an unsupported business path

### Shape constraint rules (7 ERROR / 26 WARNING)

These rules enforce "where things live" (package/module shape constraints). They started as WARNING to avoid breaking existing modules; the `*-service-interface` contract-only set is now ERROR because zero violations exist across the 2300 interface-module sources and each predicate has a proven legitimate counterexample behind its current scope. Everything else stays WARNING and upgrades only rule by rule.

1. **shape-kafka-handler-outside-kafka-package** - Kafka handler must be under a `.kafka` package
2. **shape-controller-outside-controller-package** - Controller must be under a `.controller` package
3. **shape-mongo-collection-outside-domain-collection-package** - `@Collection` must be under `.domain.collection`
4. **shape-mysql-table-outside-domain-folder** - `@Table` must be under `.domain...`
5. **shape-mysql-table-under-domain-subpackage** - `@Table` should live directly under `.domain` (not `.domain.view/.domain.inner/...`)
6. **shape-forbid-kakfa-package-typo** - Forbid `.kakfa` typo in package declarations
7. **shape-service-interface-forbid-inject** ERROR - Forbid `@Inject` / `Inject` import under `*-service-interface`
8. **shape-service-interface-forbid-kafka-handler** ERROR - Forbid Kafka handlers under `*-service-interface`
9. **shape-service-interface-forbid-controller** ERROR - Forbid Controllers under `*-service-interface`
10. **shape-service-interface-forbid-storage-imports** ERROR - Forbid storage-access imports (`db`/`mongo` beyond the enum-value annotations, `redis`, `cache`) under `*-service-interface`; `core.framework.db.DBEnumValue` and `core.framework.mongo.MongoEnumValue` stay legal because contract enums legitimately carry serialization metadata
11. **shape-service-interface-forbid-domain-entity-annotations** ERROR - Forbid `@Table/@Collection` under `*-service-interface`. Residual: a same-simple-name custom annotation would also match, because ast-grep compares the annotation name syntactically
12. **shape-service-interface-forbid-controller-import** ERROR - Forbid the `core.framework.web.Controller` import under `*-service-interface`; the broader `core.framework.web.*` form is deliberately not matched because interface modules legitimately import `core.framework.web.service.*`
13. **shape-service-interface-forbid-kafka-handler-import** ERROR - Forbid the `core.framework.kafka.MessageHandler` import under `*-service-interface`
14. **shape-webserviceimpl-forbid-db-imports** - Forbid MySQL DB imports under `*WebServiceImpl`
15. **shape-webserviceimpl-forbid-contract-annotation-imports** - Forbid HTTP contract annotation imports under `*WebServiceImpl`
16. **shape-webserviceimpl-forbid-storage-imports** - Forbid DB/Mongo/Redis/Cache imports under `*WebServiceImpl`
17. **shape-webserviceimpl-forbid-inject-storage-types** - Forbid `@Inject` Repository/Database/MongoCollection/Redis/Cache under `*WebServiceImpl`
18. **shape-web-package-forbid-database-import** - Forbid `Database` import under `...web...` (excluding `...web.controller...`)
19. **shape-web-package-forbid-storage-imports** - Forbid Repository/Database/MongoCollection/Redis/Cache imports under `...web...` (excluding `...web.controller...`)
20. **shape-property-annotation-forbidden-in-domain** - Forbid `@Property` usage under `...domain...`
21. **shape-column-projection-must-be-in-domain-view** - Projection (`@Column` without `@Table`) must be under `...domain.view...`
22. **shape-column-projection-class-name-must-end-with-view** - Projection (`@Column` without `@Table`) class name must end with `View`
23. **shape-builder-must-be-under-service-builder** - `*Builder` must be under `...service.builder...`
24. **shape-client-must-be-under-client-package** - `*Client` must be under `...client...`
25. **shape-converter-must-be-under-service-package** - `*Converter` should be under `...service...`
26. **shape-exception-must-be-under-exception-package** - `*Exception` must be under `...exception...`
27. **shape-service-forbid-thin-service-relay** - Advisory smell rule for one-line relays that only rename parameters into an injected dependency (service, repository, collection, client) with no visible owned semantics. Live enforcement of this id is the JavaLint rule of the same id, which now covers any injected dependency; this ast-grep twin currently reports 0 hits across 1149 production `*Service.java` files, so the duplicate id is pre-existing drift pending a hygiene decision
28. **shape-service-forbid-trivial-converter-wrapper** - Advisory smell rule for private one-line converter forwarding helpers inside `*Service` classes
29. **shape-kafka-impl-forbid-message-contract-definitions** - Forbid `*Message/*RequestMessage/*Topics` definitions under implementation `...kafka...`
30. **shape-service-interface-kafka-contracts-forbid-methods** WARNING - Forbid methods/constructors under `*-service-interface/**/kafka/**`. Deferred from promotion: a private constants constructor and a static factory are legitimate contract shapes, so the predicate needs narrowing first
31. **shape-forbid-package-typos** - Forbid typo packages like `.contoller` / `.serivce`
32. **shape-webservice-must-be-under-api-package** - A `*WebService` interface must live directly in its `api` package (`app.<module>.api`), not in a domain sub-package (`api.<domain>`); DTOs stay in `api/<domain>`
33. **shape-enum-constant-list-format** - Enum constants must not be separated by blank lines; each annotation sits directly above its constant

### Advisory taste rules (1 WARNING / 1 HINT)

Advisory only: these name a smell and the decision question, and never prescribe a mechanical rewrite. A finding is a review prompt, not a gate failure.

- **shape-forbid-computation-in-persisted-document** WARNING - flags a method inside a core-ng `@Collection`/`@Table` class whose body contains a loop (`for`/`while`/`do`). Calculation living on a document cannot be reused by callers that never load it and diverges silently when the stored shape changes. Coverage limit: it only sees loop bodies, so arithmetic or stream-based aggregation on a document is not detected; `equals`/`hashCode`/`toString`/`compareTo` are excluded. The decision question is whether the expression is the document's own value semantics over its own fields or business calculation that belongs to a service
- **no-single-letter-semantic-local** HINT - flags a local declared with a one-letter name, excluding positional conventions `i`, `j`, `k`, `n`, `x`, `y`. Coverage limit: it inspects local declarations only, so single-letter parameters, lambda parameters and fields are not covered, and it cannot tell a genuinely positional value from a domain value it merely failed to name

### Current motivating hits for the two rules above

`shape-webservice-must-be-under-api-package` (3 files, all server-side contracts in a domain sub-package; core-ng `api().client(...)` contracts live outside `api` and are not flagged):

- `backend/product-service-interface/src/main/java/app/product/api/item/BOItemDraftWebService.java`
- `backend/product-service-interface/src/main/java/app/product/api/menudraft/BOMenuDraftWebService.java`
- `integration/ai-marketing-integration-service-interface/src/main/java/app/aimarketingintegration/api/questionnairelocation/QuestionnaireLocationWebService.java`

`shape-enum-constant-list-format` (9 files): `backend/alert-service/.../domain/Trigger.java`, `backend/tenant-service-interface/.../api/subscription/SubscriptionServiceStatusView.java`, `frontend/merchant-site-interface/.../api/tenantsubscription/ServiceStatusAJAXView.java`, `frontend/operation-assistant-api-interface/.../api/gbp/{GBPDailyMetricOperationView,ListGBPReviewOperationResponse}.java`, `frontend/operation-assistant-api-interface/.../api/influencer/{InfluencerTaskStatusOperationView,TaskRecordStatusOperationView}.java`, `integration/influencer-integration-service-interface/.../api/influencer/{InfluencerTaskStatusView,TaskStatusView}.java`

## Usage

**Scan (single rule)** (safe): `sg scan --rule sg_rules/<rule>.sg.yaml path/to/files`
**Scan (many rules)**: `for f in sg_rules/*.sg.yaml; do sg scan --rule "$f" path/to/files; done`
**Fix** (task-scoped only): `sg scan --rule sg_rules/<rule>.sg.yaml path/to/file --update-all`

**Escalate** (when ready): upgrade a rule to ERROR, e.g. `sg scan --rule sg_rules/shape-kafka-handler-outside-kafka-package.sg.yaml --error=shape-kafka-handler-outside-kafka-package path/to/files`

**Task-aware workflow**: Check `.claude/state/current_task.json` → only scan/fix files in task scope → never auto-fix entire codebase

## Creating Rules

1. Unique kebab-case ID → save to `sg_rules/<id>.sg.yaml`
2. Set severity: ERROR (hard violations), WARNING (guidelines), or HINT (advisory smell checks)
3. Test: `sg scan --rule sg_rules/<id>.sg.yaml` → verify zero false positives
4. Add `fix:` block if auto-fix is safe

See `/CLAUDE.md` for FP-NATIVE DIRECTIVE and [ast-grep docs](https://ast-grep.github.io/)
