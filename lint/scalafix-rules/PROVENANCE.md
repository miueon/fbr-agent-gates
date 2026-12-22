# Vendored Scalafix rules — provenance

Two rule sources in `src/main/scala/fix/` are vendored verbatim from the
workshop-scalafix-rules repository; the remaining files in that package are
Gates-owned.

| file | origin |
|---|---|
| `NoStdlibOptionEither.scala` | workshop-scalafix-rules@f819e44314a197572084b53b80c41449618b6c6b `src/main/scala/fix/NoStdlibOptionEither.scala`, sha256 `e3f26d5bb585a042123eb05768141faf1c095658f048d9b66ee702f5b32f2bc0` |
| `RepoLintRuleSupport.scala` | workshop-scalafix-rules@f819e44314a197572084b53b80c41449618b6c6b `src/main/scala/fix/RepoLintRuleSupport.scala`, sha256 `22b2186be2aeb98a3c1b2c67b29f865ec0eefa74ab05d239c089f04140b19697` |

License status: none declared upstream (no LICENSE or copyright text exists
in workshop-scalafix-rules@f819e44). These copies are made under the
operator's explicit reuse directive (Gates issue 018 maintainer ruling,
2026-12-22) for this private, undistributed repository. This note records
that basis; it does not claim a license grant.

Vendoring ruling (same steer): only these two files were copied. The other
workshop rules were not copied, and no other workshop source was taken.
Mechanical compile adaptations against scalafix 0.14.7, if any, are recorded
in the issue 018 receipt; logic changes require a new ruling.

Gates-owned rules in this module (`NoLegacyTry`, `NoCatsEffect`) are fresh
code written for issue 018, modeled on the vendored rule's symbol-matching
approach and reusing `RepoLintRuleSupport` helpers.
