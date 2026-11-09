# Phase 1 — Strict Scala 3 generation and safe collection API adoption

status=planned
execution_started=false

Purpose: Strict Scala 3 generation and safe collection API adoption.
Progress: [Phase 1 checklist](phase-1-checklist.md).
This is the producer's own Phase; sm-workflow Phase 6.12 is its consumer.

Planned: 2026-11-09
Consumer: [sm-workflow 6.12-B/C](../../../sm-workflow/docs/phase/phase-6.12.md)
Coordination: [delivery dependencies](../../../sm-workflow/docs/phase/phase-6.12-dependencies.md)
Behavior: [strict Scala contract](../../../sm-workflow/docs/spec/scala-lint-profiles.md#three-stage-strict-scala-3-adoption)

## Scope and observed starting point

Deliver SLP-GEN through the actual Scala 3 generator, initially
`Scala3ClassGeneratorBase` and affected specialized generators. Its
`section_import` already emits `import scala.language.strictEquality`; it also
has a same-type CanEqual emission path. Qualify actual output and fill proven
gaps instead of introducing another generator or editing generated artifacts.

The generator host currently builds with Scala 2.12.18. Generated Scala 3 policy
must not insert Scala 3 imports/options into that host or other language backends.
Identify actual specialized output paths; a passing shared-base fixture does not
prove every generated source has an active import.

## Work and acceptance

The [Phase 1 checklist](phase-1-checklist.md) is the completion
ledger. Its existing delivery IDs and acceptance criteria are retained unchanged.

## Dependencies and boundaries

GEN-01–03 consume the existing target model/Core/CNCF contracts and the selected
compiler policy, not completion of those projects. GEN-04 depends on
[SLP-CORE](../../../goldenport-core/docs/phase/phase-4.md).
Cozy owns CML projection/orchestration and its own emitted Scala; it consumes
this generator delivery rather than duplicating templates. Model owns any
required domain-type instances. Bounded output compilation may be done in an
isolated consumer fixture; it must not add a build cycle from the generator to
its generated consumer or wait for sm-workflow Phase 6.12 closure.

Existing branch/backends, Goals, Sessions, accepted results, histories and repair
counts are preserved. This is a local plan only: no implementation, checkout
repair, generated-source edit, command, publication, commit or chat dispatch.
