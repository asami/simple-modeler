# Phase 1 checklist — Strict Scala 3 generation and safe collection API adoption

status=planned

Plan: [Phase 1](phase-1.md).
Owner: SimpleModeler development.
The original delivery IDs and criteria are preserved. All items remain OPEN.

## Stage: Producer delivery

Stage Status:
- Current status: OPEN
- Owner: SimpleModeler development
- Update rule: Retain actual generator and generated-consumer evidence.
- Closure basis: GEN-01–GEN-05 below; existing source is not new acceptance.

- [ ] GEN-01: Inventory shared/specialized Scala 3 output and retain active
      strictEquality imports for the selected scope; preserve other backends.
      Require explicit braces for structural definitions/composition and permit
      indentation only in terminal implementation expressions, following the
      consumer's NoStructuralIndentation contract. Qualify generated tokens and
      structure as well as compilation; fix the generator, not managed files.
- [ ] GEN-02: Qualify bounded/derived same-type CanEqual and valid generated
      comparisons using real output compiled with the accepted target compiler
      policy. Reject incompatible ID/value comparisons; do not use Any widening,
      universal CanEqual, equals substitution or disabling strictEquality.
- [ ] GEN-03: Return the strict-output subset to Cozy as an early accepted
      handoff with exact generator revision/coordinates, output scopes and
      compilation evidence. This B handoff does not wait for Core collection APIs.
- [ ] GEN-04: After accepted SLP-CORE, emit the actual safe extensions only at
      generated collection operations whose equality/identity meaning is known.
      Use receiver-preserving imports/API and qualify sibling-ID rejection,
      missing IDs and declared ordering/duplicate semantics. If no such generated
      operation exists, provide that inventory and an actual output-consumer
      example; do not invent production membership logic for a demonstration.
- [ ] GEN-05: Return the C adoption handoff with relevant generator tests,
      generated compilation results, independent review, actual API/dependency
      versions and publication/source-selection status.
