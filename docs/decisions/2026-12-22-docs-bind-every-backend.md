# Native, the VM and the interpreter must all do what the docs say (2026-12-22)

**Decided by:** Philip, 2026-12-22 · **Status:** Decided
**Follows:** 2026-10-23-spec-conformance.md
**Led to:** Bugs KL-KG8W, KL-KG9M, KL-N2YF, KL-NRPG, KL-PBUV, KL-PKNP, KL-PZJE, KL-R76K, KL-SVHU, KL-TF5C, KL-UT9Q

## What prompted it
The first three docs pages of the conformance sweep (PLAN.md KL-FU6U) found that much of
what works natively fails on the bytecode VM (`klar run --vm`) or in the interpreter:
`for` loops, enum values, `List`, matching on `Some`. The docs do not say that a feature
needs the native backend, and the installation page says that without LLVM
"All features work except `klar build`".

## What we weighed
- **Native only.** The docs describe native, and get a note on what the other two lack.
  Least work, and the option recommended to Philip.
- **All three.** A docs rule holds everywhere, so each gap is a bug. Chosen.
- **Native and the interpreter.** The VM would be marked as partial.

## What we decided, and why
All three. Philip chose this over the recommended option and gave no further reason. Each
failure off native is filed as a bug instead of being written into the docs as an exception.

## What it does not settle
When the gaps are fixed. They are deferred until after v0.6.0, as the VM's `inout self`
bug was (2026-12-07-vm-inout-self-after-v0.6.0.md).
