# The VM, the interpreter and the REPL stay aligned with native (2026-12-29)

**Decided by:** Philip, 2026-12-29 · **Status:** Decided
**Follows:** 2026-12-22-docs-bind-every-backend.md
**Led to:** PLAN.md KL-4N7D; BACKLOG.md KL-JY8R (the C backend idea)

## What prompted it
Philip approved a split that puts twelve bugs in the VM, the interpreter and the REPL off until
after v0.6.0, and added: "let's keep the the VM, the interpreter or the REPL in alignment with
the native."

## What we weighed
- **Leave the twelve in the general pile of deferred bugs.** Nothing would say when they are
  fixed, and the gap would grow with each native fix.
- **Fix them before v0.6.0.** It would hold up a release whose trial is native only, and Philip
  approved the split in the same message.
- **Aligned from now on, and caught up right after the release.** Chosen.

## What we decided, and why
A change to what Klar programs do lands in every backend that has the feature, in the same pull
request; that includes the fixes that block v0.6.0. The twelve known gaps come first among the
deferred work after the release. The timing is Claude's reading of Philip's message.

## What it does not settle
Whether a C backend is built. Every backend added is one more to keep aligned, so the catch-up
comes before it.
