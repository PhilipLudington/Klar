# The VM's `inout self` bug waits until after v0.6.0 (2026-12-07)

**Decided by:** Philip, 2026-12-07 · **Status:** Decided
**Led to:** Bug KL-GG8X stays deferred; PLAN.md Phase 1 Known issues task names it

## What prompted it
PR 77 made `let` freeze the whole value (`2026-10-23-let-depth.md`), so the standard
library's Deque, BTreeMap and PriorityQueue now take `inout self` on the methods that
change them. The bytecode VM (`klar run --vm`) fails calls to such methods with a
`TypeError` (Bug KL-GG8X). A side agent asked whether VM support matters for v0.6.0.

## What we weighed
- **Leave it until after v0.6.0 and list it as a known issue.** The VM stops with an error
  rather than giving a wrong answer, and plain `klar run` uses native, which is unaffected.
  Chosen.
- **Fix it before v0.6.0.** The release would wait on a VM change that a native build does
  not need.

## What we decided, and why
Philip: "No, leave it until after v0.6.0". The release is for a native performance trial,
which the VM bug does not touch.

## What it does not settle
When the bug is fixed after v0.6.0.
