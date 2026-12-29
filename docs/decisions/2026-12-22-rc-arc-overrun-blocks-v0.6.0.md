# The `Rc.new` / `Arc.new` memory overrun blocks v0.6.0 (2026-12-22)

**Decided by:** Philip, 2026-12-22 · **Status:** Decided
**Follows:** 2026-10-25-v0.6.0-deferral-pullbacks.md
**Led to:** Bug KL-5Z3F; PLAN.md KL-AACA in the v0.6.0 cut set

## What prompted it
A check of `docs/language/enums.md` against the compiler found that `Rc.new` on an enum with a
large payload aborts on Linux. `Rc` is Klar's shared, reference-counted pointer; `Arc` is the
version that is safe across threads. The compiler reserves 8 bytes for any struct or enum put in
one, whatever its real size, and then writes the whole value there. On macOS the program prints
normally and hides the damage.

## What we weighed
- **Fix it before v0.6.0.** The release waits on one more fix. Chosen.
- **Release with it as a known issue.** A trial program that shares a struct through `Rc` or
  `Arc` would corrupt its own memory with no error message.

## What we decided, and why
Asked whether the bug blocks v0.6.0, Philip said: "It does". When Philip answered, the report
covered only `Rc.new` on enums. The same day's check found the same code in `Arc.new`, and the
same overrun for structs, so the one fix covers both.

## What it does not settle
Whether the other native mismatches from the same docs check block v0.6.0.
