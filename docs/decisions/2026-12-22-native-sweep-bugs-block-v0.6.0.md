# Five more native bugs from the docs check block v0.6.0 (2026-12-22)

**Decided by:** Philip, 2026-12-22 · **Status:** Decided
**Follows:** 2026-12-22-rc-arc-overrun-blocks-v0.6.0.md
**Led to:** Bugs KL-AX5R, KL-CAZP, KL-AUEV, KL-56AA, KL-D9NH; PLAN.md KL-PCCF, KL-9QDB,
KL-VSFN, KL-385A in the v0.6.0 cut set

## What prompted it
The cloud check of the control flow, error handling and enums pages found six bugs in native
builds. Philip had already ruled that the `Rc.new` / `Arc.new` memory overrun blocks the
release. That left five:
- a method called directly on an enum value, or on another call's result, gives 0;
- an enum passed to a generic function with a trait requirement gives 0 or fails to build;
- printing the value inside a generic enum crashes;
- a `for` loop ending at exactly the largest `i32` never stops;
- looping over a map with one tuple variable passes `klar check`, then fails to build.

## What we weighed
- **All five block.** The release waits for every one. Chosen.
- **Only the first three block.** They crash or can give a wrong answer in code a trial program
  could plausibly contain. The last two are rarer or fail visibly, and would have gone in the
  release's Known issues. This was the recommendation.
- **None block.** All five would have been Known issues, silent wrong answers included.

## What we decided, and why
Philip: "All five block". Philip gave no further reason.

## What it does not settle
Whether the problems the same check found in the VM, the interpreter and the REPL matter for
v0.6.0, and what the docs should say where they and the compiler disagree.
