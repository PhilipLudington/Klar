# Four more native bugs are fixed before v0.6.0 (2027-01-01)

**Decided by:** Philip, 2027-01-01 · **Status:** Decided
**Follows:** 2026-12-29-which-pilot-bugs-block-v0.6.0.md
**Led to:** PLAN.md v0.6.0 cut set: KL-WV2C, KL-32JK, KL-FENS, KL-2B6B

## What prompted it
Four bugs were found while fixing native method calls (Bug KL-AX5R, PR 108). Claude put each in
the plan as blocking the release, by the tests in the 2026-12-29 record. The list of bugs that
must land before the release is Philip's to approve, so he was asked.

The four:
- **Bug KL-78BJ** — `"{s}"` with a `String` prints a memory address, with no error.
- **Bug KL-3UY2** — a `Path` in a List gets half the room it needs, so `l[0].join("x")` loses `/x`.
- **Bug KL-52BX** — storing a range or a buffered reader or writer in a struct overwrites nearby
  memory.
- **Bug KL-SMC6** — a method call on a generic enum passes `klar check`, then does not build.

## What we weighed
- **All four before the release** — the release waits for four more fixes, and trial programs do
  not hit these bugs. Chosen.
- **Only the `String` and `Path` bugs** — the release comes sooner, with the other two listed as
  known issues.
- **None** — the release comes soonest, with all four listed as known issues.

## What we decided, and why
All four land before v0.6.0. They meet the same tests as the bugs already on the list: three
silently do the wrong thing, and one passes the check and then fails to build.

The two docs checks, KL-BXAS and KL-FU6U, already come after the bugs that block the release
(Philip, 2026-12-29), so they now wait for these four as well.

## What it does not settle
How each bug is fixed. A bug found later is judged on its own.
