# A `match` that misses a case is refused by `klar check` (2026-12-22)

**Decided by:** Philip, 2026-12-22 · **Status:** Decided
**Led to:** Bug 33 (its open question is answered; still deferred)

## What prompted it
A `match` on a three-variant enum that handles two of them passes `klar check` today and
stops at runtime when the third value turns up. Bug 33 recorded this without saying
whether a check was wanted, and the docs are silent.

## What we weighed
- **Refuse it at check.** The program must name every case or end with `_`. Chosen.
- **Allow it, and stop with a clear message at runtime.** The mistake is found only when
  that value turns up.
- **Allow it, and do nothing for a missing case.** The missed case leaves no trace.

## What we decided, and why
Refuse it, as recommended: Klar is meant for AI to write, and a compile error shows the
mistake before the program runs. Existing programs with a gap must add the case or `_`.

## What it does not settle
The wording of the error, and how it treats a `match` on numbers or strings, where only
`_` can cover the rest.
