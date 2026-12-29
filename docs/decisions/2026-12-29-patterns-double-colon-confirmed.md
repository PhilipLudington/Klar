# Match patterns use only `::`, confirmed (2026-12-29)

**Decided by:** Philip, 2026-12-29 · **Status:** Decided
**Follows:** 2026-12-23-patterns-use-double-colon.md
**Led to:** Bug KL-W8AW; PLAN.md KL-7JXU

## What prompted it
The 2026-12-23 record rests on a question of Philip's, "It feels like :: creates more
clarity?", and not on a plain yes. Philip was asked again before that record merged.

## What we weighed
- **Only `::`.** A variant is written the same way when it is made and when it is matched. Chosen.
- **Only `.`,** as the docs say today. About 807 lines would change, and a variant would be
  spelled two ways.
- **Both.** Against "one way to do things".

## What we decided, and why
Only `::`. Philip picked that option when asked directly. The earlier record stands as written.

## What it does not settle
Whether a pattern may leave the enum name out (`Red =>`), which is accepted today.
