# A pattern gives one name, or `_`, for each value in the payload (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-XPHR, which waits on Bug KL-JT4F

## What prompted it
For a variant holding two values, `Position(i32, i32)`, the pattern `Position(p)` passes
`klar check`. The interpreter makes `p` a pair of both values; native prints an empty
line. The docs show only `Position(x, y)`.

## What we weighed
- **Refuse one name for several values.** Write `Position(x, y)`, or `Position(x, _)` to
  skip one. Chosen.
- **Let one name hold them all as a tuple.** Shorter, but the reader must look up the
  enum to learn that `p` is a pair. Passing both values on together stays easier.

## What we decided, and why
Refuse it. Philip: "Seems like its implied not explicit, so against the philosohy, right?"

## What it does not settle
The documented form `Position(x, y)` does not parse today (Bug KL-JT4F). It has to work
before the one-name form is refused.
