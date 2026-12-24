# An enum cannot use the same variant name twice (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-XDWD

## What prompted it
`enum Color { Red, Red }` passes `klar check`, and the docs say nothing about it.

## What we weighed
- **Refuse it at check.** Chosen.
- **Keep allowing it.** The second one can never be matched by name.

## What we decided, and why
Refuse it, as recommended: the second variant is never useful, and Klar already refuses
repeated names for variables in one scope, traits and methods.

## What it does not settle
Nothing further.
