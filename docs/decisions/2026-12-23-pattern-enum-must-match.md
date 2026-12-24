# A match pattern must name the enum being matched (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-WRV9

## What prompted it
With `enum Color { Red, Green }` and `enum Fruit { Apple, Red }`, a `match` on a `Color`
accepts the pattern `Fruit.Red`. Native never matches it and the interpreter does, so one
program gives two answers.

## What we weighed
- **Refuse it at check.** Chosen.
- **Allow it, going by the variant's name alone.** The enum name in the pattern would then
  mean nothing.

## What we decided, and why
Refuse it, as recommended: a wrong enum name is almost surely a mistake, and the line
should mean what it says.

## What it does not settle
Whether a pattern may leave the enum name out (`Red =>`), which is accepted today.
