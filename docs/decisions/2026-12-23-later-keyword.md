# `var x: T = later` declares a variable that must be set before it is read (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** BACKLOG.md KL-ETHX

## What prompted it
Nineteen examples in the docs declare a variable with no value (`var result: string`) and
set it in each branch below. That does not parse: Klar requires a value. Either the docs
or the language had to change.

## What we weighed
- **Change the docs only.** Examples give a starting value, such as `""`. No new syntax,
  but a forgotten branch then silently keeps the made-up value.
- **Allow `var x: T` with no value,** and refuse a read before it is set. It catches the
  forgotten branch, but leaving something out is less explicit than saying so.
- **A keyword that says it.** Same check, and the line states its intent. Chosen, with
  `later` picked over `unset` (could look like a value to compare with) and `deferred`
  (close to `defer`, which means cleanup in Go and Zig).

A rough count of the repository's Klar code found about 185 places that declare and then
set in branches, about 160 of them with a real default and about 25 that set the
variable on every path.

## What we decided, and why
`var x: T = later`. The compiler refuses any read until every path has set the variable.
Philip: "Yeah, catching this scenerio seems worth breaking the one-way rule, perhaps we
could create a keyword that means "needs to be set later" and later is enforced?"

## What it does not settle
When it is built, whether `let` may use it, and whether struct fields may.
