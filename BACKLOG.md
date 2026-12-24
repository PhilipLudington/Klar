# Backlog

- KL-ETHX The `later` keyword: `var x: T = later` declares a variable with no value yet, and the compiler refuses any read until every path has set it. When it is built, the 19 `var x: T` lines in docs/ that do not parse today become `var x: T = later`.
  Decided by Philip, not scheduled: docs/decisions/2026-12-23-later-keyword.md. (2026-12-24)
- KL-4YF9 A standard-library generational handle (slot index plus generation counter, so a reused slot is caught) whose lookup returns `?T`: the type system then forces the "entity may be gone" check.
  From Misc mail `generational-handle-backlog`; source: Jonathan Blow, "Why Games Use Entity IDs, Not Pointers". (2026-12-04)
