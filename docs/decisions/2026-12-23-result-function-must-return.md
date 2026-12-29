# A `Result` function must return `Ok` or `Err` on every path (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-WDUT

## What prompted it
`klar check` accepts a function returning `Result#[T, E]` that can reach its end with no
`return`. Natively the caller then gets whatever was in memory. The docs say that a `?T`
function returns `None` in that case, and say nothing about `Result`.

## What we weighed
- **Refuse it at check.** Every path must return `Ok(…)` or `Err(…)`. Chosen.
- **Allow it, and stop with a clear message at runtime.** The mistake is found only when
  the program reaches it.

A default like `?T`'s was not an option: an `Err` needs a reason that nobody wrote.

## What we decided, and why
Refuse it, as recommended. It follows PHILOSOPHY.md's "No implicit behavior (returns,
conversions, coercions)" and matches 2026-12-22-match-must-cover-every-case.md. The `?T`
rule stays as documented, since `None` is the one value it could mean. Functions with a
plain return type were already settled by docs/language/functions.md ("All return values
must be explicit"), and the same check covers them.

## What it does not settle
How the check treats a function that ends in an endless loop or a `panic`.
