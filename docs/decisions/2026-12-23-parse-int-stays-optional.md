# `parse_int` returns `?i64`, and file examples use `fs_read_string` (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug 11 (its direction is settled), Debt KL-RFBT

## What prompted it
The docs' error-handling examples call `parse_int(…)?` as if it returned a `Result`, and
read files with `read_file`. The compiler's `parse_int` returns `?i64`, the standard
library's `stdlib/string.kl` declares it as a `Result`, and `read_file` does not exist.

## What we weighed
- **Keep `parse_int` as `?i64`** and change the docs and `stdlib/string.kl`. The compiler
  and the HTTP modules already use this form. Chosen.
- **Change it to a `Result`.** A failure could say why (empty text, a number too big), but
  the compiler and every caller change.

For files, the docs can use the real `fs_read_string`, or the language can gain a
`read_file` alias. Philip was shown the first and did not object.

## What we decided, and why
`parse_int` stays `?i64`, as recommended: it already works, real code uses it, and a parse
usually fails for the obvious reason, so a `Result` would add little. No `read_file` alias is added, which keeps to "One way to do things (no syntax aliases)".

## What it does not settle
Whether `parse_float` and other parsing functions need the same look.
