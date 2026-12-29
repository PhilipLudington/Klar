# Match patterns use only `::` (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-W8AW

## What prompted it
Both `Color.Red` and `Color::Red` work in a match pattern. docs/language/enums.md says to
use `.` there, while a value is always made with `::`.

## What we weighed
- **Only `::`.** A variant is written one way everywhere. Chosen.
- **Only `.`,** as the docs say now. One variant would be spelled two ways, depending on
  where it stands.
- **Both.** Against "One way to do things (no syntax aliases)".

A rough count of the repository's Klar code found about 807 pattern lines with `::`, 793
of them in the compiler written in Klar (`selfhost/`), and about 101 with `.`.

## What we decided, and why
Only `::`; `.` in a pattern becomes a check error. Philip: "It feels like :: creates more
clarity?" The docs and the roughly 101 lines change with the fix.

## What it does not settle
Whether a pattern may leave the enum name out (`Red =>`), which is accepted today.
