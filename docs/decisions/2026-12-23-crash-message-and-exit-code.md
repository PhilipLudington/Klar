# A crash prints what went wrong and exits with one fixed code (2026-12-23)

**Decided by:** Philip, 2026-12-23 · **Status:** Decided
**Led to:** Bug KL-YT4V

## What prompted it
The docs say `!` on an empty optional "panics" without saying what that looks like. Native
prints nothing and dies on a trap (exit 132 on Linux); the VM and the interpreter print
an error and exit 1, a code a program may also return on purpose.

## What we weighed
- **A message and a code of its own.** Every backend prints what went wrong and exits
  with one code used only for crashes. Chosen.
- **A message and exit 1.** Simpler, but a crash looks like an ordinary failure.
- **A message only.** Native gains the message; the exit codes stay different.

## What we decided, and why
A message and a code of its own, the same on native, the VM and the interpreter, as
recommended. People see what went wrong, and scripts and AI tools can tell a crash from a
program that chose to report failure. Tests that expect 132 change with the fix.

## What it does not settle
The number (Rust's 101 was given as an example), the exact wording, and whether the message names
the source line.
