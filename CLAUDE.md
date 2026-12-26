# Klar

An application language built for AI code generation: no ambiguity, no surprises. The compiler is
Zig 0.16 with an LLVM 21 backend.

## Build and test

- Build with `./run-build.sh`; test with `./run-tests.sh`. Not `zig build`: the wrappers write the
  result files AirTower reads. One suite: `./scripts/run-<suite>-tests.sh`.
- `LLVM_PREFIX` must point at LLVM 21.
- Try a program with `./zig-out/bin/klar run file.kl`. Add `--vm` or `--interpret` for the other
  backends. `check` type-checks only. Scratch files go in `scratch/` (gitignored).
- CI runs nightly on `main`, never on pull requests, so run the full suite before opening one.

## Rules

- A language change covers the parser, the checker and all three backends (native, VM,
  interpreter), with tests in `test/native/` or `test/check/`.
- Fix a bug by committing a failing test first.
- Never push to `main`; one branch and one pull request per change.

## Where things are

- Writing Klar code: `MEMORY.md` is the full language reference. Generics are `List#[T]`.
- Why the language is the way it is: `docs/PHILOSOPHY.md`, `DESIGN.md`, `docs/decisions/`.
- What is next: `PLAN.md`. Known bugs: `BUG.md`. Both are long; search them, don't read them whole.
