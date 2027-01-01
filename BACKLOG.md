# Backlog

- KL-ETHX The `later` keyword: `var x: T = later` declares a variable with no value yet, and the compiler refuses any read until every path has set it. When it is built, the 19 `var x: T` lines in docs/ that do not parse today become `var x: T = later`.
  Decided by Philip, not scheduled: docs/decisions/2026-12-23-later-keyword.md. (2026-12-24)
- KL-JY8R A C backend: Klar emits C, so another C compiler (GCC above all) can optimize it. Clang is LLVM too, so it should gain little there; first compile a few benchmarks' hand-written C (PLAN.md KL-9R9J) with both and see whether GCC wins by enough. The C must keep Klar's defined overflow.
  Philip, for after v0.6.0 and the backend catch-up (PLAN.md KL-4N7D). (2026-12-29)
- KL-GFQ8 Have agents check Klar as they write it: teach `docs/AI-GUIDE.md` the loop (write a little, `klar check --partial`, fix, `klar test`), measure whether `klar check` is fast enough to run after every edit, and give its errors a JSON form. The AI-use comparison (PLAN.md KL-Z7JH) could test whether it helps.
  Philip's idea, from scratchpad mail `check-as-you-write`; source: Igor Kudryk's video on the Blood language. (2026-12-29)
- KL-M6PZ Build the docs into the compiler: `klar guide` prints a short table of contents and `klar guide <topic>` one topic as plain text, so an agent with only the binary reads docs that match its version. `klar init` could write an `AGENTS.md` pointing at it. Start from `docs/AI-GUIDE.md`.
  Philip's idea, from scratchpad mail `compiler-built-in-docs`; source: Igor Kudryk's video on the Blood language. (2026-12-29)
- KL-4YF9 A standard-library generational handle (slot index plus generation counter, so a reused slot is caught) whose lookup returns `?T`: the type system then forces the "entity may be gone" check.
  From Misc mail `generational-handle-backlog`; source: Jonathan Blow, "Why Games Use Entity IDs, Not Pointers". (2026-12-04)
- KL-UAUM Working WASI support: `--target wasi` produces a module that runs under a WASI host such as wasmtime, with printing, files, environment variables and the clock going through WASI (`docs/guides/wasm.md` § Future Work). Today it does not link (Bug KL-WNC6).
  Philip, in chat. (2026-12-31)
