# Klar — Implementation Plan
<!-- format: plan 1 -->

## Overview

Klar is the AI-native application language: one checker, three backends (tree-walking
interpreter, bytecode VM, LLVM native), design in [DESIGN.md](DESIGN.md). The previous
plan — the Lodex stdlib infrastructure plan, Phases 0–6 — completed on 2026-03-05 and was
removed (`b854828`; it is in git history). This plan starts from the defect backlog that
the 2026-09-03/04 review and audit runs produced: `BUG.md` Bugs 5–13 from the `/qa-review`
fixture runs and Bugs 15–59 from the `/qa-audit --calibrate klar-e7b54e7` run
(report: `~/.claude/qa-reviews/Klar/audit/2026-09-04/qa-audit-report.md`).

Current status: Next Up queue populated (2026-09-04); Phase 0 not started; Phase 1
(stable v0.6.0 for an external performance trial) added 2026-10-17, cut set
chosen 2026-10-17 (the "v0.6.0 cut set" group at the top of Next Up). Next Up
re-triaged 2026-10-24 to the three kinds (`plan-format.md` § Next Up): 36 lines moved to
`BUG.md` Deferred entries, Phase 0 and `DEBT.md`; Phase 3 (Hardening & Debt) drains them.

## Next Up

Ordered queue of found issues. Each item is one branch off `main`, one PR, worked ahead of
phase tasks. Bug fixes follow `~/.claude/rules/bug-format.md` § Fixing a bug: the failing
test is committed first and seen failing, then the fix. Order: wrong results and crashes
in user programs first, then checker/contract correctness, then tooling, then debt.

- [ ] KL-M8B6 Debt 67 — `stdlib/yaml.kl` and `stdlib/toml.kl` are past the file-size limit: split
      each into its parser and its stringify and accessor halves. (due: touching
      `stdlib/toml.kl`; not paid with KL-PCCF because it opens with an unsettled decision, which
      module a program that imports `stdlib.toml` gets each half from)
      Verified by: the module tests `toml`, `yaml` and `integration`, unchanged
- [x] KL-98BX (done 2026-12-29) Debt 12 — `BUG.md` is over the 2000-line navigation ceiling: move its closed
      (`## [x]`) entries, about 2000 of its 5600 lines, word for word to `docs/BUG-FIXED.md`
      (rule: bug-format.md § Formatting Rules), not the path the entry names, and name the
      archive at the top of `BUG.md`. (due debt; Philip, 2026-12-29: "do the BUG.md clean up
      now")
      No script changes `BUG.md`: a shell command may write the archive from
      `git show main:BUG.md`, and the entries leave `BUG.md` through Edit only
      (rule: global CLAUDE.md § Files only Edit and Write may change)
      Debt 12 is paid by the move and the pointer, though the open entries alone keep `BUG.md`
      over 2000 lines: open entries never move (rule: debt-format.md § Formatting Rules)
      Debt 48 (the stale cite in Bug 5's entry) comes due with the move and is paid here as its
      own commit after it, in the archive (rule: debt-format.md § Paying debt); the comparison
      below is judged at the move commit, and after it only that cite differs (builder's choice)
      Verified by: a comparison with `git show main:BUG.md` — every closed entry is in the
      archive byte for byte and in the same order, every open entry is still in `BUG.md`
      byte for byte and in the same order, and nothing is in both
      Reviewed: 2026-12-29 dca0d37a (gaps 2, Philip 0)

- [x] KL-89NY Nightly CI red at 6acbb23 (Windows (full suite)) — `many_params` stack overflow
      again, in the run before PR 82's 8M-stack fix merged —
      https://github.com/PhilipLudington/Klar/actions/runs/40099558667 (found: nightly
      2026-10-24) (completed 2026-10-24: already fixed by PR 82, 8bb8667, whose branch run
      40027464427 was green on every job; main since then is docs only)
- [x] KL-BZFB Nightly CI red at 25bfe92 (Windows (full suite)) — selfhost checker parity
      `many_params` exits non-zero with no output (`selfhost-too-strict`): a stack overflow.
      Since f7cccf6 (Bug 5: every alloca in the entry block) the selfhost `checker_parity`
      binary uses ~128K of stack per level of binary-expression nesting (~80K before), so
      `many_params`' 8-term sum needs ~1M at -O0 (640K at 2950b09), and Windows gives the
      main thread 1M where macOS/Linux give 8M. Reproduced on macOS with `ulimit -s 896`;
      no lifetime markers are emitted, so no frame slots are shared —
      https://github.com/PhilipLudington/Klar/actions/runs/39970742553 (found: nightly
      2026-10-23). Fix: link every Windows Klar binary with an 8M main-thread stack, as
      macOS and Linux give; frame shrinking with `llvm.lifetime` markers is Debt 57
      (Philip, 2026-10-23; `docs/decisions/2026-10-23-windows-main-thread-stack.md`).
      (completed 2026-10-23: every Windows link reserves an 8M main-thread stack, MSVC
      `/STACK` and MinGW `--stack`)
- [x] KL-AHKJ (done 2026-10-23) Assignment target checking — Bug 130: element and field writes through a `let` or by-value parameter are refused (deep `let`, decided 2026-10-23); the 8 dependent files move to `var`/`inout self`, and the REPL refuses them again. (Philip, 2026-10-23)
- [x] KL-EXUT Nightly CI red at cde6bdf (Linux x86_64 (gate)) — `float_compound_assign` fails to
      link: `undefined reference to 'fmod'`, since f64 `%` lowers to libm's `fmod` and the
      Linux link line has no `-lm` — https://github.com/PhilipLudington/Klar/actions/runs/39440684403
      (found: nightly 2026-10-20) (completed 2026-10-20: every Linux link ends with `-lm`)
- [x] KL-CWYG Nightly CI red at b663b0c (macOS (full suite)) — Bug 116: the macOS linker gets the
      Command Line Tools SDK, not the active toolchain's, and the runner's `ld` cannot read
      that SDK's `libSystem.B.tbd` — https://github.com/PhilipLudington/Klar/actions/runs/39132726672
      (found: nightly 2026-10-18) (completed 2026-10-19: the SDK comes from
      `xcrun --show-sdk-path`)

**CI (blocks every PR: the workflow has been red since 2026-04-20)**
- [x] KL-VJK5 CI — baseline the stale workflow: change only Zig 0.15.2 → 0.16.0 (all four jobs) and
      add `workflow_dispatch`; leave runners, LLVM and action versions as they are. Record
      every job's result and the runner image each one reports. Each failure that is not the
      workflow itself (a real Linux, macOS or Windows test failure) becomes a BUG.md entry and
      is fixed before the upgrade line. Done when every job is green on the old
      infrastructure. Red since 2026-04-20; blocks PR 43. (Philip, 2026-09-26) (completed
      2026-09-27, PR 44: all five jobs green in run 36299203501 after Bugs 67, 72, 73)
- [x] KL-672X Bug 66 — port `src/compat.zig` and `src/main.zig` stdio to Windows on Zig 0.16, on the
      baseline branch (`ci/baseline-zig-016`), so one PR takes CI from red to every job green.
      Only the Windows CI jobs can prove the port, and they only run with the baseline's Zig
      pin. No `continue-on-error`: the baseline PR waits for the port. Done when
      `zig build -Dtarget=x86_64-windows` and `-Dtarget=aarch64-windows` compile locally and
      both Windows jobs are green. (Philip, 2026-09-26: "get Windows working first")
      (completed 2026-09-27, PR 44)
- [x] KL-ZG7V PR 43 (Bugs 15–17): once the baseline + port PR merges, rebase `fix/gc-reachability`
      onto `main`, push `--force-with-lease`; it merges when its CI is green. (completed
      2026-09-29: merged as `4584f02` on local gates green at `225f232`, 2158 passed; PRs
      run no CI since 2026-09-28)
- [x] KL-8PEN CI — upgrade runners and actions: `ubuntu-latest` → `ubuntu-26.04`, `ubuntu-24.04-arm` →
      `ubuntu-26.04-arm`, `macos-latest` → `macos-26` (the baseline run reported
      `macos-26-arm64`, 20260907.0351); `windows-latest` stays;
      `actions/checkout` v4 → v7, `actions/setup-python` v5 → v7, `actions/cache` v4 → v6; add
      `.github/dependabot.yml` (package-ecosystem `github-actions`, schedule monthly, one
      `groups:` entry matching `*` so every action bump arrives as a single PR,
      `open-pull-requests-limit: 1`) so action majors and the Node-20 stragglers
      (`mlugg/setup-zig`, `ilammy/msvc-dev-cmd`) arrive as PRs; `/today` lists open Dependabot
      PRs on its board (installed `~/.claude` e4b4d07). Done when every job is green.
      (Philip, 2026-09-26) (completed 2026-09-28, PR 45: all five jobs green in run
      36476998913 at `e8846bb`, after Bugs 76 and 78; the same PR moves CI to nightly on
      `main` and by hand, off PRs and merges, per the 2026-09-28 decision)
- [x] KL-ZU7V CI — one LLVM version on every build: 21. Today the builds use 17 on Linux and macOS CI
      (`apt llvm-17`, `brew llvm@17`), 18.1.8 on Windows CI (vovkos), and 21.1.8 locally
      (Homebrew `llvm`, which `build.zig` `detectLLVMPrefix` finds first). Move Linux to
      `llvm-21-dev` (packaged on Ubuntu 26.04), macOS to `brew install llvm@21`, and Windows
      to vovkos `llvm-21.1.1-windows-amd64-msvc17-msvcrt.7z`, changing its `actions/cache` key
      and the `LLVM_PREFIX`/PATH lines with it. Done when every job is green on 21 and
      `CLAUDE.md` names 21 as the supported LLVM. Why: a codegen difference that shows up on
      only one platform today could come from LLVM rather than Klar. (Philip, 2026-09-26)
      (completed 2026-09-29, PR 46: all five jobs green in dispatched run 36530730189 at
      `5c07a47`, each LLVM job logging `LLVM 21 at <prefix>`; merged as `c79cb8b`)
- [x] KL-ZAWT CI — protect `main` with no required status check: block deletion and force-push
      (non-fast-forward) only. A required `Linux x86_64 (gate)` check was rejected because
      no check runs on a PR since the 2026-09-28 nightly-only move, so it would block every
      PR. Done by enabling the repository ruleset 12199325 ("Ruleset Alpha", created
      2026-01-27 with exactly these two rules on `~DEFAULT_BRANCH` and left disabled) rather
      than adding classic branch protection beside it; no bypass actors. (Philip,
      2026-09-29) (completed 2026-09-29: `gh api repos/PhilipLudington/Klar/rules/branches/main`
      lists `deletion` and `non_fast_forward` and nothing else)

**v0.6.0 cut set (blocks Phase 1: the tagged release; approved by Philip 2026-10-17)**
- [x] KL-ZJXK Deref compound assignment — Bug 99: `*p += …` and every other `op=` through an `inout`
      parameter hangs the compiler (`u8`) or fails LLVM verification (`i32`), because the
      load type is `LLVMGetElementType` of an opaque pointer (`src/codegen/emit.zig:5518`).
      (qa-review 2026-09-30) (completed 2026-10-17, fix/bug-99-deref-compound-assign)
- [x] KL-22PQ Cell — Bug 106: a second `let x: T = cell.get()` after `cell.set(v)` segfaults the
      native program; `test/native/cell_basic.kl` crashes and passes. (found: PR 56 exit-code
      count, 2026-10-04) (completed 2026-10-17, fix/bug-106-cell-get: the crash was a Cell
      dropped as an Rc at scope exit)
- [x] KL-JB2K Generic function-typed parameters — Bug 107: `apply#[T](f: fn(T) -> T, x: T)` calling
      `f(x)` segfaults the native program; `test/native/meta_pure_generic.kl` crashes and
      passes. (found: PR 56 exit-code count, 2026-10-04) (completed 2026-10-17,
      fix/bug-107-generic-fn-param: a generic body read its byval parameters' pointers as
      their values)
- [x] KL-X5DS String drop — Bug 108: any use of a `String` after `.drop()` segfaults the native
      program; `test/native/string_drop.kl` crashes and passes. Land Bug 7's widened fix
      (default expects 0) with or after these three. (found: PR 56 exit-code count,
      2026-10-04) (completed 2026-10-17, fix/bug-108-string-drop: `drop()` freed the
      header every String method reads; it now resets it to empty)
- [x] KL-F3QW Compound-assignment overflow — Bugs 111, 117: native `+=`, `-=` and `*=` wrap silently
      on overflow while `a = a + 1` traps; route them through the `*.with.overflow`
      path (`src/codegen/emit.zig` `emitAssignment`, `emitDerefAssignment` ~5479). The
      same arms build integer instructions on an `f64`, so no float `op=` builds (Bug 117).
      Added to the cut set by Philip 2026-10-17: a trial program that overflows gets
      a wrong answer with no error, and the check changes `op=` timing, so it lands
      before the performance baseline. (qa-review 2026-10-17) (completed 2026-10-19:
      every `op=` target computes its value through `emitCompoundValue`, the arithmetic
      `emitBinary` uses)
- [x] KL-YF6E Function-typed parameter calls — Bugs 113, 114: a call through a parameter typed
      `fn(f64) -> f64` (any signature other than i32) fails native LLVM verification,
      in plain and generic functions, because the call is typed `fn(..i32) -> i32`
      (Bug 113); a closure that reads a field of its struct parameter fails native
      build with `UnsupportedFeature`, because `emitClosure` binds the parameter with
      no struct type name (Bug 114). Added to the cut set by Philip 2026-10-17:
      higher-order code a trial program would plausibly write hits both.
      (found: fix/bug-107-generic-fn-param, 2026-10-17) (completed 2026-10-20: every
      binder records a function-typed name's signature, and closure parameters bind
      through `paramLocalValue` as plain-function parameters do)
- [x] KL-Y32V String from `.to_string()` — Bug 118: `let s: String = "abc".to_string()` then
      `s.len()` (or any other use) segfaults natively and under `klar run`; `--interpret`
      and `String.from("abc")` work. Added to the cut set by Philip 2026-10-20: turning a
      `string` into a `String` is ordinary in a trial program, and it crashes with no
      message. (qa-review 2026-10-20; trigger narrowed 2026-10-20, see
      `docs/decisions/2026-10-20-bug-118-in-cut-set.md`) (completed 2026-10-20: native
      lowers `to_string()` on a `string` or `String` receiver instead of falling through
      to `i32 0`, and the VM frees only bytes it allocated)
- [x] KL-HCEP Bug 34 — codegen `getTypeSize` sizes `char` as 1 byte and omits padding; enum payload
      stores overlap (`src/codegen/emit.zig:38333`, `:38342`). (qa-audit 2026-09-04)
      (completed 2026-10-21: payload slot sizes and offsets come from the data layout of
      the payload's LLVM types)
- [x] KL-23SS Bug 5 — builtin emitters alloca at the call site; `fs_stat`/`process_run` in a loop
      grow the stack every iteration (`emit.zig`); hoist to the entry block. (qa-review 2026-09-03)
      (completed 2026-10-22: every alloca in `emit.zig`, not only the builtins', goes
      through `buildEntryBlockAlloca`, which hoists into the insert block's function)
- [x] KL-D3CB Bug 63 — `let x = 1; x = 2` passes `klar check` and compiles natively (`src/checker/expressions.zig:392`
      never reads `sym.mutable`; the statement-level check at `statements.zig:78` is unreachable).
      Check mutability in the binary-assign path; failing test first. (qa-audit 2026-09-05)
      (completed 2026-10-22: every `=` and `op=` target goes through `checkAssignTarget`,
      which refuses a bare `let` or parameter name; element and field writes are Bug 130)
- [x] KL-5MXF Bug 49 — `build`/`check` exit 0 on failure at `e7b54e7` (`src/main.zig:3420`). Fix it
      directly: the failing test (a broken file, expect a non-zero exit from both commands) is
      the measurement; if it passes at HEAD, keep it as the regression test and close the
      bug. (qa-audit 2026-09-04) (completed 2026-10-23, with Bug 77: every failure path of
      `build` and `check` returns `error.CommandFailed`, which `main` turns into exit 1)
- [x] KL-QY58 Bug 44 — `process_run` space-joins `args` into one `popen` shell string, so argument
      boundaries are lost and metacharacters execute (`src/codegen/emit.zig`
      `emitProcessRun`). (Philip, 2026-10-25: before v0.6.0) (qa-audit 2026-09-04)
      (completed 2026-10-26: every argument is quoted for the shell by
      `klar_procrun_quote_arg`; `cmd` stays a shell command line)
- [x] KL-UWDG Bug 56 — `klar run` writes its binary to the predictable `/tmp/klar-run-<seconds>`
      without `O_EXCL` (`src/main.zig` `runNativeFileWithOptions`); a unique 0700 temp
      directory. (Philip, 2026-10-25: before v0.6.0) (qa-audit 2026-09-04)
      The binary keeps its `klar-run` name, inside the new directory (code:
      `src/main.zig:3779,3783`). Every path that deletes the binary today also removes the
      directory, and a failed build removes it before returning (code:
      `src/main.zig:3798-3830`). A temp directory that cannot be made fails the run with
      exit 1, as the link into an unusable `/tmp` fails it today (code:
      `src/main.zig:3797`; rule: `docs/decisions/2026-10-23-ownership-errors-exit-1.md`).
      On macOS and Linux the directory goes under `$TMPDIR` when it is set and non-empty,
      falling back to `/tmp` (Philip, 2026-10-27; decision:
      `docs/decisions/2026-10-27-klar-run-temp-dir.md`). On Windows a uniquely named
      directory under `%TEMP%` is enough; no owner-only permission list of its own
      (Philip, 2026-10-27; same record).
      (completed 2026-10-27: `klar run` builds into a fresh `klar-run-*` directory made by
      `mkdtemp`, 0700, under `$TMPDIR` or `/tmp`; on Windows under `%TEMP%`)
      Reviewed: 2026-10-27 fa6a00c0 (gaps 7, Philip 2)
- [x] KL-7VA7 Bug 51 — a parse error in an imported module is swallowed by `catch continue` and the
      build reports success (`src/main.zig`, four discovery loops); make it fatal, as the
      test runner does. (Philip, 2026-10-25: before v0.6.0) (qa-audit 2026-09-04)
      Under `check --partial` an imported module's parse error is a diagnostic like the
      entry file's: it sets `had_parse_errors`, discovery and the queries carry on, and the
      run exits 1 at the end (code: `src/main.zig:4371-4372`, `:4642-4646`).
      At a08a66d the command already exits 1 (Bug 49 made the follow-on "module '<name>'
      not found" type error fatal), but discovery still swallows the parse error. Still
      make discovery stop at the parse error, so the only error printed is the parse
      error and the misleading "module not found" line goes away (Philip, 2026-10-27;
      decision: `docs/decisions/2026-10-27-import-parse-error-stops-discovery.md`).
      (completed 2026-10-27: every discovery loop, the test runner's included, goes
      through `discoverModules`, which stops at the first module that fails to parse)
      Reviewed: 2026-10-27 e723e687 (gaps 1, Philip 0)
- [x] KL-AACA (done 2026-12-29) Rc/Arc allocation size — Bug KL-5Z3F: `Rc.new` or `Arc.new` of a struct or enum over
      8 bytes writes past its heap block (`emitRcNew`, `emitArcNew`,
      `src/codegen/emit.zig:12626`, `:12754`); the docs' `Expr` example aborts on Linux, and
      macOS hides the damage. Size both from the data layout. (blocks Phase 1: the tagged
      release; Philip, 2026-12-22) (docs conformance pilot, 2026-12-22; decision:
      `docs/decisions/2026-12-22-rc-arc-overrun-blocks-v0.6.0.md`)
      The alignment argument is the type's own, from the same data layout; the emitted
      allocators ignore it today (builder's choice).
      Verified by: Bug KL-5Z3F's steps to reproduce against its Expected
      Reviewed: 2026-12-29 8e9a381d (gaps 1, Philip 0)
- [x] KL-PCCF (done 2026-12-31) Native method-call receivers — Bugs KL-AX5R, KL-CAZP: a method on an enum literal, on a
      call result, or on an enum inside a trait-bounded generic is never called; the value is
      0, and a string one segfaults or fails to build (`emitMethodCall`,
      `src/codegen/emit.zig:11029`). (blocks Phase 1: the tagged release; Philip,
      2026-12-22) (docs conformance pilot, 2026-12-22; decision:
      `docs/decisions/2026-12-22-native-sweep-bugs-block-v0.6.0.md`)
      Every receiver the checker accepts is fixed, not only the three named: a field, an
      index, parentheses and `!` reach the same lookup and give the same 0 (rule: BUG.md
      § Bug KL-AX5R, "no page limits the receiver")
      So are a loop variable, a match binding and a local of type `T` in a generic body,
      whose type name codegen does not know (rule: docs/language/generics.md § the
      `sum_all` example, which calls a trait method on a `T` loop variable)
      So is a trait method called inside a generic impl, `impl#[T: Named] Box#[T]`; its failing
      test is committed before any fix code, the test lock lifted once for it (Philip, 2026-12-31)
      Methods on a generic enum are out: on a plain variable they already stop the build,
      because their bodies are never compiled, another cause; filed as Bug KL-SMC6
      (code: `src/codegen/emit.zig:1919`)
      A call whose method cannot be found stops the build with `InvalidAST`, as a missing
      method function does today, instead of giving 0 (code: `src/codegen/emit.zig:12525`)
      Verified by: both bugs' steps to reproduce against their Expected
      Reviewed: 2026-12-31 85a0f4de (gaps 5, Philip 1)
- [ ] KL-9QDB Generic enum payload type in a match arm — Bug KL-AUEV: the payload stays type `T`, so
      printing it segfaults natively and using it as an `i32` is refused
      (`checkVariantPattern`, `src/checker/patterns.zig`). (blocks Phase 1: the tagged
      release; Philip, 2026-12-22) (docs conformance pilot, 2026-12-22; decision:
      `docs/decisions/2026-12-22-native-sweep-bugs-block-v0.6.0.md`)
      Bug KL-WRV9 rides along (the same function): a pattern naming another enum passes check.
      (decision: `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: both bugs' steps to reproduce against their Expected
- [ ] KL-VSFN Native range loops — Bugs KL-56AA, KL-5DAK: a `for` over an inclusive range ending at the
      largest `i32` wraps and never ends; `i64`, `i16` and `u8` ranges do not build, and a
      large `u32` range is skipped silently (`emitForLoopRangeLiteral`,
      `src/codegen/emit.zig:3113`; by reading, `emitRangeNext` too). (blocks Phase 1: the
      tagged release; Philip, 2026-12-22, for KL-56AA) (docs conformance pilot, 2026-12-22;
      decisions: `docs/decisions/2026-12-22-native-sweep-bugs-block-v0.6.0.md`,
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: both bugs' steps to reproduce against their Expected
- [ ] KL-385A Native map loop with one variable — Bug KL-D9NH: `for entry: (K, V) in map` passes
      check, then the build stops with `UnsupportedFeature` (`emitForLoopMap`,
      `src/codegen/emit.zig:3984`). (blocks Phase 1: the tagged release; Philip, 2026-12-22)
      (docs conformance pilot, 2026-12-22; decision:
      `docs/decisions/2026-12-22-native-sweep-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-D9NH's steps to reproduce against its Expected
- [ ] KL-G98J Missing return — Bug KL-WDUT: a function that can end without returning passes check; a
      `Result` one then returns whatever was in memory, natively (`checkFunction`,
      `src/checker/declarations.zig:55`). (blocks Phase 1: the tagged release; decision:
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-WDUT's steps to reproduce against its Expected
- [ ] KL-KXU2 Reading an `Rc` — Bug KL-KFGV: `.get()` does not exist, and neither a field access nor
      `*r` is allowed, so a value put in an `Rc` cannot be read back
      (`src/checker/method_calls.zig:2122`). After KL-AACA. (blocks Phase 1: the tagged
      release; decision: `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-KFGV's steps to reproduce against its Expected
- [ ] KL-G9JE Native crash output — Bug KL-YT4V: an index out of bounds, an overflow or `!` on `None`
      ends the program with no message and loses what it printed before (`emitTrap`,
      `src/codegen/emit.zig:917`). The exit code is still Philip's to pick. (blocks Phase 1:
      the tagged release; decisions:
      `docs/decisions/2026-12-23-crash-message-and-exit-code.md`,
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-YT4V's steps to reproduce against its Expected
- [ ] KL-7JXU Enum pattern syntax — Bugs KL-JT4F, KL-XPHR, KL-W8AW, in that order:
      `Position(x, y)` does not parse; one name for two values passes check and prints an
      empty line natively; `.` in a pattern becomes an error, with the docs and about 101
      lines moved to `::` (`src/parser.zig:2118`, `:2162`; `checkVariantPattern`,
      `src/checker/patterns.zig`). (blocks Phase 1: the tagged release; decisions:
      `docs/decisions/2026-12-29-patterns-double-colon-confirmed.md`,
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: the three bugs' steps to reproduce against their Expected
- [ ] KL-YAMY Nested generic calls — Bug KL-YTH3: `println("{idn(x)}")` and `idn(x).to_string()` pass
      check, then the build stops with `InvalidAST` and no line number
      (`src/codegen/emit.zig`). (blocks Phase 1: the tagged release; decision:
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-YTH3's steps to reproduce against its Expected
- [ ] KL-XXVN `None` in a struct literal — Bug KL-FZTG: `U { email: None }` is refused for a `?string`
      field (`checkStructLiteral`, `src/checker/expressions.zig`). (blocks Phase 1: the
      tagged release; decision:
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-FZTG's steps to reproduce against its Expected
- [ ] KL-YHYH Exit code of a void `main` — Bug KL-JD7Y: a native program whose `main` returns `void`
      exits with a leftover number, not 0 (`src/codegen/emit.zig`). (blocks Phase 1: the
      tagged release; decision:
      `docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-JD7Y's steps to reproduce against its Expected
- [ ] KL-CRME Expression nesting depth — Bug KL-WXR7: thousands of nested brackets or minus signs
      overflow the compiler's stack; stop at a maximum depth with an error, name it in the
      docs, and mail the number to MCP-Klar (`parseGroupedOrTuple`, `parsePrefix`,
      `src/parser.zig:947`, `:472`). (blocks Phase 1: the tagged release; Philip,
      2026-12-29; decision: `docs/decisions/2026-12-29-nesting-crash-blocks-v0.6.0.md`)
      Verified by: Bug KL-WXR7's steps to reproduce against its Expected
- [ ] KL-WV2C Generic enum methods — Bug KL-SMC6: calling a method on a generic enum passes check,
      then the build stops with `InvalidAST`; the method is never compiled for the enum's type
      arguments (`declareImplMethods`, `src/codegen/emit.zig:1919`). (blocks Phase 1: the
      tagged release, by the test "passes check, then fails to build"; Philip, 2027-01-01;
      decision: `docs/decisions/2027-01-01-four-more-native-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-SMC6's steps to reproduce against its Expected
- [ ] KL-32JK Native `String` interpolation — Bug KL-78BJ: `"{s}"` with a `String` prints a memory
      address, silently (`src/codegen/emit.zig`). (blocks Phase 1: the tagged release, by the
      test "silently does the wrong thing"; Philip, 2027-01-01;
      decision: `docs/decisions/2027-01-01-four-more-native-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-78BJ's steps to reproduce against its Expected
- [ ] KL-FENS Native layout of `Range`, `BufReader` and `BufWriter` fields — Bug KL-52BX: a struct
      holding one gets a pointer-sized field, and storing the value overwrites the stack
      (`typeExprToLLVM`, `src/codegen/emit.zig`). (blocks Phase 1: the tagged release, by the
      test "silently does the wrong thing"; Philip, 2027-01-01;
      decision: `docs/decisions/2027-01-01-four-more-native-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-52BX's steps to reproduce against its Expected
- [ ] KL-2B6B Native layout of a `Path` in a List — Bug KL-3UY2: the slot is 8 bytes and a `Path` is
      16, so pushing writes past the buffer and `l[0].join("x")` silently loses `/x`
      (`typeToLLVM`, `src/codegen/emit.zig`). (blocks Phase 1: the tagged release, by the test
      "silently does the wrong thing"; Philip, 2027-01-01;
      decision: `docs/decisions/2027-01-01-four-more-native-bugs-block-v0.6.0.md`)
      Verified by: Bug KL-3UY2's steps to reproduce against its Expected

**Docs checks (Philip, 2026-12-29: after the lines above that block v0.6.0)**
- [ ] KL-BXAS Docs examples as tests — every ```klar block in docs/ is run; its `// Error:` comments must match a check error and its stated output must match, in each backend (check, build, run --vm, run --interpret). A block that cannot run is marked as such. (Philip, 2026-10-23; see docs/decisions/2026-10-23-spec-conformance.md)
      Needs: KL-AACA, KL-PCCF, KL-9QDB, KL-VSFN, KL-385A, KL-G98J, KL-KXU2, KL-G9JE, KL-7JXU, KL-YAMY, KL-XXVN, KL-YHYH, KL-CRME, KL-WV2C, KL-32JK, KL-FENS and KL-2B6B (Philip, 2026-12-29; the last four 2027-01-01)
      Done means every docs page with examples (47 on 2026-12-29) is covered, in one change
      (Philip, 2026-12-29).
      A block that only lacks a surrounding `main` gets it from the runner and carries no link
      (Philip, 2026-12-29).
      A block that uses something it does not show gets a visible "Full program" link to a
      `.kl` file in the repo, which the suite runs; the suite also fails when the block's lines
      are not in that file (Philip, 2026-12-29; decision:
      `docs/decisions/2026-12-29-docs-examples-link-full-programs.md`).
      A block that cannot run, or fails today because of a known bug, says so in a note the
      reader sees, not a hidden comment (Philip, 2026-12-29; same decision).
      A block that fails today because of an open bug is a known failure, not "cannot run": its
      mark names the bug and the backend, and the suite goes red when it starts passing (rule:
      `docs/decisions/2026-10-23-ownership-errors-exit-1.md`; every backend is bound, rule:
      `docs/decisions/2026-12-22-docs-bind-every-backend.md`).
      "Cannot run" is only for a block that never could: an elided `...` body, input from a
      person, an outside library, or a proposal not built (builder's choice).
      The `var x: T` lines with no value stay as they are, known failures naming KL-ETHX (rule:
      `docs/decisions/2026-12-23-later-keyword.md`).
      An `// Error:` comment with words must match the compiler's message on that line, and the
      doc takes the compiler's words where they differ; one with no words matches any error
      there. An error on an unmarked line fails the block (builder's choice).
      An error line that is itself commented out is uncommented for the check. A block with
      error lines is also run on every backend with those lines removed (builder's choice).
      Stated output is `// Output:`, `// Prints:` and a comment that is only a literal value
      beside a `let`, `var` or `println` (rule:
      `docs/decisions/2026-10-23-spec-conformance.md`, every rule shown by example). A list on
      one line matches the same values printed one per line (builder's choice).
      A block documented to panic must crash on every backend; its message and exit code are
      not compared until Bug KL-YT4V settles them (rule:
      `docs/decisions/2026-12-23-crash-message-and-exit-code.md`).
      A mismatch where the doc is plainly wrong is fixed in the doc; any other is filed to
      BUG.md (rule: `docs/decisions/2026-12-22-docs-bind-every-backend.md`).
      The suite joins `./run-tests.sh` and can fail it (rule:
      `docs/decisions/2026-10-23-spec-conformance.md`, "checked on every test run").
      Verified by: Bug 63's repro — with the `let` assignment check disabled, the
      `docs/language/basics.md:19` block fails the suite; answer key: the docs' own error and
      output comments
      Reviewed: 2026-12-29 7d9acf4b (gaps 17, Philip 2)
- [ ] KL-FU6U Spec conformance sweep — for every rule docs/ states in words, a small program run through check, build, VM, interpreter and REPL; every mismatch filed to BUG.md; the programs kept as tests. Swept so far: control-flow.md, error-handling.md and enums.md under docs/language/ (tests in PRs 99, 100, 101; mismatches filed 2026-12-24). (Philip, 2026-10-23; same record)
      Needs: KL-AACA, KL-PCCF, KL-9QDB, KL-VSFN, KL-385A, KL-G98J, KL-KXU2, KL-G9JE, KL-7JXU, KL-YAMY, KL-XXVN, KL-YHYH, KL-CRME, KL-WV2C, KL-32JK, KL-FENS and KL-2B6B (Philip, 2026-12-29; the last four 2027-01-01)
      One docs page per branch. Left under docs/language/: basics, functions, generics,
      modules, structs, traits; then docs/types/, memory/, advanced/, stdlib/, appendix/ and
      getting-started/.
      Number every rule the page states, with its line. For each, write the smallest program,
      and the refused case when the rule forbids something. Run it with check, build and the
      result, `run --vm`, `run --interpret` and the REPL (one line at a time, so join each
      block onto one line). Run a mismatch twice and search BUG.md before filing it. Where
      the docs are silent and backends disagree, ask Philip, one question at a time, after
      reading docs/PHILOSOPHY.md.
      Commit a program as a test only if it passes. A new test/native file also needs a
      `get_expected` line in scripts/run-native-tests.sh, or any exit code passes. Break the
      rule once to see the test fail: in a copy of the repo with `.zig-cache` deleted, or the
      old binary is silently kept. The format, module and args suites share /tmp names: never
      run two suites at once, even in two clones.

**Move checking and explicit move/clone (Philip, 2026-10-18; not in the v0.6.0 cut set)**
- [x] KL-HSDT Ownership move tracking — Bug 115: `var b: String = a` never marks `a` moved
      (`src/ownership/checker.zig` `analyzeVar`, where `analyzeLet` does), so both names
      share one String and `klar check` passes. Lands before the design below, which
      relies on the checker refusing a use after a move; Bugs 52 (build skips the
      ownership pass) and 49 (`check` exits 0 on failure) are the other two gaps.
      (found: PR 65 side note, 2026-10-18) (completed 2026-10-23: `let` and `var`
      initializers both go through `moveInitializer`; a plain `b = a` assignment is Bug 135)
- [x] KL-AXBK Design — explicit move/clone: write a design section (docs/design/) making a
      move or a copy of a non-Copy value explicit at the use site, with keywords
      `move a` and `clone a`; `clone` dispatches to the `Clone` trait the way `==`
      does to `Eq`, and calling `a.clone()` directly becomes an error. No code until
      Philip approves the design. (Philip, 2026-10-18) (completed 2026-10-24:
      `docs/design/explicit-move-clone.md`, status Proposed, with four open questions in
      its § 8; writing it found Bugs 136 and 137; § 8 Q1–Q4 answered 2026-10-24,
      `docs/decisions/2026-10-24-move-clone-open-questions.md`); approved 2026-10-24
      (`docs/decisions/2026-10-24-move-clone-approved.md`)
- [x] KL-F8KY Ownership move tracking — Bugs 135, 137, 132: move/clone rollout step 1
      (`docs/design/explicit-move-clone.md` § 7), the § 6 move-checker prerequisites in
      `src/ownership/checker.zig`. Bug 136 waits: its receiver half for step 2¾, its
      argument half for step 2½ and a selfhost migration to `ref` parameters (Philip,
      2026-10-24: it alone made 10 selfhost files fail `klar check`;
      `docs/decisions/2026-10-24-bug136-argument-half-deferred.md`). Bugs 52 and 45, the
      other § 6 prerequisites, keep their own lines (CLI, driver and LSP; Three-backend
      contract). (Philip, 2026-10-24: design approved) (completed 2026-10-24: `if` and
      `match` branches merge their move states and a branch ending in `return` keeps its
      moves to itself; `=` moves its value and re-owns its target; Copy comes from the
      type checker's resolved type, so aliases and `string` are Copy; every selfhost file
      passes `klar check`)

**Crashes and wrong results in running programs**
- [x] KL-J48A Native channels — Bug 90: a `Sender` reached by an index (`txs[0].send(v)`) or a `for`
      binding is not an endpoint; the send is dropped and the receiver hangs,
      `src/codegen/emit.zig:7795-7823`. (qa-review 2026-09-29) (completed 2026-09-29: an
      array or List index reads its element's declared type, and a `for` binding records
      its annotated type)
- [x] KL-RSZ2 native codegen — Bug 89: a non-channel type alias lowers to `i32` in `namedTypeToLLVM`
      (`src/codegen/emit.zig:7418-7433`): `type Id = i64` parameters fail verification and
      `type P = (i64, i64)` then `pair.0` segfaults the compiler. (qa-review 2026-09-29)
      (completed 2026-09-29: an alias lowers as the type it names, and a private alias is
      scoped to its module, generic bodies included; every `let`, `var`, parameter, return
      type, struct field and cast target resolves its declared type, so a struct, unsigned
      or string alias also reads as its target. A collection's element type, as in
      `List#[Id]`, still reaches the checker unscoped across modules)
- [x] KL-7FYG Native channels — Bugs 86 + 87: a `Sender` reached through a struct or tuple field
      (`w.tx.send(v)`, `src/codegen/emit.zig:31095`), or declared through a type alias
      (`getChannelTypeInfo`, `:7786`), is not recognised as an endpoint. The send is dropped
      and the receiver hangs. (qa-review 2026-09-29) (completed 2026-09-29: every channel
      test reads one path, `channelEndpointOf`, over the declared type of a local or a field
      path rooted at one; an aliased endpoint parameter lowers as the spelled-out one)
- [x] KL-BPM8 stdlib integration — Bug 79: the natively built `test/module/integration/main.kl`
      crashes in about 3% of runs (6 of 200: SIGABRT ×4, SIGSEGV ×2) and reddens
      `./run-tests.sh` on unrelated PRs. Reproduce under a sanitizer or with a heap-poisoning
      allocator to find the stdlib module or codegen path, then fix. (found: second sighting,
      2026-09-29, `plan/protect-main`) (completed 2026-09-29: `List.push` stored a u32
      literal above i32 max as 8 bytes, overflowing `sha256` `init_k`'s buffer; push, send
      and tuple elements now emit a literal at its hinted width)
- [x] KL-4D8D Native channels — Bug 83: `send` on a `Sender#[T]` function parameter emits no code
      and the receiver blocks forever, `src/codegen/emit.zig:12370`, `:31070`. (qa-review
      2026-09-29) (completed 2026-09-29: parameters and `var`s record their channel fields
      as a `let` does)
- [x] KL-2TTN contextual literal width — Bug 84: a bare `None` in a tuple element or `push` argument
      is emitted as `i32 0` (wrong tuple values, an uninitialized optional payload),
      `src/codegen/emit.zig:~4481`. (qa-review 2026-09-29) (completed 2026-09-29: a hinted
      bare `None` is the hinted optional's none value)
- [x] KL-7AKG Native codegen — Bugs 74 + 75: runtime checks that let undefined behavior through. A
      negative `i8`/`i16` index passes the bounds check (zext) and the GEP sign-extends it
      (`src/codegen/emit.zig:9898`, `:5160`, `:9957`); integer `/` and `%` have no zero or
      MIN/-1 check (`:4570`). One branch; both fail into `emitTrap`. (qa-review 2026-09-27)
      (completed 2026-09-30: every trapping index check is `emitCheckedIndex`, which checks
      and addresses with one index extended by its own signedness; every integer `/`, `%`,
      `/=` and `%=` is `emitCheckedDivRem`, which traps on a zero divisor and signed MIN / -1)
- [x] KL-QYT6 Platform layer — Bugs 68 + 69: `src/compat.zig` hard-codes Linux flag values that are
      wrong on macOS, so `createFile` ignores `truncate`/`exclusive` (`:525-528`; a shorter
      rewrite keeps the old tail) and `deleteTree` never removes directories (`:659`). Replace
      every literal with `std.c.O{…}` / `std.c.AT.REMOVEDIR`. (qa-review 2026-09-26)
      (completed 2026-10-03: every `openat`, `unlinkat`, `lseek` and statx flag in
      `compat.zig` is std's per-target constant, and an exclusive create of an existing
      file is `PathAlreadyExists`)
- [x] KL-R58W Array-to-slice coercion — Bug 97: `let s: [i32] = arr` and `= @repeat(…)` store the
      array's bytes into the slice slot, because only an array literal goes through
      `convertArrayToSlice` (`src/codegen/emit.zig` ~2636, ~2807, ~9901); the program
      crashes (SIGBUS) or reads a wrong length. (found: Builder 2026-09-30, Bug 74's test)
      (completed 2026-10-04: every `let`/`var` declared `[T]`, every plain `=` to a slice
      variable and every slice field initializer stores through `emitSliceValue`, which
      converts any array value; a plain `=` to a slice was a third copy of the bug)
- [x] KL-WX9G Type alias scope — Bug 98: `List#[Id]` of a module-private alias crashes the compiler
      when another module declares its own `Id`; the element-type readers
      (`getListTypeInfo`, `src/codegen/emit.zig:7795`, and the array, slice, `List.new` and
      `Map.new` readers) ask the checker directly instead of going through Bug 89's
      substitution. (qa-review 2026-09-30) (completed 2026-10-04: every checker read of a
      type expression in the emitter goes through `resolveExpectedType`, which substitutes
      the module's own aliases first)
- [x] KL-EA7P (done 2026-09-26) Bugs 15 + 16 + 17 — GC: allocation no longer collects; the VM collects at the top of each
      instruction (`GC.collectIfRequested`), and `markValue` traces Future payloads. Stress-GC
      runs live in the unit tests (`src/vm_gc_test.zig`); the runner flag stays the Phase 0 task
      (departed: collect at safe points, not temp-root each caller). (qa-audit 2026-09-04)
- [ ] KL-ZDA9 Bug 18 — VM carries no integer width: i128 arithmetic + no-op `.trunc#` (`src/vm.zig:1292`,
      `:1381`); carry the declared width in the value or opcode. (blocks Phase 0: the
      three-backend parity test, seeded with this trigger) (qa-audit 2026-09-04)
- [ ] KL-HAHJ Bugs 19 + 20 — interpreter `%` is Euclidean (`src/interpreter.zig:749,769`) and `len`
      is tagged `usize` (`:2818`, `:1177`). One branch. (blocks Phase 0: the three-backend
      parity test, seeded with these triggers) (qa-audit 2026-09-04)
- [ ] KL-S9YY Bug 21 — interpreter `checkedAdd/Sub/Mul` overflow i128 before their own check
      (`src/interpreter.zig:786`); `@addWithOverflow`. (crash: the interpreter panics)
      (qa-audit 2026-09-04)
- [ ] KL-U9CD Bugs 60 + 61 + 62 — VM pattern matching is unimplemented but runs: `op_match_variant`
      always pushes true (`src/vm.zig:966`), `op_is_type` emitted with no operand while the VM
      reads two bytes (`src/compiler.zig:966`, `src/vm.zig:882`), or-pattern success jump never
      patched (`src/compiler.zig:1503`). One branch: implement variant/type matching in the VM
      or refuse them at compile time; patch every `end` jump. (crash: Bug 62 runs the VM off
      the chunk) (qa-audit 2026-09-05)
- [ ] KL-7GYD Bug 48 — REPL resets the AST arena every line while function bodies point into it
      (`src/repl.zig:228`); declarations get a non-reset arena. (crash: use-after-free)
      (qa-audit 2026-09-04)
- [ ] KL-AVXC Bug 8 — `tcp_write` to a closed peer kills the process with SIGPIPE. (crash)
      (qa-review 2026-09-03)

**Checker correctness (programs the checker should refuse or type differently)**
- [ ] KL-KK75 Bug 31 — `@sizeOf` no padding, `i128` = 8 (`src/checker/builtins_check.zig:675`).
      (crash: a write sized by it overruns) (qa-audit 2026-09-04)
- [ ] KL-5KCF Bug 36 — `@fn_ptr(builtin)` yields a null pointer (`builtins_check.zig:523`,
      `emit.zig:14456`); reject in the checker. (crash: the C side calls NULL)
      (qa-audit 2026-09-04)

**Three-backend contract**
- [ ] KL-CZ4Q Bugs 41 + 42 — `parse_int`/`parse_float` grammar and `debug` float form differ per
      backend (`emit.zig:17432`, `vm_builtins.zig:427`). One branch, one grammar. (blocks
      Phase 0: the three-backend parity test, seeded with these triggers) (qa-audit 2026-09-04)
- [ ] KL-4ZNC Bug 40 — native `debug` primitive: truncating 64-byte buffer, dangling alloca pointer,
      sign-extended unsigned (`src/codegen/emit.zig:15398`). (crash: the dangling pointer)
      (qa-audit 2026-09-04)
- [ ] KL-S8QE Bug 45 — `env_get` `strdup` into a Copy `string` (`emit.zig:26961`); first check whether
      the HEAD return type is owned, then fix or close. (Philip, 2026-10-24: keeps its line,
      a move/clone § 6 prerequisite) (qa-audit 2026-09-04)
- [ ] KL-YUPN Bug 46 — `operandBytes(.op_closure)` ignores upvalue descriptors; `disasm` desyncs
      (`src/bytecode.zig:491`). (crash: `klar disasm` can panic) (qa-audit 2026-09-04)

**CLI, driver and LSP**
- [x] KL-H49P Bug 142 — `klar check --scope-at` on a file with no imports panics ("Invalid free",
      exit 134): the scope slice comes from the checker's arena and `checkFile` frees it
      with the general-purpose allocator (`src/main.zig:4567`). (crash)
      (found: fix/bug-51-import-parse-error, 2026-10-27) (completed 2026-10-27, qa-fix)
- [ ] KL-KFWY Bug 52 — ownership analysis only in `check`, entry module only (`src/main.zig:4645`);
      run it in every pipeline over every module. (Philip, 2026-10-24: keeps its line, a
      move/clone § 6 prerequisite) (qa-audit 2026-09-04)
- [ ] KL-QNB6 Bugs 54 + 57 — `klar update` deletes `klar.lock` first (`src/main.zig:6464`); git
      dependencies silently skipped (`:6375`). One branch. (data loss: the user's lock file)
      (qa-audit 2026-09-04)

## Phase 0: Regression floor for the backlog

**Goal:** Give the bug backlog the tests and tooling its two recurring classes need, so each
fix lands with a failing test and stays fixed.
**Estimated Effort:** 3–5 days

### Deliverables
- A three-backend parity test: one `.kl` corpus run under `--interpret`, the VM and native,
  outputs diffed; wired into `scripts/` and `run-tests.sh`.
- A stress-GC mode reachable from the VM test runner (collect on every allocation).
- The two `Investigating` audit bugs (45, 49) and the five `Investigating` review bugs
  (7, 9, 10, 11, 12) each measured and either closed or moved to `Open` with a repro.

### Tasks
- [ ] KL-Q25M Add `scripts/run-parity-tests.sh`: run every file in `test/parity/` on all three backends
      and fail on any output difference; seed it with the Bug 18/19/20/41/42 triggers.
- [ ] KL-8F7H Expose stress-GC (`stress_gc = true`) through a runner flag and run the VM suite under
      it once in `run-tests.sh`; seed `test/vm/` with the Bug 15/16/17 triggers.
- [ ] KL-DWKS Extend the stress-GC seeds past the stack roots the Bugs 15–17 tests cover. Add three
      programs: (1) a string in a global and a closure capturing a local string, first as
      an open upvalue and then closed, each allocating again before it is read back; (2)
      `op_array` → `op_array_push`, `op_tuple`, `op_struct`, `op_some` and `op_closure` with
      a captured upvalue, each result checked; (3) an async function that returns an array,
      a collection before `await`, then indexing the awaited array (Bug 16 end to end).
      (found: qa-review 2026-09-26, Bugs 15/16)
- [ ] KL-USSW Measure Bug 45's `env_get` return type at HEAD; update its entry. (Bug 49 moved to
      the v0.6.0 cut set in Next Up, 2026-10-17.)
- [ ] KL-KFCQ Run the Bug 9/10/11/12 repros from their entries; close or open each. (Bug 7
      closed 2026-12-29 with Debt 34)

### Testing Strategy
`./run-tests.sh` green with the two new suites included; each seeded trigger fails on
`main` before its fix and passes after.

---

## Phase 1: Stable release v0.6.0 for an external performance trial

**Goal:** Cut a tagged, installable, documented v0.6.0 at a good stopping point in the
backlog, so an outside party can evaluate Klar's performance on a paid project against a
version that does not move under them.
**Estimated Effort:** 2–4 days once the cut set has landed

Why: an interested party may run a paid project in Klar and wants to test its
performance first (Philip, 2026-10-17). The last release, v0.5.0 (tagged 2026-03-16), is
135 commits behind `main`, ships no binaries, and its version numbers disagree with each
other (`build.zig.zon` says 0.4.0, `src/version.zig` says 0.5.0).

### Deliverables
- A named cut: the commit on `main` the release is tagged from, and the Next Up lines that
  had to land before it.
- One version string, 0.6.0, everywhere a version is printed or declared.
- A `CHANGELOG.md` v0.6.0 entry and GitHub release notes, with a Known issues section.
- A recorded performance baseline at the tagged commit (`docs/benchmarks/v0.6.0.md`),
  with the same benchmarks in C, Rust, Go, C#, Swift and Python beside Klar's.
- Prebuilt binaries for macOS arm64 and Linux x86_64 on the GitHub release, plus an
  install page that works from a clean machine.
- A `release/0.6` branch for fixes the trial needs, released as 0.6.x patches while
  `main` keeps moving.

### Tasks
- [x] KL-R78F Choose the cut set: which open Next Up lines must land before the tag. The test is
      whether a program the trial would plausibly write — native build, `-O2`, structs,
      collections, strings, file and process I/O — can hit the bug. Lines that fail the
      test stay after the tag and go in Known issues. Philip approves the set. (completed
      2026-10-17: Bugs 99, 106, 107, 108 with Bug 7, 34, 5, 63, 49 — the "v0.6.0 cut set"
      group at the top of Next Up; Bug 111 added 2026-10-17 by Philip; Bug 113 added 2026-10-17 by Philip; Bug 114 added 2026-10-17 by Philip; Bugs 44, 56 and 51 added 2026-10-25 by Philip; Bugs KL-5Z3F, KL-AX5R, KL-CAZP, KL-AUEV, KL-56AA and KL-D9NH added 2026-12-22 by Philip; Bugs KL-WDUT, KL-KFGV, KL-YT4V, KL-5DAK, KL-JT4F, KL-XPHR, KL-W8AW, KL-WRV9, KL-YTH3, KL-FZTG and KL-JD7Y added 2026-12-29, judged at Philip's request; Bug KL-WXR7 added 2026-12-29 by Philip; Bugs KL-SMC6, KL-78BJ, KL-52BX and KL-3UY2 added 2027-01-01 by Philip. Networking Bugs 8, 13, 64 left out, since the trial
      project does no networking for now; add them if that changes.)
- [ ] KL-54DQ Land the cut set through the normal Next Up flow; the cut is the first `main`
      commit after the last of them where `./run-tests.sh` is green and the nightly CI
      run is green.
- [x] KL-RXK5 (done 2026-10-24) Make the version agree: `build.zig.zon` at 0.6.0, and `klar --version`, the REPL
      banner, the LLVM producer string and the LSP `serverInfo` all print it (departed:
      `src/version.zig` reads the version from `build.zig.zon` through `build_options`
      instead of keeping its own copy)
- [ ] KL-ZPPN Write the v0.6.0 `CHANGELOG.md` entry from `v0.5.0..<cut>`. In the same commit,
      delete the stray first line of `CHANGELOG.md` ("Now I have enough context. Let me
      compose the changelog.") and correct the v0.5.0 date (entry says 2026-01-28, tag is
      2026-03-16). The public v0.5.0 GitHub release body opens with the same stray line;
      fix it when publishing v0.6.0.
- [ ] KL-UPJK Known issues: list every open `BUG.md` entry a native-backend program can hit, one
      line each, in the release notes. Bug 132, once meant to be listed here
      (docs/decisions/2026-10-23-bug-132-known-issue-not-cut-set.md), is fixed and stays out.
      Include Bug KL-GG8X (`klar run --vm` fails calls to `inout self` methods) though it
      is VM only (Philip, 2026-12-07; docs/decisions/2026-12-07-vm-inout-self-after-v0.6.0.md).
      Also say in plain words that `--vm`, `--interpret` and the REPL do not yet run much
      ordinary Klar (enums, optionals, `Result`, collections; `for` on the VM), and correct
      docs/getting-started/installation.md:90, which says VM-only mode runs everything but
      `klar build` (docs/decisions/2026-12-29-which-pilot-bugs-block-v0.6.0.md).
- [ ] KL-H39R Performance baseline: run `scripts/run-benchmarks.sh` at the cut, VM and native
      `-O2`, and record each result with the machine, OS, Zig and LLVM versions in
      `docs/benchmarks/v0.6.0.md`, so the trial's numbers have something to compare to.
      Proposed rules for that page (2026-10-22, not yet settled; why in
      `docs/design/goose-inspiration.md` § Benchmark lessons):
      (a) every result links the exact source and command that produced it, and any
      comparison program in another language is written the way a competent user of that
      language would write it; (b) results where Klar is slower are reported, each with
      a one-line reason when it is known; (c) the page opens with the test evidence
      (self-host fixed point, suite counts) before any speed figure; (d) it links the
      release's Known issues list.
- [ ] KL-9R9J Other-language comparison (Philip, 2026-10-22; `docs/decisions/2026-10-22-compare-to-c-rust-and-ai-eval.md`):
      write a C, Rust, Go, C#, Swift and Python version of each runtime benchmark under
      `benchmarks/` (`fib`, `sort`/`quicksort`, `matrix`, `string`/`string_processing`,
      `rc_stress`), each doing the same work on the same input and checked by the same
      expected exit code. C and Rust show the speed ceiling, Go and C# are Klar's
      application-language peers, Swift is the reference-counted peer that shows whether
      Klar's `Rc` costs are competitive (`rc_stress` above all), and Python is the floor
      that shows what its faster development costs at run time. Build C with `clang -O2`,
      Rust with `cargo build --release`, Go with `go build`, C# with
      `dotnet publish -c Release`, Swift with `swiftc -O`, and run Python with `python3`;
      record every toolchain version, and add each as a column
      beside Klar native `-O2` in `docs/benchmarks/v0.6.0.md` under rules (a)–(d) above.
      Comparison programs are idiomatic, not tuned to lose: no deliberate extra
      allocation, no debug builds.
- [ ] KL-5U5J Release binaries: build `klar` for macOS arm64 and Linux x86_64 against LLVM 21 and
      check each runs `klar build` on a hello-world on a machine without the dev toolchain;
      write `docs/` install steps for the binary and for building from source.
- [ ] KL-AHUG Tag `v0.6.0` at the cut, branch `release/0.6` from it, and publish the GitHub
      release with the notes and binaries (Philip's action: the repo is public).

### Testing Strategy
A fresh clone at `v0.6.0` builds with LLVM 21 and passes `./run-tests.sh`; the nightly CI
run at the tagged commit is green; each release binary prints `Klar 0.6.0` and builds and
runs `benchmarks/fib.kl` natively on a clean machine; re-running the benchmarks at the tag
lands within 10% of the recorded baseline on the same machine; each comparison program
exits with its benchmark's expected code.

---

## Phase 2: AI-use comparison — Klar against C, Rust, Go, C#, Python and TypeScript

**Goal:** Measure, on the same programming tasks, how quickly an AI agent gets to working
code in Klar and in each comparison language, and how good that code is.
**Estimated Effort:** 1–2 weeks, plus the model cost of the runs (capped in the method)

Why: Klar's claim is that it is the language an AI writes best. Philip, 2026-10-22: *"I
also want some way of seeing which language is faster for AI to use and results in a high
quality code."* Python and TypeScript set the bar for development speed: *"that's the main
reason not to use a more performant language in many situations."* Go and C# are the
application-language peers; C and Rust the performant ones. Decision record:
`docs/decisions/2026-10-22-compare-to-c-rust-and-ai-eval.md`.

### Deliverables
- `docs/design/ai-eval.md`: the method, fixed before the first scored run — tasks,
  metrics, model and settings, repeat count, cost cap, and what result would count against
  Klar. Philip approves it.
- `benchmarks/ai-eval/tasks/`: 10–20 tasks, each a plain-language spec plus a hidden test
  set that talks to the program through stdin/stdout, files and exit codes only, so one
  test set serves every language. Tasks are the kind the v0.6.0 trial would write:
  structs, collections, strings, file and process I/O; no networking.
- `benchmarks/ai-eval/run.sh`: runs one agent per task × language × repeat in a clean
  directory, with the same model, prompt template and turn limit for every language, and
  records each run as JSON.
- `docs/benchmarks/ai-eval-<date>.md`: the results, per language and per task, with the
  spread across repeats.

### Tasks
- [ ] KL-Z7JH Write `docs/design/ai-eval.md`. Speed for the AI: wall time, tokens (cost), and
      build-or-run attempts until the hidden tests pass, plus whether it finished within
      the turn limit. Code quality: hidden-test pass rate; crashes and memory errors (C
      under AddressSanitizer and UndefinedBehaviorSanitizer, Rust `unsafe` blocks counted);
      runtime speed of the produced program on a larger input; and a review score from a
      separate model against a fixed rubric (correctness risks, error handling, clarity).
      The headline result is the trade-off: development speed against code quality and
      run speed, with Python and TypeScript as the development-speed bar. Languages each
      add a full set of runs, so the cost cap may drop one; the method says which first.
      It names the main bias openly: models have seen far more of every comparison
      language than of Klar, so
      Klar runs get `docs/AI-GUIDE.md` in context, and a second Klar arm without it shows
      how much the guide is doing.
      Three more metrics (Workflow mail `ai-eval-error-kinds`, 2026-11-14; Philip chose
      to file them, 2026-11-14): (1) each failed build's compiler errors sorted by kind,
      per language: unknown name or import, missing method or field, type mismatch,
      unsatisfied trait or interface, ownership or borrow, other; this separates "Klar is
      hard to write" (a language-design fix) from "the model does not know Klar's API" (a
      guide, tooling or error-message fix); (2) "compiled but failed hidden tests" as its
      own bucket apart from build failures, since Klar's claim over Go and C# lives there;
      (3) the ratio of reads and searches to edits in each run's tool calls, which should
      drop for Klar if the `meta` layer works. Evidence: Stephen Toub, "Migrating the
      GitHub Copilot runtime to Rust, using Copilot", GitHub Blog, 2026-09-16 (of 8,678
      rustc errors: 37% name/import, 22% missing method/field, 14% type mismatch, 11%
      trait bound, 1.7% ownership; agents read about 10× as often as they edited; his
      caveat: a port from a garbage-collected language keeps ownership errors low, and
      Bun's Zig-to-Rust port, https://bun.com/blog/bun-in-rust, shows the opposite).
      While writing the method, check whether Klar has a debug-only construct that can
      erase a side effect in release builds (Bun lost one inside `debug_assert!`); if it
      does, that is a `BUG.md` entry, not part of this task.
      Error recovery (Philip, 2026-12-31; scratchpad mail `error-recovery-score`): the
      method also covers (1) a recovery score per compiler error message: whether the
      agent's next edit fixed it, how many tries it took, and whether the agent gave up or
      worked around it (the recorded runs may supply this); and (2) a rerun step: keep the
      broken files the runs produced, give the same files to an agent again after a message
      is reworded, and keep the new wording only if it recovers in fewer tries. The rerun
      needs only Klar, so it can be a small separate step after the scored comparison;
      Klar's messages must not change partway through the scored runs. Source: OrcDev,
      "New programming language dropped and developers went wild", 2026-12-25, at 2:54 (the
      Blood team tests its compiler errors on coding agents; no results shown, so the
      benefit is unproven).
- [ ] KL-ZH6C Write the task set and its hidden tests; check each test set against a hand-written
      reference solution in at least one language before any agent sees the task.
- [ ] KL-ZMTZ Build `benchmarks/ai-eval/run.sh` and run one task × every language × one repeat
      as a dry run; read every transcript by hand.
- [ ] KL-CH3T Run the full set at the repeat count the method names, within the cost cap.
- [ ] KL-WYNT Write `docs/benchmarks/ai-eval-<date>.md`, including the tasks where Klar did worse
      and why, and file every Klar defect or confusing error message the runs hit to
      `BUG.md`.

### Testing Strategy
Each task's hidden tests pass on its reference solution and fail on an empty program;
re-running one recorded agent output through the scorer gives the same scores; the dry
run's transcripts show each language got the same prompt and limits; the results page
shows every number in the method, including the ones where Klar loses.

---

## Phase 3: Hardening & Debt

**Goal:** Drain the two ledgers: every `BUG.md` entry marked Deferred fixed, every open
`DEBT.md` entry paid.
**Estimated Effort:** open-ended; sized by the ledgers when the phase starts

### Deliverables
- No `BUG.md` entry carrying `**Deferred:**`.
- No open `DEBT.md` entry.

### Tasks
- [ ] KL-4N7D Backend alignment — bring the VM, the interpreter and the REPL level with native,
      ahead of the rest of this phase: Bugs KL-KG8W, KL-KG9M, KL-N2YF, KL-NRPG, KL-PBUV,
      KL-PKNP, KL-PZJE, KL-R76K, KL-SVHU, KL-TF5C, KL-UT9Q and KL-VX54, one branch per
      System. No new backend starts before it is done. (Philip, 2026-12-29;
      `docs/decisions/2026-12-29-backends-stay-aligned.md`)
- [ ] KL-3WWA Debt 57 — codegen emits no `llvm.lifetime` markers, so stack frames never share
      slots. A project of its own: each of the ~380 `buildEntryBlockAlloca` calls needs its
      slot's start and end worked out, and a wrong end miscompiles. (after v0.6.0; Philip,
      2026-12-29: "not the stack fix" now)
- [ ] KL-H5PC Fix every `BUG.md` entry marked Deferred.
- [ ] KL-3FF7 Pay every open `DEBT.md` entry.

### Testing Strategy
Each fix follows `bug-format.md`'s two commits and each payment its entry's `Payment:`;
`./run-tests.sh` green after each.

---

## Risk Register

| Risk | Impact | Likelihood | Mitigation |
|------|--------|------------|------------|
| Tree targets Zig 0.15 and the installed toolchain is 0.16 | Cannot build or run tests until reconciled | High | First task of any branch: confirm `./run-build.sh` builds; if not, the toolchain pin is the real Phase 0 |
| `emit.zig` at 38k lines makes every codegen fix a merge hazard | Slow, conflict-prone PRs | High | Take the libc-binding extraction early; keep bug branches small |
| Bug 18 (VM width) is a representation change | Touches every VM arithmetic path | Medium | Parity suite first, then the change |

## Timeline

Next Up is worked top-down between PRs. Phase 0 runs alongside the first few bug branches
because its two suites are what those branches' failing tests plug into. Phase 1 (v0.6.0)
starts once its cut set is chosen; until the tag it takes priority over the rest of
Next Up, which resumes on `main` after the tag. Phase 2 (AI-use comparison) starts after
the tag; its method document comes first, since every later task depends on it.
Phase 3 (Hardening & Debt) is last: it drains the Deferred bugs and the open debt.
