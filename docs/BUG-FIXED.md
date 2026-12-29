# Klar Compiler Bugs: fixed and closed
<!-- format: bug 1 -->

Closed entries moved word for word out of [BUG.md](../BUG.md), ids unchanged and never reused.
Open entries stay there. First sweep: 2026-12-29 (Debt 12), 52 entries.

## [x] Bug 1: `[String]` array indexing segfaults at runtime

**Status:** Fixed

**Root cause:** Two issues in native codegen:
1. LLVM's ARM64 backend mishandled `{ ptr, i64 }` aggregate parameters — the caller passed the slice in registers (x0/x1) but the callee read from the stack. Fixed by splitting `_klar_user_main`'s slice parameter into two scalar params (ptr, i64) and reconstructing the slice in the function body.
2. `isStringDataExpr` didn't recognize `.index` expressions on String arrays, causing `println(args[i])` to pass the String struct directly to puts instead of extracting the data pointer.

**Additional fix:** Added proper `target datalayout` strings for ARM64 and x86-64 platforms to the LLVM module (was missing for non-wasm targets).

---

## [x] Bug 2: Codegen crash with `Result` return types containing structs

**Status:** Fixed

**Root cause:** The sret (struct return) convention was applied inconsistently for large Result types — the function prototype would return void with an sret pointer parameter, but the `ret` instruction still tried to return the struct value directly. This was resolved by the byval/sret rework that unified large struct parameter and return handling in the LLVM codegen.

**Regression test:** `test/native/result_struct_return.kl` — covers Ok/Err paths, error propagation with `?`, and match on `Result#[Struct, Enum]`.

---

## [x] Bug 3: stdlib resolves from cwd instead of compiler binary location

**Status:** Fixed

**Root cause:** `findStdLibPath` only checked a few relative paths from the binary and missed the standard `/usr/local/lib/klar/stdlib` location. Additionally, `setStdLibPath` stored a raw pointer without duping, causing a use-after-free.

**Fix:**
1. Added `KLAR_HOME` environment variable support — if set, looks for `$KLAR_HOME/stdlib` first
2. Added `../lib/klar/stdlib` candidate path (resolves `/usr/local/bin/../lib/klar/stdlib`)
3. Fixed `setStdLibPath` to dupe the path into the resolver's arena
4. Updated `update-install.sh` to install stdlib to `/usr/local/lib/klar/stdlib/`

---

## [x] Bug 4: Tuple types containing `[char]` arrays crash codegen on import

**Status:** Fixed

**Root cause:** The LLVM codegen had incorrect type handling for tuple return types containing `[char]` slices when resolving imported module symbols. The crash manifested as exit code 133 or "UnsupportedFeature" errors, with LLVM verification failures like `Both operands to a binary operator are not of the same type!`. This was resolved as a side effect of the byval/sret rework for large struct parameter passing and the collection value semantics fixes (List/String heap indirection).

**Regression test:** `test/module/tuple_char_array/` — imports functions returning `(State, [char])` and `(char, State)` tuples across module boundaries, verifying tuple element access and chained calls.

---

## [x] Bug 5: Builtin emitters allocate on the stack at the call site — `fs_stat` / `process_run` inside a loop grow the stack every iteration

**Status:** Fixed

**System:** codegen stack temporaries — `buildEntryBlockAlloca` and every alloca in `src/codegen/emit.zig`

**Description:** `buildEntryBlockAlloca` (`src/codegen/emit.zig:491` at HEAD) exists
and its comment states the reason: an `alloca` that is not in the function's entry
block allocates fresh stack space every time it executes, the space is not reclaimed
until the function returns, and LLVM's mem2reg only promotes entry-block allocas. The
Phase 0 builtin emitters ignore it and call `self.builder.buildAlloca` at the current
insertion point: at HEAD `emitFsStat` has 2 such allocas (including the 256-byte stat
buffer) and `emitProcessRun` 9 (buffer pointer, length, capacity, Result temporaries);
at the introducing commit `e7b54e7` the five emitters had 12 and no entry-block alloca.
When the Klar call sits inside a `while` / `for` body, those allocas are emitted into
the loop block and run once per iteration.

**Steps to reproduce:**
1. Native-build a program that calls `fs_stat("/tmp")` (or `process_run`) in a loop of
   ~50,000 iterations.
2. Run it.

**Expected:** Constant stack usage; the loop completes.

**Actual:** Stack grows by ~300+ bytes per iteration until the 8 MB main-thread stack
is exhausted and the process segfaults. (Established by reading the emitted-IR
construction, not reproduced at runtime.)

**Found by:** `/qa-review` calibration run over `e7b54e7` (Fixture 3), 2026-09-03 —
Fable 5.1 shard-A generalist, HIGH `[performance]`; verified by counting `buildAlloca`
vs `buildEntryBlockAlloca` in the two emitters at `e7b54e7` and at HEAD. Fix: use
`buildEntryBlockAlloca` for every alloca in `emitEnvGet`, `emitEnvSet`, `emitFsStat`,
`emitProcessRun` (and any later builtin that copied the pattern).

**Fix:** The pattern was not confined to the builtins: 369 allocas in 181 emitter
functions (method calls, collection methods, `for` loops, struct literals, closures)
were built at the insertion point, and nine more called `llvm.c.LLVMBuildAlloca`
directly. All of them now go through `buildEntryBlockAlloca` (`src/codegen/emit.zig`)
except `emitCellNew`'s storage: a Cell is that slot's address, so it stays at the call
site to give each evaluation its own Cell. That function takes the function to hoist into from the
builder's insert block rather than `current_function`, which the runtime-helper
bodies (`getOrDeclareStringSubstring` and the like) never set; with
`current_function`, `string_primitives.kl` fails LLVM verification. Reproduced at
runtime before the fix: 200,000 `fs_stat` calls in a loop segfault (exit 139).

**Test:** `test/native/loop_stack_temporaries.kl` (exits 0; 139 before the fix) and the
native runner's `alloca_entry_block` IR check on the same file (6 of 14 allocas outside
an entry block before the fix).

---

## [x] Bug 7: Native test runner never enforces the exit code of `process_spawn` and `tcp_basic`

**Status:** Fixed

**Fix:** a test `get_expected` does not name must exit 0 (`scripts/run-native-tests.sh`), and
every test with another success value is named there (with Debt 34, 2026-12-29).

**Test:** none — the test runner itself; `get_expected` now gives 0 for both names.

**Description:** `scripts/run-native-tests.sh` decides pass/fail with `get_expected`
(`:80-130` at HEAD `09b3b9b`), a hand-maintained `case` that falls through to
`*) echo -1` — "accept any result". The Phase 6 commit `20a5a3e` added
`test/native/process_spawn.kl` and `test/native/tcp_basic.kl` without adding their
cases; only `process_spawn_windows) echo 0` was ever added later (`:128`). Both tests
return non-zero on every failure path (`return 1` … `return 10`), and none of those
returns can fail the suite: the runner prints `✓ process_spawn (exit: 1)` and counts it
passed.

**Steps to reproduce:**
1. Edit `test/native/process_spawn.kl` so `main` returns 1 unconditionally.
2. `./scripts/run-native-tests.sh`.

**Expected:** `✗ process_spawn (expected: 0, got: 1)`, suite fails.

**Actual:** `✓ process_spawn (exit: 1)`, suite passes.

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-B generalist, CRITICAL `[test-coverage]`; verified in the fixture tree and at HEAD.
Fix: add `process_spawn) echo 0 ;;` and `tcp_basic) echo 0 ;;`, and consider making the
default expect 0 rather than accept anything (the same reviewer's PRE-EXISTING note), so
the next new test cannot silently opt out.

**Widened (2026-10-04):** the two tests above are two of many. Of the 338 tests in
`test/native/` that run normally (no `Expected: build-error`, `Expected: trap` or
`Skip: native-tests` header), **281 have no `get_expected()` entry**, so the `*) echo -1`
fallback passes them on any exit code. At `b9d81b2`, 194 of the 281 exit 0, 81 exit another
non-zero code (most look like deliberate returns such as 42, 50 or 15), and 7 exit ≥ 128.
Three of the 7 are expected aborts (`test_assert_fail`, `test_assert_eq_fail`, `test_panic`
→ 134). Three are real crashes reported as ✓: Bugs 106 (`cell_basic`), 107
(`meta_pure_generic`) and 108 (`string_drop`). The seventh, `hash_trait_string` → 133, is a
defect in the test: it subtracts two `i64` hashes (`h1 - h3`, -6615550055289275125 −
5717881983045765875), which overflows and traps as Klar defines it. It should compare the
hashes with `==`. (Count: PR 56 session, from the full run output; the four ≥ 128 cases
re-run individually 2026-10-04.)
New fix: the default expects 0. A test that returns a deliberate non-zero value gets an
explicit entry, each of the 81 is checked against what its source intends, and
`hash_trait_string` compares with `==`. This turns Bugs 106–108 red, so it lands after
they are fixed or on the same branch.

---

## [x] Bug 15: GC — `allocObject` returns an unrooted object, so the caller's next `allocBytes` can collect and free it half-built

**Status:** Fixed

**System:** VM GC reachability — when `src/gc.zig` collects (`allocObject`/`allocBytes`) and what it marks (`markRoots`/`markValue`), against every `createGC` caller in `src/vm.zig`, `src/vm_value.zig`, `src/vm_builtins.zig`

**Description:** `GC.allocObject` (`src/gc.zig:183`) links the new object into the sweep
list and returns it; nothing roots it. Every `createGC` then calls `allocBytes` for the
payload (`vm_value.zig` `ObjArray.createGC`, `ObjString.createGC`, `gc.zig:250`), and
`allocBytes` (`gc.zig:215`) may run `collectGarbage` first. The new object is not on the VM
stack yet, so it is white, gets swept, and `freeObject` frees `items`/`chars` while they
are still `undefined`. `next_gc = bytes_allocated * 2` after a collection can be small, so
the window is real; under `stress_gc` it is certain.

**Steps to reproduce:**
1. Run any program that builds an array literal with `--debug`/stress GC enabled (or a
   heap near `next_gc`).
2. Observe the crash in `freeObject` on the half-initialised object.

**Expected:** A freshly allocated object survives the allocation of its own payload.

**Actual:** It can be swept between `allocObject` and `allocBytes`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory,
CRITICAL `[resources]`; verified by reading at `e7b54e7` and at HEAD `949fc4c`
(`src/gc.zig:183-215`). Fix: pin the new object as a temporary root until the caller has
initialised it (or allocate the payload first).

**Fix:** Allocation no longer collects. `allocObject` and `allocBytes` (`src/gc.zig`) only set
`collection_requested` (on every allocation under `stress_gc`, else when the heap crosses
`next_gc`), and `GC.collectIfRequested` — called once per instruction at the top of the VM's
`run` loop, where every live value is on a root — is the only place a collection starts. One
path covers this bug, Bug 17 and every other caller that holds a half-built object or a popped
operand in a Zig local across an allocation.

**Test:** `src/vm_gc_test.zig` — "an object allocated under stress survives the allocation of
its own payload (Bug 15)", "a finished but unrooted object survives the next object allocation
under stress", and the stress-mode and threshold program runs.

---

## [x] Bug 16: GC — `markValue` treats `.future` as a primitive, so an async return payload's objects are collected while `await` still points at them

**Status:** Fixed

**System:** VM GC reachability — when `src/gc.zig` collects (`allocObject`/`allocBytes`) and what it marks (`markRoots`/`markValue`), against every `createGC` caller in `src/vm.zig`, `src/vm_value.zig`, `src/vm_builtins.zig`

**Description:** `op_return` from an async function stores the result in a heap `*Value`
(`src/vm.zig:593` at HEAD, `:587` at `e7b54e7`) and wraps it in a Future. `GC.markValue`
(`src/gc.zig:374`) lists `.future` with `.int, .float, .bool_, .char_, .void_` and marks
nothing, so a payload holding an array/string/struct is unreachable to the collector.

**Steps to reproduce:**
1. `async fn f() -> [i32] { return [1, 2, 3] }`; hold the Future across further
   allocations that trigger a collection; then `await` it.

**Expected:** The array survives until the Future is consumed.

**Actual:** It is swept; `await` reads freed memory.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory,
CRITICAL `[correctness]`; verified by reading at `e7b54e7` and at HEAD `949fc4c`
(`src/gc.zig:374`, `src/vm.zig:593`). Fix: mark `future.value.*` in `markValue`.

**Fix:** `GC.markValue` (`src/gc.zig`) marks through a Future's payload box
(`.future => |f| if (f.value) |v| self.markValue(v.*)`).

**Test:** `src/vm_gc_test.zig` — "a completed Future's payload is marked, so its array survives
a collection (Bug 16)".

---

## [x] Bug 17: VM — `trim`/`slice`/`substring` pop the receiver, then allocate from a slice borrowed out of it

**Status:** Fixed

**System:** VM GC reachability — when `src/gc.zig` collects (`allocObject`/`allocBytes`) and what it marks (`markRoots`/`markValue`), against every `createGC` caller in `src/vm.zig`, `src/vm_value.zig`, `src/vm_builtins.zig`

**Description:** In `invokeStringMethod` (`src/vm.zig:1485` trim, `:1537` slice, `:1575`
substring at HEAD; `:1477/:1531/:1569` at `e7b54e7`) the receiver is popped, then a
sub-slice of `str.chars` is handed to `ObjString.createGC`, which can run a collection. A
temporary receiver (`("  " + name).trim()`) is unrooted by then, so its chars are freed and
then copied from.

**Steps to reproduce:**
1. Build a temporary string and call `.trim()` on it with the heap near `next_gc`.

**Expected:** The trimmed copy is taken before the receiver can be freed.

**Actual:** Use-after-free of the receiver's bytes.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory,
CRITICAL `[resources]`; verified by reading at both commits. Fix: create the new string
before popping the receiver, or pin it.

**Fix:** Bug 15's fix — allocation never collects, so the popped receiver's bytes stay valid
until the method's instruction ends; the collection its allocation requests runs at the next
instruction boundary, after the result is on the stack. `invokeStringMethod` is unchanged.

**Test:** `src/vm_gc_test.zig` — "a string method's popped receiver survives a collection
triggered by the method's own allocation (Bug 17)" (segfaulted in `internString` copying the
freed receiver on the unfixed tree).

---

## [x] Bug 34: Codegen — `getTypeSize` sizes `char` as 1 byte and omits alignment padding, so enum payload stores overlap

**Status:** Fixed

**System:** enum payload layout — `variantPayloadStruct` in `src/codegen/emit.zig` (the
enum literal's stores, `registerMonomorphizedEnum`, `registerNonGenericEnum`)

**Description:** `getTypeSize` (`src/codegen/emit.zig:38329` at HEAD, `:31565` at `e7b54e7`)
lists `.char_` with the 1-byte types (`:38333`) while `typeToLLVM` lowers `char` to `i32`
(`:37811`), and its struct/tuple branch sums raw sizes with no padding (`:38342`). The
enum-literal emitter uses the running sum as the store offset inside the payload byte
array (`:11025`, `:11045` at HEAD; `:9871`, `:9891` at `e7b54e7`) and the monomorphized-enum
registration uses it for the slot size. `layout.zig:93` and `types_emit.zig` both say
`char` is 4 bytes.

**Steps to reproduce:**
1. `enum T { C(char, i32) }`; `let t: T = T.C('x', 42)`; match and print both fields.
2. `enum E { V(i8, i64) }` — the `i64` lands at offset 1 in a 9-byte slot.

**Expected:** `'x'` and `42`.

**Actual:** The 4-byte `'x'` store is overwritten from offset 1 by the 4-byte `42` store;
both read back garbage.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — codegen territory,
CRITICAL + HIGH `[correctness]`; verified by reading at both commits. Fix: return 4 for
`char_`, align each offset and the total as `layout.zig:177` does.

**Reproduced 2026-10-21:** a multi-element payload cannot be destructured in a match (the
parser stops at `T::C(c, n)`), so step 1 cannot print both fields. The bug shows in two
other ways: a `char` payload gets a 1-byte slot, so `Glyph::Ch('x')` reads back as
16958837 after a by-value copy, and a `Hold(Mixed)` payload with `Mixed { a: i8, b: i64 }`
gets 9 bytes for a 16-byte struct, so `b` reads back as garbage. Steps 1 and 2's stores
sit at offset 1 in the IR.

**Fix:** `getTypeSize` is gone. `variantPayloadStruct` builds an unnamed LLVM struct of a
variant's payload element types (each through `typeToLLVM`, the types the stores use);
`variantPayloadSize` takes its size from the module's data layout and
`variantPayloadOffset` each element's offset (`LLVMOffsetOfElement`). The enum literal's
tuple and struct stores, and both enum registrations' slot sizes, go through them.

**Test:** `test/native/enum_payload_layout.kl` (exit 0 in `scripts/run-native-tests.sh`),
and the runner's `enum_payload_offsets` IR check on the same file.

---

## [x] Bug 44: `process_run` space-joins `cmd` and `args` into one `popen` shell string — argument boundaries are lost and metacharacters execute

**Status:** Fixed

**System:** native process_run — `emitProcessRun` in `src/codegen/emit.zig`

**Description:** `emitProcessRun` (`src/codegen/emit.zig:27215`, `popen` at `:27365` at HEAD;
`:24928`/`:25065` at `e7b54e7`) builds `"<cmd> <arg1> <arg2>…"` and hands it to `popen`,
i.e. `/bin/sh -c`. The checker declares `args: List#[string]` as separate arguments.
Raised by every `/qa-review` run over this commit since 2026-09-01; never filed.

**Steps to reproduce:**
1. `process_run("touch", ["a b.txt"])`; 2. `process_run("echo", ["; rm -rf x"])`.

**Expected:** One file `a b.txt`; the literal text echoed.

**Actual:** Two files; a second command runs.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
HIGH `[security]`; verified by reading at both commits. Fix: `posix_spawn`/`execvp` with a
real argv (the Phase 6 `process_spawn` path may already be the model).

**Fix:** `emitProcessRun` appends each argument through `klar_procrun_quote_arg`
(`getOrDeclareProcRunQuoteArg`, `src/codegen/emit.zig`), which quotes it for the shell
`popen` starts: `'…'` with `'` as `'\''` on POSIX; on Windows, unchanged when nothing in it
needs quoting, else `^"…^"` with MSVCRT backslash rules and a `^` before each cmd.exe
metacharacter. `cmd` stays a shell command line, passed as written: the existing callers
(`"exit 1"`, `awk '…'`, `selfhost/main.kl`'s `klar_bin + " dump-ast"`) rely on that, so the
suggested `execvp` with a real argv was not taken. The Windows arm is checked only by a
cross-compile here; the nightly Windows job runs the test.

**Test:** `test/native/process_run_args.kl`

---

## [x] Bug 49: `klar build` and `klar check` exit 0 when compilation fails

**Status:** Fixed

**System:** driver exit status — `checkFile`, `buildNative` and `main` in `src/main.zig`

**Description:** At `e7b54e7`, `buildNative` and `checkFile` print type/codegen errors and
`return` normally (`src/main.zig:2620`), so the process exits 0, while `fmt` and `test`
call `process.exit(1)`; `scripts/run-module-tests.sh:42` gates on the build's exit code,
which can never fail. `docs/getting-started/cli-reference.md` promises non-zero. **At HEAD
the exit mechanism changed** (`main` is `pub fn main(minimal: …) !void` at `:476`, no
`process.exit` calls remain) — the error paths at `:3420` still `return`; whether `main`
now converts that to a non-zero status is the thing to check before fixing.

**Steps to reproduce:**
1. `klar build broken.kl; echo $?` and `klar check broken.kl; echo $?`.

**Expected:** Non-zero.

**Actual:** `0` at `e7b54e7`, and still `0` at `b663b0c` (2026-10-18, macOS arm64) for
every failure measured: a type error (`let x: i32 = "s"`) under both `check` and `build`,
and a failed ownership check under `check` (`klar check move_probe.kl` prints
`Ownership check failed with 1 error(s): 4:13 [use_after_move]` and exits 0, where
`move_probe.kl` is `var a: String = String.from("abc")`, `let b: String = a`,
`println(a.as_str())`). Scripts and CI therefore cannot see any of these failures.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[error-handling]`; verified by reading at `e7b54e7`, unverified at HEAD.

**Fix:** A failed command now returns `error.CommandFailed` after printing why, and `main`
(`src/main.zig`, now a wrapper around `runCli`) turns that error into exit status 1. Every
failure path of `buildNative`, `checkFile` and the `build`/`check` argument handling in
`runCli` returns it, including a failed ownership check and `check --partial` with
diagnostics; `runNativeFileWithOptions` propagates a failed build instead of swallowing it,
and the compile and setup failures of `runVmFile` and `runInterpreterFile` (`run --vm`,
`run --interpret`) return it too.
The `--scope-at` / `--expected-type-at` queries still exit 0 on a program with type errors,
since they answer a question about it. Fixed with Bug 77. Exiting 1 on ownership errors
exposed ownership-checker false positives in four selfhost sources; they are expected
failures in `scripts/run-selfhost-tests.sh` until Bug 132 is fixed
(`docs/decisions/2026-10-23-ownership-errors-exit-1.md`).

**Test:** `scripts/run-args-tests.sh`, section "klar check / klar build exit status (Bug
49)", with `test/args/exit_status_type_error.kl` and `test/args/exit_status_parse_error.kl`.

---

## [x] Bug 51: A parse error in an *imported* module is swallowed by `catch continue`, and the build reports success

**Status:** Fixed

**System:** module discovery — the `parseModuleSource` discovery loops in `src/main.zig`

**Description:** `parseModuleSource(…) catch continue` skips the module in the discovery
loop of `run --interpret`, `build`, `check` and `--vm` (`src/main.zig:1198`, `:3086`,
`:4460`, `:6009` at HEAD; `:959`, `:2554`, `:3774`, `:5331` at `e7b54e7`); `module_ast`
stays null, check and emit skip it, and if the entry uses none of its symbols the build
prints "Parse error in …" and then succeeds. `runTestFile` alone treats it as fatal.

**Steps to reproduce:**
1. Two files; the imported one has a syntax error; the entry imports it but uses nothing.

**Expected:** Build fails.

**Actual:** "Parse error in …" followed by a successful build.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[error-handling]`; verified by reading at both commits. Fix: treat it as fatal, as the test
runner does.

**Fix:** every discovery loop (`run --interpret`, `build` and native `run`, `check`,
`--vm`, and the test runner) now calls one function, `discoverModules` in
`src/main.zig`, which stops at the first module that cannot be read or parsed; the
command exits 1 with only that parse error printed, so the "module '<name>' not found"
type error Bug 49 had made fatal no longer follows it. Under `check --partial` the
module is skipped instead, discovery and the queries carry on, and the run exits 1 at
the end (`docs/decisions/2026-10-27-import-parse-error-stops-discovery.md`).

**Test:** `scripts/run-args-tests.sh` § "a parse error in an imported module stops
discovery (Bug 51)" with `test/args/import_parse_error.kl` and
`test/args/import_parse_error_helper.kl`. Before the fix each of check, build, run,
run --vm and run --interpret printed the parse error and then "module
'import_parse_error_helper' not found".

---

## [x] Bug 56: `klar run` writes its temporary binary to the predictable `/tmp/klar-run-<unix-seconds>` without `O_EXCL`

**Status:** Fixed

**System:** klar run temp binary — `runNativeFileWithOptions` in `src/main.zig`

**Description:** `runNativeFileWithOptions` formats `/tmp/klar-run-{timestamp}`
(`src/main.zig:3774` at HEAD, `:3121` at `e7b54e7`; the Windows arm the same) and the linker
writes it. On a shared host the path can be pre-created as a symlink; two runs in the same
second clobber and delete each other's binary.

**Steps to reproduce:**
1. Two `klar run` invocations in the same second.

**Expected:** Independent temp files.

**Actual:** Same path.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[security]`; verified by reading at both commits. Fix: a unique 0700 temp directory.

**Fix:** `runNativeFileWithOptions` (`src/main.zig`) builds into a fresh directory made
by `compat.makeTempDir` (`src/compat.zig`): `mkdtemp(3)` on POSIX, so a random
`klar-run-XXXXXX` name with mode 0700, under `$TMPDIR` when set and non-empty, else
`/tmp`; on Windows a timestamped `klar-run-<hex>` under `%TEMP%` made by an exclusive
create and retried on a clash. The binary is `klar-run` inside it. Every path that used
to delete the binary removes the directory, a failed build removes it before returning,
and a directory that cannot be made fails the run with exit 1
(`docs/decisions/2026-10-27-klar-run-temp-dir.md`).

**Test:** `scripts/run-args-tests.sh` § "klar run builds into its own temp directory
(Bug 56)" with `test/args/run_temp_dir.kl` (POSIX only). Before the fix the binary was the
0755 file `/tmp/klar-run-<seconds>`, `$TMPDIR` was ignored, and an unusable `$TMPDIR`
did not stop the run (it exited 42).

---

## [x] Bug 63: Assignment to an immutable `let` binding passes `klar check` and compiles natively

**Status:** Fixed

**System:** assignment target checking — `checkAssignTarget` in `src/checker/type_utils.zig`, called by `checkBinary` (`src/checker/expressions.zig`) and `checkAssignment` (`src/checker/statements.zig`)

**Description:** The checker's assignment path (`src/checker/expressions.zig:392` at HEAD, `:356`
at `e7b54e7`) runs only `isAssignable`, which is true for every identifier, index, field and
deref; it never consults the binding's mutability. The one site that does (`statements.zig:78`)
handles an `assign` statement node the parser never produces, because `=` is lowered as an infix
binary operator. Result: `let x = 1; x = 2` is accepted at check time, compiled by the native
backend, and executed; only the tree-walking interpreter refuses, and only at runtime.

**Steps to reproduce:**
1. `fn main() -> i32 { let x: i32 = 1  x = 2  return x }`
2. `klar check prog.kl` · `klar build prog.kl && ./build/prog; echo $?` · `klar run --vm prog.kl; echo $?` · `klar run --interpret prog.kl`

**Expected:** `klar check` reports "cannot assign to immutable binding `x`" and every backend refuses.

**Actual:** (Klar 0.5.0, 2026-09-05) `check`: "All checks passed". `build`: succeeds; the native binary exits **2** (the mutated value). `--vm`: exits 0. `--interpret`: "Runtime error in main: ImmutableAssignment" (exit 1) — the only backend that notices, and at runtime.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-05 — checker territory, CRITICAL
`[correctness]`, found independently by two runs; verified by reading at both commits and by
running the four commands above on the installed compiler. Fix: check `sym.mutable` in the
binary-assign path (the symbol carries it — `expressions.zig:315` reads it for references), or
route `=` to the statement node that already checks it.

**Fix:** Every `=` and `op=` target goes through one check, `checkAssignTarget`
(`src/checker/type_utils.zig`), which refuses a bare name bound immutably (`let`, a
parameter) with `mutability_error` "cannot assign to immutable binding '<name>'". The
file path (`checkBinary`) and the REPL's statement node (`checkAssignment`, built only by
`parseReplInput`) both call it, so the REPL no longer refuses element and field writes
through a `let` that a file accepts; that question is Bug 130. Since every backend runs
the checker first, `check`, `build`, `run` and `run --interpret` all stop with the error.

**Test:** `test/check/immutable_let_assign.kl`, `test/check/immutable_let_compound_assign.kl`,
`test/check/immutable_param_assign.kl`, `test/native/immutable_let_assign_build_error.kl`;
`test/check/mutable_var_assign_pass.kl` keeps `var` assignable.

---

## [x] Bug 66: Klar does not compile for Windows since the Zig 0.16 migration

**Status:** Fixed

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim),
`src/main.zig` `getStdOut`/`getStdErr`

**Description:** The Zig 0.15.2 → 0.16.0 migration (`2c69c7f`, 2026-04-20) rebuilt file,
directory and process I/O in `src/compat.zig` on libc and POSIX file descriptors, and says
so: `initArgs` "only targets the platforms currently exercised by the Klar build (macOS,
Linux)". There is no Windows path in the file. CI's Windows jobs, which would have caught
it, never ran after that date because the Linux gate they wait on was red on the stale Zig
pin. So both Windows targets CI builds (`x86_64-windows` full suite, `aarch64-windows`
cross-compile) fail to compile.

**Steps to reproduce:**
1. On macOS with Zig 0.16.0: `zig build -Dtarget=aarch64-windows --prefix <scratch dir>`
   (the CI `cross-compile-windows-arm64` job's command).
2. The same with `-Dtarget=x86_64-windows`.

**Expected:** `klar.exe` is produced for both targets, as it was on Zig 0.15.2.

**Actual:** (2026-09-26, `ci/baseline-zig-016` at `dd207a6`) both fail with the same
6 errors, and these are only Zig's first analysis wave, so more will follow once they are
fixed:
- `std/c.zig:10648`, `:10657`: "dependency on libc must be explicitly specified" (the
  aarch64 cross-compile does not link libc; `compat.zig` calls `std.c.*` unconditionally,
  65 call sites)
- `src/compat.zig:842`: `cwd()` builds a POSIX `AT_FDCWD` integer where Windows needs a
  `HANDLE`
- `src/compat.zig:885`: `initArgs` stores `minimal.args.vector`, which is `[]const u16` on
  Windows
- `src/main.zig:45`, `:55`: `std.os.windows.kernel32.GetStdHandle` no longer exists in 0.16

**Found by:** the CI baseline item (PLAN.md Next Up, 2026-09-26), running the Windows
ARM64 job's command locally before pushing.

**Fix:** Windows gets its own implementation of the compat surface, over Zig 0.16's
cross-platform `std.Io` (`std.Io.Dir`, `std.Io.File`, `std.process.spawn`,
`std.process.Args`/`Environ`, `std.Io.Clock`) on the process-wide single-threaded `Io`, in
the new `src/compat_windows.zig`. Every `compat` entry point in `src/compat.zig` returns into
it first when the target is Windows; the POSIX code after that branch is what macOS and
Linux still run. Linking libc on Windows was rejected: Windows libc has no `openat`,
`fstatat`, `readdir`, `fork` or `waitpid`, and the aarch64-windows build links no libc at
all. The 20 `kernel32.GetStdHandle` sites (`main.zig`, `interpreter.zig`, `vm.zig`,
`vm_builtins.zig`, `repl.zig`, `lsp.zig`, `meta_query.zig`, `formatter.zig`,
`interop/kira_manifest.zig`) read `std.Io.File.stdout/stderr/stdin().handle`. The registry
client (`src/pkg/registry.zig`) connects through `std.Io.net` on Windows. On Windows,
`klar run` exits with the child's exit code cut to 8 bits: std already reports a Windows exit
status as a `u8` (`std/Io/Threaded.zig:15196`), so the `@truncate` before `compat.exit`
changes nothing.

**Test:** none: the reproduction is the cross-compile itself.
`zig build -Dtarget=x86_64-windows` and `-Dtarget=aarch64-windows` into a scratch prefix
both fail at `fa3c287` and both produce `klar.exe` after the fix. With LLVM enabled (the CI
x86_64 job), `zig build-exe -fno-emit-bin -target x86_64-windows-gnu -lc` against the LLVM
headers and the same for `zig test` both type-check clean. That the Windows binary *runs*
correctly (the full suite on `windows-latest`) only the CI Windows job can show.

---

## [x] Bug 67: Klar does not compile for Linux since the Zig 0.16 migration

**Status:** Fixed

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim),
`src/main.zig` `getStdOut`/`getStdErr`

**Description:** Zig 0.16 defines `std.c.Stat` and `std.c.fstat` as `void` on Linux (std
steers callers to statx). `compat.File.stat` calls `std.c.fstat` and `compat.Dir.statFile`
and `statFromCStat` use `std.c.Stat`, so Klar has not compiled for Linux since the 0.16
migration (`2c69c7f`). The macOS gates stayed green because macOS still has both, and the
Linux CI gate never got as far as compiling Klar: it failed first in `build.zig` on the stale
Zig 0.15.2 pin. The baseline CI run would have hit this at the gate job, and nothing
behind the gate would have run.

**Steps to reproduce:**
1. On macOS with Zig 0.16.0, at `fa3c287`: `zig build-exe -fno-emit-bin -target
   x86_64-linux-gnu -lc -I /opt/homebrew/opt/llvm/include --dep build_options
   -Mroot=src/main.zig -Mbuild_options=<file with pub const has_llvm: bool = true;>`
2. The same with `-target aarch64-linux-gnu`.

**Expected:** Both type-check clean, as the macOS target does.

**Actual:** `src/compat.zig:325:25: error: type 'void' not a function` (`std.c.fstat`), and
once that is bypassed, `type 'void' does not support field access` on `st.mode` in
`statFromCStat`.

**Found by:** the Bug 66 port (2026-09-26), type-checking the Linux targets to confirm the
port left them alone.

**Fix:** `compat.File.stat` and `compat.Dir.statFile` stat through the `statx` syscall on
Linux (`linuxStat` in `src/compat.zig`, `AT_EMPTY_PATH` for the open-file case), returning
the same `compat.Stat` shape. macOS keeps `std.c.fstat`/`fstatat`, untouched.

**Test:** none: the reproduction is the type-check in Steps to reproduce, red at
`fa3c287`, clean for both Linux targets after the fix, for `zig build-exe` and `zig test`
alike. Whether the Linux binary links against CI's LLVM 17 and passes the suite only the
CI Linux jobs can show.

---

## [x] Bug 68: On macOS, `compat.Dir.createFile` ignores `truncate` and `exclusive` — a shorter rewrite leaves the old file's tail behind

**Status:** Fixed

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim)

**Description:** `createFile` (`src/compat.zig:525-528`) builds its `openat` flags from Linux
octal literals: `0o100` for `O_CREAT`, `0o1000` for `O_TRUNC`, `0o200` for `O_EXCL`. macOS
numbers them differently (`O_CREAT` 0x200, `O_TRUNC` 0x400, `O_EXCL` 0x800). So on macOS
`0o1000` sets `O_CREAT`, `0o100` sets `O_ASYNC` and `0o200` sets `O_FSYNC`. `truncate` and
`exclusive` are never honoured. Any rewrite shorter than the file it replaces (`klar fmt`,
`klar.lock`, `klar.json`) keeps the old file's trailing bytes. Present since the 0.16
migration (`2c69c7f`).

**Steps to reproduce:**
1. Through `compat`, write "LONG CONTENT HERE 1234567890" to a file.
2. `writeFile` the same path with "short".
3. Read it back. Also `createFile(.{ .exclusive = true })` on that existing file.

**Expected:** "short" (5 bytes); the exclusive create fails with `PathAlreadyExists`.

**Actual:** `'shortCONTENT HERE 1234567890'` (28 bytes); the exclusive create returns a handle.

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-26 — GenA; probe
`scratch/qa-shardA/probe/probe.zig` — reviewer's evidence, not re-read.

**Fix:** `createFile` and `openFile` build their `openat` flags as `std.c.O`, std's
per-target layout, so `CREAT`, `TRUNC`, `EXCL` and the access mode are the target's own
bits; `mapOpenErrno` maps `EEXIST` to `PathAlreadyExists`, which an exclusive create of an
existing file now returns (`src/compat.zig`, fix/bug-68-69-compat-flags).

**Test:** `src/compat_test.zig` — "Dir.createFile truncates…" and "Dir.createFile
exclusive refuses an existing file with PathAlreadyExists".

---

## [x] Bug 69: On macOS, `compat.Dir.deleteTree` never removes directories — `klar clean` leaves `build/` behind

**Status:** Fixed

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim)

**Description:** `deleteTree` (`src/compat.zig:659`) hard-codes `AT_REMOVEDIR = 0x200`,
which is the Linux value; the comment calls it common to both. On macOS it is 0x80, so the
final `unlinkat` of each directory is a plain file unlink, which fails on a directory, and the
error is discarded. Files inside are deleted and every directory stays.

**Steps to reproduce:**
1. `makePath("…/tree/sub")`, then write a file in it.
2. `deleteTree("…/tree")`, then `access("…/tree")`.

**Expected:** `access` fails; the tree is gone.

**Actual:** `access` succeeds and `tree/sub/` is still on disk.

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-26 — GenA; probe
`scratch/qa-shardA/probe/probe2.zig` — reviewer's evidence, not re-read.

**Fix:** `deleteTree` passes `std.c.AT.REMOVEDIR` (0x80 on macOS, 0x200 on Linux) to its
final `unlinkat` (`src/compat.zig`, fix/bug-68-69-compat-flags).

**Test:** `src/compat_test.zig` — "Dir.deleteTree removes nested directories, not only
their files".

---

## [x] Bug 72: On Windows every `compat.Child.spawn` fails before the child starts — every `klar build` link fails with no linker output

**Status:** Fixed

**System:** platform layer — `src/compat_windows.zig` `io()`, the one `std.Io` every Windows
compat call runs on

**Description:** `compat_windows.zig` runs every call on
`std.Io.Threaded.global_single_threaded`, whose allocator is `Allocator.failing`
(`std/Io/Threaded.zig:1677`). `std.process.spawn` on Windows builds the command line and
searches PATH in an arena over that allocator (`processSpawnWindows`, `:15578`), so every
spawn returns `error.OutOfMemory` before `CreateProcess` runs. `linker.zig` maps it to
`LinkerFailed`, and every native build on Windows prints "Linker error: Linker failed" with
nothing from `link.exe`, because `link.exe` never started.

**Steps to reproduce:**
1. CI run 36291851109, Windows (full suite), job 108543946245.
2. Same mechanism on macOS: `std.process.spawn(Io.Threaded.global_single_threaded.io(),
   .{ .argv = &.{"true"} })` returns `error.OutOfMemory`; the same call on a `Threaded`
   given a real allocator spawns and exits 0.

**Expected:** `klar build` links through `link.exe` and the native, selfhost, module, app and
args suites run on Windows.

**Actual:** 370 builds fail with "Linker error: Linker failed. Check that all required
libraries are available." (native 6/375 passed, selfhost 29/549, module 2/26, app 1/10,
args 55/61).

**Found by:** PR 44's first CI run (2026-09-27), reproduced from `scratch/win-job.log` and the
macOS spawn repro above.

**Fix:** `compat_windows.zig` runs on its own copy of std's `init_single_threaded` with
`std.heap.page_allocator` in place of `Allocator.failing`, so spawn (and every other Windows
compat call that allocates inside `std.Io`) gets memory. Everything else about the `Io` is
unchanged: the process environment block for PATH, no worker threads.

**Test:** `src/compat.zig` test "Child spawns a program found on PATH and reports its exit
code" (`cmd.exe /c exit 3` on Windows). Only the Windows CI job runs it on the Windows path.

---

## [x] Bug 73: Native runtime checks fail into a bare `unreachable` — on aarch64 Linux a failed bounds check falls through instead of trapping

**Status:** Fixed

**System:** native codegen — `src/codegen/emit.zig`, the failure block of every runtime check
(array, slice and List bounds, `List.set`, overflow, `!`, `unwrap`, `unwrap_err`, match
failure)

**Description:** Each runtime check branches to a failure block that holds only LLVM
`unreachable`. That is undefined behavior, not a trap: LLVM emits a trap for it only where
the target turns on TrapUnreachable (Darwin does; the x86 Linux gate's `array_bounds` also
stopped), and on aarch64 Linux it
emits no instruction at all, so a failed check runs off the end of the function into
whatever code follows. It also licenses the optimizer to delete the check. Klar promises no
undefined behavior and bounds-checked indexing.

**Steps to reproduce:**
1. `klar build test/native/array_bounds.kl -c --target aarch64-linux --emit-asm`.
2. Read `main`: the `bounds.fail` block (`.LBB0_2`) is empty and is the last label before
   `.Lfunc_end0`. The macOS build of the same file has `brk #0x1` there.

**Expected:** Every failure block traps on every target (`llvm.trap`), so `array_bounds`
aborts.

**Actual:** On the Linux ARM64 runner `klar_test_array_bounds` never exited; the job hung
98 minutes until the run was cancelled (CI run 36291851109, job 108543946262).

**Found by:** PR 44's first CI run (2026-09-27), reproduced locally by cross-compiling to
aarch64 Linux assembly.

**Fix:** New `Emitter.emitTrap` (`llvm.trap`, then `unreachable`). All 17 failure blocks
call it: the 16 runtime-check sites and `match.failed`. The aarch64 Linux `bounds.fail` block
is now `brk #0x1`. Left as bare `unreachable`: blocks after a call that does not return
(`abort`, `exit`), merge blocks no branch reaches, the two `?` fallbacks the checker rules
out, and the wasm unsupported-feature trap (wasm's `unreachable` always traps).

**Test:** `test/native/runtime_traps.kl`, checked by `runtime_trap_lowering` in
`scripts/run-native-tests.sh`.

---

## [x] Bug 74: A negative narrow signed index passes the native bounds check — `arr[k]` with an `i8` of -1 reads before the array

**Status:** Fixed

**System:** native codegen — `src/codegen/emit.zig`, the failure block of every runtime check

**Description:** The bounds check zero-extends a narrow index before its unsigned compare,
but the GEP takes the raw index, which LLVM sign-extends (`src/codegen/emit.zig:9898-9930`;
the same pattern at `:5160-5185` and `:9957-9990`). An `i8` of -1 becomes 255 for the check,
passes against any length above 255, and then addresses element -1. The checker accepts any
integer index type (`src/checker/expressions.zig:1149`). Reads and writes both go out of
bounds, with no trap: the undefined behavior Bug 73's work set out to remove.

**Steps to reproduce:**
1. `var arr: [i32; 300] = @repeat(0, 300)`, `let one: i8 = 1`, `let zero: i8 = 0`,
   `let k: i8 = zero - one`, `let v: i32 = arr[k]`, then `println`.
2. `klar build` it and run the binary.

**Expected:** The bounds check traps.

**Actual:** The program prints and exits normally (probe `scratch/probe/neg_index.kl`, macOS
arm64, 2026-09-27: "read arr[-1] without trapping", exit 7).

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-27 — GenA2; verified by probe.

**Fix:** One bounds check, `Emitter.emitCheckedIndex`, for every trapping index: the eight
array and slice read, write and `ref arr[i]` sites, the three List index reads, and
`List.set` (which List index writes also use). It extends the index by its own signedness
(sign for a signed index, zero for an unsigned one) to at least 64 bits, compares it
unsigned against the zero-extended length, and returns that same i64 for the address. The
unsigned half of the bug went too: a `u8` of 200 was zero-extended for the check and
sign-extended to -56 by the GEP, so `arr[k] = 42` wrote outside `arr[200]`. An index read
through a field or element takes its signedness from `isExprSigned`, which calls it signed
(Bug 95): an unsigned one above its signed maximum now traps instead of misaddressing.

**Test:** `test/native/runtime_checks/index_neg_i8_read.kl`, `index_neg_i8_write.kl`,
`index_neg_i8_slice.kl` (each `// Expected: trap`), and
`test/native/runtime_checks/unsigned_index_and_division.kl`.

---

## [x] Bug 75: Native integer `/` and `%` have no zero or MIN/-1 check — `10 / 0` returns 0 on arm64

**Status:** Fixed

**System:** native codegen — `src/codegen/emit.zig`, the failure block of every runtime check

**Description:** Integer `/` and `%` lower to bare `sdiv`/`udiv`/`srem`/`urem`
(`src/codegen/emit.zig:4570-4581`), which is LLVM undefined behavior for a zero divisor and
for `MIN / -1`. x86 raises SIGFPE; aarch64 returns 0. The VM returns `DivisionByZero`
(`src/vm.zig:1294`), so the backends disagree on the same program.

**Steps to reproduce:**
1. `fn main(args: [String]) -> i32`, `let z: i32 = args.len() - 1`, `let r: i32 = 10 / z`,
   `println("10 / 0 returned {r}")`.
2. `klar build` it and run the binary with no arguments.

**Expected:** A runtime trap, as the VM reports division by zero.

**Actual:** Prints "10 / 0 returned 0" and exits 7 (probe `scratch/probe/div_zero.kl`, macOS
arm64, 2026-09-27).

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-27 — GenA2; verified by probe.

**Fix:** One lowering, `Emitter.emitCheckedDivRem`, for integer `/` and `%` and for `/=`
and `%=` on a local, an array element, a field and a dereference. Before dividing it
branches to a trapping `div.fail` block when the divisor is zero, or, for a signed
dividend, when it is MIN and the divisor -1. An unsigned dividend has no MIN / -1 case.
The four compound sites always emitted `sdiv`/`srem`; they now pass the target's
signedness, so a `u8` of 200 `/= 3` is 66, not 238. Left unchecked: three internal
divisions whose divisor is a nonzero constant or a channel capacity.

**Test:** `test/native/runtime_checks/div_by_zero.kl`, `mod_by_zero.kl`,
`div_assign_by_zero.kl`, `div_min_neg_one.kl`, `mod_min_neg_one.kl` (each
`// Expected: trap`), and `test/native/runtime_checks/unsigned_index_and_division.kl`.

---

## [x] Bug 76: `klar build -c -o <path>` fails when the path is on another filesystem — the freestanding tests are red on Ubuntu 26.04

**Status:** Fixed

**System:** file move — `compat.Dir.rename` (`src/compat.zig`), called by `buildNative`'s
`-c -o` path (`src/main.zig`)

**Description:** `-c` emits the object under `build/` and then renames it to the `-o` path.
`compat.Dir.rename` is a bare `renameat`, which fails with `EXDEV` when the two paths are on
different filesystems, and it maps `EXDEV` to `Unexpected`. Ubuntu 26.04 mounts `/tmp` as
tmpfs, so every `-c -o /tmp/…` build fails there.

**Steps to reproduce:**
1. Mount a RAM disk: `diskutil erasevolume HFS+ KlarXdev $(hdiutil attach -nomount ram://20480)`.
2. `klar build test/native/freestanding/bare_metal_target.kl --target aarch64-none-elf
   --freestanding -c -o /Volumes/KlarXdev/b.o`.

**Expected:** The object file lands at `/Volumes/KlarXdev/b.o`.

**Actual:** `Failed to rename object file: Unexpected`, and no file. In CI run 36301572227
(PR 45's first run on `ubuntu-26.04`) the gate's freestanding tests failed this way, 2 of 2.

**Found by:** PR 45's CI run 36301572227 (2026-09-27); reproduced locally on a RAM disk
2026-09-28.

**Fix:** `compat.Dir.rename` tries the rename first. When it fails with `CrossDevice`
(`EXDEV`, or `NOT_SAME_DEVICE` from Windows `dirRename`), it copies the file to the
destination and deletes the source (`copyThenDelete`), as `mv` does. Only a cross-filesystem
move stops being atomic. Every caller goes through this one path: `buildNative`'s `-c -o`,
and the same-directory temp-file rename in `src/main.zig`, which never crosses filesystems.

**Test:** `src/compat.zig`, test "Dir.rename moves a file onto another filesystem" (runs the
cross-device case on Linux via `/dev/shm`, and on macOS when a RAM disk is mounted at
`/Volumes/KlarXdev`).

---

## [x] Bug 77: A failed `klar build` prints its error and exits 0

**Status:** Fixed

**Description:** `buildNative` reports a failure by writing to stderr and returning from a
`!void` function, so `main` sees success. `src/main.zig` has about 80 such paths. The `-c -o`
rename failure also leaves the object file in the current directory.

**Steps to reproduce:**
1. Mount a RAM disk at `/Volumes/KlarXdev` and check out a tree before Bug 76's fix.
2. `klar build test/native/freestanding/bare_metal_target.kl --target aarch64-none-elf
   --freestanding -c -o /Volumes/KlarXdev/b.o; echo $?`.

**Expected:** A nonzero exit status.

**Actual:** `Failed to rename object file: Unexpected`, exit status 0, and
`bare_metal_target.o` left in the current directory (seen 2026-09-28 while reproducing
Bug 76).

**Found by:** Builder on `ci/upgrade-runners-actions`, 2026-09-28, while reproducing Bug 76.

**Fix:** Bug 49's fix: every `buildNative` failure path returns `error.CommandFailed`, which
`main` turns into exit status 1. The object file a failed `-c -o` rename leaves behind is
Bug 131.

**Test:** `scripts/run-args-tests.sh`, section "klar check / klar build exit status (Bug
49)" (build on a type error, a parse error and a missing file). The rename failure itself
needs a second filesystem and has no test here; `src/compat.zig`'s cross-device rename test
covers the rename.

---

## [x] Bug 78: `run-unit-tests.sh` counts a skipped Zig test as a failure — the Windows job is red on a skip

**Status:** Fixed

**Description:** The wrapper reads `N/M tests passed` from `zig build test --summary all` and
sets `failed = M - N`. Zig counts a test that returns `error.SkipZigTest` in `M` but not in
`N`, so one skip made the wrapper report one failure and exit 1 while `zig build test`
itself succeeded. Bug 76's test skips on Windows, which exposed it.

**Steps to reproduce:**
1. Put a stub `zig` first on `PATH` that prints
   `Build Summary: 4/4 steps succeeded; 293/294 tests passed (1 skipped)` and exits 0.
2. `./scripts/run-unit-tests.sh`.

**Expected:** `All 293 tests passed (1 skipped)`, exit 0.

**Actual:** `1/294 tests failed`, exit 1. CI run 36473776418, Windows (full suite): "run test
293 pass, 1 skip", then "✗ Unit Tests failed".

**Found by:** CI run 36473776418 on `ci/upgrade-runners-actions`, 2026-09-28.

**Fix:** The wrapper reads the skip count from the parenthesis after `tests passed` only and
sets `failed = M - N - K` (`scripts/run-unit-tests.sh`). The summary line names the skips.
The first fix matched the first `(K skipped)` on the line, so a skipped build step or a
`(1 skipped, 1 failed)` test count still miscounted (qa-review 2026-09-28).

**Test:** `scripts/test-run-unit-tests.sh`, run by `run-tests.sh`: a stub `zig` prints real
Zig 0.16 summary lines (no skips, a skip, a skip beside a failure, a skipped step) and the
test checks the wrapper's exit code and `.test-results.json` counts.

---

## [x] Bug 79: Native `integration` module test crashes intermittently (SIGABRT or SIGSEGV, ~3% of runs)

**Status:** Fixed

**System:** contextual literal width — `emitExprWithHint` in `src/codegen/emit.zig`, the
codegen side of the checker's `checkExprWithHint`: `List.push`, `Sender.send`, tuple
elements

**Description:** The natively built integration binary sometimes dies before printing
anything, with SIGABRT (exit 134) or SIGSEGV (exit 11). The same binary passes on most runs,
so the crash depends on something that varies between runs (heap addresses, uninitialized
memory, timing), not on the input. The test writes and deletes the fixed paths
`/tmp/klar_integration_test.json` and `/tmp/klar_integration_manifest.json`, and the first
sighting guessed that another checkout raced on them. The second sighting rules that out as
the lead: it reproduced with no other Klar test run live.

**Steps to reproduce:**
1. `./zig-out/bin/klar build test/module/integration/main.kl -o <bin>`
2. Run `<bin>` 200 times and count nonzero exits.

**Expected:** `integration` exits 0 on every run.

**Actual:** First sighting, on `fix/gc-reachability` at `225f232`, 2026-09-29:
`✗ integration (expected: 0, got: 134)`, empty output. That rebuilt binary then exited 0 in
80 direct runs. Second sighting, on `plan/protect-main` at `1565e9b` plus a PLAN.md-only
edit, 2026-09-29: the same `./run-tests.sh` failure (2161/2162). The rebuilt binary then
crashed in **6 of 200** direct runs (exit 134 four times, exit 11 twice), with no other Klar
test run live. The next full `./run-tests.sh` passed 2162/2162.

**Found by:** Builder on `fix/gc-reachability`, 2026-09-29, re-gating PR 43.

**Cause:** heap corruption, not a race. Every crash is in test 11 (`test_hash_pipeline`), in
`stdlib/sha256.kl`. `init_k` pushes 64 constants into a `List#[u32]`; the 31 above i32 max
(`k.push(2870763221)`, …) were emitted as i64 and stored 8 bytes into a 4-byte slot. At a
buffer's last slot (index 7, 15, 31, 63) the extra 4 bytes land on the next heap block. When
that block is the header of `sha256`'s input list, the low half of its data pointer becomes
0, and `sha256_pad` faults at `0x100000000` (SIGSEGV) or a later `realloc` aborts on the bad
pointer (SIGABRT). The checker typed each literal as the element type through
`checkExprWithHint`; codegen emitted `push`'s argument with no hint at all. `Sender.send` had
the same gap. `MallocScribble=1` makes the crash likely: 22 of 40 runs failed.

**Fix:** `emitExprWithHint` (`src/codegen/emit.zig`) mirrors `checkExprWithHint`: the hint
reaches a literal, a bare `None`, an `Ok`/`Err`/`Some`/`None` call and a tuple (through
parentheses) and nothing nested inside them. `List.push` passes the list's element type,
`Sender.send` the channel's (`getSenderElementType`), and tuple elements their own element
type, which also stops a tuple element's hint leaking into an index literal or a user
call's arguments inside it. The integration binary then
passed 60 of 60 runs under `MallocScribble=1`.

**Test:** `test/native/list_push_literal_width.kl`, `test/native/channel_send_literal_width.kl`,
`test/native/hint_reach_literal_width.kl`

---

## [x] Bug 83: `send` on a `Sender#[T]` function parameter emits no code, so the receiver blocks forever

**Status:** Fixed

**System:** Native channels — `isSenderExpr` / `getSenderElementType` in `src/codegen/emit.zig`

**Description:** The send dispatch (`src/codegen/emit.zig:12370-12388`) recognises a sender
through `isSenderExpr` (`:31070`), which looks for a local marked `is_sender` and then asks
the checker. A `Sender#[T]` that arrives as a function parameter matches neither, so the
`send` call falls through and nothing is emitted: the function body loads `%tx` and returns.
The receiver never gets a value and `recv()` blocks forever. `getSenderElementType` uses
the same two-step lookup and would fail the same way once the dispatch is fixed.

**Steps to reproduce:**
1. `fn produce(tx: Sender#[i64]) -> void { tx.send(7) }`, and in `main` create a channel,
   call `produce(tx)`, then `rx.recv()`.
2. `klar build` it with `--emit-llvm` and run it.

**Expected:** `@produce` calls the channel send, and `recv()` returns 7.

**Actual:** `define void @produce(ptr %0)` contains only `load ptr %tx` and `ret void`; the
binary hangs until it is killed.

**Found by:** /qa-review on fix/bug-79-integration-crash, 2026-09-29 — GenA — reviewer's evidence (probe `scratch/qa79a/send_param.kl`, IR and hang), not re-read.

**Fix:** Only a `let` recorded the channel fields (`is_sender`, `is_receiver`,
`channel_element_type`) on its local; a function parameter and a `var` of the same type did
not, and the checker fallback in `isSenderExpr` cannot see a parameter once its function
has been checked. Both now take them from `getChannelTypeInfo(type_)`, as the `let` does
(`src/codegen/emit.zig`). A `var Sender` hung the same way and is fixed with it. Methods,
generic functions and closures taking a `Sender` fail earlier, at LLVM verification: see
Bug 85.

**Test:** `test/native/channel_param_endpoints.kl`

---

## [x] Bug 84: A bare `None` in a tuple element or a `push` argument is emitted as `i32 0`

**Status:** Fixed

**System:** contextual literal width — `emitExprWithHint` in `src/codegen/emit.zig`, the
codegen side of the checker's `checkExprWithHint`: `List.push`, `Sender.send`, tuple
elements

**Description:** `emitExprWithHint` sets `expected_type` for a bare `None` identifier, but
`emitIdentifier` (`src/codegen/emit.zig:~4481`) never reads it, so every bare `None`
outside `return` becomes the `i32 0` placeholder. A tuple is then built from `{i32, i32}` and
read as `{?i64, i32}`. A `push(None)` stores 4 bytes into a 16-byte optional slot, which
leaves the payload uninitialized; the tag reads 0 only by luck.

**Steps to reproduce:**
1. `let t: (?i64, i32) = (None, 3)` then `return t.1`; separately
   `var os: List#[?i64] = List.new#[?i64]()`, `os.push(None)`, with `--emit-llvm`.
2. `klar build` and run.

**Expected:** Exit 3; the push stores a full `?i64` none value.

**Actual:** Exit 192; the IR has `store i32 0, ptr %push.elem_ptr`. It is the same before
and after Bug 79's fix.

**Found by:** /qa-review fix-check on fix/bug-79-integration-crash, 2026-09-29 — GenA — reviewer's evidence (probes `scratch/qa79a/fc_none.kl`, `fc_pushnone.ll`), not re-read.

**Fix:** `emitIdentifier` (`src/codegen/emit.zig`) emits a bare `None` that is not a local
as `emitNone` of the hinted optional when `expected_type` is an optional, as `None()` does.
The tuple is now built as `{ {i1, i64}, i32 }` and `push(None)` stores the whole `{i1, i64}`.
The push half has no runtime symptom (the 4-byte zero also zeroed the tag); it is checked
in the IR only.

**Test:** `test/native/none_hint_width.kl`

---

## [x] Bug 86: `send` on a struct-field or tuple-field `Sender` emits no code, so the receiver blocks

**Status:** Fixed

**System:** Native channels — `isSenderExpr` / `getSenderElementType` in `src/codegen/emit.zig`

**Description:** `isSenderExpr` (`src/codegen/emit.zig:31095`) and `isReceiverExpr` (`:31110`)
recognise a local marked `is_sender`/`is_receiver`, then ask the checker. A target that is not
a bare identifier, such as a struct field `w.tx.send(v)` or a tuple field `pair.0.send(v)`, is
neither, so the send falls through and nothing is emitted. This happens in `main` as well as
in a function, and it is Bug 83's mechanism on a different target.

**Steps to reproduce:**
1. `struct W { tx: Sender#[i64] }`, build `w` from `channel#[i64]()`'s sender, then
   `w.tx.send(7)` followed by `rx.recv()`.
2. `klar build` and run it.

**Expected:** `recv` returns 7.

**Actual:** The send emits only the field GEP and load. With a later `send(1)`, `recv` reads
1 (probes exit 1). Without one, `recv` blocks forever.

**Found by:** /qa-review on fix/bug-83-sender-param, 2026-09-29 — GenA — reviewer's evidence
(probes `scratch/qa83/struct_field_main.kl`, `param_recv_via_field.kl`, `struct_field_sender.kl`), not re-read.

**Fix:** Every channel test (`isSenderExpr`, `isReceiverExpr`, `getSenderElementType`,
`getReceiverElementType`, and `recv`'s element width) now goes through
`channelEndpointOf` (`src/codegen/emit.zig`), which reads the declared type of a local or
of a struct or tuple field path rooted at one (`localPathType`), at any depth, before
falling back to the checker. The per-local `is_sender`/`is_receiver`/`channel_element_type`
flags are gone: the local's recorded `semantic_type` carries the same fact. Impl methods
(with `Self` read as the impl's struct) and monomorphized functions and methods record it
for their parameters too, and a field path through a generic struct (`Holder#[i32]`)
reads the monomorphized struct's fields. Closure parameters do not, since a native closure
cannot yet take a struct parameter at all (the call fails LLVM verification).

**Test:** `test/native/channel_field_endpoints.kl`

---

## [x] Bug 87: An aliased channel endpoint type is not a channel endpoint — `send` hangs or fails verification

**Status:** Fixed

**System:** Native channels — `isSenderExpr` / `getSenderElementType` in `src/codegen/emit.zig`

**Description:** `getChannelTypeInfo` (`src/codegen/emit.zig:7786-7803`) counts only a literal
`generic_apply` of `Sender`/`Receiver` as a channel type. An alias (`type Tx = Sender#[i64]`)
is not resolved, so a `let` of that type gets no channel fields and a parameter of that type
is lowered as `i32`. Since Bug 83's fix, parameters and `var`s go through the same helper
and share the gap.

**Steps to reproduce:**
1. `type Tx = Sender#[i64]`, then `let tx: Tx = pair.0`, `tx.send(4000000000)`, `rx.recv()`.
2. Separately, `fn produce(tx: Tx) -> void { tx.send(1) }` called with the sender.
3. `klar build` and run each one.

**Expected:** The value arrives, as it does with `Sender#[i64]` written out.

**Actual:** The `let` case hangs (`timeout 5` exit 124). The parameter case fails LLVM
verification with `call void @produce(ptr %tx3)`, where the function is declared `i32`.

**Found by:** /qa-review on fix/bug-83-sender-param, 2026-09-29 — GenA — reviewer's evidence
(probes `scratch/qa83/alias_let.kl`, `alias_param.kl`), not re-read.

**Fix:** A local's `semantic_type` is its declared type resolved through the checker, so
an alias of `Sender#[T]`/`Receiver#[T]` resolves to the endpoint, and `channelEndpointOf`
(Bug 86's one path) reads it for a `let`, a `var` or a parameter. `namedTypeToLLVM` lowers
a named alias of an endpoint as `typeExprToLLVM` lowers a spelled-out `Sender#[T]` (the
pointer), so a parameter of the alias matches its call site. How that pointer relates to
the `{ ptr }` endpoint layout elsewhere is Bug 85's question, unchanged here.

**Test:** `test/native/channel_alias_endpoints.kl`

---

## [x] Bug 89: A non-channel type alias lowers to `i32` — wrong-width parameters and a compiler segfault

**Status:** Fixed

**System:** native codegen — `namedTypeToLLVM` in `src/codegen/emit.zig`

**Description:** `namedTypeToLLVM` (`src/codegen/emit.zig:7418-7433`) resolves an alias only
for extern types and, since Bug 87, for channel endpoints. Every other alias falls through
to the `i32` default, so a parameter or local declared through `type Id = i64` or
`type P = (i64, i64)` gets the wrong LLVM type.

**Steps to reproduce:**
1. `type Id = i64` with `fn f(x: Id) -> i64 { return x }`, called from `main`; or
   `type P = (i64, i64)` with `let pair: P = (1, 2)` then `pair.0`.
2. `klar build` it.

**Expected:** It builds; the alias lowers as the type it names.

**Actual:** The first fails LLVM verification (`ret i32 %x1` in a function returning `i64`).
The second segfaults the compiler in `LLVMStructGetTypeAtIndex` (`emitFieldAccess`, `:9864`).

**Found by:** /qa-review on fix/bug-86-channel-field-alias, 2026-09-29 — GenA — reviewer's
evidence (probes in the review scratchpad), not re-read.

**Fix:** The emitter records every non-generic `type Name = T` under its module
(`registerTypeAlias`, from `registerAllStructDecls`), and reads aliases under the module
whose code it is emitting, a monomorphized generic body included (`decl_alias_scopes`).
A `pub` alias is also kept by bare name, which is how an importer finds it; two modules
exporting a `pub` alias of the same name still collide there, the last registered winning.
`resolveAliasTypeExpr` follows a named type through its aliases, and `namedTypeToLLVM`
lowers an alias as the type expression it names. These sites resolve the declared type:
the `let` and `var` arms of `emitStmt`, the parameter loops of `emitFunction` and
`emitImplMethods` (a `ref` parameter's inner type included), the literal hint a `let`,
`var` or return type asks the checker for (`substituteAliases`, at every depth of a tuple,
optional, array, result or generic argument), a struct field's recorded type name, and a cast's target in `emitTypeCast` and
`isExprSigned`. The
struct name, signedness, string, array and collection readers below them see the named
type. Reading the code turned up the same cause past the LLVM type: a struct alias lost its
field names (`UnsupportedFeature`), an unsigned alias compared and divided as signed, and a
string alias local read `len()` as 0. The duplicate signedness reader `isTypeSigned` is
gone, its callers on `isTypeExprSigned`. A generic alias is still unrecorded.

**Test:** `test/native/type_alias_lowering.kl`, `test/native/type_alias_readers.kl`,
`test/native/type_alias_declarations.kl`, `test/module/type_alias_scope/`

---

## [x] Bug 90: A channel endpoint reached by an index or a `for` binding is not an endpoint

**Status:** Fixed

**System:** Native channels — `isSenderExpr` / `getSenderElementType` in `src/codegen/emit.zig`

**Description:** `channelEndpointOf` (`src/codegen/emit.zig:7780-7823`) finds an endpoint
through a local or a field path rooted at one (`localPathType`). An index expression has no
case there, and a `for` loop binding is registered without `semantic_type`, so both fall to
the checker fallback, which cannot see them. The send is silently dropped, as in Bug 86.

**Steps to reproduce:**
1. `let txs: [Sender#[i64]; 1] = [tx]` then `txs[0].send(4000000001)` and `rx.recv()`; or
   `for t: Sender#[i64] in txs { t.send(4000000001) }` followed by a sentinel send.
2. `klar build` it and run.

**Expected:** The value arrives on the receiver.

**Actual:** The indexed send emits nothing and the `recv` hangs (exit 124); the loop
binding's send is dropped and `recv` reads the sentinel (exit 1).

**Found by:** /qa-review on fix/bug-86-channel-field-alias, 2026-09-29 — GenA — reviewer's
evidence (probes `arr.kl`, `forl.kl`), not re-read.

**Fix:** `localPathType` (`src/codegen/emit.zig`), the declared-type reader behind Bug 86's
one path `channelEndpointOf`, now reads an index of an array, a slice or a List as the
element type, so `txs[0]`, `s[0]` on a slice parameter, `fleet.txs[0]` and `ws[0].tx` resolve
like any field path. A `for` binding over an array, slice, List or Set records its annotated
type (which the parser requires) as its `semantic_type`, as a `let` does, and a `for (k, v)`
over a Map records the Map's key and value types.

**Test:** `test/native/channel_index_endpoints.kl`

---

## [x] Bug 97: An array variable or `@repeat` assigned to a slice is not converted natively — `let s: [i32] = arr` crashes

**Status:** Fixed

**System:** array-to-slice coercion — the `let` and `var` declaration paths in
`src/codegen/emit.zig` (`is_slice_decl and is_array_literal_value`, ~2636 and ~2807) and
the slice-typed struct field path (~9901), which call `convertArrayToSlice` only for an
array literal

**Description:** A slice-typed declaration converts its value to `{ ptr, len }` only when
the value is an array literal. Any other array value, such as an array variable or an
`@repeat(...)`, takes the normal path and stores the array's bytes straight into the slice
slot, so the slice's pointer and length are the array's first elements. The interpreter runs
both programs correctly.

**Steps to reproduce:**
1. `let arr: [i32; 3] = [1, 2, 3]`, `let s: [i32] = arr`, `if s.len() != 3 { return 1 }`,
   `if s[2] != 3 { return 2 }`, `return 0`.
2. The same with `let s: [i32] = @repeat(7, 3)` and `if s.len() != 3 { return 1 }`.
3. `klar build` each and run; then `klar run --interpret`.

**Expected:** Both exit 0, as they do under `--interpret`.

**Actual:** The array variable exits 138 (SIGBUS); `@repeat` exits 1 (the length is wrong).
With `var arr: [i32; 300]` the same line exits 139 or 133 depending on size (probes
`scratch/probe74/coerce.kl`, `rep.kl`, `sl*.kl`, macOS arm64, 2026-09-30).

**Found by:** Builder on fix/bug-74-75-runtime-checks, 2026-09-30, writing Bug 74's slice
test; verified by probe.

**Fix:** Every stored array-to-slice coercion goes through one path, `emitSliceValue`
(`src/codegen/emit.zig`, beside `convertArrayToSlice`), which decides on the emitted value's
type rather than the AST's shape: any array value is copied to a heap backing and becomes
`{ ptr, len }`, a large `@repeat` is written straight into that backing, and a slice passes
through unchanged. The `let` and `var` declarations of a `[T]` take it ahead of the
large-`@repeat` path, a plain `=` to a slice variable takes it, and so does a slice-typed
struct field initializer. Function arguments keep `convertArgIfNeeded`'s stack copy, which
lives as long as the call. (fix/bug-97-array-slice-coercion, 2026-10-04)

**Test:** `test/native/array_to_slice_coercion.kl`

---

## [x] Bug 98: `List#[Id]` of a module-private alias crashes the compiler when another module declares its own `Id`

**Status:** Fixed

**System:** type alias scope — the element-type readers in `src/codegen/emit.zig`
(`getListTypeInfo` `:7795`, array/slice readers `:7769`, `:7777`, `List.new` `:18353`,
`Map.new` `:20233-20234`, `:21946`)

**Escaped from:** fix/bug-89-type-alias-lowering (PR 53) — scoped aliases for declared,
parameter and return types, but not for the element-type readers, and its Fix text says
every `let` and `var` reads its own module's alias

**Description:** Bug 89's fix substitutes a module's own aliases before the codegen asks the
checker for a declared type. The readers that get a collection's element type still ask the
checker directly, and the checker does not keep aliases per module, so when two modules each
declare `type Id` the element type of `List#[Id]` can be the other module's `Id`.

**Steps to reproduce:**
1. Module `a`: `type Id = i64`, `pub fn f() -> Id { var xs: List#[Id] = List.new#[Id]();
   xs.push(5000000000); let k: i32 = 0; return xs[k] }`.
2. Module `b`: `type Id = i32`, `pub fn b_val() -> Id { return 7 }`.
3. `main.kl` imports both and returns 42 when `f()` is 5000000000 and `b_val()` is 7.
4. `klar build main.kl`.

**Expected:** It builds and exits 42.

**Actual:** The compiler crashes with "integer does not fit in destination type" at
`src/codegen/emit.zig:4472`. It builds and exits 42 without module `b`, with `List#[i64]`,
or when `b`'s `Id` is also `i64` (probe `scratch/gb89/mod/q/r3_l3/`).

**Found by:** /qa-review fix-check round 3 on fix/bug-89-type-alias-lowering, 2026-09-30 —
GenB, reply received after PR 53 merged; filed by /qa-review on fix/bug-74-75-runtime-checks
— reviewer's evidence (probe with three controls), not re-read.

**Fix:** Every place `src/codegen/emit.zig` asks the checker to resolve a type expression now
goes through `resolveExpectedType`, which substitutes the current module's aliases first
(Bug 89's `substituteAliases`, which recurses through optional, array, slice, tuple and generic
arguments but not into a function type: Bug 109): the array, slice, List, Map and Set element
readers, `List.with_capacity`, `Map.new` / `Map.with_capacity` (`resolveMapEntrySize`),
`Set.with_capacity`, `channel_create`, `getVariantPayloadType` and `resolveTypeExprDirect`.
The crash was intermittent, not certain: an unscoped `Id` falls through to the checker's
`lookupSymbolAcrossModules`, which walks a pointer-keyed map of module scopes, so which
module's `Id` it found changed from run to run.

**Test:** `test/module/type_alias_elements/` (in `scripts/run-module-tests.sh`)

---

## [x] Bug 99: `*p += …` (any compound assignment) through an `inout` parameter hangs the compiler or fails LLVM verification

**Status:** Fixed

**System:** deref compound assignment — the `.unary` deref arm of compound assignment in
`src/codegen/emit.zig` (`ptr_elem_type = LLVMGetElementType(typeOf(ptr))`, `:5518`)

**Description:** The compound-assignment path through a dereference takes the load type
from `LLVMGetElementType` of the pointer's LLVM type. Pointers are opaque, so that call
returns no real element type, and every `op=` arm loads with a garbage type. Plain
`*p = *p + 1` works (`test/native/ref_inout.kl`).

**Steps to reproduce:**
1. `fn bump(p: inout i32) -> void { *p += 1 }`, called with `ref d` from `main`.
2. The same with `p: inout u8` and `*p += 1.as#[u8]`, or `*p /= 3.as#[u8]`.
3. `klar build` each.

**Expected:** Each builds; `d` is updated through the reference.

**Actual:** The `i32` form fails LLVM verification (`%addtmp = add half %loadtmp, i32 1`);
the `u8` forms never finish building (killed after 20 s) (probes `scratch/qr7475/h5.kl`,
`h7.kl`, `h2.kl`, macOS arm64, 2026-09-30).

**Found by:** /qa-fix on fix/bug-74-75-runtime-checks, 2026-09-30, writing the deref case
of finding #1's test; verified by probe (the `+=` arm is untouched by that branch).

**Fix:** `emitDerefAssignment` takes the load type from `inferDerefType`, the one pointee
lookup the `*p` read now also calls (its inline copy in `emitUnary` `.deref` deleted);
`inferDerefType` gained the reference parameter's `reference_inner_type`
(`src/codegen/emit.zig`).

**Test:** `test/native/deref_compound_assign.kl`

---

## [x] Bug 106: A second `let x: T = cell.get()` after `cell.set(v)` segfaults natively

**Status:** Fixed

**System:** Cell — the native `Cell.new` / `.get()` / `.set()` lowering in
`src/codegen/emit.zig`

**Description:** `test/native/cell_basic.kl` crashes with SIGSEGV (exit 139) and the native
runner reports it as passing, because the test has no `get_expected()` entry (Bug 7). The
crash needs a `let` bound from `get()` after a `set()`: returning `counter.get()` directly
works.

**Steps to reproduce:**
1. `let counter: Cell#[i32] = Cell.new(10)`, `let initial: i32 = counter.get()`,
   `counter.set(42)`, `let updated: i32 = counter.get()`, `return updated`.
2. `klar build` it and run the binary.

**Expected:** Exit 42.

**Actual:** Exit 139 (SIGSEGV). The same program with `return counter.get()` in place of the
second `let` exits 42 (probes `scratch/c/c2.kl`, `scratch/c/c3.kl`, macOS arm64).

**Found by:** PR 56 session's exit-code count from the `./run-tests.sh` output at `b9d81b2`,
2026-10-04; re-run individually and narrowed by the Bug 98 pick-up, 2026-10-04.

**Cause:** not `get()` or `set()`. `tryGetRcInnerType` gives `Cell.new(v)` an inner type
like `Rc.new(v)`, and the `let`/`var` lowering registered every variable with an inner type
as an Rc droppable. At scope exit `klar_rc_drop` read a refcount 16 bytes before the Cell's
stack storage, decremented it and freed it when it hit zero. Whether that crashed depended
on the stack layout, which is why the second `let` mattered.

**Fix:** `isCellExpr` (`src/codegen/emit.zig`) tells a Cell (`Cell.new(v)` or a variable
bound to one) from an Rc; `LocalValue.is_cell` records it. The `let` and `var` lowering skip
`registerDroppable` for a Cell, and `isRcType` no longer reads a Cell variable as an Rc.

**Test:** `test/native/cell_basic.kl` (now expects 42) and `test/native/cell_shapes.kl`,
plus the `cell_drop_lowering` IR check in `scripts/run-native-tests.sh` (exactly one
`klar_rc_drop` call in `cell_shapes.kl`, the Rc's).

---

## [x] Bug 107: A generic function with a `fn(T) -> T` parameter segfaults natively when it calls it

**Status:** Fixed

**System:** generic function-typed parameters — monomorphization of a generic function whose
parameter is a function type, in `src/codegen/emit.zig` (`declareMonomorphizedFunction` and
the indirect call through the parameter)

**Description:** `test/native/meta_pure_generic.kl` crashes with SIGSEGV (exit 139) and the
native runner reports it as passing (Bug 7). `meta pure` is not involved: the crash is
`apply#[T](f: fn(T) -> T, x: T)` calling `f(x)`. The test's other two generic functions,
`identity#[T]` and `add_generic#[T: Ordered]`, work.

**Steps to reproduce:**
1. `fn apply#[T](f: fn(T) -> T, x: T) -> T { return f(x) }`.
2. In `main`: `let inc: fn(i32) -> i32 = |x: i32| -> i32 { return x + 1 }`,
   `let e: i32 = apply#[i32](inc, 5)`, print `e`, return 0.
3. `klar build` it and run the binary.

**Expected:** Prints `6`, exits 0.

**Actual:** Exit 139 (SIGSEGV), nothing printed (probe `scratch/c/m2.kl`, macOS arm64).

**Found by:** PR 56 session's exit-code count from the `./run-tests.sh` output at `b9d81b2`,
2026-10-04; re-run individually and narrowed by the Bug 98 pick-up, 2026-10-04.

**Cause:** not the call through `f`. `declareMonomorphizedFunction` passes every parameter
over 8 bytes byval, a pointer to the caller's copy, and a closure (`{ ptr, ptr }`) is 16
bytes. `emitMonomorphizedFunction` stored that pointer into the parameter's alloca as if
it were the value, so the body read the pointer's bytes as the closure and called garbage.
A struct over 8 bytes passed to any generic function was read the same way: no crash, the
wrong fields (`identity#[Point]` with two `f64` fields).

**Fix:** `bindParamAlloca` (`src/codegen/emit.zig`) is the one path both function bodies,
`emitFunction` and `emitMonomorphizedFunction`, bind a parameter through: a byval
parameter is loaded through its pointer and copied. `isByvalParam` reads the
`byval_functions` entry by user parameter index, so an sret return does not shift it.

**Test:** `test/native/meta_pure_generic.kl` (now expects 0), `test/native/generic_byval_params.kl`
and `test/native/generic_byval_sret.kl`.

---

## [x] Bug 108: Using a `String` after `.drop()` segfaults natively

**Status:** Fixed

**System:** String drop — the native `String.drop()` lowering in `src/codegen/emit.zig`
(the heap-header `String` representation)

**Description:** `test/native/string_drop.kl` crashes with SIGSEGV (exit 139) and the native
runner reports it as passing (Bug 7). The test, and the method's comment, say a dropped
`String` is reset to empty and can be pushed to again. `drop()` alone is safe; the next use
of the variable crashes, which is consistent with `drop()` freeing the heap header and
leaving the variable pointing at it.

**Steps to reproduce:**
1. `var s1: String = String.from("Drop me")`, `s1.drop()`, `println(s1.len().to_string())`,
   `return 0`.
2. `klar build` it and run the binary.

**Expected:** Prints `0`, exits 0.

**Actual:** Exit 139 (SIGSEGV). Dropping and returning without touching `s1` again exits 0
(probes `scratch/c/s.kl`, `scratch/c/s2.kl`, macOS arm64).

**Found by:** PR 56 session's exit-code count from the `./run-tests.sh` output at `b9d81b2`,
2026-10-04; re-run individually and narrowed by the Bug 98 pick-up, 2026-10-04.

**Fix:** `emitStringDrop` (`src/codegen/emit.zig`) freed the data buffer *and* the heap
header, then stored null into the variable's header pointer; every later String method
dereferences that header with no null check, so the next use read address 0. It now frees
the buffer only and resets the header in place to `{ null, 0, 0 }`, the state
`String.new()` builds, as `emitListDrop` already does for a List. A second `drop()` frees
`free(NULL)`, a no-op.

**Test:** `test/native/string_drop.kl` (the native runner now expects exit 0 for it; exit
139 before the fix).

---

## [x] Bug 111: Native `+=`, `-=` and `*=` wrap silently on overflow; `a = a + 1` traps

**Status:** Fixed

**System:** compound-assignment overflow — the `.add_assign`/`.sub_assign`/`.mul_assign`
arms in `src/codegen/emit.zig` (`emitAssignment` and `emitDerefAssignment`, ~5479), which
use plain `buildAdd`/`buildSub`/`buildMul` instead of the `*.with.overflow` path (~4745)
that binary `+`, `-`, `*` take

**Description:** Klar defines plain integer arithmetic to trap on overflow (wrapping is
`+%`, saturating `+|`). Natively, `a = a + 1` traps, but `a += 1` on the same value wraps,
directly and through an `inout` reference. `/=` and `%=` already go through
`emitCheckedDivRem`, so division by zero traps.

**Steps to reproduce:**
1. `var a: i32 = 2147483647`, then `a += 1`, `return 0` from `main`.
2. `klar build` it and run the binary; repeat with `a = a + 1`.

**Expected:** Both trap (exit 133), as the interpreter's `.trap` compound assignment does.

**Actual:** `a += 1` exits 0 with `a` wrapped; `a = a + 1` exits 133 (probes
`scratch/rv99m/direct.kl`, `deref.kl`, `plain.kl`, macOS arm64, 2026-10-17).

**Found by:** /qa-review on fix/bug-99-deref-compound-assign, 2026-10-17 — GenA WATCH
(`emit.zig:5503`, read as matching native semantics); verified by the main loop's probe
against `a = a + 1`.

**Fix:** Every compound-assignment target (variable, array element, struct field, deref)
computes its stored value through `emitCompoundValue` (`src/codegen/emit.zig`), which
maps `op=` to the operation of `emitNumericOp`, the one `emitBinary` also uses for
`+ - * / %`: `*.with.overflow` on integers, signed or unsigned by the target's type.

**Test:** `test/native/runtime_checks/add_assign_overflow.kl`, `sub_assign_overflow.kl`,
`mul_assign_overflow.kl`, `elem_add_assign_overflow.kl`, `field_mul_assign_overflow.kl`,
`deref_add_assign_u8_overflow.kl`.

---

## [x] Bug 113: A call through a function-typed parameter is typed `fn(..i32) -> i32`, so any other signature fails native build

**Status:** Fixed

**System:** function-typed parameters — the parameter binders in `src/codegen/emit.zig`
(`emitFunction`, `emitMonomorphizedFunction`) record no `closure_return_type` /
`closure_param_types`, so `emitClosureCallTyped` falls back to `i32` for every argument
and the return

**Cut set:** v0.6.0 — added by Philip 2026-10-17 (PLAN.md Next Up, "v0.6.0 cut set"):
higher-order code a trial program would plausibly write hits it.

**Description:** A parameter of type `fn(A) -> R` is bound without its signature, so the
call `f(x)` in the body is built as `i32 (ptr, i32)`. With `A` or `R` other than `i32`
LLVM verification rejects the module. Plain and generic functions both fail.

**Steps to reproduce:**
1. `fn applyf(f: fn(f64) -> f64, x: f64) -> f64 { return f(x) }`; in `main`:
   `let half: fn(f64) -> f64 = |v: f64| -> f64 { return v / 2.0 }`,
   `if applyf(half, 9.0) != 4.5 { return 4 }`, `return 0`.
2. `klar build` the file. Repeat with `fn apply#[T](f: fn(T) -> T, x: T) -> T` called as
   `apply#[f64](half, 9.0)`.

**Expected:** Both build and exit 0.

**Actual:** `LLVM Module verification failed: Call parameter type does not match function
signature!` (`call i32 %fn.ptr(ptr %env.ptr, double %x1)`), no binary (probes
`scratch/g_ng.kl`, `scratch/g_f.kl`, macOS arm64, 2026-10-17).

**Found by:** the Bug 107 pick-up, fix/bug-107-generic-fn-param, 2026-10-17, while
widening its test to `apply#[f64]`. Not Bug 107's cause (that was the byval pointer read
as a value), so it was left out of that branch.

**Fix:** `tryGetClosureTypeInfo` records the parameter types as well as the return (it
returned `null` for them, so a `let`-bound closure called with an `f64` failed the same
way), `tryGetClosureTypeInfoFromType` does the same for a checker type, and every binder
records the signature: `let`/`var` as before, plain-function and closure parameters
through `paramLocalValue`, monomorphized parameters from the concrete type, and a
generic parameter named in a monomorphized body (`let id: fn(T) -> T`) lowers to its
concrete type (`src/codegen/emit.zig`, fix/bug-113-fn-typed-params, 2026-10-20).

**Test:** `test/native/fn_typed_param_calls.kl`.

---

## [x] Bug 114: A closure that reads a field of its struct parameter fails native build with `UnsupportedFeature`

**Status:** Fixed

**System:** function-typed parameters — the parameter binders in `src/codegen/emit.zig`
(`emitFunction`, `emitMonomorphizedFunction`) record no `closure_return_type` /
`closure_param_types`, so `emitClosureCallTyped` falls back to `i32` for every argument
and the return

**Cut set:** v0.6.0 — added by Philip 2026-10-17 (PLAN.md Next Up, "v0.6.0 cut set",
the Bug 113 line): rides with Bug 113, same System.

**Description:** `emitClosure` binds each closure parameter into `named_values` by hand
with only `value`, `ty` and `is_signed` (`src/codegen/emit.zig` ~13216), so a struct
parameter carries no struct type name. Field access on it (`p.x`) then has no struct to
resolve against and codegen returns `UnsupportedFeature`. The same System as Bug 113: a
hand-built parameter binding that drops the type metadata a `let` binding records, here
in the closure binder rather than the function binders. A closure that only takes the
struct and never reads a field builds, and a closure that returns a struct builds and
runs; struct size does not matter (a one-field struct fails too).

**Steps to reproduce:**
1. `struct Point { x: i32, y: i32 }`; in `main`:
   `let getx: fn(Point) -> i32 = |p: Point| -> i32 { return p.x }`,
   `let pt: Point = Point { x: 7, y: 3 }`, `if getx(pt) != 7 { return 4 }`, `return 0`.
2. `klar build` the file.

**Expected:** It builds and exits 0.

**Actual:** `Codegen error: UnsupportedFeature`, no binary. The closure definition alone
(no call) fails the same way; `|p: Point| -> i32 { return 1 }` builds (probes
`scratch/closure_struct.kl`, `scratch/closure_struct_nocall.kl`,
`scratch/closure_struct_small.kl`, `scratch/closure_struct_unused.kl`, macOS arm64,
2026-10-17, on `main` at da2e8d5).

**Found by:** the Bug 107 Builder while writing that branch's tests (2026-10-17); it
filed nothing then. Reproduced and filed at the next pick-up, plan/bug-113-cut-set.

**Fix:** `emitClosure` binds its parameters through `paramLocalValue`, the binder plain
functions use, so a closure parameter carries a function parameter's metadata (struct
name, reference, collection, string and signature) (`src/codegen/emit.zig`,
fix/bug-113-fn-typed-params, 2026-10-20).

**Test:** `test/native/closure_struct_param.kl`.

---

## [x] Bug 115: A move into a `var` binding is not tracked, so the moved-from name stays usable

**Status:** Fixed

**System:** ownership move tracking — `OwnershipChecker.analyzeVar`
(`src/ownership/checker.zig` ~246), which defines the new variable but never marks the
initializer's identifier moved, as `analyzeLet` (~226) does

**Description:** `let b: String = a` marks `a` moved, and a later use of `a` is
`use_after_move`. `var b: String = a` does not, so `a` stays usable and both names share
one String: a change through `b` shows through `a`. Klar's ownership docs
(`docs/memory/ownership.md` § Move Semantics) say assignment moves a non-Copy value
whatever the binding kind.

**Steps to reproduce:**
1. `push_copy_probe.kl`: `fn main() -> i32 { var a: String = String.from("abc")`,
   `var b: String = a`, `b.push('x')`, `println(a.as_str())`, `return a.len() }`.
2. `klar check` it, then `klar build` it and run the binary.

**Expected:** `klar check` reports `use_after_move` at the `a.as_str()` line.

**Actual:** `All checks passed`, and the binary prints `abcx` (2026-10-18, macOS arm64,
`main` at `b663b0c`). Once Bug 52 makes `build` run the ownership pass, this gap still
lets the program through.

**Found by:** a side note on PR 65 (Bug 108) and the session's probes, 2026-10-18,
discussed with Philip; decision record `docs/decisions/2026-10-18-explicit-move-clone.md`.

**Fix:** `analyzeLet` and `analyzeVar` (`src/ownership/checker.zig`) both end in
`moveInitializer`, which marks a non-Copy owned identifier initializer moved; the rule
used to live inline in `analyzeLet` only. A plain `b = a` assignment still does not move
`a` (Bug 135). The selfhost `klar check` results are unchanged.

**Test:** `test/check/ownership_var_binding_move.kl` (and
`test/check/ownership_var_copy_no_move.kl` for the Copy side).

---

## [x] Bug 116: macOS native link hands `/usr/bin/ld` the Command Line Tools SDK, not the active toolchain's

**Status:** Fixed

**System:** macOS SDK lookup — `findMacOSSDK` (`src/codegen/linker.zig` ~334), the
`-syslibroot` of `linkForPlatform`'s macOS branch

**Description:** `findMacOSSDK` returns the first of two fixed paths that exists,
`/Library/Developer/CommandLineTools/SDKs/MacOSX.sdk` ahead of Xcode's, while the linker
it is handed to is `/usr/bin/ld`, the shim that runs the `ld` of the developer directory
`xcode-select` (or `DEVELOPER_DIR`) names. When the Command Line Tools ship a newer SDK
than the selected Xcode's `ld` understands, every native link fails. The nightly macOS
runner image `macos-26-arm64` 20261013.0424.1 has exactly that: the CLT `MacOSX.sdk` is
`MacOSX27.0.sdk`, whose `libSystem.B.tbd` lists `arm64e.x1-macos`, and the Xcode `ld`
rejects it.

**Steps to reproduce:**
1. On a Mac whose `xcode-select -p` is Xcode, compare `xcrun --show-sdk-path` with the
   path `findMacOSSDK` returns.
2. On the nightly runner, `klar build` any program.

**Expected:** The SDK is the active toolchain's, the one `xcrun --show-sdk-path` names,
and the link succeeds.

**Actual:** Step 1: `findMacOSSDK` returns the CLT path while xcrun names
`/Applications/Xcode.app/.../MacOSX.sdk` (macOS arm64, 2026-10-19). Step 2: `ld: tapi
error: malformed file .../CommandLineTools/SDKs/MacOSX27.0.sdk/usr/lib/libSystem.B.tbd:4:20:
error: unknown architecture arm64e.x1-macos` on every build: 399 native, 33 module, 6
args and 520 selfhost tests failed in nightly run 39132726672 (2026-10-18, `main` at
`b663b0c`).

**Found by:** nightly CI, 2026-10-18, read at the next `/continue-plan` pick-up.

**Fix:** `findMacOSSDK` asks `xcrun --show-sdk-path` first (`xcrunSDKPath`,
`src/codegen/linker.zig`), which names the selected toolchain's SDK and honors `SDKROOT`;
the two fixed paths remain only as the fallback when xcrun cannot answer.

**Test:** `src/codegen/linker.zig` — "findMacOSSDK names the SDK of the toolchain
/usr/bin/ld runs, as xcrun reports it" (now wired into the unit test root,
`src/main.zig`).

---

## [x] Bug 117: Native compound assignment on an `f64` fails LLVM verification

**Status:** Fixed

**System:** compound-assignment overflow — the `.add_assign`/`.sub_assign`/`.mul_assign`
arms in `src/codegen/emit.zig` (`emitAssignment` and `emitDerefAssignment`, ~5479), which
use plain `buildAdd`/`buildSub`/`buildMul` instead of the `*.with.overflow` path (~4745)
that binary `+`, `-`, `*` take

**Description:** Every compound-assignment arm builds integer instructions whatever the
operand type: `add`/`sub`/`mul` directly, `sdiv`/`srem` through `emitCheckedDivRem`'s
non-integer fall-through. On an `f64` the module fails verification ("Integer arithmetic
operators only work with integral types"), so no float `op=` builds natively, on a
variable, an array element, a field or through an `inout` reference. Binary `+` on the
same values picks `fadd`.

**Steps to reproduce:**
1. `var x: f64 = 1.5`, then `x += 2.0`, `return 0` from `main`.
2. `klar build` it. Repeat with `-=`, `*=`, `/=`, `%=`.

**Expected:** It builds, and `x` is 3.5.

**Actual:** `LLVM Module verification failed: Integer arithmetic operators only work with
integral types! %addtmp = add double %loadtmp, 2.000000e+00`, for each of the five
operators (`sdiv double`, `srem double` for the last two); `klar build` still exits 0
(Bug 49). Probes `scratch/b111/f.kl`, `fdiv.kl`, `fmod.kl`, macOS arm64, 2026-10-19.

**Found by:** /continue-plan on fix/bug-111-compound-assign-overflow, 2026-10-19, probing
Bug 111's arms.

**Fix:** Bug 111's: `emitCompoundValue` reads the loaded value's LLVM type and gives a
float `fadd`/`fsub`/`fmul`/`fdiv`/`frem` through `emitNumericOp`, as binary operators do.

**Test:** `test/native/float_compound_assign.kl`.

---

## [x] Bug 118: `.to_string()` on a `string` returns a `String` that segfaults on first use

**Status:** Fixed

**System:** `to_string()` lowering — `emitMethodCall` (`src/codegen/emit.zig`) and
`VM.invokeMethod` (`src/vm.zig`)

**Description:** Any use of a `String` made by calling `.to_string()` on a `string`
crashes the program, natively and under `klar run`; `--interpret` exits 0. No function
parameters are involved: `s.len()` (probe c.kl), the same from a `let a: string` (g.kl),
and `println(s.as_str())` (e.kl) all crash. `String.from("abc")` passed to a function
(b.kl) and `42.to_string()` (f.kl) work. Re-probed 2026-10-20 at 6e7a42c, probes
`scratch/b118/*.kl`; the original report blamed `String` parameters.

**Steps to reproduce:**
1. `fn main() -> i32 { let s: String = "abc".to_string()  if s.len() != 3 { return 3 }  return 0 }`
   (c.kl).
2. `klar build` it and run the binary, then `klar run` it, then `klar run --interpret`.

**Expected:** Exit 0 all three ways.

**Actual:** Exit 139 (segfault) natively and under `klar run`; exit 0 under
`--interpret` (macOS arm64, 2026-10-20).

**Found by:** /qa-review on fix/bug-113-fn-typed-params, 2026-10-20 — code-reviewer;
trigger re-probed and widened the same day.

**Fix:** Native: `emitMethodCall` had no `to_string` arm for a `string` or a `String`
receiver, so the call fell through to the unrecognized-method placeholder `i32 0`, which
was stored into the `String` slot and read as a header pointer. A `string` receiver now
goes through `emitStringFromPtr` (which `String.from` also calls now, in place of its own
copy of the same code), and a `String` receiver through `emitStringClone`. VM:
`invokeMethod`'s `to_string` freed whatever `valueToString` returned, including a
string receiver's GC-owned bytes (a double free) and a bool's static `"true"`/`"false"`
(a bus error); it now frees only when `valueToStringAlloc` says it allocated, and the
`valueToString` wrapper that dropped that flag is gone. Interpreter: `evalMethodCall`'s
`to_string` formatted every receiver with the debug formatter, which quotes a `string`
(`"hello"` came back with length 7); a `string` receiver now converts to a copy of its
own bytes.

**Test:** `test/args/string_to_string_backends.kl` (all three backends, from
`scripts/run-args-tests.sh`), `test/native/string_data_to_string.kl`.

---

## [x] Bug 130: An element or field write through a `let` binding passes `klar check`

**Status:** Fixed

**System:** assignment target checking — `checkAssignTarget` in `src/checker/type_utils.zig`, called by `checkBinary` (`src/checker/expressions.zig`) and `checkAssignment` (`src/checker/statements.zig`)

**Description:** Bug 63's fix refuses `=` and `op=` to a bare immutable name only.
`a[0] = 9` on `let a: [i32; 2]` and `p.x = 5` on `let p: P` still pass, though both
change a value the `let` declared immutable. Refusing every element and field write rooted
in an immutable binding (`isMutable`'s recursion) is not a drop-in fix: it rejects 8
tracked files, every one through an element write on a `List` or slice handle, such as
`self.buf[i] = v` in `stdlib/deque.kl`, `stdlib/btree_map.kl` and `stdlib/priority_queue.kl`,
`list[i] = v` on a `List` parameter in `benchmarks/runtime/quicksort.kl`, and `s[i] = 5` on a
slice in `test/native/runtime_traps.kl`. Before Bug 63's fix the REPL's statement path
refused all of these and files refused none. Decided 2026-10-23
(docs/decisions/2026-10-23-let-depth.md): every element and field write rooted in a `let`
binding or a by-value parameter is a `mutability_error`, handles included. The stdlib
collections' mutating methods take `inout self`, and the other files take `var` or `inout`.
Scope: `src/checker/`, `stdlib/*`, `benchmarks/runtime/quicksort.kl`,
`test/native/runtime_traps.kl`.

**Steps to reproduce:**
1. `struct P { x: i32 }` and `fn main() -> i32 { let a: [i32; 2] = [1, 2]  a[0] = 9  let p: P = P { x: 1 }  p.x = 5  return a[0] + p.x }`
2. `klar check prog.kl`

**Expected:** a `mutability_error` for each of the two writes into a value bound by `let`.

**Actual:** (2026-10-22, fix/bug-63-immutable-assign at cbdce97) "All checks passed".

**Found by:** Builder on fix/bug-63-immutable-assign, 2026-10-22 — measured by checking
every tracked `.kl` file with the full `isMutable` check in place.

---

## [x] Bug 132: The ownership checker reports use-after-move after an early return and after a loop reassignment

**Status:** Fixed

**System:** ownership move tracking — `src/ownership/checker.zig`

**Description:** Two shapes are reported as use-after-move when no use follows a move:
1. A move inside a branch that returns. In `selfhost/checker_decl.kl:120`, `return c`
   sits in an `if` that ends the function, yet later uses of `c` on the fall-through path
   are reported (`125:16`, `134:30`). Same shape: `return ur_ok`
   (`selfhost/checker.kl:1556`, reported at `1559:61`), `return paths`
   (`selfhost/module_resolver.kl:122`, reported at `136:13`, `140:12`).
2. A loop that reassigns the moved name. `p2 = advance(p2)` in `selfhost/parser.kl:163`
   moves `p2` into the call and rebinds it, yet the next iteration's use is reported
   (`163:9`, `163:22`).

**Steps to reproduce:**
1. `klar check selfhost/checker_decl.kl` (likewise `checker`, `module_resolver`,
   `parser`).

**Expected:** `All checks passed`, exit 0.

**Actual:** `Ownership check failed`, every error `[use_after_move]`: 127 in
`checker_decl`, 12 in `checker`, 12 in `module_resolver`, 3 in `parser`; exit 1 since
Bug 49's fix (exit 0, unseen, before it).

**Found by:** Builder on fix/bug-49-exit-status, 2026-10-23 — the selfhost suite went red
once `klar check` exited 1 on ownership errors.

**Fix:** branch states merge in `src/ownership/checker.zig` (`beginBranches`,
`startBranch`, `endBranch`, `finishBranches`). Every in-scope variable's state is saved
at an `if` or `match`, and each branch starts from it. A branch that ends in `return`
drops its moves, and a variable moved at the end of any branch that falls through is
moved afterwards. A `return` in a loop or closure body does not end the enclosing path.
The loop shape had the same cause (`return p2` inside the loop's `if`), plus Bug 135's
re-own on `p2 = advance(p2)`. All 21 selfhost files pass `klar check`, and the selfhost
suite's `OWNERSHIP_XFAIL` list is empty.

**Test:** `test/check/ownership_early_return_move.kl`, `ownership_loop_return_move.kl`,
`ownership_match_return_move.kl`, `ownership_else_branch_fresh.kl`;
`ownership_branch_move_persists.kl` pins that a move in a branch that falls through still
counts.

---

## [x] Bug 135: A plain `b = a` assignment never moves `a`, so the moved-from name stays usable

**Status:** Fixed

**System:** ownership move tracking — `src/ownership/checker.zig`

**Description:** The parser reads `b = a` as an `expr_stmt` holding a `binary` with op
`assign` (`klar dump-ast`), so the ownership checker sees it in `analyzeBinary`, which
analyzes both sides and marks nothing moved. `analyzeAssignment` is never reached for it.
Bug 115's fix covers `let` and `var` initializers only. Klar's ownership docs
(`docs/memory/ownership.md` § Move Semantics) say assignment moves a non-Copy value.
Marking the move alone would not be enough: the assignment also needs to make `b` owned
again, which is Bug 132's loop-reassignment shape.

**Steps to reproduce:**
1. `fn main() -> i32 { var a: String = String.from("abc")`, `var b: String =
   String.from("x")`, `b = a`, `println(a.as_str())`, `return 0 }`.
2. `klar check` it.

**Expected:** `use_after_move` at the `a.as_str()` line.

**Actual:** `All checks passed` (2026-10-23, macOS arm64, `fix/bug-115-var-move` at
`469d0fe`).

**Found by:** the Bug 115 fix's probe of the remaining copies, 2026-10-23.

**Fix:** `analyzeAssign` in `src/ownership/checker.zig` serves both the assignment
statement and a `binary` with an assignment op. Plain `=` moves a bare non-Copy value
through `moveValue`, the path that `let`, `var` and `return` use, and makes a variable
target owned again, so assigning to a moved name is no error.

**Test:** `test/check/ownership_assign_moves.kl`, `test/check/ownership_assign_reowns.kl`.

---

## [x] Bug 137: A variable of a type alias of a Copy type is treated as moved, so a later read is a false `use_after_move`

**Status:** Fixed

**System:** ownership move tracking — `src/ownership/checker.zig`

**Description:** `isCopyFromTypeExpr` decides Copy from the spelled type name. A name it
does not list, such as `Id` from `type Id = i32`, falls to "user-defined structs:
conservatively not Copy", so `let b: Id = a` marks `a` moved. The type checker resolves
the alias to `i32`, which is Copy.

**Steps to reproduce:**
1. `type Id = i32` and `fn main() -> i32 { let a: Id = 1`, `let b: Id = a`,
   `println(a.to_string())`, `println(b.to_string())`, `return 0 }`.
2. `klar check` it.

**Expected:** `All checks passed`.

**Actual:** `6:13 [use_after_move]: use of moved variable 'a'`, exit 1 (2026-10-24,
macOS arm64, `main` at `21a75b1`).

**Found by:** writing the explicit move/clone design, 2026-10-24.

**Fix:** the ownership pass takes Copy from the resolved type. `isCopyFromTypeExpr`
resolves a name that is neither a primitive nor a known builtin through
`OwnershipChecker.type_lookup`, which `main.zig`'s `ownershipTypeLookup` answers from the
type checker, and asks `Type.isCopyType()`. Primitives come from `Primitive.fromName`, so
`string` is Copy too (design § 8 Q1).

**Test:** `test/check/ownership_alias_copy.kl`, `ownership_string_copy.kl`;
`ownership_alias_move.kl` pins that an alias of `String` still moves.

---

## [x] Bug 142: `klar check --scope-at` on a file with no imports panics with "Invalid free"

**Status:** Fixed

**System:** check scope query — `checkFile`'s `--scope-at` branch in `src/main.zig` and
`extractScopeAtOffsetInScope` in `src/checker/checker.zig`

**Description:** For a file with no imports, `checkFile` gives the `TypeChecker` an arena
allocator (`checker_alloc`, `src/main.zig` ~4416-4420), and
`extractScopeAtOffsetInScope` builds its result with `self.allocator`
(`src/checker/checker.zig:3676`), so the slice lives in that arena. `checkFile` then
frees it with the general-purpose allocator (`defer allocator.free(scope_entries)`,
`src/main.zig:4567`), and the debug allocator panics after the bindings print. A file
with imports uses the general-purpose allocator for the checker and does not crash.

**Steps to reproduce:**
1. `klar check test/args/no_args.kl --scope-at 2:5`

**Expected:** the scope listing, then exit 0.

**Actual:** the listing, then `panic: Invalid free` at `src/main.zig:4567` and exit 134.
The same at `c64004f` (`main`).

**Found by:** fix/bug-51-import-parse-error, 2026-10-27 — paying Debt 54's `--scope-at`
exit-status case; reproduced on `main`.

**Fix:** `checkFile` frees the scope slice with the checker's own allocator
(`checker.allocator`), which owns it in both the arena and the general-purpose case
(`src/main.zig`, the `--scope-at` branch).

**Test:** `scripts/run-args-tests.sh` "check --scope-at exit status: file with no imports
exits 0" and "… type error still exits 0" (red at 4dfa085, exit 134).

---

## [x] Bug KL-5Z3F: `Rc.new` and `Arc.new` of a struct or enum over 8 bytes corrupt the heap

**Status:** Fixed

**Fix:** `emitRcNew` and `emitArcNew` go through one function, `emitRefCountedNew`
(`src/codegen/emit.zig`), which takes the size and alignment from the module's data layout.
That also corrects tuples and arrays, which got 8 bytes, and `bool`, which got 0.

**Test:** `test/native/rc_arc_alloc_size.kl`, and the `rc_arc_alloc_lowering` check in
`scripts/native-ir-checks.sh`, which reads the size each allocation asks for.

**System:** native `Rc` and `Arc` allocation — `emitRcNew` (`src/codegen/emit.zig:12626`),
`emitArcNew` (`:12754`)

**Description:** A struct or enum bigger than 8 bytes is written past the end of the block
`Rc.new` or `Arc.new` allocates. Both fall back to a size of 8 bytes for types they do not
list, structs and enums among them. (Cause from reading.) The docs' own recursive `Expr`
example (docs/language/enums.md:201) hits it.

**Steps to reproduce:**
1. `enum Expr { ⏎ Number(i32), ⏎ Add(Rc#[Expr], Rc#[Expr]), ⏎ }`, and in `main`
   `let two: Rc#[Expr] = Rc.new(Expr::Number(2)) ⏎ println("created")`
2. `klar build` it and run the result.
3. The same with `struct S { a: i32, b: i32, c: i32 }` and, in `main`, two lines
   `let r: Rc#[S] = Rc.new(S { a: 0, b: 1, c: 2 })` (the second named `q`) before the `println`.
4. The same with `struct T { a: string, b: string, c: string }` and one `Arc.new`.

**Expected:** `created`, each.

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) all three abort inside malloc, exit 134,
nothing printed. An enum whose largest payload is one `i32` or one `Rc`, and a struct of
two `i32`, do not crash.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101); the struct
and `Arc` cases by the review of PR 102, 2026-12-24.
