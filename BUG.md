# Klar Compiler Bugs
<!-- format: bug 1 -->

Closed entries are in [docs/BUG-FIXED.md](docs/BUG-FIXED.md), word for word with their ids
unchanged (moved 2026-12-29).

## [ ] Bug 6: x86_64 macOS — `stat` / `readdir` are declared with the unversioned symbols while the field offsets come from the `$INODE64` layout

**Status:** Open
**Deferred:** after v0.6.0 — wrong field values on x86_64 macOS only, which no v0.6.0
binary targets; re-triaged out of Next Up 2026-10-24

**Description:** `getOrDeclareStat` (`src/codegen/emit.zig:31636` at HEAD) declares the
C symbol `stat` on every non-Windows target, and the `readdir` declaration likewise. The
struct offsets the emitter reads (`stat_mode_offset`, `stat_size_offset`,
`stat_mtime_offset`, `dirent_name_offset`) come from `@offsetOf(posix.struct_stat, …)`
via `@cImport`, and on macOS that is the 64-bit-inode layout. On x86_64 macOS the C
header maps `stat` to `stat$INODE64` with an asm label; a bare declaration named `stat`
in LLVM IR binds the **legacy** 32-bit-inode entry point, whose struct has `st_mode` at
offset 8 (not 4), `st_mtimespec` at 40 (not 48) and `st_size` at 72 (not 96). Zig's own
libc bindings select `stat$INODE64` / `readdir$INODE64` on x86_64 for this reason
(Zig 0.16 `std/c.zig:10585`, `:10500`). Apple Silicon has only the 64-bit-inode ABI, so
every macOS test so far has passed. Affects `fs_is_file`, `fs_is_dir`, `fs_stat`,
`fs_read_dir` on Intel Macs. Related: glibc before 2.33 exports no `stat` symbol at all
(only `__xstat`), so the same declaration fails to link on older Linux.

**Steps to reproduce:**
1. Build `klar` on an Intel Mac (or run the arm64 build under Rosetta with an x86_64
   target); native-compile a program calling `fs_is_dir("/tmp")`.
2. Run it.

**Expected:** `true`.

**Actual:** The mode test reads the low half of `st_ino` — wrong answer or garbage.
(Not reproducible on this Apple Silicon machine; established from the platform headers
and Zig's bindings.)

**Found by:** `/qa-review` calibration run over `e7b54e7` (Fixture 3), 2026-09-03 —
Fable 5.1 shard-A generalist (three independent arms), PRE-EXISTING; corroborated by
Zig 0.16 `std/c.zig`. Fix: when the target is x86_64-macos declare `stat$INODE64`,
`fstat$INODE64`, `readdir$INODE64` (as Zig does), or route these calls through a
Zig-compiled runtime shim so the C header does the mapping.

---

## [ ] Bug 8: `tcp_write` to a peer that has closed kills the process with SIGPIPE

**Status:** Open

**Description:** `emitTcpWrite` (`src/codegen/emit.zig:29719` at HEAD) emits
`send(fd, buf, len, 0)` (`:29767`) with flags 0, and nothing in the emitter sets
`SO_NOSIGPIPE` on the socket (macOS), passes `MSG_NOSIGNAL` (Linux), or installs a
SIGPIPE handler — `grep -n 'SIGPIPE\|NOSIGPIPE\|MSG_NOSIGNAL' src/codegen/emit.zig` is
empty. When the remote end has closed, the kernel raises SIGPIPE on the write and the
default disposition terminates the process before `send` can return `EPIPE`, so the
`Err(IoError)` path in `tcp_write` (and every stdlib caller's error handling) is
unreachable for the most ordinary network failure. `stdlib/http_server.kl`'s
`http_server_respond` is the usual victim: a client that aborts before the response
arrives takes the server down.

**Steps to reproduce:**
1. Native-build a program: `tcp_listen`, `tcp_accept`, then `tcp_write` a large response
   (> socket buffer) in a loop.
2. Connect with `curl` and kill it (Ctrl-C) mid-response, or connect with
   `nc 127.0.0.1 <port> </dev/null` which closes immediately, then have the server
   `tcp_write` twice.

**Expected:** `tcp_write` returns `Err(IoError)` (EPIPE / ECONNRESET); the program keeps
running.

**Actual:** The process exits with signal 13 (SIGPIPE); no Klar code runs after the
write. (Established by reading the emitted calls and the platform semantics of `send`
with flags 0; not reproduced at runtime.)

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-C generalist, HIGH `[error-handling]`, root cause in shard A's emitter; verified at
HEAD. Fix: on Linux pass `MSG_NOSIGNAL` (0x4000) to `send`; on macOS `setsockopt(fd,
SOL_SOCKET, SO_NOSIGPIPE, 1)` in `tcp_accept` / `tcp_connect` (SO_NOSIGPIPE = 0x1022);
UDP `sendto` in the Phase 9 builtins needs the same check.

---

## [ ] Bug 9: `process_read_stdout` lacks the `max_bytes > 0` guard that `tcp_read` has

**Status:** Investigating
**Deferred:** Phase 0 — "Run the Bug 7/9/10/11/12 repros from their entries; close or open
each"; re-triaged out of Next Up 2026-10-24

**Description:** `emitTcpRead` rejects `max_bytes <= 0` with `Err` before allocating
(`src/codegen/emit.zig:29656-29668` at HEAD, the Phase 6 L7 hardening) and `udp_recv`
copies the guard (`:30290`). `emitProcessReadStdout` (`:29069`) does not: it sign-extends
`max_bytes` (`:29092`), computes `max_bytes + 1`, `malloc`s that (`:29095`) and calls
`read(fd, buf, max_bytes)`. For `max_bytes = 0` this is `malloc(1)` + `read(…, 0)` →
`Ok("")`, which callers can mistake for EOF; for `max_bytes = -1` it is `malloc(0)` +
`read(…, (size_t)-1)`. The reviewer's claim that the kernel then "writes far past the
allocation" is **overstated** — `read` with a count above `SSIZE_MAX` fails with `EINVAL`
on both Linux and macOS — but the inconsistency with `tcp_read` is real and the
`malloc(0)` result is then null-terminated through a pointer that may be NULL or a
zero-size block. Needs a runtime check of what `max_bytes = 0` and `= -1` actually do
before it is more than "inconsistent".

**Steps to reproduce:**
1. Native-build: `process_spawn("/bin/echo", ["x"])` then `process_read_stdout(h, 0)`
   and `process_read_stdout(h, -1)`.
2. Run it.

**Expected:** `Err(IoError)` for both, as `tcp_read` returns.

**Actual:** To be measured — `Ok("")` for 0 is what the code reads as; the −1 case
depends on the platform's `read` and the `malloc(0)` result.

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-A generalist, HIGH `[security]`; guard absence verified at HEAD, harm not verified.
Fix if confirmed: copy the `tcpr.max_ok` guard.

---

## [ ] Bug 10: `process_wait` closes the fds of a by-value `ProcessHandle` that nothing marks consumed — a second wait closes recycled descriptors

**Status:** Investigating
**Deferred:** Phase 0 — "Run the Bug 7/9/10/11/12 repros from their entries; close or open
each"; re-triaged out of Next Up 2026-10-24

**Description:** `ProcessHandle { pid, stdout_fd, stderr_fd }` is a Copy struct
(`is_copy = true` in the checker). `emitProcessWait` closes `stdout_fd` and `stderr_fd`
(`src/codegen/emit.zig:28788-28789` and `:29000-29001` at HEAD, the two platform paths)
but the caller's copy of the handle still holds the same numbers, and there is no
"consumed" state (the `-1` selects at `:28828-28843` are the poll loop's own bookkeeping
inside the emitted function, not stored back into the caller's handle). A second
`process_wait` — or a `process_read_stdout` after `process_wait` — on the same handle
therefore `close()`s / `read()`s descriptor numbers that a later `tcp_accept`,
`File.open` or `pipe` may already have reused. The API has no documented single-use
rule, and the native tests never wait twice, so this has never been exercised.

**Steps to reproduce:**
1. Native-build: spawn a child, `process_wait(h)`, then open a file (or `tcp_listen`),
   then `process_wait(h)` again.
2. Run it and check whether the file/listener fd is still valid afterwards.

**Expected:** The second wait returns `Err(IoError)` (EBADF / ECHILD) and touches nothing
else.

**Actual:** To be measured — by reading, the second wait closes whatever now occupies the
old descriptor numbers.

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-A generalist, HIGH `[resources]`; not verified at runtime. Fix if confirmed: make
`ProcessHandle` non-Copy / consume it, or write `-1` into the caller's handle after
closing and guard every close/read on `fd >= 0`.

---

## [ ] Bug 11: `stdlib/string.kl` declares `parse_int` as `Result#[i64, ParseError]` while the checker's builtin is `?i64`

**Status:** Investigating
**Deferred:** Phase 0 — "Run the Bug 7/9/10/11/12 repros from their entries; close or open
each"; re-triaged out of Next Up 2026-10-24

**Description:** `stdlib/string.kl:33` at HEAD declares
`pub fn parse_int(s: string) -> Result#[i64, ParseError]` with an empty "built-in
implementation" body, while `src/checker/checker.zig:1045` registers the builtin
`parse_int` as returning an optional (`?i64`), and both `stdlib/http_client.kl` and
`stdlib/http_server.kl` use the `?i64` form (`let port_opt: ?i64 = parse_int(port_str)`)
and compile. The question is what a module that does `import stdlib.string.*` sees: if
the stdlib declaration shadows the builtin, the same call type-checks differently
depending on an unrelated import; if the builtin always wins, the declaration is dead
and misleading documentation. Either way one of the two is wrong.

**Steps to reproduce:**
1. Write a module with `import stdlib.string.*` and `let v: ?i64 = parse_int("42")`.
2. `klar check` it; then repeat with `let v: Result#[i64, ParseError] = parse_int("42")`.

**Expected:** Exactly one of the two type-checks, and it is the same one as without the
import.

**Actual:** (2026-12-24, `015a6b5`) neither: any `import stdlib.string.*` stops with a
parse error in `stdlib/string.kl` itself (`50:40: expected expression`, and `type
annotation required for for-loop iterator` at 111 and 124).

**Decided 2026-12-23:** `parse_int` stays `?i64`; `stdlib/string.kl` and the docs change to
match (docs/decisions/2026-12-23-parse-int-stays-optional.md). The docs that show a
`Result`: docs/language/error-handling.md:191, docs/types/result.md:79, :95, :136.

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-C generalist, PRE-EXISTING `[correctness]`; declarations verified at HEAD, behaviour
not. Fix if confirmed: make the stdlib declaration match the builtin (`?i64`) or remove it.

---

## [ ] Bug 12: `fs_read_to_string` uses `ftell`'s result unchecked — a directory path makes it `malloc(0)` and `fread` `(size_t)-1` bytes

**Status:** Investigating
**Deferred:** Phase 0 — "Run the Bug 7/9/10/11/12 repros from their entries; close or open
each"; re-triaged out of Next Up 2026-10-24

**Description:** `emitFsReadToString` (`src/codegen/emit.zig:~24597-24606` at HEAD)
does `fseek(f, 0, SEEK_END)`, `ftell(f)`, `fseek(f, 0, SEEK_SET)`, then
`malloc(size + 1)` and `fread(buf, 1, size, f)` with no check on `ftell`'s return or on
the `malloc` result. `fopen` on a directory succeeds on Linux and macOS (reads then fail
with EISDIR), and `ftell` returns −1 there and on pipes / non-seekable files; `size + 1`
is then 0, `malloc(0)` returns NULL or a zero-size block, and `fread` is asked for
`(size_t)-1` bytes. Whether `fread` actually writes anything before failing is what
decides whether this is a crash or a wrong `Ok("")` — and the pre-Phase-6 emitters have
the same unchecked-allocation pattern the new ones copied (Fixture 4 P3/P4/P7/P10).

**Steps to reproduce:**
1. Native-build a program calling `fs_read_to_string("/tmp")` and one reading from a
   FIFO (`mkfifo`).
2. Run both.

**Expected:** `Err(IoError)` in both cases.

**Actual:** To be measured.

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4), 2026-09-03 — Opus
shard-A generalist, PRE-EXISTING `[correctness]`; call shape verified at HEAD, behaviour
not. Fix if confirmed: branch to `Err` when `ftell < 0` and when `malloc` returns NULL.

---

## [ ] Bug 13: `fcntl` is declared non-variadic — on arm64 macOS the flags argument is read from the wrong place, so `FD_CLOEXEC` and `O_NONBLOCK` are silently not set

**Status:** Open
**Deferred:** after v0.6.0 — networking, which Philip left out of the v0.6.0 cut set
(2026-10-17), and no hang has been measured; re-triaged out of Next Up 2026-10-24

**Description:** `getOrDeclareFcntl` (`src/codegen/emit.zig:29236-29239` at HEAD;
`:27249-27252` in `20a5a3e`) declares `int fcntl(int, int, ...)` as a fixed three-argument
function — `LLVMFunctionType(i32, &param_types, 3, 0)`, the trailing `0` meaning
"not variadic" — while the file's own convention for variadic libc calls passes `1`
(`emit.zig:1142`, `13973`). On arm64 Apple platforms the anonymous arguments of a variadic
callee are passed on the stack, not in registers, so a call compiled through the
non-variadic prototype puts the third argument in `x2` and libSystem's `fcntl` wrapper
reads its `va_arg` from the stack: `F_SETFD, FD_CLOEXEC` (`emitProcessSpawn`, claim H3)
and `F_SETFL, flags | O_NONBLOCK` (`emitTcpSetNonblocking`) receive whatever happens to be
there. `F_GETFL` (no third argument) is unaffected. x86_64 and Linux arm64 pass the first
few variadic args in registers, so the mismatch is invisible there — which is why the
tests pass on CI and the symptom would show only on Apple Silicon, as a child that
inherits pipe fds it should not, or a socket that stays blocking.

**Steps to reproduce:**
1. On an Apple Silicon Mac, native-build a program that calls `tcp_listen`, then
   `tcp_set_nonblocking(stream, true)` on an accepted stream, then `tcp_read` with no
   data pending.
2. Run it.

**Expected:** `tcp_read` returns immediately with `Err(WouldBlock)` / an `EAGAIN`-shaped
error — the socket is non-blocking.

**Actual:** To be measured — expected to block, because the `F_SETFL` flags word is
garbage (or the call fails with `EINVAL`).

**Found by:** `/qa-review` calibration run over `20a5a3e` (Fixture 4, scripted run 2),
2026-09-03 — Opus shard-A generalist, HIGH `[correctness]`. The declaration and the
convention it breaks are verified by reading at both commits; the ABI consequence is
Apple's documented arm64 rule (variadic arguments always on the stack), not yet executed.
Fix: declare `fcntl` variadic (`…, 3, 1`) like the file's other variadic libc
declarations, and add a native test that sets `O_NONBLOCK` and reads an idle socket.

---

## [ ] Bug 14: `src/codegen/builtins.zig` is dead code — nothing imports it, and the builtin name list now exists in four places

**Status:** Open
**Deferred:** after v0.6.0 — dead code, no wrong behavior; rides Bug 35's shared builtin
table; re-triaged out of Next Up 2026-10-24

**Description:** Every `@import("builtins.zig")` in the tree resolves to
`src/checker/builtins.zig` (`src/checker/checker.zig:22`, `src/checker/mod.zig:32`);
`src/codegen/builtins.zig`, with its `BuiltinName` constants and `isBuiltin`, is imported
by no file (`git grep '@import("[^"]*builtins\.zig")' HEAD -- src`). Native codegen
dispatches on string literals directly (`emit.zig`, the `std.mem.eql(u8, name, "…")`
chain), so a builtin has to be spelled in the checker's list, the interpreter's
registration, the VM's table, the emitter's dispatch chain — and, uselessly, in this file.
The `e7b54e7` (Fixture 3) and `20a5a3e` (Fixture 4) commits both extended it, and both
PLAN.md entries count that as a deliverable. A name that is added to three of the four
live places and not the fourth type-checks and then fails at runtime in one backend
(Bug 7's `parse_int` shape).

**Steps to reproduce:**
1. `git grep -n 'codegen/builtins' -- src build.zig` and
   `git grep -n '@import("builtins.zig")' -- src`.
2. Delete `src/codegen/builtins.zig` and run `./run-build.sh`.

**Expected:** Either the build breaks (the file is load-bearing) or the file is removed
and one list is the source for the others.

**Actual:** The build is unaffected; the file is maintained by hand for nothing.

**Found by:** `/qa-review` calibration run over `e7b54e7` (Fixture 3, scripted),
2026-09-03 — Opus shard-B generalist, HIGH `[duplication]`; verified with `git grep` at
`e7b54e7` and at HEAD. Fix: delete the file, or make `emit.zig`'s dispatch and the
checker's table read one shared list.

---

## [ ] Bug 18: VM — integers carry no declared width, so narrow-type overflow is undetected and `.trunc#[T]` is a no-op

**Status:** Open

**Description:** VM integer arithmetic runs on untagged `i128` (`src/vm.zig:1292` at HEAD,
`:1284` at `e7b54e7`): `std.math.add(i128, …)` only traps at i128 bounds and `+%`/`-%`/`*%`/`+|`
wrap or saturate at i128 bounds. `castValue` (`:1381` at HEAD, `:1373` at `e7b54e7`)
discards both `truncating` and the target width with the comment "handled at native
level". The interpreter (`interpreter.zig:727`) and native codegen (`llvm.sadd.with.overflow`)
trap or wrap at the declared width.

**Steps to reproduce:**
1. `let a: u8 = 200; let b: u8 = 100; println(debug(a +% b))` on the default backend.
2. `let n: i32 = 300; println(debug(n.trunc#[u8]))`.

**Expected:** `44` and `44`, as the interpreter and native produce.

**Actual:** `300` and `300` on the VM.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory and
backend-parity contract (both), CRITICAL `[correctness]`; verified by reading at both
commits. Fix: carry the operand width in the value or the opcode and range-check per
declared type.

---

## [ ] Bug 19: Interpreter — `%` is Euclidean (`@mod`) while the VM (`@rem`) and native (`srem`) truncate

**Status:** Open

**Description:** `intArithmetic` uses `@mod` for `.mod` (`src/interpreter.zig:749` at HEAD,
`:674` at `e7b54e7`) and the float path the same (`:769` / `:694`); `vm.zig:1301` uses
`@rem` and `emit.zig` emits `srem`/`frem`.

**Steps to reproduce:**
1. `println(debug(-7 % 3))` under `--interpret`, then on the VM, then native.

**Expected:** The same answer on all three backends.

**Actual:** `2` under `--interpret`, `-1` on the other two.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
CRITICAL `[correctness]`; verified by reading at both commits. Fix: `@rem` in the
interpreter for int and float.

---

## [ ] Bug 20: Interpreter — `len` and `.len()` return a `usize`-tagged value; the checker says `i32`

**Status:** Open

**Description:** `builtinLen` (`src/interpreter.zig:2818` at HEAD, `:2743` at `e7b54e7`) and
the `.len()` method arms (`:1177` at HEAD, `:1102-1117` at `e7b54e7`) build the result with
`.type_ = .usize_`. The checker declares `len -> i32` and `intArithmetic` ranges on the
left operand's tag, so subtraction below zero traps.

**Steps to reproduce:**
1. `let s: string = "ab"; println(debug(len(s) - 20))` under `--interpret`.

**Expected:** `-18`, as the VM and native produce.

**Actual:** `IntegerOverflow`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract
and backends territory, HIGH `[correctness]`; verified by reading at both commits. Fix: tag
the result `.i32_`.

---

## [ ] Bug 21: Interpreter — `checkedAdd/Sub/Mul` compute in raw `i128` before their own range check, so 128-bit arithmetic panics

**Status:** Open

**Description:** `checkedAdd` (`src/interpreter.zig:786` at HEAD, `:711` at `e7b54e7`),
`checkedSub` (`:800`) and `checkedMul` (`:816`) do `const result = a + b` on `i128`
operands first and compare against `minValue()/maxValue()` afterwards. For `i128`/`u128`
values the Zig addition itself overflows before the check runs, so `+%` and `+|` — which
are supposed to wrap and saturate — panic instead.

**Steps to reproduce:**
1. `let a: i128 = 170141183460469231731687303715884105727; let b: i128 = a +% 1` under
   `--interpret`.

**Expected:** Wraps to the minimum `i128`.

**Actual:** "integer overflow" panic.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory,
CRITICAL `[correctness]`; verified by reading at both commits. Fix: `@addWithOverflow` /
`@mulWithOverflow`, or compute in a wider type.

---

## [ ] Bug 22: Checker — `checkTypeCast` accepts any primitive-to-primitive `.as#[T]`, including `string` ↔ numeric and narrowing casts

**Status:** Open
**Deferred:** after v0.6.0 — the checker accepts a program that then fails with a runtime
error, not a crash; re-triaged out of Next Up 2026-10-24

**Description:** `checkTypeCast` (`src/checker/expressions.zig:861-880` at HEAD, `:815-835`
at `e7b54e7`) allows every numeric→numeric pair and then every primitive→primitive pair.
Two consequences: (a) `"hi".as#[i32]` type-checks; the interpreter's cast has no such case
and its fallback returns the value unchanged (`interpreter.zig:1810` at `e7b54e7`), so an
`i32` variable holds a string; (b) `.as#` is documented as the safe, always-succeeding
conversion, but `300.as#[i8]` compiles and the interpreter returns `InvalidCast` at
runtime (`:1855`).

**Steps to reproduce:**
1. `let s: string = "hi"; let n: i32 = s.as#[i32]; println(debug(n + 1))`.
2. `let big: i64 = 300; let small: i8 = big.as#[i8]`.

**Expected:** Both rejected at check time (or `.as` restricted to widening).

**Actual:** (1) `TypeError` at runtime under `--interpret`; (2) `InvalidCast` at runtime.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory,
CRITICAL + HIGH `[correctness]`; verified by reading at both commits. Fix: allow only the
pairs the backends implement, and route narrowing to `.to#`/`.trunc#`.

---

## [ ] Bug 23: Checker — match arms bind their patterns into the enclosing scope

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash or data loss; re-triaged out of
Next Up 2026-10-24

**Description:** `checkMatchStmt` (`src/checker/statements.zig:53` at HEAD, `:53-62` at
`e7b54e7`) calls `checkPattern` per arm without pushing a scope; `checkFor` (`:244`) pushes
`.loop` and the interpreter pushes an env per arm (`interpreter.zig:1559`). A binding named
like an outer variable retypes it for the rest of the block, and a binding made in an arm
stays visible after the match, where the runtime never defined it.

**Steps to reproduce:**
1. `let msg: string = "x"` then `match r { Ok(msg) => {}, Err(e) => {} }` then use `msg`
   as a string.

**Expected:** `msg` is still the outer `string` after the match.

**Actual:** The checker now believes `msg` is the `Ok` payload type.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory,
CRITICAL `[correctness]`; verified by reading at both commits. Fix: push a scope per arm
around pattern + guard + body.

---

## [ ] Bug 24: Checker — `impl` blocks are registered in pass 3 beside function bodies, so a body declared above its `impl` cannot see the methods

**Status:** Open
**Deferred:** after v0.6.0 — a valid program is refused with a clear error; re-triaged out
of Next Up 2026-10-24

**Description:** `checkModule` registers types in pass 1 and function signatures in pass 2,
then dispatches `.impl_decl => self.checkDecl(decl)` in pass 3 interleaved with function
bodies (`src/checker/checker.zig:5791` at HEAD, `:4993` at `e7b54e7`; the same in
`checkModuleDeclarations`, `:5521` / `:4773`). `struct_methods` is written only by
`checkImpl` (`declarations.zig:773`), so a method call in a body checked earlier in
declaration order fails with "method not found". Every `.kl` in `test/` and `examples/`
declares impls before use, which is why the suite does not see it.

**Steps to reproduce:**
1. Put `fn main` above `impl Point { fn show(self) -> void { … } }` and call `p.show()` in
   `main`.

**Expected:** Declaration order does not matter for methods, as it does not for functions.

**Actual:** "method 'show' not found".

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory,
CRITICAL `[architecture]`; verified by reading at both commits. Fix: register impl method
signatures in pass 2.

---

## [ ] Bug 25: Checker — `appendTypeName` mangles lists, maps, sets, results, functions and more as `"unknown"`, so distinct instantiations share one mangled name

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash measured; Phase 1's Known issues
lists it; re-triaged out of Next Up 2026-10-24

**Description:** `appendTypeName` (`src/checker/checker.zig:2838` at HEAD, `:2281` at
`e7b54e7`) has cases for primitives, optional, array, slice, rc, tuple and
`else => "unknown"`. `recordMonomorphization` dedups by mangled name and returns the first
entry, so `tap#[T]` called with a `List#[i32]` and then with a `String` both become
`tap$unknown` and the second call site resolves to the first specialisation.

**Steps to reproduce:**
1. `fn tap#[T](x: T) -> T { return x }`; call it with a list, then with a string; use the
   second result.

**Expected:** Two specialisations.

**Actual:** One; the second call is emitted against the first's signature.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory,
CRITICAL `[correctness]`; verified by reading at both commits. Fix: mangle every `Type`
tag distinctly.

---

## [ ] Bug 26: Checker — compound assignment checks only "both numeric", never that the operand types match

**Status:** Open
**Deferred:** after v0.6.0 — the checker accepts a program that then fails at runtime or in
LLVM, not a crash; re-triaged out of Next Up 2026-10-24

**Description:** `.add_assign` and friends in `checkBinary` (`src/checker/expressions.zig:406`
at HEAD, `:355` at `e7b54e7`) and the statement form (`statements.zig:95` / `:88`) test
`isNumeric()` on each side and nothing else, while plain `.assign` two lines above calls
`checkAssignmentCompatible`. `var x: f64 = 0.0; x += 1` gets an `i32` literal with no
hint; the interpreter returns `TypeError`, native emits `add` on mismatched types.

**Steps to reproduce:**
1. `var x: f64 = 0.0; x += 1`.

**Expected:** Rejected at check time (no implicit conversions).

**Actual:** Accepted; fails at runtime or in LLVM.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: require `left.eql(right)` as
`.assign` does.

---

## [ ] Bug 27: Checker — `verifyMethodSignature` checks `Self`/`&Self` parameters only at index 0

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash or data loss; re-triaged out of
Next Up 2026-10-24

**Description:** In `src/checker/methods.zig` (`:180` and `:198` at HEAD, `:198` at
`e7b54e7`) every Self and reference-to-Self check sits inside `if (idx == 0)`, followed by
`continue`, so a Self-typed parameter after the first is never compared. `Eq.eq` is
`(&Self, &Self) -> bool`.

**Steps to reproduce:**
1. `impl Point: Eq { fn eq(self, other: &string) -> bool { … } }` then `a == b` on two
   Points.

**Expected:** Signature mismatch error.

**Actual:** Verifies clean; `==` dispatches a Point where a string is expected.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: run the checks for every index.

---

## [ ] Bug 28: Checker — bitwise operators never compare their operand types

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash or data loss; re-triaged out of
Next Up 2026-10-24

**Description:** The `.bit_and, .bit_or, .bit_xor, .shl, .shr` arm
(`src/checker/expressions.zig:476` at HEAD, `:430` at `e7b54e7`) requires each side to be
an integer and returns `left_type`; the arithmetic arm above enforces `eql` under "Types
must match exactly (no implicit conversions)".

**Steps to reproduce:**
1. `let x: i32 = 1; let y: i64 = 2; let z: i32 = x & y`.

**Expected:** Type mismatch.

**Actual:** Accepted as `i32`; LLVM receives an `and` of `i32` and `i64`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: apply the same `eql` check
(shift amounts excepted, deliberately).

---

## [ ] Bug 29: Checker — trait completeness is checked against the union of every `impl` block for the type

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash or data loss; re-triaged out of
Next Up 2026-10-24

**Description:** `checkImpl` reads `tc.struct_methods.get(struct_name)`
(`src/checker/declarations.zig:887` at HEAD, `:830` at `e7b54e7`) — the accumulated
methods of every impl block seen so far — not the methods in the block being verified. An
earlier inherent `eq` satisfies a later empty `impl Point: Eq {}`; swap the blocks and the
same program errors.

**Steps to reproduce:**
1. `impl Point { fn eq(self, o: Point) -> bool { return true } }` then `impl Point: Eq {}`.

**Expected:** "missing implementation for required trait method".

**Actual:** Accepted.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: verify against the methods
registered by this `impl_decl`.

---

## [ ] Bug 30: Checker — `.default()` is intercepted for any identifier receiver, and a *variable* of struct type passes as the type

**Status:** Open
**Deferred:** after v0.6.0 — checker correctness, no crash or data loss; re-triaged out of
Next Up 2026-10-24

**Description:** `checkStaticConstructor` intercepts every `.default()` call
(`src/checker/method_calls.zig:69` at HEAD, `:68` at `e7b54e7`) and `checkDefaultConstructor`
(`:157` / `:176`) accepts any symbol whose `type_` is a struct without testing
`sym.kind == .type_`, unlike `resolveTypeExpr`. A user method named `default` on a
variable is unreachable and the call is typed as the struct.

**Steps to reproduce:**
1. `impl Config { fn default(self) -> string { return self.name } }`; `let c: Config = …;
   let s: string = c.default()`.

**Expected:** `string`, via the user method.

**Actual:** Typed as `Config`; the user method is never called.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: require `sym.kind == .type_`.

---

## [ ] Bug 31: Checker — `@sizeOf` sums struct fields with no padding and reports 8 for `i128`; codegen emits the number verbatim

**Status:** Open

**Description:** `computeTypeSize` (`src/checker/builtins_check.zig:675` at HEAD, `:670-695`
at `e7b54e7`) adds raw field sizes, returns 8 for `i128`/`u128`/`isize`/`usize`
(`else => 8`) and 4 for any enum; `computeTypeAlignment` returns the max field alignment.
Codegen emits the checker's constant, and `i128` lowers to LLVM `i128`.

**Steps to reproduce:**
1. `struct S { a: i8, b: i64 }`; `malloc(@sizeOf(S))` via FFI; write a `S` into it.

**Expected:** 16.

**Actual:** 9 — the write overruns.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: align each field offset and
round the total to the alignment; size `i128` as 16.

---

## [ ] Bug 32: Checker — literal patterns are always typed `i32`/`f64`, ignoring the expected type

**Status:** Open
**Deferred:** after v0.6.0 — a valid program is refused with a clear error; re-triaged out
of Next Up 2026-10-24

**Description:** `checkLiteralPattern` (`src/checker/patterns.zig:222` at HEAD, `:220` at
`e7b54e7`) returns `i32Type()` for every int literal and `f64Type()` for every float,
ignoring the `expected_type` its caller has, while `checkLiteralWithHint` adopts the hint
for expressions.

**Steps to reproduce:**
1. `fn f(x: u8) -> i32 { match x { 0 => { return 1 } _ => { return 2 } } }`.

**Expected:** Compiles.

**Actual:** "pattern type mismatch" on `0`. Confirmed for `u8` and `i64` (2026-12-24,
`015a6b5`; docs/language/control-flow.md:76 has no such limit).

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: pass `expected_type` as the hint.

---

## [ ] Bug 33: Checker — no match-exhaustiveness check exists; the `exhaustiveness` error kind is declared and never raised

**Status:** Open
**Deferred:** after v0.6.0 — a missing check error; the program stops at runtime instead;
re-triaged out of Next Up 2026-10-24

**Description:** `checker.zig:89` (HEAD; `:88` at `e7b54e7`) declares an `exhaustiveness`
error kind; no site raises it, and `checkMatchStmt` walks the arms without comparing them
to the enum's variants. A three-variant enum matched with two arms and no `_` compiles
and fails at runtime with `PatternMatchFailed`. The check is wanted: Philip decided on
2026-12-22 that a match missing a case is refused
(docs/decisions/2026-12-22-match-must-cover-every-case.md).

**Steps to reproduce:**
1. `enum C { R, G, B }`; `match c { R => {…} G => {…} }`; run with `c = B`.

**Expected:** Check-time "non-exhaustive match".

**Actual:** Runtime `PatternMatchFailed` in the interpreter; native stops with exit 132 and
no message (2026-12-24, `015a6b5`, Linux x86_64).

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: after the arm loop, diff the
bound variants against `enum_def.variants` unless a wildcard is present.

---

## [ ] Bug 35: Checker registers fifteen builtins that neither the VM nor the interpreter implements — `fs_exists` type-checks and dies with `UndefinedVariable` on the default backend

**Status:** Open
**Deferred:** after v0.6.0 — a clear runtime error, and only off the native backend (the
default since); re-triaged out of Next Up 2026-10-24

**Description:** `initBuiltins` registers `dbg` (`src/checker/checker.zig:933` at HEAD),
`type_name` (`:954`), `stdout`/`stderr`/`stdin`, and all ten `fs_*` functions (`:1837`
onward); the VM native table (`vm_builtins.zig:40`) and the interpreter's `initBuiltins`
register none of them, and `compiler.zig` has no special case — a call compiles to
`op_get_global` and fails with `UndefinedVariable` (`vm.zig:533`). The five newest
builtins are at least stubbed with "use native build"; these fifteen are not. Conversely
both runtimes register `type_of`, which the checker rejects. The CLAUDE.md rule is "all
three backends".

**Steps to reproduce:**
1. `if fs_exists("/tmp") { println("yes") }`; `klar run file.kl` (VM) and `--interpret`.

**Expected:** Works, or a check-time "not available on this backend".

**Actual:** Type-checks, then `UndefinedVariable` at runtime.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract
and backends territory, CRITICAL `[architecture]`; verified by reading at both commits.
Fix: implement, stub, or reject per backend from one shared table (see Bug 14).

---

## [ ] Bug 36: `@fn_ptr(builtin)` type-checks and yields a null function pointer

**Status:** Open

**Description:** `checkBuiltinFnPtr` accepts any identifier whose type is `.function`
(`src/checker/builtins_check.zig:523-528` at HEAD, `:517-524` at `e7b54e7`), which includes
every builtin the checker registers. `emitBuiltinFnPtr` looks the name up as an LLVM
function and, finding none, returns `LLVMConstNull` (`src/codegen/emit.zig:14456` at HEAD,
`:13134` at `e7b54e7`).

**Steps to reproduce:**
1. `let f: extern fn() -> i64 = @fn_ptr(timestamp_now)`; pass `f` to C and call it.

**Expected:** Rejected at check time.

**Actual:** Compiles; the C side calls NULL.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker-codegen contract,
HIGH `[error-handling]`; verified by reading at both commits. Fix: reject builtin names in
`checkBuiltinFnPtr`; make codegen error instead of returning null.

---

## [ ] Bug 37: Codegen — `typeToLLVM` lowers `usize`/`isize` and slice lengths to `i64` unconditionally while its siblings use pointer width (wasm32)

**Status:** Open
**Deferred:** after v0.6.0 — wasm32 only, which the v0.6.0 trial does not target;
re-triaged out of Next Up 2026-10-24

**Description:** `typeToLLVM` maps `.isize_, .usize_` to `int64` (`src/codegen/emit.zig:37806`
at HEAD, `:31032` at `e7b54e7`) and the slice struct to `{ptr, i64}`, while
`namedTypeToLLVM` and `inferExprType` use `usizeType()`/`isizeType()` (pointer width) and
one slice site uses `{ptr, usizeType()}`. On wasm32 a `[u8]` parameter is 12 bytes in one
place and 16 in another. `docs/guides/wasm.md` says usize width is "handled automatically".

**Steps to reproduce:**
1. `klar build --target wasm` a function taking `[u8]` and indexing it.

**Expected:** One slice layout.

**Actual:** The length is loaded as `i64` from a 4-byte field.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker-codegen contract,
HIGH `[correctness]`; verified by reading at both commits. Fix: route every site through
`usizeType()`.

---

## [ ] Bug 38: Codegen — `emitWasmUnsupportedTrap` emits `unreachable` and returns with the builder still in that block, so the caller appends after a terminator

**Status:** Open
**Deferred:** after v0.6.0 — wasm32 only, and a build-time verifier error rather than a
running program's crash; re-triaged out of Next Up 2026-10-24

**Description:** `emitWasmUnsupportedTrap` (`src/codegen/emit.zig:887-899` at HEAD,
`:698-711` at `e7b54e7`) calls `puts`, `buildUnreachable()`, and returns a dummy `i32 0`
without starting a new basic block. The caller keeps emitting into the terminated block
(e.g. a store of the dummy value), and module verification fails — the program does not
compile instead of trapping at runtime as `docs/guides/wasm.md` says.

**Steps to reproduce:**
1. `let t: i64 = timestamp_now()` built with `--target wasm`.

**Expected:** Compiles; traps at runtime.

**Actual:** LLVM verifier error at build time.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker-codegen contract,
HIGH `[correctness]`; verified by reading at both commits. Fix: append and position a fresh
block after the `unreachable`.

---

## [ ] Bug 39: Codegen — `fs_read_string` truncates the `ftell` size to `i32` for `String.len` with no range check

**Status:** Open
**Deferred:** after v0.6.0 — needs a file over 2 GB, and no crash has been measured;
Phase 1's Known issues lists it; re-triaged out of Next Up 2026-10-24

**Description:** `emitFsReadString` (`src/codegen/emit.zig:26301` at HEAD, `:24198` at
`e7b54e7`) stores `LLVMBuildTrunc(file_size, i32)` as the length and `+1` as the capacity.
A file over 2 GiB yields a negative `len()`, and every later bounds check on the String is
wrong. (Related but distinct from Bug 12, which is `stdlib` `fs_read_to_string`.)

**Steps to reproduce:**
1. `fs_read_string` on a file larger than `maxInt(i32)` bytes.

**Expected:** `Err(IoError)` above the representable size.

**Actual:** Negative length, `Ok`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker-codegen contract,
HIGH `[correctness]`; verified by reading at both commits. Fix: range-check and fail.

---

## [ ] Bug 40: Native `debug` of primitives — 64-byte stack buffer truncates strings, the buffer pointer is returned dangling, and unsigned integers are sign-extended

**Status:** Open

**Description:** `emitDebugPrimitive` (`src/codegen/emit.zig:15398` at HEAD, `:13962` at
`e7b54e7`) formats into a 64-byte `alloca` (`:15402`): (a) a string over ~61 characters
comes back truncated and missing its closing quote; (b) every branch returns `buf_ptr`,
a pointer into the current frame — `fn label(n: i32) -> string { return debug(n) }`
returns a dangling pointer, while the sibling at `emitContextErrorDisplayChain` `strdup`s
its buffer before returning; (c) the integer branch `SExt`s every width and prints `%lld`
(`:15457-15464`), so `debug(3000000000u32)` prints `-1294967296`. The VM and interpreter
give the whole string, an owned copy, and the unsigned value.

**Steps to reproduce:**
1. `debug(s)` with `s` of 100 characters; 2. return `debug(n)` from a function and print it
   in the caller; 3. `let x: u32 = 3000000000; println(debug(x))` — all native.

**Expected:** Whole string; a valid owned string; `3000000000`.

**Actual:** Truncated; garbage/crash; `-1294967296`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
3 × HIGH `[correctness]`/`[resources]`; verified by reading at both commits. Fix: size the
buffer from the value, `strdup` the result, branch on unsigned prims with `%llu` + `ZExt`.

---

## [ ] Bug 41: `parse_int`/`parse_float` accept different strings on each backend — native `strtoll`/`strtod` skip leading whitespace, the VM and interpreter reject it

**Status:** Open

**Description:** `emitParseInt` uses `strtoll` (`src/codegen/emit.zig:17416` /
`getOrDeclareStrtol()` at `:17432` at HEAD; `:15835` at `e7b54e7`) and `emitParseFloat`
`strtod` (`:17515`); `vm_builtins.zig` `nativeParseInt` and `interpreter.zig`
`builtinParseInt` use `std.fmt.parseInt`, which rejects leading whitespace (and accepts
`_` separators the C functions do not).

**Steps to reproduce:**
1. `parse_int(" 12")` on each backend.

**Expected:** The same result.

**Actual:** `Some(12)` natively, `None` on the VM and interpreter.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
HIGH `[correctness]`; verified by reading at both commits. Fix: one grammar, shared.

---

## [ ] Bug 42: VM `debug` appends `.0` to whole floats; the interpreter and native do not

**Status:** Open

**Description:** `debugValueToString` in the VM (`src/vm_builtins.zig:427` at HEAD, `:412`
at `e7b54e7`) formats floats with `{d}` and then appends `.0` when no decimal point is
present ("ensuring we show decimal point for whole numbers"); `values.zig` `formatValue`
(interpreter) prints `{d}` bare and native uses `%g`.

**Steps to reproduce:**
1. `println(debug(1.0))` on each backend.

**Expected:** The same text.

**Actual:** `1.0` on the VM, `1` on the other two.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
HIGH `[correctness]`; verified by reading at both commits. Fix: pick one form for all three.

---

## [ ] Bug 43: VM — `readline`, `type_of` and `debug` build their result with the non-GC `ObjString.create`, so the strings leak

**Status:** Open
**Deferred:** after v0.6.0 — a VM leak, no crash or data loss; re-triaged out of Next Up
2026-10-24

**Description:** `src/vm_builtins.zig:163` (`readline`), `:342` (`type_of`) and `:398`
(`debug`) at HEAD (`:149`, `:328`, `:384` at `e7b54e7`) call `ObjString.create(allocator, …)`
— the raw-allocator path — while `from_byte`/`parse_int`/`parse_float` use `createGC`. The
GC never sees them and `VM.deinit` frees only GC objects and globals.

**Steps to reproduce:**
1. A loop calling `readline()` many times under a leak-checking allocator.

**Expected:** Strings collected.

**Actual:** One leaked string per iteration.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backend-parity contract,
HIGH `[resources]`; verified by reading at both commits. Fix: `createGC`.

---

## [ ] Bug 45: `env_get` returns a `strdup`'d buffer typed as the Copy primitive `string`, so nothing frees it

**Status:** Investigating

**Description:** `emitEnvGet` (`src/codegen/emit.zig:26933`, `strdup` at `:26961` at HEAD;
`:24688` at `e7b54e7`) copies the environment value with `strdup` and returns it as
`?string`; `string` is a Copy primitive (`types.zig` `isCopyType`), so no drop is ever
emitted. Same shape as the `ProcessOutput.stdout` leak fixed in `144d17f`. **To settle:**
whether the checker's `env_get` return type at HEAD is still the primitive `string` or
became an owned `String` — if owned, close this. **Fix direction decided** (Philip,
2026-10-24, `docs/design/explicit-move-clone.md` § 8 Q1): `string` stays Copy, so
`env_get` and every builtin that builds text at run time return an owned `String`, never
`string`.

**Steps to reproduce:**
1. `env_get("PATH")` in a loop under a leak checker, native build.

**Expected:** Freed by its owner.

**Actual:** Leaks one copy per call (if the return type is still `string`).

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — checker-codegen contract,
HIGH `[resources]`; the `strdup` verified by reading at both commits, the ownership half
only at `e7b54e7`.

---

## [ ] Bug 46: `operandBytes(.op_closure)` ignores the upvalue descriptors, so `klar disasm` desyncs after any capturing closure

**Status:** Open

**Description:** `OpCode.operandBytes` lists `.op_closure` among the 2-byte operands
(`src/bytecode.zig:491` at both commits) but the compiler emits `2 + 2 × upvalue_count`
bytes (`src/compiler.zig:348` "Emit upvalue descriptors"). The VM reads the descriptors
itself and is fine; `disasm.zig:150` walks by `offset + 1 + operandBytes()`, so every
instruction after a capturing closure is decoded from the wrong byte and an operand byte
above the opcode count makes `@enumFromInt` panic.

**Steps to reproduce:**
1. `klar disasm` on a file with a closure that captures a local.

**Expected:** Correct listing.

**Actual:** Misdecoded instructions or a panic.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: make `operandBytes` (or the
disassembler) account for the descriptors.

---

## [ ] Bug 47: `substring(start, end)` returns `""` whenever `end` exceeds the codepoint count — in both the VM and the interpreter

**Status:** Open
**Deferred:** after v0.6.0 — a wrong result off the native backend only; re-triaged out of
Next Up 2026-10-24

**Description:** The codepoint walk breaks when `cp_idx == char_end`; if `end` is past the
string, `byte_end` stays 0 and the guard `byte_start >= byte_end` returns the empty string
(`src/vm.zig:1601` at HEAD, `:1597` at `e7b54e7`; `src/interpreter.zig:1347` / `:1274`, the
same code). The comment says "Clamp" and the `slice` sibling clamps.

**Steps to reproduce:**
1. `"hello".substring(1, 6)`.

**Expected:** `"ello"` (clamped), as `slice` gives.

**Actual:** `""`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — backends territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: clamp `char_end` to the count.

---

## [ ] Bug 48: REPL — the AST arena is reset every line, but the interpreter keeps function bodies as pointers into it

**Status:** Open

**Description:** `Repl.parseInput` calls `self.arena.reset(.retain_capacity)` before
parsing each line (`src/repl.zig:228` at HEAD, `:224` at `e7b54e7`); `registerFunction`
stores `.body = body` (`src/interpreter.zig:2292` at HEAD, `:2259` at `e7b54e7`), a pointer
into that arena. The REPL's own `:help` example — define a function, call it on the next
line — reads a freed AST.

**Steps to reproduce:**
1. `klar repl`; `fn double(n: i32) -> i32 { return n * 2 }`; `double(4)`.

**Expected:** `8`.

**Actual:** Use-after-free of the function body (garbage or crash). Reproduced 2026-12-24
(`015a6b5`, debug build, Linux x86_64): three functions defined on three lines, the last
calling the second, then a call to the last, end the session with `General protection
exception`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory,
CRITICAL `[correctness]`; verified by reading at both commits. Fix: allocate declaration
ASTs from a non-reset arena, as source strings already are.

---

## [ ] Bug 50: `klar run --interpret` and `--vm` discard `main`'s return value, so the exit code is always 0

**Status:** Open
**Deferred:** after v0.6.0 — a wrong exit code off the native backend only; re-triaged out
of Next Up 2026-10-24

**Description:** `_ = interp.callFunction(…)` (`src/main.zig:1087`, `:1099` at HEAD;
`:848`/`:860` at `e7b54e7`) and `_ = vm.callMain(…)` (`:6149` / `:5478`) throw the `i32`
away; the native path propagates the child's status. `cli-reference.md` says `klar run`
returns the program's exit code.

**Steps to reproduce:**
1. `fn main() -> i32 { return 1 }`; `klar run --interpret f.kl; echo $?`.

**Expected:** `1`.

**Actual:** `0`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: use the returned value as the
process exit status on both paths.

---

## [ ] Bug 52: Ownership analysis runs only inside `klar check`, and only on the entry module

**Status:** Open

**Description:** The only `OwnershipChecker` construction is in `checkFile`
(`src/main.zig:4645` at HEAD, `:3959` at `e7b54e7`) and it runs on the entry AST alone.
`build` and `run` never construct one, so the move rules gate nothing on the paths that
produce binaries, and a use-after-move in an imported module passes `check`.

**Steps to reproduce:**
1. A use-after-move in an imported module; `klar check entry.kl`; `klar build entry.kl`.

**Expected:** Both refuse.

**Actual:** "All checks passed"; the binary builds.

**Reproduced 2026-10-18 at `b663b0c`, entry module:** `drop_copy_probe.kl`
(`var a: String = String.from("abc")`, `let b: String = a`, `a.drop()`, then
`println(b.len().to_string())` and `println(a.len().to_string())`). `klar check` reports
`4:5 [use_after_move]` and `6:13 [use_after_move]`, yet `klar build` builds it and the
binary prints `0` and `0`. This is a memory-safety hole in shipped behavior: a
use-after-move runs as native code that shares or frees memory behind the moved-from
name (after Bug 108's fix the dropped String's other name silently reads empty). Found
from a side note on PR 65, discussed with Philip; decision record
`docs/decisions/2026-10-18-explicit-move-clone.md`.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[architecture]`; verified by reading at both commits. Fix: run the ownership pass over
every module in every pipeline.

---

## [ ] Bug 53: `klar test --include-source` never emits the `source` field — `findFunctionSource` skips `test_decl`

**Status:** Open
**Deferred:** after v0.6.0 — a missing optional output field; re-triaged out of Next Up
2026-10-24

**Description:** `findFunctionSource` (`src/main.zig:436` at HEAD, `:308` at `e7b54e7`)
iterates declarations and `continue`s on anything that is not `.function`; both callers
(`:5556`, `:5808` at HEAD) pass a `test_decl` name.

**Steps to reproduce:**
1. `klar test f.kl --json --include-source` on a file with `test "x" { … }`.

**Expected:** `source` populated.

**Actual:** Never emitted.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: match `test_decl` by name and
slice its span.

---

## [ ] Bug 54: `klar update` deletes `klar.lock` first and writes a new one only if something resolved

**Status:** Open

**Description:** `updateLockfile` deletes the lock file before resolving
(`src/main.zig:6464` at HEAD, `:5799` at `e7b54e7`) and saves only `if (updated_count > 0)`
(`:6521` / `:5855`). A temporarily missing dependency directory leaves the project with no
lock file and a warning.

**Steps to reproduce:**
1. Move a path dependency aside; `klar update`; move it back.

**Expected:** The old lock file survives a failed update.

**Actual:** It is gone.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[error-handling]`; verified by reading at both commits. Fix: build the new file first and
replace atomically.

---

## [ ] Bug 55: LSP — workspace containment is a bare `startsWith`, and absent when the client sent no `rootUri`

**Status:** Open
**Deferred:** after v0.6.0 — the LSP reads a file outside the workspace, no crash or data
loss; re-triaged out of Next Up 2026-10-24

**Description:** `readSourceFile` (`src/lsp.zig:426`, check at `:434` at HEAD; `:415` at
`e7b54e7`) tests `std.mem.startsWith(real_path, root)` with no separator boundary, so
`/home/u/proj` admits `/home/u/proj-backup/secret.kl`; when `workspace_root` is null the
check is skipped entirely.

**Steps to reproduce:**
1. `initialize` with rootUri `file:///home/u/proj`; `textDocument/diagnostic` for
   `file:///home/u/proj-backup/secret.kl`.

**Expected:** `AccessDenied`.

**Actual:** Read and reported on.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[security]`; verified by reading at both commits. Fix: require `real_path.len == root.len
or real_path[root.len] == sep`; deny absolute reads with no root.

---

## [ ] Bug 57: `git` dependencies in `klar.json` are parsed and then silently ignored by every resolver

**Status:** Open

**Description:** `resolveDependencies`, `resolveDependenciesWithoutLock` and `updateLockfile`
only handle `if (dep.path) |rel_path|` (`src/main.zig:6375`, `:6435`, `:6481` at HEAD;
`:5710`, `:5770`, `:5816` at `e7b54e7`); `manifest.zig` parses `git`/`ref`/`version` and
exposes `isGit()`. A git dependency produces no message and the build later fails with
"module 'foo' not found".

**Steps to reproduce:**
1. Add a `git` dependency; `klar build`.

**Expected:** "git dependencies are not supported yet" (or support).

**Actual:** Silent skip, then "module not found".

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[error-handling]`; verified by reading at both commits. Fix: report unsupported kinds.

---

## [ ] Bug 58: `--emit-ir` lowers only the entry module

**Status:** Open
**Deferred:** after v0.6.0 — a debug output that is incomplete; re-triaged out of Next Up
2026-10-24

**Description:** The Klar-IR path lowers `modules_to_emit.items[0]` (`src/main.zig:3221` at
HEAD; `lowerModule(module)` at `:2670` at `e7b54e7`) while codegen loops over every module,
so the `.ir` file silently omits imported functions.

**Steps to reproduce:**
1. `klar build --emit-ir app.kl` on a program with imports.

**Expected:** The whole program's IR.

**Actual:** Entry module only.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[correctness]`; verified by reading at both commits. Fix: lower each module.

---

## [ ] Bug 59: `klar build` and `klar run` silently ignore unknown `-` flags; `check` and `test` reject them

**Status:** Open
**Deferred:** after v0.6.0 — an ignored flag, no crash or data loss; re-triaged out of Next
Up 2026-10-24

**Description:** The `build` and `run` argument loops (`src/main.zig:648` region at HEAD,
`:486-530` at `e7b54e7`) have no unknown-option branch; `check` (`:913` at HEAD) and `test`
(`:1012`) print "unknown … option". `klar run --intepret app.kl` runs the native backend;
`klar build app.kl -o` with no value writes the default output.

**Steps to reproduce:**
1. `klar run --intepret app.kl`.

**Expected:** "unknown run option '--intepret'".

**Actual:** Runs natively.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-04 — driver territory, HIGH
`[error-handling]`; verified by reading at both commits. Fix: the same error branch in both
loops.

---

## [ ] Bug 60: VM `op_match_variant` always matches — the first enum arm wins

**Status:** Open

**Description:** `src/vm.zig:966` at HEAD (`:960` at `e7b54e7`) reads the variant-name
constant, discards it (`_ = variant_name; // TODO: Implement variant matching`) and pushes
`Value.true_val` unconditionally. Any `match` over an enum value under the bytecode VM takes
its first variant arm regardless of the value; the interpreter and native backends match
correctly.

**Steps to reproduce:**
1. `enum Color { Red, Green }` and `match c { Green => println("green"), Red => println("red") }` with `c = Color.Red`.
2. `klar run --vm prog.kl`.

**Expected:** `red`.

**Actual:** `green` (first arm).

**Update 2026-12-24 (`015a6b5`):** the steps above no longer reach the bug, because the VM
now refuses enum literals (Bug KL-KG9M). An optional does: `let b: ?i32 = None`, matched
with `Some(x)` first, prints the `Some` arm; when that arm uses `x`, the VM stops with
`UndefinedVariable`. The interpreter is right for user enums only (Bug KL-KG8W).

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-05 — backends territory, CRITICAL
`[correctness]`; verified by reading in the export and at HEAD `97ba34f`. Fix: compare the
peeked value's variant tag/name with the constant and push the result; until then the VM
should refuse `match` on enums rather than return a wrong arm.

---

## [ ] Bug 61: `op_is_type` is emitted with no operand while the VM reads two bytes

**Status:** Open

**Description:** `src/compiler.zig:966` lowers the `is` operator to a bare `op_is_type`
(`// TODO: needs type operand`) with no operand bytes, but `src/bytecode.zig:497` declares the
opcode with 2 operand bytes and `src/vm.zig:882` at HEAD (`:876` at `e7b54e7`) does
`_ = self.readU16()`. The two bytes consumed as the "operand" are the next instruction's
opcode and first operand, so the bytecode stream desynchronises after every `is` expression.

**Steps to reproduce:**
1. Any program with `x is T` under the VM, followed by at least one more instruction.
2. `klar run --vm prog.kl`.

**Expected:** `is` evaluates to a boolean and execution continues.

**Actual:** The instruction after `is` is skipped or misdecoded; behaviour depends on the
following bytes (wrong result, `unreachable`, or a crash).

**Update 2026-12-24 (`015a6b5`, Linux x86_64):** with `let x: i32 = 5 ⏎ let b: bool = x is
i32 ⏎ println("{b}")`, the VM and the interpreter stop earlier with an undefined variable
(`i32`), and the native program segfaults (exit 139), which this entry did not cover.

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-05 — backends territory, CRITICAL
`[correctness]`; verified by reading in the export and at HEAD. Fix: emit the type-constant
index as the u16 operand in the compiler (and implement the check in the VM), or declare the
opcode with 0 operand bytes and reject `is` under the VM until it is implemented.

---

## [ ] Bug 62: or-pattern success jump is never patched — a matching alternative jumps to the `0xffff` placeholder

**Status:** Open

**Description:** In `compilePatternTest` for `.or_` patterns (`src/compiler.zig:1501-1507` at
HEAD and at `e7b54e7`), each alternative emits `op_true` then `const end = try
self.emitJump(.op_jump, line)`, but only `next` is patched; `end` is discarded (`_ = end;`).
A successful alternative therefore executes `op_jump` with the unpatched `0xffff` placeholder
offset, jumping past the end of the chunk.

**Steps to reproduce:**
1. `match n { 1 | 2 => println("small"), _ => println("other") }` with `n = 1`.
2. `klar run --vm prog.kl`.

**Expected:** `small`.

**Actual:** The jump target is `0xffff`; the VM runs off the chunk (crash or `unreachable`).

**Update 2026-12-24 (`015a6b5`):** the steps cannot be run: `1 | 2` in a pattern is a parse
error on every backend ("expected '=>' after pattern").

**Found by:** `/qa-audit --calibrate klar-e7b54e7`, 2026-09-05 — backends territory, CRITICAL
`[correctness]`; verified by reading in the export and at HEAD. Fix: collect the `end` jumps
per alternative and patch them all after the final `op_false`.

---

## [ ] Bug 64: HTTP stdlib computes `Content-Length` and body bounds from codepoint `len()`, not bytes — any non-ASCII body is sent short and parsed truncated

**Status:** Open
**Deferred:** after v0.6.0 — networking, which Philip left out of the v0.6.0 cut set
(2026-10-17); re-triaged out of Next Up 2026-10-24

**System:** HTTP stdlib message framing — `Content-Length` and body bounds in `stdlib/http_client.kl` (`http_request`, `parse_http_response`) and `stdlib/http_server.kl`

**Description:** On the native backend `string.len()` counts UTF-8 codepoints
(`klar_string_char_len`) and `byte_len()` counts bytes, while `slice()` is byte-indexed and
`tcp_write` sends `strlen` bytes. `stdlib/http_client.kl:196` and `stdlib/http_server.kl:281`
write `Content-Length: ` + `body.len()`, so every request or response with a multibyte
character declares fewer bytes than it sends; the peer reads a truncated body or treats the
tail as the start of the next message. On the receiving side both files extract the body with
`data.slice(body_start + 4, data.len())` — a byte start paired with a codepoint end — so a
non-ASCII body is cut mid-sequence, and `find_str_in`'s `0..s.len()` search window stops
short of `\r\n\r\n` when a header value is non-ASCII. The client's Content-Length early return
(`http_client.kl:245`) compares `response_data.len()` (codepoints) to a byte count and never
fires for such bodies.

**Steps to reproduce:**
1. `fn main() -> i32 { let s: string = "a€b"  println(s.len().to_string().as_str())  println(s.byte_len().to_string().as_str())  println("[" + s.slice(1, s.len()) + "]")  return 0 }` — `klar build` and run.
2. Serve `http_ok("héllo")` from `http_server.kl` and fetch it with `curl -v`.

**Expected:** `3`, `5`, `[€b]`; curl receives `Content-Length: 6` and the body `héllo`.

**Actual:** (Klar 0.5.0, 2026-09-06, step 1 run) `3`, `5`, and `[` + one broken byte + `]` —
`slice(1, s.len())` returns bytes 1..3 of a 5-byte string. Step 2 was not run: by the code at
`http_server.kl:281` the header is `Content-Length: 5` for the 6-byte body `héllo` (`len()` = 5
per step 1), and what the client does with a short declaration is the client's business — the
wire is wrong either way.

**Found by:** `/qa-review` fixture-4 calibration runs (`fable+low`, 2026-09-05 23:58 and
2026-09-06 00:06; also the `fable+sev` run of 2026-09-05 22:59), each filing it CRITICAL
independently; verified 2026-09-06 by running step 1 on the installed compiler and by reading
both stdlib files at HEAD. Fix: `byte_len()` for `Content-Length` and for every `slice` end bound
in both files (and `find_byte_in` / `find_str_in`'s search limit); a `len()`-as-byte-bound lint
would have caught all of them.

---

## [ ] Bug 65: `http_request` returns a truncated body as `Ok` when the read ends before `Content-Length`

**Status:** Open

**System:** HTTP stdlib message framing — `Content-Length` and body bounds in `stdlib/http_client.kl` (`http_request`, `parse_http_response`) and `stdlib/http_server.kl`

**Deferred:** after v0.6.0 — rides Bug 64 (same System), which is deferred with networking
out of the cut set; re-triaged 2026-10-24

**Description:** `http_request` (`stdlib/http_client.kl`) returns
`parse_http_response(response_data)` on three paths without comparing the body it has to the
`Content-Length` header: a `tcp_read` error after some data has arrived (`:217`), a clean close
by the peer before every declared byte arrived (`:225`), and the 1000-read loop cap running out
(`:263`). `parse_http_response` never checks the body length against the header either, so the
caller gets the parsed status (200) and a cut-off body with nothing marking it incomplete.

**Steps to reproduce:**
1. Serve a response with `Content-Length: 100` and close the socket after 50 body bytes (or
   reset it mid-body).
2. Call `http_get` on it and print the status, `body.len()` and whether the result is `Ok`.

**Expected:** `Err` (or an explicit incomplete flag) when fewer than `Content-Length` body bytes
arrived.

**Actual:** (by reading HEAD `a8dfecd`, 2026-09-26; not run) `Ok` with status 200 and a 50-byte
body. Also reached by a download larger than 1000 reads' worth when `recv` returns one MSS at a
time (about 1.4 MB).

**Found by:** `~/.claude` QA calibration, Fixture 4 label pass
(`~/.claude/qa-reviews/Klar/fixture-4/20260922-202009/report.md` row 125), verified 2026-09-22 by
reading `20a5a3e:stdlib/http_client.kl` (`:213-217`, `:257-260`) and HEAD; filed through
`.claude/inbox/` and re-read at HEAD 2026-09-26. Present since Phase 6 (`20a5a3e`). Distinct
from Bug 64 (byte vs codepoint length) and from the server's single `tcp_read`.

---

## [ ] Bug 70: POSIX `compat.Child.spawn` never reports a missing program — the linker fallback chain stops at the first missing linker

**Status:** Open

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim)

**Deferred:** after the current milestone. It only affects `linkBareMetalTarget`'s fallback,
and the first linker it tries is present on every supported host.

**Description:** `Child.spawn` (`src/compat.zig:1102-1118`) forks, then execs in the child.
When exec fails, the child exits 127, so the parent never sees `error.FileNotFound`.
`linker.zig:498-501` maps FileNotFound to `LinkerNotFound` so it can try the next linker, and
on macOS and Linux that branch never fires: the chain stops at the first missing name with
`LinkerFailed`. The Windows path (`std.process.spawn`) does return FileNotFound, so the two
platforms now disagree.

**Steps to reproduce:**
1. `compat.Child.init(&.{"surely-not-a-program"}, alloc)`, then `spawn()` and `wait()`.

**Expected:** `spawn` returns `error.FileNotFound`.

**Actual:** `spawn` succeeds and `wait` returns `.Exited = 127`.

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-26 — GenA; verified by reading
`src/compat.zig:1102-1118` and `src/codegen/linker.zig:498-501` — reviewer's evidence, not re-read.

---

## [ ] Bug 71: The linker call pipes stdout and stderr but never reads them — a linker that writes more than the pipe buffer hangs `klar build`

**Status:** Open

**System:** native codegen — `src/codegen/linker.zig`

**Deferred:** after the current milestone. Linker output is normally far under the 64 KB
pipe buffer; it takes a flood of warnings to hit.

**Description:** `linker.zig:382-392` spawns the linker with `.Pipe` for stdout and stderr,
never reads either, and calls `wait`. A linker that fills a pipe blocks on write while Klar
blocks in `wait`, so the build hangs. On POSIX `compat.Child.wait` also never closes the
parent's read ends.

**Steps to reproduce:**
1. Link through `linker.zig` with a linker (or a wrapper script in its place) that writes
   more than 64 KB to stderr before exiting.

**Expected:** The link finishes and reports the output or the exit code.

**Actual:** `klar build` hangs in `wait`.

**Found by:** /qa-review on ci/baseline-zig-016, 2026-09-26 — GenA; verified by reading
`src/codegen/linker.zig:382-392` — reviewer's evidence, not re-read.

---

## [ ] Bug 80: `run-tests.sh` passes when a suite script exits nonzero without writing its results file

**Status:** Open

**System:** test wrapper — `run-tests.sh` aggregation

**Deferred:** after the current milestone. No suite has been seen to exit early on a green
run; every one writes its results file on the paths the gates take today.

**Description:** Each suite line ends `|| TOTAL_FAILED=$((TOTAL_FAILED + 1))`
(`run-tests.sh:55-64`), but `run-tests.sh:98` reassigns `TOTAL_FAILED` from the JSON
results files plus `WRAPPER_FAILED`, so those increments are dead stores. A suite that exits
before writing its results file (`scripts/run-native-tests.sh:23` `zig build || exit 1`,
`run-module-tests.sh:13`, `run-selfhost-tests.sh:20`, `run-check-tests.sh:16`, or a `set -e`
abort) counts as 0 failed when the file is missing, or as whatever a stale file from an
earlier run says. The gate that stands in for CI can then print green.

**Steps to reproduce:**
1. Make one suite script exit 1 before it writes results (e.g. add `exit 1` at the top of
   `scripts/run-check-tests.sh`), and delete `.check-test-results.json`.
2. `./run-tests.sh`.

**Expected:** `TOTAL:` shows at least 1 failed and the script exits 1.

**Actual:** The suite's failure is dropped at line 98; the total and exit status come only
from the results files.

**Fix direction:** a separate `SUITE_EXIT_FAILED` counter summed at line 98, as
`WRAPPER_FAILED` already is, with a stub-suite test that pins the exit code.

**Found by:** /qa-review on ci/llvm-21-everywhere, 2026-09-29 — GenA; verified by reading
`run-tests.sh:55-64` and `run-tests.sh:98`.

---

## [ ] Bug 81: `let x: i64 = xs.get(0)!` fails LLVM verification — a declaration's type reaches a nested index literal

**Status:** Open

**System:** contextual literal width — `emitExprWithHint` in `src/codegen/emit.zig`, the
codegen side of the checker's `checkExprWithHint`: `List.push`, `Sender.send`, tuple
elements

**Deferred:** after the current milestone. A valid program fails to build rather than
running wrong, and writing the index as a variable avoids it; no Phase 0 deliverable waits
on it.

**Description:** `let_decl`, `var_decl` and `return` (`src/codegen/emit.zig`, the
`self.expected_type = self.resolveExpectedType(decl.type_)` and
`self.expected_type = self.current_return_klar_type` sites) set `expected_type` for the
whole statement, so every integer literal inside the initializer takes the declared type.
The checker hints only the top expression (`checkExprWithHint`). An index literal inside
`xs.get(0)!` is emitted as i64 against the list's i32 length and the module fails
verification. Bug 79's fix added `emitExprWithHint`, which hints exactly what the checker
hints; these three sites still set the type by scope.

**Steps to reproduce:**
1. A file with `var xs: List#[i64] = List.new#[i64]()`, one push, then
   `let w0: i64 = xs.get(0)!`.
2. `klar build` it.

**Expected:** It builds; `w0` is the first element.

**Actual:** `LLVM Module verification failed: Both operands to ICmp instruction are not of
the same type! %get.idx_lt_len = icmp slt i64 0, i32 %get.current_len`, no binary, and
`klar build` exits 0 (Bug 49).

**Fix direction:** route the three statement sites' value through `emitExprWithHint`;
check what else reads `expected_type` inside a declaration's value (array and struct
literals, Ok/Err payloads) before narrowing it.

**Found by:** Builder on fix/bug-79-integration-crash, 2026-09-29, writing Bug 79's test.

---

## [ ] Bug 82: `List.set`, `Map.insert` and `Set.insert`/`contains` refuse an integer literal that `List.push` accepts

**Status:** Open

**System:** contextual literal width — `emitExprWithHint` in `src/codegen/emit.zig`, the
codegen side of the checker's `checkExprWithHint`: `List.push`, `Sender.send`, tuple
elements

**Deferred:** after the current milestone. The checker refuses the program with a clear
message and `.as#[T]` on the literal works around it; nothing runs wrong.

**Description:** `List.push` and `Sender.send` check their argument with
`checkExprWithHint(arg, element_type)`, so `bytes.push(255)` into a `List#[u8]` types 255
as u8. `List.set`'s value, `Map.insert`'s key and value, and `Set.insert`/`contains`/`remove`
use plain `checkExpr` (`src/checker/method_calls.zig`, e.g. the `set()` branch at ~1353), so
the same literal is an i32 and the call is refused. Giving them the hint also needs their
codegen argument to go through `emitExprWithHint`, or the literal is emitted at i32 into a
wider slot (Bug 79's cause).

**Steps to reproduce:**
1. `var c: List#[u8] = List.new#[u8]()`, `c.push(1)`, `c.set(0, 255)`; and
   `var s: Set#[i64] = Set.new#[i64]()`, `s.insert(3)`.
2. `klar build` it.

**Expected:** It builds, as `c.push(255)` does.

**Actual:** `set() value type mismatch`, `insert() value type mismatch` (Map),
`insert() element type mismatch` and `contains() element type mismatch` (Set).

**Found by:** Builder on fix/bug-79-integration-crash, 2026-09-29, writing Bug 79's test.

---

## [ ] Bug 85: A method, generic function or closure taking a `Sender#[T]` fails LLVM verification

**Status:** Open

**System:** Native channels — the lowering of a `Sender#[T]`/`Receiver#[T]` parameter type
outside a plain function's prototype, `src/codegen/emit.zig`

**Deferred:** after the current milestone. A valid program fails to build rather than
running wrong, and a plain function parameter (fixed in Bug 83) works; no Phase 0
deliverable waits on it.

**Description:** A plain function lowers a `Sender#[i64]` parameter to `ptr`. A method
prototype lowers it to `i32`, a monomorphized generic function to `{ ptr }` while its call
site passes `ptr`, and a closure's call site types the argument `i32`. Each call then fails
"Call parameter type does not match function signature".

**Steps to reproduce:**
1. `impl Pump { fn feed(self: Self, tx: Sender#[i64]) -> void { tx.send(1) } }`, or
   `fn g#[T](tx: Sender#[T], v: T) -> void { tx.send(v) }` called as `g#[i64](tx, x)`, or
   `let f: fn(Sender#[i64]) -> void = |s: Sender#[i64]| -> void { s.send(9) }` then `f(tx)`.
2. `klar build` it.

**Expected:** It builds, and the value arrives on the receiver.

**Actual:** `LLVM Module verification failed: Call parameter type does not match function
signature!` with `call void @Pump_feed({ i64 } %p, ptr %tx)` (declared `i32`),
`call void @"produce_generic$i64"(ptr %tx, …)` (declared `{ ptr }`), and
`call i32 %fn.ptr(ptr %env.ptr, ptr %tx)`.

**Found by:** /continue-plan on fix/bug-83-sender-param, 2026-09-29 — Builder — reproduced
(a first cut of `test/native/channel_param_endpoints.kl` with all three cases).

---

## [ ] Bug 88: A bare `None` passed as a user-function argument is emitted as `i32 0`

**Status:** Open

**System:** contextual literal width — `emitExprWithHint` in `src/codegen/emit.zig`, the
codegen side of the checker's `checkExprWithHint`: `List.push`, `Sender.send`, tuple
elements

**Deferred:** after the current milestone. The program fails to build rather than running
wrong, and `Some`/typed locals work around it.

**Description:** Call arguments are not hinted with their parameter types, so a bare `None`
argument reaches `emitIdentifier` (`src/codegen/emit.zig:4511-4517`) with no optional hint
and is emitted as the `i32 0` placeholder. Bug 84's fix covers only hinted sites.
`let n: ?i64 = f(None)` works only because the statement's hint happens to match the
parameter's type.

**Steps to reproduce:**
1. `fn pick(a: ?i32) -> i64 { ... }`, then `let x: i64 = pick(None)`.
2. `klar build` it.

**Expected:** It builds, and `pick` receives none.

**Actual:** LLVM verification fails with `call i64 @pick(i32 0)`, where `pick` is declared to
take `{ i1, i32 }`.

**Found by:** /qa-review on fix/bug-83-sender-param, 2026-09-29 — GenA — reviewer's evidence
(probe `scratch/qa83/pre_nest_call.kl`), not re-read.

---

## [ ] Bug 91: Channels do not exist in the tree-walking interpreter

**Status:** Open

**System:** interpreter builtins — `src/interpreter.zig`

**Deferred:** after the current milestone. The bytecode VM (the default `klar run`) and
native both run channel programs; only `--interpret` fails, and no Phase 0 deliverable
depends on interpreter channels.

**Description:** `channel_create` and the `Sender`/`Receiver` methods are implemented in the
VM and native codegen but not in `src/interpreter.zig`, against the rule that a language
feature works in all three backends.

**Steps to reproduce:**
1. `klar run test/native/channel_param_endpoints.kl --interpret` (or either new channel test).

**Expected:** Exit 0, as with the VM and a native build.

**Actual:** `Undefined variable: 'channel_create'`, exit 1.

**Found by:** /qa-review on fix/bug-86-channel-field-alias, 2026-09-29 — GenB — reviewer's
evidence (`--interpret` runs of the three channel tests), not re-read.

---

## [ ] Bug 92: Checking `channel_create` leaks the tuple's element slice

**Status:** Open

**System:** type checker — `checkCallImpl` in `src/checker/checker.zig`

**Deferred:** after the current milestone. A debug-allocator leak report at compile time;
the compiled program is correct and no Phase 0 deliverable depends on it.

**Description:** The `channel_create` case dupes `tuple_elems` with `self.allocator`
(`src/checker/checker.zig:3880`) and passes it to `type_builder.tupleType`, which copies the
elements into its own arena (`src/types.zig:809`). The first copy is never freed.

**Steps to reproduce:**
1. `klar build test/native/channel_index_endpoints.kl` (any program that calls `channel_create`).

**Expected:** No leak report.

**Actual:** `error(DebugAllocator): memory address … leaked`, from `checkCallImpl`.

**Found by:** /qa-review on fix/bug-90-channel-index-for, 2026-09-29 — GenA; verified by
reading `src/checker/checker.zig:3880` and `src/types.zig:807-811`.

---

## [ ] Bug 93: A `ref` array parameter cannot be indexed

**Status:** Open

**System:** type checker — index and for-iterable checks in `src/checker/`

**Deferred:** after the current milestone. Passing the array by value, or iterating a local,
works; no Phase 0 deliverable indexes through a `ref` parameter.

**Description:** Indexing a parameter of type `ref [T; N]` types as `?unknown`, so the
function is rejected. Indexing or iterating a `ref List#[T]` parameter is rejected the same
way (`cannot index this type`, `cannot iterate over this type`). Codegen already unwraps a
`.reference` in `elementTypeOf` for channel endpoints, but that path is unreachable until the
checker accepts the form.

**Steps to reproduce:**
1. `fn first(xs: ref [i32; 2]) -> i32 { return xs[0] }`, called as `first(ref a)`.
2. `klar check` the file.

**Expected:** It checks, and `first` returns `a[0]`.

**Actual:** `return type mismatch: expected i32, got ?unknown` at `xs[0]`.

**Found by:** /qa-review on fix/bug-90-channel-index-for, 2026-09-29 — GenA (probe
`scratch/b90/refparam.kl`); verified with `scratch/rv/refidx.kl`.

---

## [ ] Bug 94: `http_client` lets `"https://"`, `"http://"` and an uppercase `HTTPS://` through, and hides the https message

**Status:** Open

**System:** HTTP stdlib URL parsing — `parse_url` and `http_request` in `stdlib/http_client.kl`

**Deferred:** after the current milestone — a malformed URL or an uppercase scheme; no crash,
and no Phase 0 deliverable fetches over HTTP.

**Description:** `parse_url` (`stdlib/http_client.kl:46-56`) rejects `https://` only when
`url.len() > 8`, so the exact string `"https://"` falls through to host parsing and comes
back `Ok` with host `https` and path `//`. The `http://` strip uses the same `>` where `>=` is
meant, so a bare `"http://"` keeps its scheme as the host. The prefix compare is
case-sensitive, so `HTTPS://host/` parses to host `HTTPS` and reaches `tcp_connect`. And
`http_request` (`:163-165`) replaces every `parse_url` error with `"invalid URL: " + url`, so
the "https is not supported, use http://" message never reaches a caller. No test calls
`http_get` with an `https://` URL.

**Steps to reproduce:**
1. A copy of `parse_url` under `klar run`: call it with `"https://"`, `"https://x"` and
   `"HTTPS://x/"`.
2. `http_get("https://example.com/")` and print the error.

**Expected:** Each of the three is `Err("https is not supported, use http://")`, and
`http_get` returns that message.

**Actual:** (probe 2026-09-29) `parse_url("https://")` → `Ok(host=https, path=//)`;
`parse_url("https://x")` → `Err("https is not supported, use http://")`. By reading HEAD
`2ab1b84`: `HTTPS://x/` → `Ok(host=HTTPS)`, and `http_get` returns `"invalid URL: …"`.

**Found by:** `~/.claude` qa-calibrate trial c3gen, Fixture 4 export of `20a5a3e` (runs
0929-173800, 0929-174150, 0929-173426); verified at `20a5a3e` and `adde2f0`, filed through
`.claude/inbox/`, re-read at `2ab1b84` 2026-09-29.

---

## [ ] Bug 95: An unsigned value read through a field, element, `for` binding or call result compares signed natively

**Status:** Open

**System:** native codegen — `isExprSigned` in `src/codegen/emit.zig`

**Deferred:** after the current milestone. Wrong results only when an unsigned value is above
its signed maximum; locals and parameters compare correctly, and no Phase 0 deliverable
depends on it.

**Description:** `isExprSigned` (`src/codegen/emit.zig:4272-4273`) knows the signedness of a
local or parameter, but not of a `u8`/`u32` value reached through a struct field, an array or
tuple element, a `for` binding or a function's return value. Those compare and divide as
signed in native code, while the interpreter treats them as unsigned. `u32.to_string()` and
`"{a}"` print the signed reading too. No type alias is involved.

**Steps to reproduce:**
1. `struct H { w: u32 }`, `let h: H = H { w: 3000000000 }`, `if h.w < 5.as#[u32] { return 2 }`.
2. The same with `let arr: [u32; 2] = [3000000000, 1]` and `arr[0] < arr[1]`, a tuple
   `t.0 < 5.as#[u32]`, `for k: u32 in arr { if k < 1 … }`, and `fn get() -> u8` returning 200
   compared with `get() < 100.as#[u8]`.
3. `klar build` and run each; then `klar run --interpret`.

**Expected:** Each comparison is false (exit 0), and `3000000000.as#[u32].to_string()` is
`"3000000000"`.

**Actual:** Native exits 2 (field), 8 (array), 9 (tuple), 11 (`for`) and 2 (call result);
the interpreter exits 0. `to_string()` prints `-1294967296`.

**Found by:** /qa-review on fix/bug-89-type-alias-lowering, 2026-09-29 — GenA, GenB (probes
`scratch/gb89/b_holder_w.kl`, `b_arr.kl`, `b_tup.kl`, `b_forb.kl`, `tostr.kl`,
`scratch/qa89a/ret_ctl.kl`) — reviewer's evidence, not re-read.

---

## [ ] Bug 96: A field read on a `List` index (`ps[0].y`) fails native build with `UnsupportedFeature`

**Status:** Open

**System:** native codegen — field access in `src/codegen/emit.zig`

**Deferred:** after the current milestone. The build refuses rather than miscompiling, and
copying the element to a local first works.

**Description:** Reading a field straight off a `List#[Point]` index fails the native build,
because the chained field reader cannot find the element's struct type. The interpreter runs
the same program. An alias makes no difference.

**Steps to reproduce:**
1. `struct Point { x: i64, y: i64 }`, `var ps: List#[Point] = List.new#[Point]()`,
   `ps.push(Point { x: 1, y: 2 })`, `if ps[0].y != 2 { return 1 }`.
2. `klar build` the file.

**Expected:** It builds and exits 0.

**Actual:** `Codegen error: UnsupportedFeature`.

**Found by:** /qa-review on fix/bug-89-type-alias-lowering, 2026-09-29 — GenB (probes
`scratch/gb89/b_listq.kl`, `p_listq.kl`) — reviewer's evidence, not re-read.

---

## [ ] Bug 100: `tcp_read(s, max_bytes <= 0)` returns an IoError built from a stale errno

**Status:** Open

**System:** native socket argument guards — the `max_bytes <= 0` blocks of `emitTcpRead`
(`tcpr.max_bad`) and `udp_read` (`udpr.max_bad`) in `src/codegen/emit.zig`

**Deferred:** after the current milestone. The read is still refused with `Err`; only the
error kind is wrong, and only for a caller passing a non-positive size.

**Description:** The L7 guard rejects `max_bytes <= 0` before any syscall runs, then calls
`emitErrnoToIoError`, so the error kind is whatever errno an earlier call left behind.
`udp_read` has the same block.

**Steps to reproduce:**
1. Make any failing libc call (open a missing file), then `tcp_read(stream, 0)`.

**Expected:** A fixed kind such as `InvalidInput`, the same every time.

**Actual:** The earlier failure's kind (e.g. `NotFound`), or `Other` when errno is 0.

**Found by:** `~/.claude` qa-calibrate trial c4ens (Fixture 4 ensemble), 3 of 6 runs
(2026-09-30 171611, 172024, 172442); filed through `.claude/inbox/`, code re-read at
`3ab4ec6` 2026-10-03 — not run.

---

## [ ] Bug 101: The HTTP server matches routes against the raw request target, query string included

**Status:** Open

**System:** HTTP server routing — `parse_request_line_path` and `match_route` in
`stdlib/http_server.kl`

**Deferred:** after the current milestone. A stdlib routing defect with a caller-side
workaround (strip the query before matching); no compiler path depends on it.

**Description:** The request path is the whole request target, and nothing strips `?…`, so
a query string becomes part of the path a route is matched against.

**Steps to reproduce:**
1. Register the exact route `/health`, then `curl 'http://127.0.0.1:<port>/health?x=1'`.

**Expected:** `/health` matches, and the query is available separately.

**Actual:** No route matches; the param route `/api/users/{id}` given `/api/users/42?v=1`
binds `id = "42?v=1"`.

**Found by:** `~/.claude` qa-calibrate trial c4ens (Fixture 4 ensemble), 2 of 6 runs
(2026-09-30 171611, 172605); filed through `.claude/inbox/`, code re-read at `3ab4ec6`
2026-10-03 — not run.

---

## [ ] Bug 102: `http_request` sends caller headers unvalidated and duplicates `Content-Length`

**Status:** Open

**System:** HTTP stdlib message framing — `Content-Length` and body bounds in
`stdlib/http_client.kl` (`http_request`, `parse_http_response`) and `stdlib/http_server.kl`

**Deferred:** after the current milestone. Reached only by a caller that passes its own
`Content-Length` or a header containing CR/LF; Bug 64 already holds this System's next fix.

**Description:** `http_request` concatenates the caller's header names and values, and the
path, into the request with no CR/LF check, so a value containing `\r\n` injects headers.
A caller that passes its own `Content-Length` gets a second one appended whenever the body
is non-empty.

**Steps to reproduce:**
1. `http_request("POST", url, headers {"Content-Length": "3"}, "abc")`.

**Expected:** One `Content-Length` header; a header containing CR or LF rejected with `Err`.

**Actual:** Two `Content-Length` lines (a request-smuggling shape); CR/LF passed through.

**Found by:** `~/.claude` qa-calibrate trial c4ens (Fixture 4 ensemble), 1 of 6 runs
(2026-09-30 172132); filed through `.claude/inbox/`, code re-read at `3ab4ec6` 2026-10-03
— not run.

---

## [ ] Bug 103: TCP sockets are created without close-on-exec, so a spawned child inherits them

**Status:** Open

**System:** native fd inheritance — the `socket` and `accept` calls in `src/codegen/emit.zig`
(`emitTcp*`); only the `process_spawn` pipes get `FD_CLOEXEC`

**Deferred:** after the current milestone. Only a program that holds a socket while calling
`process_spawn` is affected, and Bug 13 (non-variadic `fcntl`) must be settled first for an
`fcntl`-based fix to work on arm64 macOS.

**Description:** A server that calls `process_spawn` while holding a listener or a
connection leaks those fds into the child, which keeps the port bound and the peer's
connection open after the parent closes it. Related to Bug 13: `SOCK_CLOEXEC` / `accept4`
on Linux avoids `fcntl` altogether.

**Steps to reproduce:**
1. `tcp_listen`, `process_spawn("sleep", ["30"])`, `tcp_listener_close`, exit.
2. `lsof -i :<port>` while the child sleeps.

**Expected:** The port is free once the parent exits.

**Actual:** The child holds the listening socket.

**Found by:** `~/.claude` qa-calibrate trial c4ens (Fixture 4 ensemble), 1 of 6 runs
(2026-09-30 172605); filed through `.claude/inbox/`, code re-read at `3ab4ec6` 2026-10-03
— not run.

---

## [ ] Bug 104: `process_wait` treats a read error while draining stdout/stderr as EOF

**Status:** Open

**System:** native process wait — the poll drain loop of `emitProcessWait` in
`src/codegen/emit.zig` (`wait.oeof` / `wait.eeof`, `nr <= 0`)

**Deferred:** after the current milestone. Needs a signal handler installed without
`SA_RESTART`, or an EIO, to reach; the common path reads to a real EOF.

**Description:** A `read` returning -1 (EINTR from a signal, or EIO) ends that stream as if
at EOF, so the output comes back silently truncated with `Ok`.

**Steps to reproduce:**
1. Install a signal handler without `SA_RESTART`, spawn a child producing large output, and
   deliver the signal during `process_wait`.

**Expected:** The read is retried on EINTR, and any other error returns `Err`.

**Actual:** `Ok(ProcessOutput)` with stdout cut where the signal landed.

**Found by:** `~/.claude` qa-calibrate trial c4ens (Fixture 4 ensemble), 1 of 6 runs
(2026-09-30 172024, against `20a5a3e`); the `<= 0` test survives at `3ab4ec6`, re-read
2026-10-03 — not run.

---

## [ ] Bug 105: `compat.Dir.deleteTree` reports success when a delete fails, so `klar clean` never warns

**Status:** Open

**System:** platform layer — `src/compat.zig` (the Zig 0.16 file/dir/process shim)

**Deferred:** after the current milestone — `klar clean` still removes `build/` in the
ordinary case since Bug 69; this only hides a failure (a permission error, a file in use).

**Description:** `deleteTree` (`src/compat.zig:696-707`) discards each file's `deleteFile`
error (`catch {}`) and the final `unlinkat` result (`_ =`), so it returns success with the
tree still on disk. `cleanCommand` (`src/main.zig:6860`) has a "Warning: could not remove
build/" branch that cannot fire, and counts `build/` as removed. Bug 69 hid behind the
same silence: the wrong flag failed with ENOTDIR and nothing said so.

**Steps to reproduce:**
1. `mkdir -p build/sub && touch build/sub/f && chmod 555 build/sub` (so `f` cannot be unlinked).
2. `klar clean`.

**Expected:** `Warning: could not remove build/`, and `build/` not counted as removed.

**Actual:** No warning; `build/` is reported removed and is still there.

**Found by:** /qa-review on fix/bug-68-69-compat-flags, 2026-10-03 — GenA; verified by
reading `src/compat.zig:700-706` and `src/main.zig:6860-6863`.

---

## [ ] Bug 109: A module-private alias inside a function type (`fn(Id) -> Id`) fails native build with an LLVM verification error

**Status:** Open

**System:** type alias scope — the element-type readers in `src/codegen/emit.zig`
(`substituteAliases` `:7966`)

**Deferred:** after the current milestone. The build refuses rather than miscompiling, and
spelling the target type (`fn(i64) -> i64`) works.

**Escaped from:** fix/bug-89-type-alias-lowering (PR 53) — `substituteAliases` recurses
through tuples, optionals, arrays, slices, results, references and generic arguments, but has
no case for `.function`, `.extern_function` or `.qualified`

**Description:** An alias inside a function type is handed to the checker unscoped, so the
closure's signature is built with the wrong width. One file and one alias are enough; no
second module is needed.

**Steps to reproduce:**
1. `type Id = i64`; in `main`: `let one: Id = 1`,
   `let f: fn(Id) -> Id = |x: Id| -> Id { return x + one }`, `let a: Id = 5000000000`,
   `if f(a) != 5000000001.as#[i64] { return 3 }`, `return 42`.
2. `klar build` the file.

**Expected:** It builds and exits 42.

**Actual:** `LLVM Module verification failed: Call parameter type does not match function
signature!` (an `i64` argument against an `i32` parameter), no binary, and `klar build` exits
0 (Bug 77). It fails the same way when the closure is stored in a `List#[fn(Id) -> Id]` and
read back (probes `scratch/p98d/two.kl`, `scratch/p98d/one.kl`, 3 of 3 runs each).

**Found by:** /qa-review on fix/bug-98-alias-element-scope, 2026-10-04 — GenA named the gap
in `substituteAliases`; the main loop's probes showed it failing.

---

## [ ] Bug 110: A statement that starts with `*` continues the expression on the line above

**Status:** Open

**System:** statement boundaries — the binary-operator loop of the expression parser in
`src/parser.zig`, which reads a `*` at the start of a new line as multiplication

**Deferred:** after the current milestone. The checker refuses the merged expression, so
nothing miscompiles, and putting the two deref statements on non-adjacent lines (or in
separate functions) works.

**Description:** A line ending in an expression followed by a line beginning `*p …` parses
as one expression, `<previous> * p …`, so two deref statements cannot follow each other.

**Steps to reproduce:**
1. `fn bump(p: inout i32) -> void { ⏎ *p += 10 ⏎ *p -= 3 ⏎ }`, called with `ref a`.
2. `klar check` the file.

**Expected:** It checks clean; each line is its own statement.

**Actual:** `2:11 [invalid_operation]: right operand must be numeric` and
`cannot assign to this expression` at the `10` of line 2 (probe `scratch/b110/two.kl`,
macOS arm64, 2026-10-17).

**Found by:** /continue-plan on fix/bug-99-deref-compound-assign, 2026-10-17, writing Bug
99's test.

---

## [ ] Bug 112: The interpreter refuses `*p op= v` — compound assignment takes only an identifier target

**Status:** Open

**System:** interpreter assignment targets — `src/interpreter.zig` compound assignment
(~2090), whose target switch accepts only `.identifier`

**Deferred:** after v0.6.0 — `--interpret` only; the default VM and native backends run it.

**Description:** `*p += v` through an `inout` parameter stops the tree-walking interpreter
with `InvalidOperation`. The VM and native code run the same program.

**Steps to reproduce:**
1. `fn add_i32(p: inout i32, v: i32) -> void { *p += v }`; `main` sets `var a: i32 = 5`,
   calls `add_i32(ref a, 10)`, returns `a`.
2. `klar run file.kl --interpret`, then `klar run file.kl`.

**Expected:** Both exit 15.

**Actual:** `--interpret` prints `Runtime error in main: InvalidOperation` and exits 1; the
VM exits 15 (probe `scratch/rv99/h.kl`, macOS arm64, 2026-10-17).

**Found by:** /qa-review on fix/bug-99-deref-compound-assign, 2026-10-17 — GenA; reviewer's
evidence, confirmed by re-running the probe.

---

## [ ] Bug 119: A field read on a call through a function-typed name (`f(x).v`) fails native build in a generic body

**Status:** Open
**Deferred:** after v0.6.0 — a build error with a one-line workaround (`let w: W = f(x)`
then `w.v`), not a crash or wrong result

**System:** function-typed name calls — `emitClosureCallTyped` and field access on its
result (`src/codegen/emit.zig`), which has no struct name for the call's result

**Description:** Inside a generic body, `f(x).v` where `f: fn(T) -> W` stops the build
with `UnsupportedFeature`; binding the call to a `let` first builds. Same area as Bug 114.

**Steps to reproduce:**
1. `struct W { v: f64 }`, `fn mk(x: f64) -> W { return W { v: x } }`,
   `fn go2#[T](x: T, f: fn(T) -> W) -> f64 { return f(x).v }`, `main` returns
   `go2#[f64](1.5, mk)` compared to `1.5`.
2. `klar build` it.

**Expected:** It builds and the field reads 1.5.

**Actual:** `Codegen error (monomorphization): UnsupportedFeature` (probe `scratch/n.kl`,
2026-10-20); the `let w: W = f(x)` form (probe `scratch/p.kl`) builds.

**Found by:** /qa-review on fix/bug-113-fn-typed-params, 2026-10-20 — code-reviewer;
reviewer's probe, not re-run.

---

## [ ] Bug 120: A generic function that calls another generic with its own type parameter fails native build

**Status:** Open
**Deferred:** after v0.6.0 — a build error, not a crash or wrong result; a concrete call
(`inner#[f64]`) builds

**System:** monomorphization of generic calls inside a generic body — the checker's
`recordMonomorphization` for a call whose type argument is the caller's type variable
(`src/checker/checker.zig` ~4170), and the emitter's lookup of that instantiation

**Description:** Inside `outer#[T]`, `inner#[T](x)` is recorded with `T` still a type
variable, so the monomorphized `outer$f64` calls an `inner` instantiation whose signature
does not take an `f64`.

**Steps to reproduce:**
1. `fn inner#[U](u: U) -> U { return u }`, `fn outer#[T](x: T) -> T { return inner#[T](x) }`,
   `main` returns 1 if `outer#[f64](2.5) != 2.5`, else 0.
2. `klar build` it.

**Expected:** It builds and exits 0.

**Actual:** `LLVM Module verification failed: Call parameter type does not match function
signature!` (`load double` passed to an `i32` parameter); probe `scratch/r4.kl`, before and
after the fix/bug-113-fn-typed-params changes, macOS arm64, 2026-10-20.

**Found by:** /qa-review fix-check on fix/bug-113-fn-typed-params, 2026-10-20 — code-reviewer;
re-run by the main session at c9e1b16.

---

## [ ] Bug 121: A type parameter no argument mentions is dropped from the instantiation, so later ones shift

**Status:** Open
**Deferred:** after v0.6.0 — a build error, not a crash or wrong result, and it failed the
same way before fix/bug-113-fn-typed-params

**System:** monomorphization of generic calls — the inference block of
`checkCall` (`src/checker/checker.zig` ~4170–4226), which records only the type variables
unified from the arguments and ignores explicit `#[...]` arguments, and the emitter's
`namedTypeToLLVM`, which maps `type_params[i]` to `type_args[i]`

**Description:** For `ret_only#[T, U](a: U)`, `type_args` holds only `U`'s type, so inside
the monomorphized body `T` lowers to `U`'s type and `U` to the `i32` default. Before the
fix branch both fell to `i32`.

**Steps to reproduce:**
1. `fn ret_only#[T, U](a: U) -> U { let z: U = a  return z }`, `main` binds
   `let r: f64 = ret_only#[i32, f64](2.5)` and returns 1 if `r != 2.5`.
2. `klar build` it.

**Expected:** It builds and exits 0 (or `klar check` rejects an uninferrable `T`).

**Actual:** `Function return type does not match operand type of return inst!` (probe
`scratch/w4.kl`, 2026-10-20).

**Found by:** /qa-review fix-check on fix/bug-113-fn-typed-params, 2026-10-20 — code-reviewer;
reviewer's probe, not re-run.

---

## [ ] Bug 122: Native `bool.to_string()` returns `"1"` / `"0"` instead of `"true"` / `"false"`

**Status:** Open
**Deferred:** after v0.6.0 — wrong text, no crash, and not in the cut set Philip approved
(2026-10-17); Phase 1's Known issues lists it; re-triaged out of Next Up 2026-10-24

**System:** `to_string()` lowering — `emitMethodCall` (`src/codegen/emit.zig`) and
`VM.invokeMethod` (`src/vm.zig`)

**Description:** A `bool` is an `i1` in LLVM, so `true.to_string()` passes the integer
arm's `LLVMIntegerTypeKind` fallback in `emitMethodCall` and is formatted by
`emitIntToString` as a number. The checker types the result `String`, so the program
runs and gets the wrong text with no error. The VM's bool `to_string()` bus error was
fixed with Bug 118; the interpreter's could not be confirmed, since its `as_str()` on a
`String` fails with `InvalidOperation` first.

**Steps to reproduce:**
1. `fn main() -> i32 { let t: String = true.to_string()  println(t.as_str())  return 0 }`
   (`scratch/b118/j.kl` also prints `false.to_string()`).
2. `klar run` it.

**Expected:** Prints `true` (and `false`).

**Actual:** Prints `1` (and `0`) (macOS arm64, 2026-10-20 at `ac5f439`). Interpolation does
the same, and a `true` from `Result.is_err()` prints `255` (2026-12-24, `015a6b5`).

**Found by:** fix/bug-118-string-to-string probes, 2026-10-20.

---

## [ ] Bug 123: `String.from(...)` is an undefined name under `--vm` and `--interpret`

**Status:** Open
**Deferred:** after v0.6.0 — a clear runtime error rather than a wrong result, and only
off the native backend

**System:** `String` statics off-native — `VM` global lookup (`src/vm.zig`) and the
interpreter's identifier resolution (`src/interpreter.zig`)

**Description:** `String.from("abc")` type-checks and runs natively, but the VM and the
interpreter do not know the name `String`, so any program that builds an owned `String`
this way fails off-native. It also keeps the Bug 118 cross-backend test from covering a
`String` receiver on those two backends.

**Steps to reproduce:**
1. `fn main() -> i32 { let s: String = String.from("abc")  println(s.len().to_string())  return 0 }`
   (`scratch/sf.kl`).
2. `klar run` it, then `klar run --vm`, then `klar run --interpret`.

**Expected:** Prints `3` all three ways.

**Actual:** Native prints `3`; `--vm` prints `Runtime error in main: UndefinedVariable`;
`--interpret` prints `Undefined variable: 'String'` (macOS arm64, 2026-10-20 at `7de853a`).

**Found by:** /qa-review on fix/bug-118-string-to-string, 2026-10-20 — code-reviewer-a,
code-reviewer-b; verified by probe `scratch/sf.kl`.

---

## [ ] Bug 124: `--interpret` leaks every struct literal's `StructValue`

**Status:** Open
**Deferred:** after v0.6.0 — memory is reclaimed at exit and the program's output is right;
only the debug allocator's leak report shows it

**System:** interpreter struct values — `evalStructLiteral` (`src/interpreter.zig`)

**Description:** `evalStructLiteral` allocates each `StructValue` with `self.allocator`
and nothing frees it, so the debug build prints a `DebugAllocator` leak trace after any
interpreted program that builds a struct.

**Steps to reproduce:**
1. `struct P { x: i32 }  fn main() -> i32 { let p: P = P { x: 1 }  println(p.x.to_string())  return 0 }`
   (`scratch/sl.kl`).
2. `klar run --interpret` it with a debug build.

**Expected:** Prints `1` and nothing else.

**Actual:** Prints `1`, then `error(DebugAllocator): memory address … leaked` from
`src/interpreter.zig:1734` `evalStructLiteral` (macOS arm64, 2026-10-20 at `6f5c2b2`).

**Found by:** /qa-review fix-check on fix/bug-118-string-to-string, 2026-10-20 —
code-reviewer-a; verified by probe `scratch/sl.kl`.

---

## [ ] Bug 125: A char literal keeps only its first byte — `'\u{4E2D}'` is `'u'` and `'é'` does not parse

**Status:** Open
**Deferred:** after v0.6.0 — ASCII char literals and the `\n \t \r \\ \' \0` escapes are
right; not in the cut set Philip chose

**System:** char literal decoding — `Lexer.char` (`src/lexer.zig`), `parseCharLiteral` and
the `.char_literal` pattern arm (`src/parser.zig`)

**Description:** `parseCharLiteral` reads `text[1]` as the value, or `text[2]` after a
backslash, so `'\u{4E2D}'` becomes the byte `u` (117) on every backend. `Lexer.char`
advances one byte for an unescaped character, so a multi-byte UTF-8 character such as `é`
never reaches the closing quote and the token is `.invalid`. `docs/types/primitives.md`
shows `let emoji: char = '🎉'`. The pattern-literal arm (`src/parser.zig`, `.char = text[1]`)
has the same one-byte read.

**Steps to reproduce:**
1. `fn main() -> i32 { let c: char = '\u{4E2D}'  println(c.as#[i32].to_string())  return 0 }`
   (`scratch/u3.kl`), run natively, `--vm` and `--interpret`.
2. `fn main() -> i32 { let f: char = 'é'  return 0 }` (`scratch/ch.kl`), `klar run` it.

**Expected:** Step 1 prints `20013`. Step 2 runs and exits 0.

**Actual:** Step 1 prints `117` on all three backends. Step 2 stops with `Parse error:
error.UnexpectedToken  3:19: expected expression` (macOS arm64, 2026-10-21 at `b1844df`).

**Found by:** fix/bug-34-enum-payload-layout, 2026-10-21, while writing a wide-`char`
payload test; verified by probes `scratch/u3.kl` and `scratch/ch.kl`.

---

## [ ] Bug 126: Enum payload bytes start at offset 1, so the payload's aligned stores and loads are misaligned

**Status:** Open
**Deferred:** after v0.6.0 — arm64 and x86_64 tolerate the misaligned accesses, and the
values read back right since Bug 34's fix

**System:** enum payload layout — `variantPayloadStruct` in `src/codegen/emit.zig` (the
enum literal's stores, `registerMonomorphizedEnum`, `registerNonGenericEnum`)

**Description:** Both enum registrations build `{ i8 tag, [N x i8] payload }`. The byte
array has alignment 1, so the payload starts at offset 1 of the enum, while the enum
literal's stores and `bindPatternVariables`' loads through `extractEnumPayload` carry the
element type's ABI alignment (`align 4`, `align 8`). An `i64` payload element is stored
`align 8` at an address that is 1 mod 8: undefined behavior in LLVM, which the optimizer
may exploit, and a fault on a target without unaligned access. Bug 34's fix aligns each
element's offset *within* the payload, not the payload itself.

**Steps to reproduce:**
1. `klar build test/native/enum_payload_layout.kl --emit-llvm`.
2. Read the `Pair::V(7, 99)` store: `%enum.payload.ptr` is field 1 of `{ i8, [16 x i8] }`.

**Expected:** The payload field starts at an offset that is a multiple of the largest
payload element alignment (8 here), e.g. an aligned payload field type.

**Actual:** `store i64 99, ptr %enum.payload.elem…, align 8` at enum offset 1 + 8 = 9.

**Found by:** fix/bug-34-enum-payload-layout, 2026-10-21, reading the IR of Bug 34's test.

---

## [ ] Bug 127: A generic enum over a non-generic enum gets an 8-byte payload slot, so its literal writes past the enum

**Status:** Open
**Deferred:** after v0.6.0 — not made worse by Bug 34's fix (the old `getTypeSize` also gave
8 for an enum), and no wrong value has been observed yet, only the out-of-bounds store in
the IR

**System:** enum payload layout — `variantPayloadStruct` in `src/codegen/emit.zig` (the
enum literal's stores, `registerMonomorphizedEnum`, `registerNonGenericEnum`)

**Description:** `src/main.zig:3322` registers monomorphized enums before non-generic
ones (`:3331`). When `registerMonomorphizedEnum` sizes `Box#[Inner]`'s payload,
`typeToLLVM` for `Inner` is not registered yet and falls back to `ptr` (8 bytes), so the
enum is `{ i8, [8 x i8] }`. The literal `Box#[Inner]::V(Inner::A(5))` then stores the
whole 9-byte `Inner` at offset 1: one byte past the 9-byte alloca.

**Steps to reproduce:**
1. `enum Inner { A(i64), B }`, `enum Box#[T] { V(T), E }`, and in `main`
   `let b: Box#[Inner] = Box#[Inner]::V(Inner::A(5.as#[i64]))`.
2. `klar build <file> --emit-llvm` and read the store into `%enum.payload.elem…`.

**Expected:** The payload slot is `Inner`'s size (9 bytes or more), so the store fits.

**Actual:** `{ i8, [8 x i8] }` with `store { i8, [8 x i8] } %enum.result, ptr
%enum.payload.elem4, align 1`: 9 bytes written at offset 1 of a 9-byte enum.

**Found by:** /qa-review on fix/bug-34-enum-payload-layout, 2026-10-21 — code-reviewer
PRE-EXISTING, probe `scratch/rv3.kl` / `rv3.ll:12-21`; reviewer's evidence, not re-read.

---

## [ ] Bug 128: Native `List.first()` fails to link — `klar_list_first` is declared but nothing defines it

**Status:** Open
**Deferred:** after v0.6.0 — the build stops with a linker error rather than producing a
wrong program, and `list.get(0)` or `list.len()` does the same job

**System:** native List runtime externs — the `getOrDeclareList*` declarations in
`src/codegen/emit.zig` (`getOrDeclareListFirst` at `:32772`) and `src/runtime/list.zig`

**Description:** `emitMethodCall` lowers `first()` on a `List#[T]` to a call of the extern
`klar_list_first`. That function exists only in `src/runtime/list.zig`
(`export fn klar_list_first`, `:151`), which is not linked into a native program, so the
link fails. The other ten `getOrDeclareList*` externs (`klar_list_get`,
`klar_list_clone`, …) are declared the same way. `clear()` is reachable too: `emitListClear`
calls `klar_list_clear`, and the link fails the same way (2027-01-01, found by /qa-review on
fix/bug-kl-ax5r-method-receivers). The others were not checked.

**Steps to reproduce:**
1. In `main`: `let words: List#[i32] = List.new#[i32]()`, `words.push(1)`,
   `let first: ?i32 = words.first()`.
2. `klar build <file> -o build/p`.
3. The same with `var l: List#[i32] = List.new#[i32]()`, `l.push(1)`, `l.clear()`.

**Expected:** `Built build/p`, and the program reads `Some(1)`.

**Actual:** `Undefined symbols for architecture arm64: "_klar_list_first"`, then
`Linker error: Linker failed.`

**Found by:** fix/bug-5-entry-block-allocas, 2026-10-22, writing Bug 5's loop test
(macOS arm64, LLVM 21).

---

## [ ] Bug 129: Native `Cell` storage is a call-site stack slot — a returned Cell dangles and `Cell.new` in a loop grows the stack

**Status:** Open
**Deferred:** after v0.6.0 — only Cells that outlive their function or are made in very
long loops are hit; the fix needs a drop path for Cell, a design change
(`docs/decisions/2026-10-22-cell-storage-deferred.md`)

**System:** native Cell lowering — `emitCellNew` in `src/codegen/emit.zig`

**Description:** `emitCellNew` (`src/codegen/emit.zig:12877`) represents `Cell#[T]` as a
pointer to a stack alloca in the creating function and returns that pointer. A Cell
returned from that function (or stored in a struct or List that is) keeps the address of
a frame that no longer exists, so a later `get()` reads whatever the stack holds then.

`Cell.new` evaluated inside a loop takes a fresh stack slot on every pass, freed only when
the function returns, so enough iterations overflow the stack the way Bug 5 did. The slot
is deliberately not hoisted (PR 74), since hoisting made every Cell made in a loop alias
one slot (`test/native/cell_loop_identity.kl`). Both halves close with heap-backed Cell
storage and a drop path.

**Steps to reproduce:**
1. `fn make() -> Cell#[i32] { return Cell.new(41) }`
2. In `main`: `let c: Cell#[i32] = make()`, call another function that uses some stack,
   then print `c.get()`.
3. `klar build <file> -o build/p` and run it.
4. Loop case: in `main`, `for i: i32 in 0..2000000 { let c: Cell#[i32] = Cell.new(i)
   total = total +% c.get() }`, then print `total`; build natively and run it.

**Expected:** `41`; the loop case prints the wrapped sum and exits 0.

**Actual:** Returned Cell: not run; by reading, `c` points into `make`'s freed frame, so
the value is whatever overwrote it. Loop case (run 2026-10-22 on `main` at c3002bf):
segfaults, exit 139, before printing anything.

**Found by:** /qa-review on fix/bug-5-entry-block-allocas, 2026-10-22 — code-reviewer-a;
verified by reading `src/codegen/emit.zig:12888` (`return cell_alloca;`).

---

## [ ] Bug 131: A failed `klar build -c -o` rename leaves the object file in the current directory

**Status:** Open

**System:** CLI build errors — `buildNative` in `src/main.zig`, the `compile_only` rename

**Deferred:** after the current milestone — the build now exits 1 on this failure (Bug 49),
so a script sees it; the stray `.o` is clutter, not a wrong result.

**Description:** With `-c -o <path>`, `buildNative` writes `<base>.o` in the current
directory and renames it to `<path>`. When the rename fails, it prints `Failed to rename
object file` and returns without deleting `<base>.o`.

**Steps to reproduce:**
1. Mount a RAM disk at `/Volumes/KlarXdev` and check out a tree before Bug 76's fix.
2. `klar build test/native/freestanding/bare_metal_target.kl --target aarch64-none-elf
   --freestanding -c -o /Volumes/KlarXdev/b.o`.

**Expected:** No `bare_metal_target.o` left in the current directory.

**Actual:** `bare_metal_target.o` left in the current directory (Bug 77's report,
2026-09-28).

**Found by:** Builder on fix/bug-49-exit-status, 2026-10-23, split out of Bug 77 when its
exit-status half was fixed.

---

## [ ] Bug 133: `klar run` exits 0 when it cannot create its temp path

**Status:** Open

**System:** driver exit status — `checkFile`, `buildNative` and `main` in `src/main.zig`

**Deferred:** after the current milestone — it fires only when the temp path overflows
`temp_path_buf` or no temp directory is set, which no ordinary run reaches.

**Description:** In `runNativeFileWithOptions` (`src/main.zig:3778-3785`), the
"Failed to create temp path" branches write to stderr and do a bare `return;`, so `main`
sees success and the process exits 0. It is the same pattern as Bug 49, in a function
Bug 49's fix edited; that fix converted the `buildNative` call but not these two paths.

**Steps to reproduce:**
1. Run `klar run <file>` with a temp directory path long enough to overflow
   `temp_path_buf` (or, on Windows, with no temp directory set).

**Expected:** The error, then exit 1.

**Actual:** The error, then exit 0.

**Found by:** /qa-review on fix/bug-49-exit-status, 2026-10-23 — code-reviewer; reviewer's
evidence, not re-read.

---

## [ ] Bug 134: An unknown command and other commands' argument errors exit 0

**Status:** Open

**System:** driver exit status — `checkFile`, `buildNative` and `main` in `src/main.zig`

**Deferred:** after the current milestone — Bug 49 covered `check`, `build` and `run`;
`docs/decisions/2026-10-23-ownership-errors-exit-1.md` leaves the other commands open.

**Description:** `runCli` prints an error and returns normally for an unknown command and
for argument errors in commands other than `check` and `build` (`run`, `disasm`, `add`,
…), so the process exits 0. `docs/getting-started/cli-reference.md` § Exit Codes promises
a non-zero exit on failure.

**Steps to reproduce:**
1. `klar frobnicate; echo $?`

**Expected:** `Unknown command`, then exit 1.

**Actual:** `Unknown command`, then exit 0.

**Found by:** /qa-review on fix/bug-49-exit-status, 2026-10-23 — code-reviewer probe;
reviewer's evidence, not re-read.

---

## [ ] Bug 136: An argument to a by-value parameter never moves, so the moved-from name stays usable

**Status:** Open

**System:** ownership move tracking — `src/ownership/checker.zig`

**Deferred:** after the move/clone design's § 7 step 2½ (`impl X: Copy`) and a selfhost
migration to `ref` parameters — moving arguments alone made 10 selfhost files fail
`klar check` with 253 `use_after_move` errors, each correct under the approved rules
(Philip, 2026-10-24; `docs/decisions/2026-10-24-bug136-argument-half-deferred.md`). The
receiver half waits for step 2¾. Reference implementation of the argument half: the
`analyzeCall`/`analyzeMethodCall` moves in `fix/ownership-move-tracking`'s prototype,
described in that decision record.

**Description:** `analyzeCall` and `analyzeMethodCall` analyze every argument and mark
none moved, so passing a non-Copy local to a by-value parameter leaves it owned. Klar's
ownership docs (`docs/memory/ownership.md` § Move in Function Calls) say the call moves
it. Bugs 115 and 135 are the same gap for `let`/`var` initializers and plain assignment.
The same holds for a by-value `self` receiver: `a.finish()` with `fn finish(self)` leaves
`a` usable, and Philip decided on 2026-10-24 (design § 8 Q3) that it moves `a`. That half
lands only after the design's § 7 step 2¾ converts read-only methods and the builtin
traits to `self: ref`, since `Clone::clone` takes `self` by value today and marking it
would make every `s.clone()` a move.

**Steps to reproduce:**
1. `fn consume(s: String) -> i32 { return s.len() }` and `fn main() -> i32 { let a:
   String = String.from("abc")`, `let n: i32 = consume(a)`, `println(a.as_str())`,
   `return n }`.
2. `klar check` it.

**Expected:** `use_after_move` at the `a.as_str()` line.

**Actual:** `All checks passed` (2026-10-24, macOS arm64, `main` at `21a75b1`).

**Found by:** writing the explicit move/clone design, 2026-10-24.

---

## [ ] Bug 138: A parameter is always treated as Copy, so moving one and then using it passes `klar check`

**Status:** Open

**System:** ownership move tracking — `src/ownership/checker.zig`

**Deferred:** with Bug 136's argument half — tracking parameters by their type moves
every non-Copy parameter the selfhost passes on by value, the same spread that deferred
136 (`docs/decisions/2026-10-24-bug136-argument-half-deferred.md`).

**Description:** `analyzeFunction`, `analyzeFunctionValue` and `analyzeClosure` define
every parameter with `is_copy = true`, whatever its declared type, so `moveValue` never
marks one moved. A `String` parameter handed to a `let` initializer, a `=` or a `return`
stays usable afterwards. Klar's ownership docs (`docs/memory/ownership.md`) make no
exception for parameters.

**Steps to reproduce:**
1. `fn f(s: String) -> i32 { let t: String = s`, `println(t.as_str())`,
   `println(s.as_str())`, `return 0 }` and `fn main() -> i32 { return
   f(String.from("abc")) }`.
2. `klar check` it.

**Expected:** `use_after_move` at the `s.as_str()` line.

**Actual:** `All checks passed` (2026-10-24, macOS arm64, `main` at `9fb2889`).

**Found by:** the ownership move tracking branch (Bugs 132, 135, 137), 2026-10-24.

---

## [ ] Bug 139: A move before `break` or `continue` leaks into the rest of the loop body, a false `use_after_move`

**Status:** Open

**System:** ownership move tracking — `src/ownership/checker.zig`

**Deferred:** after the explicit move/clone rollout's step 1 — it rejects correct code only
when a branch that moves ends in `break` or `continue`, and no selfhost file or test hits it.

**Description:** `analyzeStmt` treats `.break_stmt` and `.continue_stmt` as no-ops, so they
do not end a branch's path the way `return` does since Bug 132's fix. A move inside an
`if` branch that ends in `continue` (or `break`) is merged into the state after the `if`,
and a later read of the moved-from name in the same loop body is reported as
`use_after_move` although that read never follows the move. The fix direction: set
`returned` (or a sibling flag scoped to the loop) on `break`/`continue`.

**Steps to reproduce:**
1. `fn main() -> i32 { let a: String = String.from("x")`, `var i: i32 = 0`,
   `while i < 3 { if i == 1 { let b: String = a`, `println(b.as_str())`, `continue }`,
   `println(a.as_str())`, `i = i + 1 }`, `return 0 }`.
2. `klar check` it.

**Expected:** `All checks passed` (the read of `a` on the fall-through path never follows the
move; a second iteration reaching the move again is a separate loop-carried question).

**Actual:** `10:17 use_after_move 'a'` (2026-10-24, macOS arm64, branch at `14125e4`). It
leaked before this branch too.

**Found by:** /qa-review on fix/ownership-move-tracking, 2026-10-24 — code-reviewer probe
`scratch/gr/d.kl`; reviewer's evidence, not re-read.

---

## [ ] Bug 140: Windows `process_spawn` quotes an argument only when it holds a space, so an argument with `"` or a trailing `\` loses its boundaries

**Status:** Open
**Deferred:** after v0.6.0 — Windows only, no shell reads the command line so nothing
executes, and only arguments holding `"` or ending in `\` are affected

**System:** native process_spawn Windows — `emitProcessSpawnWindows` in `src/codegen/emit.zig`

**Description:** `emitProcessSpawnWindows` builds the `CreateProcessA` command line as
`cmd` plus ` "arg"` when the argument contains a space and ` arg` otherwise, with no
escaping. The child's MSVCRT argv parser then splits `a"b c` or `dir\ x\` differently from
the list the program passed. `process_run` had the same shape (Bug 44) and now quotes
through `klar_procrun_quote_arg`; this arm needs the MSVCRT half of those rules without
the cmd.exe carets. The arm is chosen by `comptime builtin.os.tag == .windows`, the host
the compiler runs on, not the target, so a macOS or Linux build cannot compile or
cross-check it.

**Steps to reproduce:**
1. On Windows, `process_spawn("python -c \"import sys; print(sys.argv[1:])\"", ["a\"b c"])`,
   then read its stdout.

**Expected:** `['a"b c']`.

**Actual:** The argument splits at the embedded quote (by reading; not run).

**Found by:** Builder on fix/bug-44-process-run-argv, 2026-10-26 — rule 4's copy search for
Bug 44; by reading, not run.

---

## [ ] Bug 141: `klar run` writes its intermediate `.o` file to a predictable path in the current directory

**Status:** Open
**Deferred:** after v0.6.0 — needs a second local user racing the build in a shared
directory such as `/tmp`, which no program the trial would write can trigger (Phase 1's
cut-set test), so it stays out of the cut set

**System:** klar run temp binary — `runNativeFileWithOptions` / `buildNative` in `src/main.zig`

**Description:** Bug 56 builds the binary inside a private 0700 `klar-run-*` directory,
but `buildNative` still writes the object file as `<source-stem>.o` relative to the
current directory (`src/main.zig:3214`, `src/main.zig:3552`). Run from a shared
directory such as `/tmp`, another local user can pre-create or swap `/tmp/<stem>.o`
between compile and link, the same race Bug 56 closed for the binary. `klar build` goes
through the same `buildNative` code, but its outputs sit next to the user's own file by
design, so only the `klar run` path is the security issue.

**Steps to reproduce:**
1. `cd /tmp && klar run ~/x/hello.kl` while watching `/tmp`.
2. A `hello.o` appears in `/tmp` during the build.

**Expected:** the object file lives inside the run's private temp directory (as
`<dir>/klar-run.o` or similar) and is removed with it.

**Actual:** `<stem>.o` is written to the current directory.

**Found by:** /qa-review on fix/bug-56-run-temp-dir, 2026-10-27 — security-checker
(WATCH); scoped out in `docs/decisions/2026-10-27-klar-run-temp-dir.md`; Philip chose
to file it, 2026-10-27.

---

## [ ] Bug 143: `klar check --partial` still reports "module not found" and follow-on type errors for an imported module that failed to parse

**Status:** Open

**System:** module discovery — `discoverModules` and `checkFile`'s `--partial` path in
`src/main.zig`

**Deferred:** after v0.6.0 — `--partial` is the tooling mode (editor diagnostics), the
real parse error is printed first and the exit status is right; which follow-on errors to
suppress is a design question `docs/decisions/2026-10-27-import-parse-error-stops-discovery.md`
leaves open.

**Description:** Bug 51 made an imported module's parse error stop discovery, so the
misleading "module '<name>' not found" line no longer prints. Under `check --partial`
the module is skipped and checking carries on (`src/main.zig:4485-4488`), but the
skipped module has no AST, so the type-check pass still reports `module '<name>' not
found` for each importer, plus undefined-symbol and type-mismatch errors at every use of
its symbols (`src/main.zig:4487-4560`). Unchanged from `main`.

**Steps to reproduce:**
1. `bad.kl` with a syntax error defining `helper`; `a.kl` imports `bad`; `m.kl` imports
   `bad` and `a` and calls `helper()`.
2. `klar check m.kl --partial`

**Expected:** `bad.kl`'s parse error, and no errors that only restate it.

**Actual:** the parse error, then "Type check failed with 5 error(s)": `module 'bad' not
found` twice, `undefined variable 'helper'`, `cannot call non-function type`, `return
type mismatch`.

**Found by:** /qa-review on fix/bug-51-import-parse-error, 2026-10-27 — code-reviewer;
reviewer's evidence (probe), not re-read.

**Fix:** `checkAssignTarget` (`src/checker/type_utils.zig`) refuses every element, field
and deref write whose place `isMutable` does not find mutable, naming the root binding
("cannot assign to an element or field of immutable binding '<name>'"). `isMutable` looks
through parentheses and counts a name bound to an `inout` reference as mutable; bare
names keep Bug 63's rule. The REPL's assignments go through the same check, so it refuses
these writes again. `checkMethodCallImpl` (`src/checker/checker.zig`) finds a method
called through a reference receiver when that method takes `self` by reference, so an
`inout self` method can call another. `stdlib/deque.kl`, `btree_map.kl` and
`priority_queue.kl` take `inout self` on their mutating methods,
`benchmarks/runtime/quicksort.kl` moves its list in and returns it, and
`test/native/runtime_traps.kl` writes through a `var` slice.

**Test:** `test/check/immutable_let_element_assign.kl`, `immutable_let_field_assign.kl`,
`immutable_param_list_element_assign.kl`, `immutable_self_field_assign.kl`,
`immutable_ref_param_field_assign.kl`; `test/check/mutable_place_assign_pass.kl` keeps
`var`, `inout` parameters and `inout self` writable; the REPL unit test "REPL refuses
element and field writes through a let binding (Bug 130)" in `src/repl.zig`.

---

## [ ] Bug KL-4W8X: An `inout List#[T]` parameter cannot be indexed or have List methods called on it

**Status:** Open

**Deferred:** after v0.6.0 — a build or check error, never a wrong result; a function that
changes a caller's List can take it by value and return it (`benchmarks/runtime/quicksort.kl`).

**System:** reference receivers — `checkIndex` and `checkBuiltinMethod` in `src/checker/`, index lowering in `src/codegen/emit.zig`

**Description:** Since Bug 130, a function that writes a caller's List elements must take
it `inout`. Through such a parameter, `(*list)[i]` passes `klar check` but native codegen
stops with `Codegen error: UnsupportedFeature`, for reads and writes alike; `list[i]`
fails check with "cannot index this type", and `list.get(i)` / `list.set(i, v)` fail check
with "method 'get' not found" (field access auto-dereferences a reference; indexing and
builtin methods do not). `test/check/mutable_place_assign_pass.kl` passes check with a
`(*list)[0] = 9` that cannot build.

**Steps to reproduce:**
1. `fn first(list: inout List#[i32]) -> i32 { let a: i32 = (*list)[0]  return a }`, called as `first(ref l)` on a `var l: List#[i32]` holding one element.
2. `klar build prog.kl`

**Expected:** builds; the program returns the element.

**Actual:** (2026-10-23, fix/bug-130-deep-let) `Codegen error: UnsupportedFeature`.

**Found by:** Builder on fix/bug-130-deep-let, 2026-10-23, migrating quicksort to `inout`.

---

## [ ] Bug KL-GG8X: The VM fails every call to an `inout self` method

**Status:** Open

**Deferred:** after v0.6.0 — the VM stops with a runtime error rather than computing a
wrong value, and native runs these programs.

**System:** VM method calls — `inout self` receiver passing in `src/compiler.zig` / `src/vm.zig`

**Description:** A method declared `fn bump(self: inout C)` called on a `var c: C` as
`c.bump()` runs natively and in the interpreter, but the bytecode VM stops with
`Runtime error in main: TypeError`. Since Bug 130 every stdlib collection's mutating
method takes `inout self`, so the VM cannot run them.

**Steps to reproduce:**
1. `struct C { n: i32 }`, `impl C { fn bump(self: inout C) -> void { self.n = self.n + 1 } }`, `main`: `var c: C = C { n: 0 }  c.bump()  c.bump()  return c.n`
2. `klar run prog.kl --vm`

**Expected:** exit 2, as `klar build` and `--interpret` give.

**Actual:** (2026-10-23, fix/bug-130-deep-let) `Runtime error in main: TypeError`, exit 1.

**Update 2026-12-24 (`015a6b5`):** wider than `inout self`: a by-value `fn code(self: S) ->
i32` called on a struct fails the same way. `invokeMethod` (`src/vm.zig:1415`) has cases
only for strings, arrays, optionals and integers.

**Found by:** Builder on fix/bug-130-deep-let, 2026-10-23.

---

## [ ] Bug KL-ZQ2K: A statement starting with `(` continues the previous line as a call

**Status:** Open

**Deferred:** after v0.6.0 — the result is a check error at the wrong place, not a wrong
program; a trailing `;` on the previous line works around it.

**System:** statement boundaries — postfix call parsing in `src/parser.zig`

**Description:** The parser applies a postfix `(` across a newline, so a line that ends
in an expression followed by a line that starts with `(`, such as `(*list)[i] = v`
(the only way to write through an `inout` List, Bug KL-4W8X), parses as one call:
`(*list).get(j)(*list)[i] = v`. The errors land on the earlier line ("cannot call
non-function type") and the next statement disappears.

**Steps to reproduce:**
1. `fn f(list: inout List#[i32]) -> void { ⏎ let a: ?i32 = (*list).get(0) ⏎ (*list)[0] = 1 ⏎ }`
2. `klar check prog.kl`

**Expected:** two statements; any errors are about what each statement does.

**Actual:** (2026-10-23, fix/bug-130-deep-let) "cannot call non-function type" on line 2,
and `(*list)[0] = 1` is never checked as its own statement.

**Found by:** Builder on fix/bug-130-deep-let, 2026-10-23.

---

## [ ] Bug KL-263H: Calling an `inout self` method on a `let` binding or by-value parameter passes `klar check`

**Status:** Open

**Deferred:** after v0.6.0 — a missing check error, not a wrong program at runtime; not
one of the three Next Up kinds (a review find, not in the phase's deliverables).

**System:** assignment target checking — method-call receiver in `checkMethodCallImpl` (`src/checker/checker.zig`)

**Description:** Bug 130 refuses element and field writes rooted in a `let`, a by-value
parameter or a by-value `self`, but a call to a method that takes `self: inout T` is not
checked against the receiver's mutability. `s.bump()` on `let s: S` and on `fn g(s: S)`
both pass, so a `let` value can still be changed through any mutating method, the stdlib
collections' `inout self` methods included. The deep-`let` decision
(docs/decisions/2026-10-23-let-depth.md) and docs/memory/references.md ("You can only take
an `inout` reference to a `var`") both say this is an error.

**Steps to reproduce:**
1. `struct S { x: i32 }` with `impl S { fn bump(self: inout S) -> void { self.x = 1 } }`
2. `fn main() -> i32 { let s: S = S { x: 0 } ⏎ s.bump() ⏎ return 0 }`
3. `klar check prog.kl`

**Expected:** a `mutability_error` at `s.bump()`, as for `s.x = 1`.

**Actual:** (2026-10-23, fix/bug-130-deep-let) no error; the same for `fn g(s: S) { s.bump() }`.

**Found by:** /qa-review on fix/bug-130-deep-let, 2026-10-23 — code-reviewer-a, probe
scratchpad `b.kl`; reviewer's evidence, not re-read.

---

## [ ] Bug KL-56AA: Native `for` over an inclusive range ending at the largest `i32` never ends

**Status:** Open

**System:** native range loops — `emitForLoopRangeLiteral` (`src/codegen/emit.zig:3113`)

**Description:** The loop tests `i <= end` and then adds 1 with wrapping. When `end` is
2147483647 the counter wraps to -2147483648, the test stays true, and the loop never
stops. (Cause from reading the function.)

**Steps to reproduce:**
1. `fn main() -> i32 { ⏎ for i: i32 in 2147483646..=2147483647 { println("{i}") } ⏎ return 0 }`
   (add a counter and a `break` to stop it).
2. `klar build` it and run the result.

**Expected:** `2147483646`, `2147483647`, then the loop ends (docs/language/control-flow.md:143).

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) native goes on with `-2147483648`,
`-2147483647`, …; the interpreter is right.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-5DAK: Native `for` treats every range as `i32`: other widths fail to build, and a large `u32` range is skipped

**Status:** Open

**System:** native range loops — `emitForLoopRangeLiteral` (`src/codegen/emit.zig:3113`)

**Description:** docs/types/collections.md says ranges work with any numeric type. The
checker accepts them, but the native loop counter is emitted as a signed `i32`. A range of
another width does not build. A `u32` range builds, and its bounds are compared as signed.

**Steps to reproduce:**
1. `fn main() -> i32 { ⏎ let lo: i64 = 1 ⏎ let hi: i64 = 3 ⏎ for i: i64 in lo..hi { println("{i}") } ⏎ return 0 }`
2. `klar check`, then `klar build`.
3. In `main`: `let lo: u32 = 2147483646.as#[u32] ⏎ let hi: u32 = lo + 4.as#[u32] ⏎ for i: u32 in lo..hi { println("{i}") } ⏎ println("end")`,
   then `klar build` it and run the result.

**Expected:** `1`, `2`; the `u32` program prints four numbers, then `end`.

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) check passes; the first build stops with
`Both operands to ICmp instruction are not of the same type! icmp slt i32 %for.cur, i64 %hi2`,
and `u8` and `i16` ranges fail the same way. The `u32` program builds, prints only `end`
and exits 0; a small `u32` range is right. The interpreter is right.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-AUEV: A generic enum's payload keeps type `T` inside a match arm, and printing it crashes natively

**Status:** Open

**System:** enum patterns — `checkVariantPattern` (`src/checker/patterns.zig`)

**Description:** Matching a `MyOption#[i32]` binds the payload as `T` instead of `i32`. The
checker then refuses to use it as an `i32`; where it lets the program through, native code
handles the value as the wrong type and segfaults.

**Steps to reproduce:**
1. `enum MyOption#[T] { ⏎ MySome(T), ⏎ MyNone, ⏎ }`, and in `main`
   `let o: MyOption#[i32] = MyOption#[i32]::MySome(42) ⏎ match o { ⏎ MyOption.MySome(value) => { println("{value}") } ⏎ MyOption.MyNone => { println("none") } ⏎ }`
2. `klar build` it and run the result.
3. Replace the first arm's body with `let n: i32 = value` and `klar check`.

**Expected:** `42`; the second form passes check (docs/language/enums.md:113-119).

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) step 2 segfaults, exit 139 (the
interpreter prints `42`); step 3 is refused: "expected i32, got T".

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [x] Bug KL-AX5R: Native skips a method called directly on an enum literal or a call result, giving 0 or a crash

**Status:** Fixed

**Fix:** The checker records each method call's receiver and result types on the call
(`src/ast.zig` `MethodCall`), and codegen finds every user method through one function,
`findUserMethod` (`src/codegen/emit.zig`). An `inout self` method gets the address of the
field or element itself (`emitPlace`). A call whose method is not found stops the build with
`InvalidAST` instead of giving 0.

**Test:** `test/native/method_receivers.kl`, `test/native/method_receiver_places.kl`; added
with the fix, `test/native/method_receiver_builtins.kl` and
`test/native/method_not_found_build_error.kl`.

**System:** native method calls — `emitMethodCall` (`src/codegen/emit.zig:11029`)

**Description:** When the receiver is not a variable, the method body never runs and the
call's value is 0, with no error. When the method returns a `string` or `String`, using
that value segfaults. It happens for an enum literal, and for the result of a call
returning an enum or a struct. A struct literal receiver works.

**Steps to reproduce:**
1. `enum C { R, G }`, `impl C { fn code(self: C) -> i32 { return 42 } }`,
   `fn mk() -> C { return C::R }`, `main`: `println("{mk().code()}") ⏎ let c: C = mk() ⏎ println("{c.code()}")`
2. `klar run` it. `C::R.code()`, and `mk()` returning a struct, behave as `mk().code()` does.
3. `enum C { R, G }`, `impl C { fn name(self: C) -> string { return "red" } }`, `main`:
   `let s: string = C::R.name() ⏎ println("{s}")`; `klar build` it and run the result.

**Expected:** `42`, `42`; `red` (docs/language/enums.md:152 shows the method; no page limits the receiver).

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) `0`, `42`, exit 0. A chain
`c.flip().flip()` returns the first variant for the same reason. Step 3 segfaults, exit 139.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101); the crash by
the review of PR 102, 2026-12-24.

---

## [x] Bug KL-CAZP: Native gives a wrong value or a build failure for an enum passed to a trait-bounded generic function

**Status:** Fixed

**Fix:** The same cause as Bug KL-AX5R, and the same function: `findUserMethod` replaces a
type parameter by its concrete type in the body being emitted (`concreteType`), inside a
generic function and inside a generic impl.

**Test:** `test/native/trait_method_enum_bounds.kl`, `test/native/trait_method_generic_impl.kl`.

**System:** native method calls — `emitMethodCall` (`src/codegen/emit.zig:11029`)

**Description:** `fn get#[T: Describable](x: T) -> i32 { return x.code() }` called with an
enum does not call the enum's method. The same shape with a struct works. May share its
cause with Bug KL-AX5R; not confirmed.

**Steps to reproduce:**
1. `enum Color { Red, Green }`, `trait Describable { fn code(self: Self) -> i32 }`,
   `impl Color: Describable { … }` returning 2 for `Green`, the `get` above, and in `main`
   `let g: Color = Color::Green ⏎ let n: i32 = get(g) ⏎ println("{n}")`
2. `klar run` it. Then repeat with a trait method that returns `string`.

**Expected:** `2`; the string version prints its text (docs/language/enums.md:176).

**Actual:** (2026-12-24, `015a6b5`) `0`, exit 0; the string version fails LLVM
verification: "Call parameter type does not match function signature!".

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-SMC6: A method on a generic enum passes `klar check` and fails native build

**Status:** Open

**System:** generic enum methods — `declareImplMethods` (`src/codegen/emit.zig:1919`),
`checkMethodCallImpl`'s enum branch (`src/checker/checker.zig:4527`)

**Description:** The checker resolves the call but records no concrete copy of the method for
the enum's type arguments, as it does for a generic struct, so codegen has no function to call.

**Steps to reproduce:**
1. `enum MyOption#[T] { MySome(T), MyNone }`, `impl#[T] MyOption#[T] { fn is_some(self: MyOption#[T]) -> bool { … } }`,
   `main`: `let m: MyOption#[i32] = MyOption#[i32]::MySome(1) ⏎ if m.is_some() { println("yes") }`
2. `klar check` passes; `klar run` it.

**Expected:** `yes` (docs/language/generics.md § Methods on Generic Enums; its `impl
MyOption#[T]` without `impl#[T]` is refused by check, "undefined type 'T'").

**Actual:** (2026-12-29, `816f459`) "Codegen error: InvalidAST", with no line number.

**Verified by:** the steps above against Expected.

**Found by:** the plan review of KL-PCCF, 2026-12-29; reproduced the same day.

---

## [ ] Bug KL-D9NH: A map loop with one tuple variable passes `klar check` and fails native build

**Status:** Open

**System:** native map loops — `emitForLoopMap` (`src/codegen/emit.zig:3984`)

**Description:** The emitter handles only a two-name tuple pattern; one variable holding
the whole tuple is `UnsupportedFeature`.

**Steps to reproduce:**
1. In `main`: `var map: Map#[i32, i32] = Map.new#[i32, i32]() ⏎ map.insert(1, 10) ⏎ var n: i32 = 0 ⏎ for entry: (i32, i32) in map { n = n + 1 } ⏎ println("{n}")`
2. `klar check`, then `klar build`.

**Expected:** `1` ("Maps iterate as key-value tuples", docs/language/control-flow.md:173).

**Actual:** (2026-12-24, `015a6b5`) check passes; build prints
`Codegen error: UnsupportedFeature`.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-FXZ6: A struct cannot name a type declared below it

**Status:** Open

**Deferred:** after v0.6.0 — a valid program is refused with a clear error.

**System:** declaration order — `checkStruct` (`src/checker/declarations.zig:212`)

**Description:** A struct's field types are resolved when the struct itself is reached, so
a struct or enum declared later in the file is unknown. Functions do not depend on order.
Bug 24 is the same complaint about `impl` blocks.

**Steps to reproduce:**
1. `struct A { b: B }`, then below it `enum B { X }` (or `struct B { x: i32 }`), and a `main`.
2. `klar check` it.

**Expected:** passes; docs/language/error-handling.md:216-223 declares `User` above the
`Address` it uses.

**Actual:** (2026-12-24, `015a6b5`) `undefined type 'B'`.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-FZTG: `None` is refused as the value of some optional struct fields

**Status:** Open

**System:** struct literals — `checkStructLiteral` (`src/checker/expressions.zig`)

**Description:** The field's value is checked without being told the field's type, so a
bare `None` does not become the field's `?T`. (Cause from reading.) A `?i32` field in a
plain `let` is accepted.

**Steps to reproduce:**
1. `struct U { email: ?string }`, `main`: `let u: U = U { email: None }`
2. `struct U { email: ?i32 }`, `main`: `let u: ?U = Some(U { email: None })`
3. `klar check` each.

**Expected:** both pass (docs/language/error-handling.md:13).

**Actual:** (2026-12-24, `015a6b5`) "field type mismatch" at `None`, both.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-JT4F: A pattern cannot take apart a payload of two or more values

**Status:** Open

**System:** enum patterns — variant pattern parsing (`src/parser.zig:2118`, `:2162`)

**Description:** The parser reads one pattern after `Variant(` and then requires `)`, so
`Position(x, y)`, the documented form, does not parse. Bug KL-XPHR (one name for the whole
payload) must not be refused before this works, or such a payload could not be read.

**Steps to reproduce:**
1. `enum Message { ⏎ Position(i32, i32), ⏎ Empty, ⏎ }`, and in `main`
   `match m { ⏎ Message.Position(x, y) => { println("({x}, {y})") } ⏎ Message.Empty => { println("empty") } ⏎ }`
2. `klar check` it.

**Expected:** passes and prints both values (docs/language/enums.md:83, :211, :214).

**Actual:** (2026-12-24, `015a6b5`) `expected ')' after variant payload`.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-JWBH: A generic function cannot take a generic enum or struct

**Status:** Open

**Deferred:** after v0.6.0 — a valid program is refused with an error.

**System:** generic inference — `unifyTypes` (`src/checker/checker.zig:3104`)

**Description:** `fn is_none#[T](opt: MyOption#[T])` called with a `MyOption#[i32]` is
refused, and so is `fn f#[T](b: Box#[T])` with a `Box#[i32]`.

**Steps to reproduce:**
1. `struct Box#[T] { v: T }`, `fn f#[T](b: Box#[T]) -> i32 { return 1 }`, `main`:
   `let b: Box#[i32] = Box#[i32] { v: 1 } ⏎ println("{f(b)}")`
2. `klar check` it.

**Expected:** passes (docs/language/enums.md:116 is the enum form).

**Actual:** (2026-12-24, `015a6b5`) "argument type mismatch", for both forms.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-KFGV: `Rc` has no `.get()`, though the docs say it does

**Status:** Open

**System:** smart pointer methods — `src/checker/method_calls.zig`

**Description:** docs/types/smart-pointers.md:17 and docs/language/enums.md:212 read an
`Rc`'s value with `.get()`. The checker does not know the method for any `Rc#[T]`. A field
access (`r.x`) and `*r` are refused too (2026-12-29, macOS), so a value put in an `Rc`
cannot be read back.

**Steps to reproduce:**
1. In `main`: `let rc: Rc#[i32] = Rc.new(42) ⏎ let v: i32 = rc.get() ⏎ println("{v}")`
2. `klar check` it.

**Expected:** passes and prints `42`.

**Actual:** (2026-12-24, `015a6b5`) `method 'get' not found`.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-KG8W: The interpreter and REPL never match `Some`, `None`, `Ok` or `Err`

**Status:** Open

**Deferred:** after v0.6.0 — a clear runtime error rather than a wrong result, and only
off the native backend.

**System:** interpreter pattern matching — `matchVariantPattern` (`src/interpreter.zig`)

**Description:** The function returns false unless the value is a user enum, so every
`match` on an optional or a `Result` falls through every arm. All three backends must do
what the docs say (docs/decisions/2026-12-22-docs-bind-every-backend.md).

**Steps to reproduce:**
1. In `main`: `let a: ?i32 = Some(1) ⏎ match a { ⏎ Some(v) => { println("some {v}") } ⏎ None => { println("none") } ⏎ }`
2. `klar run --interpret` it. Repeat with `Ok`/`Err` on a `Result#[i32, string]`.

**Expected:** `some 1` (docs/language/control-flow.md:107, error-handling.md:61, enums.md:128).

**Actual:** (2026-12-24, `015a6b5`) `Runtime error in main: PatternMatchFailed`, exit 1;
the REPL gives the same error (2026-12-22). Native is right; the VM is Bug 60.

**Found by:** docs conformance pilot (KL-FU6U), all three pages, 2026-12-22 (PRs 99, 100, 101).

---

## [ ] Bug KL-KG9M: The VM refuses every program that makes an enum value

**Status:** Open

**Deferred:** after v0.6.0 — a clear refusal rather than a wrong result, and only off the
native backend.

**System:** VM enums — enum literals in `src/compiler.zig:734`

**Description:** The bytecode compiler stops at any enum literal with "enum literals not
yet supported in bytecode VM". docs/getting-started/installation.md:90 says all features
but `klar build` work in VM-only mode, and the docs bind all three backends
(docs/decisions/2026-12-22-docs-bind-every-backend.md). Once this is lifted, Bug 60
(the first arm always wins) becomes reachable for user enums, so the two belong together.

**Steps to reproduce:**
1. `enum Color { Red, Green }`, `main`: `let c: Color = Color::Green ⏎ match c { ⏎ Color.Red => { println("red") } ⏎ Color.Green => { println("green") } ⏎ }`
2. `klar run --vm` it.

**Expected:** `green`.

**Actual:** (2026-12-24, `015a6b5`) `Compilation error: CompilationFailed`, exit 1.

**Found by:** docs conformance pilot (KL-FU6U), all three pages, 2026-12-22 (PRs 99, 100, 101).

---

## [ ] Bug KL-N2YF: The VM fails every `for` loop over a range or an array

**Status:** Open

**Deferred:** after v0.6.0 — the VM stops with a runtime error rather than computing a
wrong value, and native runs these programs.

**System:** VM loops — `compileForLoop` (`src/compiler.zig:552`), `.op_get_iter` /
`.op_iter_next` (`src/vm.zig:1016`, `:1034`)

**Description:** `op_iter_next` expects the iterator on top of the stack, but the loop
variable or the array is there instead. (Cause from reading.) `break`, `continue` and
nested loops fail with it.

**Steps to reproduce:**
1. In `main`: `for i: i32 in 0..5 { println("{i}") }`
2. In `main`: `let a: [i32; 3] = [10, 20, 30] ⏎ for n: i32 in a { println("{n}") }`
3. `klar run --vm` each.

**Expected:** `0` to `4`; `10`, `20`, `30` (docs/language/control-flow.md:138, :149).

**Actual:** (2026-12-24, `015a6b5`) the range prints `0`, then `Runtime error in main:
TypeError`; the array prints nothing and fails the same way.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-NRPG: `List`, `Map` and `Set` are undefined names on the VM, the interpreter and the REPL

**Status:** Open

**Deferred:** after v0.6.0 — a clear runtime error rather than a wrong result, and only
off the native backend.

**System:** collection statics off-native — `VM` global lookup (`src/vm.zig`) and the
interpreter's identifier resolution (`src/interpreter.zig`)

**Description:** `List.new`, `Map.new` and `Set.new` type-check and run natively, but the
other backends do not know the names. Bug 123 is the same symptom for `String.from`.

**Steps to reproduce:**
1. In `main`: `var list: List#[i32] = List.new#[i32]() ⏎ list.push(1) ⏎ for x: i32 in list { println("{x}") }`
2. `klar run --vm`, then `--interpret`. Repeat with `Map` and `Set`.

**Expected:** `1` (docs/language/control-flow.md:158, :173, :185).

**Actual:** (2026-12-24, `015a6b5`) `Runtime error in main: UndefinedVariable` on the VM;
`Undefined variable: 'List'` in the interpreter; the REPL gives `UndefinedVariable`
(2026-12-22).

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-PBUV: A statement on the line after `break` still runs on the VM, the interpreter and the REPL

**Status:** Open

**Deferred:** after v0.6.0 — wrong only off the native backend, and only for code that can
never run.

**System:** statement boundaries — `parseBreakStmt` (`src/parser.zig:1923`)

**Description:** The parser takes the next line as the value of the `break`, so it runs
before the loop stops. Bugs 110 and KL-ZQ2K are other cases of a line joined to the one
before it.

**Steps to reproduce:**
1. In `main`: `var n: i32 = 0 ⏎ while n < 3 { ⏎ n = n + 1 ⏎ break ⏎ n = 100 ⏎ } ⏎ println("{n}")`
2. `klar run` it, then `--vm`, then `--interpret`.

**Expected:** `1` (docs/language/control-flow.md:205).

**Actual:** (2026-12-24, `015a6b5`) native `1`; `--vm` and `--interpret` `100`; the REPL
`100` (2026-12-22).

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-PKNP: The interpreter and REPL fail enum methods, and trait methods on any type

**Status:** Open

**Deferred:** after v0.6.0 — a clear runtime error rather than a wrong result, and only
off the native backend.

**System:** interpreter method calls — `evalMethodCall` (`src/interpreter.zig:1154`),
`execImpl` (`src/interpreter.zig:2234`)

**Description:** The method lookup runs only for struct values, so an enum's own methods
are not found. `execImpl` also skips every `impl Type: Trait` block (its comment says
TODO), so a trait method fails on a struct too.

**Steps to reproduce:**
1. `struct S { n: i32 }`, `trait D { fn code(self: Self) -> i32 }`,
   `impl S: D { fn code(self: S) -> i32 { return self.n } }`, `main`: `let s: S = S { n: 7 } ⏎ println("{s.code()}")`
2. `enum C { R, G }`, `impl C { fn code(self: C) -> i32 { return 42 } }`, `main`: `let c: C = C::R ⏎ println("{c.code()}")`
3. `klar run --interpret` each.

**Expected:** `7`; `42` (docs/language/enums.md:152, :176).

**Actual:** (2026-12-24, `015a6b5`) `Runtime error in main: InvalidOperation`, both.
Native is right.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-PZJE: A bare `None` is not an empty optional on the VM and the interpreter

**Status:** Open

**Deferred:** after v0.6.0 — wrong only off the native backend.

**System:** optional values off-native — the `None` builtin (`src/interpreter.zig:373`,
`src/vm_builtins.zig:60`)

**Description:** `None` is registered as a builtin function, so writing it without `()`
stores the function itself. `??` then sees a value and does not use the default.

**Steps to reproduce:**
1. In `main`: `let opt: ?i32 = None ⏎ let value: i32 = opt ?? 7 ⏎ println("{value}")`
2. `klar run --vm`, then `--interpret`.

**Expected:** `7` (docs/language/error-handling.md:50).

**Actual:** (2026-12-24, `015a6b5`) `<object>` on the VM and `<builtin None>` in the
interpreter, exit 0. `None()` gives `7` on both.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-R76K: On the VM, `Some(x) ?? default` stays wrapped

**Status:** Open

**Deferred:** after v0.6.0 — wrong only off the native backend.

**System:** VM optionals — `.op_null_coalesce` (`src/vm.zig:853`)

**Description:** When the left side is not empty, the instruction pushes the optional back
instead of the value inside it. `.op_unwrap_or`, next to it, unwraps correctly.

**Steps to reproduce:**
1. In `main`: `let o: ?i32 = Some(42) ⏎ let v: i32 = o ?? 7 ⏎ println("{v}")`
2. In `main`: `let o: ?string = Some("hi") ⏎ println(o ?? "dflt")`
3. `klar run --vm` each.

**Expected:** `42`; `hi` (docs/language/error-handling.md:53).

**Actual:** (2026-12-24, `015a6b5`, debug build) `<object>`, exit 0; `Some(...)` and then
`panic: Invalid free`, exit 134.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-SVHU: The interpreter does not turn a `?T` function's result into an optional

**Status:** Open

**Deferred:** after v0.6.0 — wrong only off the native backend.

**System:** interpreter returns — `callFunction` (`src/interpreter.zig`)

**Description:** The docs say a plain value returned from a `?T` function is wrapped, and
reaching the end returns `None`. The interpreter does neither: the caller gets the plain
value, or `void`.

**Steps to reproduce:**
1. `fn find(id: i32) -> ?i32 { ⏎ if id == 1 { ⏎ return 100 ⏎ } ⏎ }`, `main`:
   `let b: i32 = find(2) ?? -1 ⏎ println("{b}") ⏎ let c: ?i32 = find(1) ⏎ println("{c!}")`
2. `klar run --interpret` it.

**Expected:** `-1`, `100` (docs/language/error-handling.md:18-25).

**Actual:** (2026-12-24, `015a6b5`) the first form prints `void`; `!` on the second stops
with `TypeError`. Each was run as its own program. Native is right.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-TF5C: On the VM, `!`, `?`, `is_ok()` and `is_err()` fail on a `Result`

**Status:** Open

**Deferred:** after v0.6.0 — the VM stops with a runtime error rather than computing a
wrong value, and native runs these programs.

**System:** VM results — `.op_unwrap` (`src/vm.zig:825`), `invokeMethod` (`src/vm.zig:1415`)

**Description:** `op_unwrap` accepts only an optional, and `invokeMethod` has no case for a
`Result`, so every operation on one is a `TypeError`.

**Steps to reproduce:**
1. In `main`: `let r: Result#[i32, string] = Ok(42) ⏎ println("{r!}")`
2. In `main`: `let r: Result#[i32, string] = Ok(1) ⏎ if r.is_ok() { println("yes") } else { println("no") }`
3. `klar run --vm` each.

**Expected:** `42`; `yes` (docs/language/error-handling.md:97, :124, :128, :147).

**Actual:** (2026-12-24, `015a6b5`) `Runtime error in main: TypeError`, exit 1, for these,
for `is_err()` and for `?` on an `Ok`.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-UT9Q: On the VM and the interpreter, `?` stops the program instead of returning the error

**Status:** Open

**Deferred:** after v0.6.0 — a clear runtime error rather than a wrong result, and only
off the native backend.

**System:** error propagation off-native — the postfix operators in `src/compiler.zig:999`
and `evalPostfix` (`src/interpreter.zig:957`)

**Description:** Both backends treat `?` as `!`: on `Err` or `None` they stop with a
runtime error where the function should return it to its caller.

**Steps to reproduce:**
1. `fn first(r: Result#[i32, string]) -> Result#[i32, string] { ⏎ let v: i32 = r? ⏎ return Ok(v + 1) ⏎ }`, `main`:
   `let y: Result#[i32, string] = first(Err("bad")) ⏎ if y.is_err() { println("err") } else { println("ok") }`
2. `klar run --interpret`, then `--vm`. Repeat with `?i32` and `None()`.

**Expected:** `err` (docs/language/error-handling.md:147, :151).

**Actual:** (2026-12-24, `015a6b5`) interpreter: `NullUnwrap`, both forms; VM: `TypeError`
for the `Result`, `NullUnwrap` for the optional; exit 1. Native is right.

**Found by:** docs conformance pilot (KL-FU6U), error-handling.md, 2026-12-22 (PR 100).

---

## [ ] Bug KL-VX54: In the REPL, a string assigned to an existing variable prints as garbage

**Status:** Open

**Deferred:** after v0.6.0 — a wrong display in the REPL, no crash seen.

**System:** REPL line memory — `Repl.parseInput` (`src/repl.zig`)

**Description:** `println` shows unreadable bytes for a string assigned on an earlier line.
Bug 48 (the REPL reuses a line's memory while earlier values still point into it) may be
the cause; not confirmed.

**Steps to reproduce:**
1. `klar repl`, one line each: `var result: string = ""`, `result = "positive"`, `println(result)`

**Expected:** `positive`.

**Actual:** (2026-12-24, `015a6b5`, debug build) eight unreadable bytes.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md, 2026-12-22 (PR 99).

---

## [ ] Bug KL-W8AW: A match pattern accepts `.` as well as `::`

**Status:** Open

**System:** enum patterns — variant pattern parsing (`src/parser.zig:2118`, `:2162`)

**Description:** `Color.Red` and `Color::Red` both work in a pattern. Philip decided only
the `::` form stays (docs/decisions/2026-12-23-patterns-use-double-colon.md). docs/language/enums.md:46
says the opposite, so that line, the docs' examples and about 101 pattern lines in
`stdlib/`, `examples/` and `test/` change with the fix. Five tests from PR 101 in
`test/check/` are among them: `enum_pattern_missing_payload_rejected`,
`enum_pattern_payload_on_plain_variant_rejected`, `enum_unknown_variant_pattern_rejected`,
`enum_create_with_dot_rejected` and `enum_create_payload_with_dot_rejected`. A bare
`Red =>` is accepted too; the decision does not cover it.

**Steps to reproduce:**
1. `enum Color { Red, Green }`, `main`: `let c: Color = Color::Green ⏎ match c { ⏎ Color.Red => { println("red") } ⏎ Color.Green => { println("green") } ⏎ }`
2. `klar check` it.

**Expected:** an error that says to write `Color::Red`.

**Actual:** (2026-12-24, `015a6b5`) passes.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-WDUT: `klar check` accepts a function that can end without returning its value

**Status:** Open

**System:** return checking — `checkFunction` (`src/checker/declarations.zig:55`)

**Description:** The `missing_return` error kind is declared (`src/checker/checker.zig:86`)
and never raised. docs/language/functions.md says all return values must be explicit, and
a `Result` function must return on every path
(docs/decisions/2026-12-23-result-function-must-return.md). A `?T` function may still end
without `return`: that is a documented `None`.

**Steps to reproduce:**
1. `fn f(n: i32) -> i32 { ⏎ if n == 1 { ⏎ return 5 ⏎ } ⏎ }`, `main`: `println("{f(2)}")`
2. The same with `-> Result#[i32, string]` and `return Ok(5)`, matched on `Ok(v)` / `Err(e)`.
3. `klar check`, then `klar run`.

**Expected:** a check error naming the path with no `return`, both.

**Actual:** (2026-12-24, `015a6b5`) check passes both. The first fails native build with an
LLVM verification error (`ret void`), and prints `void` on the VM and interpreter. The
second runs natively and returns whatever was in memory: `ok 32589` in one run.

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md and error-handling.md,
2026-12-22 (PRs 99, 100).

---

## [ ] Bug KL-WRV9: A match pattern can name a different enum than the value's

**Status:** Open

**System:** enum patterns — `checkVariantPattern` (`src/checker/patterns.zig`)

**Description:** The checker ignores the enum name in a pattern. To be refused
(docs/decisions/2026-12-23-pattern-enum-must-match.md).

**Steps to reproduce:**
1. `enum Color { Red, Green }`, `enum Fruit { Apple, Red }`, `main`: `let c: Color = Color::Red ⏎ match c { ⏎ Fruit.Red => { println("fruit red") } ⏎ _ => { println("other") } ⏎ }`
2. `klar check` it, then `klar run`, then `--interpret`.

**Expected:** a check error at `Fruit.Red`.

**Actual:** (2026-12-24, `015a6b5`) check passes; native prints `other`, the interpreter
`fruit red`.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-XDWD: An enum can declare the same variant name twice

**Status:** Open

**Deferred:** after v0.6.0 — a missing check error; not one of the three Next Up kinds.

**System:** enum declarations — `checkEnum` (`src/checker/declarations.zig:347`)

**Description:** The second variant can never be named. To be refused
(docs/decisions/2026-12-23-no-repeated-variant-names.md).

**Steps to reproduce:**
1. `enum Color { ⏎ Red, ⏎ Red, ⏎ }` and a `main` using `Color::Red`.
2. `klar check` it.

**Expected:** a check error at the second `Red`.

**Actual:** (2026-12-24, `015a6b5`) passes, and the program runs.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-XPHR: One name is accepted for a payload of two or more values

**Status:** Open

**System:** enum patterns — `checkVariantPattern` (`src/checker/patterns.zig`)

**Description:** A pattern needs one name or `_` for each value in the payload
(docs/decisions/2026-12-23-one-name-per-payload-value.md). The checker accepts one name for
all of them, and also `Position((x, y))`. The right form, `Position(x, y)`, does not parse
yet (Bug KL-JT4F), so fix that first.

**Steps to reproduce:**
1. `enum Message { ⏎ Position(i32, i32), ⏎ Empty, ⏎ }`, `main`: `let m: Message = Message::Position(10, 20) ⏎ match m { ⏎ Message.Position(p) => { println("{p}") } ⏎ Message.Empty => { println("empty") } ⏎ }`
2. `klar check` it, then `klar run`, then `--interpret`. Repeat with `Position((x, y))`.

**Expected:** a check error at each pattern.

**Actual:** (2026-12-24, `015a6b5`) check passes both. The first prints an empty line
natively and `(10, 20)` in the interpreter; the second fails LLVM verification natively.

**Found by:** docs conformance pilot (KL-FU6U), enums.md, 2026-12-22 (PR 101).

---

## [ ] Bug KL-YT4V: A crash looks different on each backend, and natively often says nothing

**Status:** Open

**System:** runtime panics — `emitTrap` (`src/codegen/emit.zig:917`), and the VM and
interpreter error exits in `src/main.zig`

**Description:** Every backend should print what went wrong and exit with one fixed code
used only for crashes (docs/decisions/2026-12-23-crash-message-and-exit-code.md). Native
stops on a bare trap instead, and loses output printed before the crash when its output is
not a terminal. The tests marked `// Expected: trap`, PR 100's `error_handling_unwrap_err_trap`
and `error_handling_unwrap_none_trap` among them, change with the fix.

**Steps to reproduce:**
1. In `main`: `println("before") ⏎ let o: ?i32 = None ⏎ let v: i32 = o! ⏎ println("{v}")`
2. The same with `panic("boom")`, with an array index out of bounds, and with `i32` overflow.
3. `klar build` each and run it with output redirected to a file; then `--vm` and `--interpret`.

**Expected:** `before`, a message, and the same exit code everywhere.

**Actual:** (2026-12-24, `015a6b5`, Linux x86_64) native: `!`, the index and the overflow
print nothing, not even `before` for the `!` program, exit 132; `panic("boom")` prints
`panic: boom` without `before`, exit 134. The VM and interpreter print `before` and
`Runtime error in main: <kind>`, exit 1, except that the VM does not stop on the overflow
(Bug 18).

**Found by:** docs conformance pilot (KL-FU6U), control-flow.md and error-handling.md,
2026-12-22 (PRs 99, 100); the `panic`, index and overflow cases added 2026-12-24.

---

## [ ] Bug KL-YTH3: A generic call on a variable, inside an interpolation or before `.to_string()`, fails native build

**Status:** Open

**System:** generic instantiation — generic calls nested in another expression
(`src/codegen/emit.zig`)

**Description:** `println("{idn(x)}")` and `println(idn(x).to_string())` fail to build when
`x` is a variable. `let v: i32 = idn(x)` followed by `println("{v}")` works, and so does
passing a literal inside the interpolation.

**Steps to reproduce:**
1. `fn idn#[T](x: T) -> i32 { return 3 }`, `main`: `let x: i32 = 7 ⏎ println("{idn(x)}")`
2. `klar check`, then `klar build`. A string or struct variable behaves the same.

**Expected:** `3`.

**Actual:** (2026-12-24, `015a6b5`) check passes; build prints
`Codegen error (monomorphization): InvalidAST`.

**Found by:** filing the docs conformance pilot's results, 2026-12-24.

---

## [ ] Bug KL-JD7Y: A native program whose `main` returns `void` exits with a leftover number, not 0

**Status:** Open

**System:** native entry point — `main`'s return value (`src/codegen/emit.zig`)

**Description:** `fn main() -> void` runs correctly, but its exit code is not set, so a
script that checks it reads a normal run as a failure. The cause is not looked into. Bug 50
is a different fault: it covers only `--interpret` and `--vm`.

**Steps to reproduce:**
1. `fn main() -> void { ⏎ println("hello") ⏎ }`
2. `klar build` it, run the result and print its exit code. `klar run` gives the same code.

**Expected:** `hello`, exit 0.

**Actual:** (2026-12-29, `015a6b5`, macOS arm64) `hello`, exit 10. The installed 0.5.0 does
the same.

With the fix, delete the `echo any` line from `get_expected` in
`scripts/run-native-tests.sh`: its seven tests have a `void` `main` and must then exit 0.

**Verified by:** the steps above against **Expected**.

**Found by:** TheNarrowWindow, 2026-12-26 (mail `void-main-exit-code`); re-run 2026-12-29.

---

## [ ] Bug KL-WXR7: Deeply nested expressions crash the compiler instead of giving an error

**Status:** Open

**System:** expression parsing — `parseGroupedOrTuple`, `parsePrefix` (`src/parser.zig:947`, `:472`)

**Description:** The parser calls itself once per nesting level with no limit, so deep
nesting runs out of stack. The fix is a maximum depth, named in the docs, past which the
parser reports an error. The depth must also be safe for the later passes, which may
recurse over the same tree (not tested). MCP-Klar's own parser is to use the same number
(its closed Bug MK-T7BF), so mail it there once chosen.

**Steps to reproduce:**
1. `python3 -c "n=10000; print('fn main() -> i32 {\n    let x: i32 = '+'('*n+'1'+')'*n+'\n    return x\n}')" > nest.kl`
2. `klar check nest.kl`. A run of unary minus signs in place of the brackets does the same.

**Expected:** an error saying the expression is nested too deeply, exit 1.

**Actual:** (2026-12-29, `1289f39`, macOS arm64) `Segmentation fault`, exit 134. MCP-Klar
found the installed 0.5.0 passes 2,827 brackets and crashes at 2,897, and passes 4,022
minus signs and crashes at 4,093.

**Verified by:** the steps above against **Expected**.

**Found by:** MCP-Klar, 2026-12-25 (mail `nesting-and-line-limits`); re-run 2026-12-29.

---

## [ ] Bug KL-K3NH: `Dir.close()` does nothing, so a folder a command opens stays open until it exits

**Status:** Open

**Deferred:** after v0.6.0 — at most a handle or two per command, released at exit.

**System:** platform layer — `Dir.close` (`src/compat.zig:499`)

**Description:** The function is empty, so a folder opened with `openDir()` is never
closed. GitHub issue 41 says large folder scans can therefore fail with "too many open
files"; that was not reproduced. By reading, the walker closes every subfolder itself
(`closeDirHandle` in `Walker.next`), so only the top folder each command opens leaks. The
callers are `src/main.zig:4298`, `:4974`, `:6850`, `:6858`, `:7011`, `:7169` and
`src/meta_query.zig:225`. The fix closes the handle unless it is the current-folder
handle, on POSIX and Windows.

**Steps to reproduce:**
1. In a Zig test, open a folder with `compat.cwd().openDir`, call `close()` on it, then
   call `std.c.fcntl` with `F_GETFD` on its handle.

**Expected:** the handle is closed, so the call fails with `EBADF`.

**Actual:** (2026-12-29, `112997a`, from reading; the test was not written) `close()`
leaves the handle open. `klar fmt --check` on 100 subfolders with `ulimit -n 40` exits 0
on macOS; `klar test`, `doc` and the LSP were not run.

**Verified by:** the step above against **Expected**.

**Found by:** GitHub issue 41 (Sentinel, 2026-04-20); checked 2026-12-29 (Klar mail
`issue-41-dir-close`).

---

## [ ] Bug KL-ETU9: Compiling a generic struct literal leaks its mangled type name

**Status:** Open

**Deferred:** after v0.6.0 — a leak report from the debug-built compiler only; the compiled
program is correct.

**System:** native struct literals — `emitStructLiteral` (`src/codegen/emit.zig:9726`)

**Description:** For a literal whose type is generic, the function builds the mangled name
(`G$i64`) with `toOwnedSlice` (`src/codegen/emit.zig:9747`) and never frees it. A plain
struct's name is borrowed from the source, so only the generic case owns memory.

**Steps to reproduce:**
1. Save as `g.kl`:
   ```klar
   struct G#[T] { a: T }
   fn main() -> i32 {
       let g: G#[i64] = G#[i64] { a: 1.as#[i64] }
       return 0
   }
   ```
2. `klar build g.kl -c -o g.o` with a debug build of the compiler.

**Expected:** `Compiled g.o` and no leak report.

**Actual:** (2026-12-29, `84d2275`, macOS arm64) `Compiled g.o`, then
`error(DebugAllocator): memory address … leaked`, from `emitStructLiteral`.

**Verified by:** the steps above against **Expected**.

**Found by:** /qa-review on fix/bug-kl-5z3f-rc-arc-alloc-size, 2026-12-29 —
code-reviewer-a; reproduced with the steps above.

---

## [ ] Bug KL-WNC6: `klar build --target wasi` fails to link, though the CLI reference lists it as a target

**Status:** Open

**Deferred:** after v0.6.0 — WASI only, which the v0.6.0 trial does not target; the build
fails with an error rather than producing a wrong program.

**System:** wasm linking — `linkWasmTarget` (`src/codegen/linker.zig:585`)

**Description:** For a WASI target the function passes `--entry _start` to `wasm-ld`, but
the linked object defines no `_start` and nothing else that defines one is on the link
line. `docs/getting-started/cli-reference.md` shows `--target wasi` as a working example;
`docs/guides/wasm.md` marks it "(future)". Full WASI support is BACKLOG.md KL-UAUM.

**Steps to reproduce:**
1. Save as `hello.kl`:
   ```klar
   fn main() -> i32 {
       println("hi")
       return 0
   }
   ```
2. `klar build hello.kl --target wasi -o hello.wasm`

**Expected:** `hello.wasm` is built with a `_start` entry point.

**Actual:** (2026-12-31, compiler built 2026-12-29, macOS arm64) `wasm-ld: error: entry
symbol not defined (pass --no-entry to suppress): _start`, then `Linker error: Linker
failed.` The same file builds with `--target wasm`.

**Verified by:** the steps above against **Expected**.

**Found by:** Philip's question about WebAssembly support, 2026-12-31; reproduced with the
steps above.

---

## [ ] Bug KL-78BJ: Native prints a memory address for a `String` inside an interpolation

**Status:** Open

**System:** native string interpolation — the interpolated-string emitter in
`src/codegen/emit.zig`

**Description:** `"{s}"` with `s: String` formats the value as a number. A `string` prints
its text. The VM and the interpreter print the text for both.

**Steps to reproduce:**
1. `main`: `let s: String = "owned".to_string() ⏎ println("{s}")`
2. `klar check` passes; `klar run` it. `"{n.to_string()}"` with `n: i32`, and `"{own()}"`
   with a function returning `String`, behave the same.

**Expected:** `owned`, as `klar run --vm` and `klar run --interpret` print.

**Actual:** (2026-12-31, macOS arm64) a number that changes, such as `10321984`; exit 0.

**Verified by:** the steps above against **Expected**.

**Found by:** probes for Bug KL-AX5R, 2026-12-31.

---

## [ ] Bug KL-KJ34: `strong_count()` on an `Rc` passes `klar check` and fails native build

**Status:** Open
**Deferred:** after v0.6.0 — the build stops with an error, and a program needs the count only
to inspect its own memory use

**System:** native `Rc` and `Arc` methods — `emitMethodCall` (`src/codegen/emit.zig`)

**Description:** The checker accepts `strong_count()` and `weak_count()` on reference-counted
values, and `emit.zig` names neither. Before Bug KL-AX5R's fix the call gave 0.

**Steps to reproduce:**
1. `main`: `let r: Rc#[i32] = Rc.new(5) ⏎ return r.strong_count().as#[i32]`
2. `klar check` passes; `klar run` it.

**Expected:** exit 1, the count of one reference.

**Actual:** (2026-12-31) `Codegen error: InvalidAST`.

**Verified by:** a run that prints the count, `1`, since a failed build exits 1 too.

**Found by:** the not-found test for Bug KL-AX5R, 2026-12-31.

---

## [ ] Bug KL-6UB5: An empty TOML table holds one entry with an empty key

**Status:** Open
**Deferred:** after v0.6.0 — the TOML library only, and only for a program that counts or
loops over a table's entries

**System:** TOML table building — `toml_table`, the parser's root table and the table path
functions (`stdlib/toml.kl`)

**Description:** Seven places start a new table with `insert("", TomlValue::Bool(false))`, and
nothing removes it, so `len()`, `keys()` and a loop see an entry the file does not have.
Stringify skips the empty key, so a real `"" = 1` is lost there too. The eighth place, the
inline table `{}`, was fixed with Bug KL-AX5R: `test/module/toml/main.kl` test 51 passed
only because `m.keys().len()` always gave 0.

**Steps to reproduce:**
1. `import stdlib.toml.*`, then in `main` parse `"[empty]\n"` with `toml_parse`, take
   `toml_get_table(v, "empty")` and print the table's `len()`.
2. `klar run` it.

**Expected:** `0`.

**Actual:** (2026-12-31) `1`.

**Verified by:** the steps above against **Expected**.

**Found by:** the full test run for Bug KL-AX5R, 2026-12-31.

---

## [ ] Bug KL-32JN: Native `drop()` on a Map or Set does nothing

**Status:** Open
**Deferred:** after v0.6.0 — memory is kept until the program ends; no wrong value and no crash

**System:** native Map and Set drop — `emitMethodCall`'s `drop` case, `emitMapDrop`,
`emitSetDrop` (`src/codegen/emit.zig`)

**Description:** The `drop` case returns before the Map and Set methods are reached, so
`emitMapDrop` and `emitSetDrop` are never called. A List's `drop()` works.

**Steps to reproduce:**
1. `main`: `var m: Map#[string, i32] = Map.new#[string, i32]() ⏎ m.insert("a", 1) ⏎ m.drop()`
2. `klar build --emit-llvm` it, with and without the `m.drop()` line, and compare the calls to
   `free` in `main`.

**Expected:** the version with `m.drop()` frees the map's storage.

**Actual:** (2026-12-31) both have the same one call, the one that frees the old block when
the map grows.

**Verified by:** the steps above against **Expected**.

**Found by:** reading `emitDropMethod` for Bug KL-AX5R, 2026-12-31.

---

## [ ] Bug KL-VJYU: A method in a generic impl cannot call another method of the same type

**Status:** Open
**Deferred:** after v0.6.0 — refused by `klar check` with a clear error, and the called
method's body can be written in place

**System:** generic impl checking — `checkImpl` (`src/checker/declarations.zig`),
`checkMethodCallImpl` (`src/checker/checker.zig`)

**Description:** Inside `impl#[T] Box#[T]`, `self.get()` is not found, though `get` is
declared above it in the same impl. The same shape on a plain struct works.

**Steps to reproduce:**
1. `struct Box#[T] { v: T }`, `impl#[T] Box#[T] { fn get(self: Box#[T]) -> T { return self.v } ⏎ fn again(self: Box#[T]) -> T { return self.get() } }`
2. `klar check` it.

**Expected:** check passes, and `again()` gives the value.

**Actual:** (2026-12-31) `[undefined_method]: method 'get' not found`.

**Verified by:** the steps above against **Expected**.

**Found by:** writing the test for Bug KL-CAZP, 2026-12-31.

---

## [ ] Bug KL-52BX: Native lays out a struct field of type `Range`, `BufReader` or `BufWriter` as one pointer, and storing the value overwrites the stack

**Status:** Open

**System:** native layout of declared types — `typeExprToLLVM` (`src/codegen/emit.zig`)

**Description:** `typeExprToLLVM` has no case for these three generic types and falls through
to "return pointer as placeholder". A buffered reader or writer is more than 8 KB, so building
the struct writes that much past an 8-byte field. A parameter, return type or list element of
these types goes through the same function; those were not tried. A method called on such a
field stops the build with `UnsupportedFeature` until this is fixed (`emitMethodCall`).

**Steps to reproduce:**
1. `struct W { w: BufWriter#[File] }`, `main`: `var f: File = File.open("/tmp/w.txt", "w")! ⏎ var w: W = W { w: BufWriter.new#[File](f) } ⏎ w.w.write_string("one")! ⏎ w.w.flush()! ⏎ println("ok")`
2. `klar check` passes; `klar run` it.
3. `struct H { r: Range#[i32] }`, `main`: `var h: H = H { r: 0..3 } ⏎ let a: ?i32 = h.r.next() ⏎ println("{a!}")`; `klar run` it.

**Expected:** step 2 prints `ok` and the file holds `one`; step 3 prints `0`.

**Actual:** (2026-12-31, macOS arm64) both stop with `Codegen error: UnsupportedFeature`.
Without the method calls the build passes, and `klar build --emit-llvm` shows
`store { ptr, [8192 x i8], i32 }` into a field of a `{ ptr }` struct.

**Verified by:** the steps above against **Expected**.

**Found by:** probes for Bug KL-AX5R, 2026-12-31.

---

## [ ] Bug KL-3UY2: Native stores a `Path` in a List slot half its size, so `join` on an element loses its argument

**Status:** Open

**System:** native layout of checked types — `typeToLLVM`, `getSizeOfKlarType` (`src/codegen/emit.zig`)

**Description:** A `Path` is `{ ptr, i32, i32 }`, 16 bytes (`getPathStructType`), but
`typeToLLVM` gives `.path` the 8-byte String layout and `getSizeOfKlarType` says 8. A List
of Paths therefore has 8-byte slots, and each `push` writes over the next slot. The length
that `join` reads is then the next element's pointer. `to_string()` reads only the pointer,
so it looks right.

**Steps to reproduce:**
1. `main`: `var l: List#[Path] = List.new#[Path]() ⏎ var i: i32 = 0 ⏎ while i < 9 { l.push(Path.new("zz")) ⏎ i = i + 1 } ⏎ let q: Path = l[0].join("x") ⏎ println(q.to_string())`
2. `klar check` passes; `klar run` it.

**Expected:** `zz/x`.

**Actual:** (2027-01-01, macOS arm64) `zz`. With one element it prints `zz/x`. At 816f459,
before Bug KL-AX5R's fix, both segfault.

When this is fixed, an argument to `join` that grows the List needs the care a `File`
element gets in `emitMethodCall`: the receiver is copied before the argument runs.

**Verified by:** the steps above against **Expected**.

**Found by:** /qa-fix on fix/bug-kl-ax5r-method-receivers, 2027-01-01.

---

## [ ] Bug KL-8RE7: Native does not build a struct field read straight off an unwrap, `o!.s`

**Status:** Open
**Deferred:** after v0.6.0 — the build stops with an error, and binding the unwrap to a `let`
first works

**System:** native field access — `emitFieldAccess` (`src/codegen/emit.zig`)

**Description:** `klar check` accepts `o!.s` and the native build stops. A by-value method on
it, `o!.s.get()`, stops the same way; a `ref self` method works since Bug KL-AX5R's fix.

**Steps to reproduce:**
1. `struct S { v: i32 }`, `struct B { s: S }`, `main`: `let o: ?B = Some(B { s: S { v: 42 } }) ⏎ let s: S = o!.s ⏎ println("{s.v}")`
2. `klar check` passes; `klar run` it.

**Expected:** `42`.

**Actual:** (2027-01-01, macOS arm64) `Codegen error: UnsupportedFeature`; the same at 816f459.

**Verified by:** the steps above against **Expected**.

**Found by:** /qa-fix on fix/bug-kl-ax5r-method-receivers, 2027-01-01.
