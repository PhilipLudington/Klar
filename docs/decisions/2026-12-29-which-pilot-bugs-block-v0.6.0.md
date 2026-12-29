# Which of the docs check's other bugs are fixed before v0.6.0 (2026-12-29)

**Decided by:** Claude's judgement, asked for by Philip, 2026-12-29 · **Status:** Decided
**Follows:** 2026-12-22-native-sweep-bugs-block-v0.6.0.md
**Led to:** PLAN.md v0.6.0 cut set: KL-G98J, KL-KXU2, KL-G9JE, KL-7JXU, KL-YAMY, KL-XXVN,
KL-YHYH, and additions to KL-VSFN and KL-9QDB

## What prompted it
The docs check filed 31 bugs. Philip had already ruled that six block the release. The filing
put the other 25 off until after it. Asked whether that was right, Philip said: "let's make a
judgement call on other bugs on which ones to do before and which after."

## How each was judged
The cut set's own test is whether a program the trial would plausibly write, built natively,
can hit the bug. Among those, a bug goes before the release when at least one of these holds:
- the program silently does the wrong thing;
- it passes `klar check` and then fails to build, as the map loop Philip ruled in does;
- ordinary documented code is refused or gives no help when it fails;
- fixing it later would break programs written for v0.6.0.

## Before v0.6.0
- **KL-WDUT** — a function that forgets to return can hand back whatever was in memory.
- **KL-KFGV** — nothing put in an `Rc` can be read back.
- **KL-YT4V** — a native crash prints no message and loses earlier output.
- **KL-5DAK** — `for` over `i64` does not build, and a large `u32` range is skipped silently.
- **KL-JT4F, KL-XPHR** — a variant holding two values cannot be taken apart, and the form that
  is accepted prints an empty line.
- **KL-W8AW** — the docs teach `.` in patterns, which is being removed. Changing it after the
  release would break trial code.
- **KL-WRV9** — a pattern can name the wrong enum; the same function as KL-AUEV, already in.
- **KL-YTH3** — `println("{f(x)}")` with a generic `f` fails to build with no line number.
- **KL-FZTG** — `None` is refused for an optional string field.
- **KL-JD7Y** — a program whose `main` returns nothing exits with a leftover number. Reported by
  another project, not by the docs check.

## After v0.6.0
- **Twelve that do not affect native builds:** KL-KG8W, KL-KG9M, KL-N2YF, KL-NRPG, KL-PBUV,
  KL-PKNP, KL-PZJE, KL-R76K, KL-SVHU, KL-TF5C, KL-UT9Q, KL-VX54. The trial is native. The release
  notes must say plainly how little the other backends run.
- **KL-FXZ6** — a struct naming a type declared below it: a clear error, fixed by reordering.
- **KL-JWBH** — a generic function taking a generic struct: a clear error, and less common code.
- **KL-XDWD** — an enum with the same variant twice: harmless, and nobody writes it on purpose.

## What it does not settle
The crash exit code, asked when KL-YT4V is built. Bugs deferred before the docs check keep the
2026-10-25 ruling.
