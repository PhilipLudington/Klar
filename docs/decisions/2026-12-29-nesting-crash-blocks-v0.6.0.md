# The deep nesting crash is fixed before v0.6.0 (2026-12-29)

**Decided by:** Philip, 2026-12-29 · **Status:** Decided
**Follows:** 2026-12-29-which-pilot-bugs-block-v0.6.0.md
**Led to:** Bug KL-WXR7 in the PLAN.md v0.6.0 cut set

## What prompted it
Thousands of nested brackets or minus signs crash the compiler instead of giving an error.
MCP-Klar reported it, and it was first filed to wait until after v0.6.0. The review of that
filing asked whether a crash should wait.

## What we weighed
- **Fix it before v0.6.0.** The release waits on one more fix. Chosen.
- **After v0.6.0.** Real code does not nest that deep, so a trial program would not hit it.
  This was the recommendation.

## What we decided, and why
Philip: "Yes, we should fix KL-WXR7 before release". Philip gave no further reason.

## What it does not settle
The maximum depth. It is chosen when the bug is fixed, named in the docs, and mailed to
MCP-Klar, whose own parser is to use the same number.
