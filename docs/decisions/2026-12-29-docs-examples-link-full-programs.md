# Short docs examples link to the full program, and the docs checks wait for v0.6.0's blockers (2026-12-29)

**Decided by:** Philip, 2026-12-29 · **Status:** Decided
**Follows:** 2026-10-23-spec-conformance.md
**Led to:** PLAN.md KL-BXAS (docs examples as tests) and KL-FU6U (spec conformance sweep)

## What prompted it
KL-BXAS runs every Klar example in the docs as a test. On 2026-12-29 the docs held 608
examples on 47 pages, and 503 of them were fragments that cannot run alone: some only lack
a surrounding `main`, others use a type or function they never show. The first proposal put
the missing code in hidden comments. Philip: "Why hide the link to the full program, maybe
people will want to see that too?" (spelling corrected).

## What we weighed
**Where the missing code goes**
- **Hidden comments above the example.** Keeps pages short, but hides something a reader
  may want.
- **Rewrite each example as a full program.** Pages get much longer, and the point of a
  two-line example is harder to see.
- **A separate list kept with the tests.** Has to be updated whenever an example moves.
- **A visible link to a full program, only where code is missing.** Chosen.
- **A visible link under every fragment.** About 500 small files to write and keep up.

**How much is covered, and when**
- **The pages already checked by hand first, the rest later.** A reviewable size, but pages
  stay unchecked for longer. This was the recommendation.
- **All pages in one change, after the release blockers.** Chosen.

## What we decided, and why
An example that uses something it does not show gets a visible "Full program" link to a real
`.kl` file. The tests run that file and check that the example's lines are in it, so the two
cannot drift apart. An example that only lacks a `main` gets no link, since the test runner
adds it. A note the reader can see says when an example cannot run, or fails today because of
a known bug.

KL-BXAS is done when every page with examples is covered. It and KL-FU6U both wait until the
13 Next Up lines that block v0.6.0 are done, so the release comes sooner. The cost is that
mismatches on the unchecked pages stay unknown until then.

## What it does not settle
Where the full program files live and how the links and notes are worded.
