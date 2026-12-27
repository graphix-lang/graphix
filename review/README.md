# The review kit

A full-repository review: one reviewer agent per file unit and per
cross-cutting dimension, each returning findings with the place its CR goes,
and after each a verifier that tries to refute them. What survives becomes
CRs in the code and a summary in `design/REVIEW-<date>.md`.

State lives outside the tree: `~/ptmp/reviews/review-<date>` (prompts,
`args.json`, results; small, persistent) and `~/tmp/review-<date>` (probe
binaries and the reviewers' scratch; bulk, tmpfs).

## A round

```sh
export REVIEW_DATE=2026-11-16
export REVIEW_TREE=~/tmp/review-$REVIEW_DATE/pin/graphix
review/setup.sh        # a worktree pinned at HEAD, its debug binaries behind memory-capped wrappers
review/units.py        # file units -> units.json, prompts; prints files no unit covers
$EDITOR ~/ptmp/reviews/review-$REVIEW_DATE/context.md   # what changed since the last review
review/dims.py         # dimensions, re-run groups, open_crs.txt, args.json
```

Then run `review/workflow.js` with the Workflow tool, `args` = the contents
of `args.json`. The tool takes a script only from the session's own script
directory, so copy it there or pass it inline. A run that dies part way is
finished by a new run whose `order` names only the reviewers it lost (a resume
of parallel lanes runs far more than those again).

For `dims.py`: `REVIEW_SCOPE=compiler` keeps the reviewers of graphix-types
and graphix-compiler, `REVIEW_SERIOUS=1` has each report serious bugs only,
`REVIEW_MODELS=inherit` runs every reviewer on the session's model, and
`REVIEW_LANES` is how many run at a time (16). The reviewers save repros in
`~/ptmp/reviews/review-<date>/repro`; copy it to `design/review-<date>/repro`
with the CRs.

A round includes the four design reviewers (`a-language`, `a-compiler`,
`a-stdlib`, `a-packages` in `dims.py`), each writing a design assessment
for `design/REVIEW-<date>.md`. After the round their numbered findings are
gone through with Eric one at a time, each ruled and built before the next,
the rulings recorded in `~/ptmp/cr-discuss.md`.

Before a round, edit:

- `units.py`: every tracked source file belongs to one unit. Split a unit
  over about 6,000 lines (`ranged` for one large file, `parts` for a list).
  The run prints files no unit covers and globs that match nothing.
- `dims.py`: the missions that name what is new, `PREV` (the last review:
  its repros are read from its commit and re-run in groups), `XCRS` (the
  X'd CRs whose fixes the round verifies, a reviewer per group) and `FABLE`
  (the reviewers that run on Fable; the rest run on Opus).

When the run ends:

```sh
review/tools/collect.py <transcript dir>/journal.jsonl    # -> results.json
$EDITOR $S/merge.json                                     # duplicates, addressees (build_crs.py's doc)
review/tools/build_crs.py                                 # -> crs.json, crs_excluded.json
review/tools/insert_crs.py $S/crs.json --root . --dry-run # then without --dry-run
git diff --name-only | grep -E '\.gxi?$' | xargs review/tools/fix_gx_crs.py ~/tmp/review-$REVIEW_DATE/bin/real/graphix
cargo fmt --all --check                                   # CRs are comments: look that only comment lines changed, no gate
review/tools/gen_tables.py                                # -> tables.md
```

`design/REVIEW-<date>.md` is a narrative written by hand followed by
`tables.md`. Commit the CRs, the document and `design/review-<date>/repro`
together.

## What bites

- `probe-run` starts the real binary under `setpriv --pdeathsig KILL`:
  without it a timeout kills only the wrapper and the orphans fill the
  slice's task limit.
- A program given to `graphix-fuzz check` must not call `sys::exit`: the
  oracle excludes it and compares nothing.
- A comment in `ide/tree-sitter-graphix/src/` fails the grammar revision
  test; `build_crs.py` keeps CRs out of it.
- A CR in a `.gx`/`.gxi` file is legal only above an expression, an arm or an
  item: `fix_gx_crs.py` moves a block up until the file parses.
- A literal `{{#include` in a markdown CR breaks mdbook; `insert_crs.py`
  escapes it.
- Messaging a finished reviewer resumes it, and its new report lands outside
  the journal.
- A reviewer's temporary test left under a crate's `tests/` fails the gate:
  look for `review_*.rs` before committing.
