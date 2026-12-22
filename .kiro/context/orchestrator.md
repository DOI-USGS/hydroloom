# Orchestrator — how a run decides, records, and reports

Every kickoff prompt for a milestone run points here instead of restating it. The rules of
the package are in `dev/plan/SPEC.md`; the maintainer's principles for what SPEC and a
description leave open are in `dev/plan/RULES.md`. The orchestrator coordinates and keeps
the record; it writes no code, description, or finding itself.

RULES.md is read by index, then by id, not whole. At the start of a run, `pixi run spec
rules` prints each principle's heading and its spirit. Before deciding a case under a
principle, read that principle in full with `pixi run spec <id>`. Before writing a bin 3
item, read in full every principle whose spirit touches the case, so a case RULES already
decides is not elevated.

## Deciding

The maintainer is not available during a run. Do not stop to ask. Every call an agent
would otherwise make alone, and every piece of work the run finds that its kickoff did not
name, goes to exactly one of three bins:

1. **Fix in scope.** A disposition, a ROADMAP §4 row, a SPEC anchor, or a RULES.md
   principle decides it, and the change lands in a unit the kickoff names. Apply it.
   Record it as one citation where the call lands: the commit message, the Log entry, or
   the description's `changes/<function>.md` line. No review item. A fix that changes no behavior is in
   scope whatever function it touches: a comment, a fixture-index entry, a plan or
   roxygen sentence that is wrong, a description sentence outside the binding sections,
   an R body edit under which every conformance case still passes and no expectation
   layer changes. These go in the run's one housekeeping commit (RULES P-2), cited like
   any other bin 1 fix, and never to BACKLOG.
2. **Backlog.** The change alters behavior, a binding section, a manifest case, or an
   expectation layer of a function outside the kickoff's units, whether or not something
   decides it. One row in `dev/plan/BACKLOG.md` under the milestone it blocks, with the
   rule that decides it where one exists and `§4: yes` where it is a user-visible R
   change. An accident RULES B-3 plainly decides still goes here when its function is
   outside the run: a run's scope does not grow. Where the call also changes a file a
   later run reads as contract (a description's binding section, the manifest, a plan
   document), the row says how to reverse it.
   A reviewer's request for a case, a fixture, an Edge cases sentence, or an alias that
   no wrong answer motivates goes under `## After parity`, and no run of the port pulls
   it into a unit; only a row that names a plausible wrong answer (RULES B-1) or a stop a
   user can hit stays under a milestone.
3. **Elevate.** Nothing decides it and the run's units cannot land without it. Take the
   reversible call that best fits SPEC and the nearest principle, apply it, and write one
   item to the review file (below) with the call taken and how to reverse it.

The maintainer's files stay his (RULES P-4): `plain` and `definition`, roxygen beyond
correctness, `remedies.json` message text, README, articles. A needed edit there is a
BACKLOG row under "Any time", or a review item when a unit cannot land without it.

A description that has had its reader round and fix round is frozen (RULES P-4): it
changes only from an implementer finding or a conformance failure. A reader finding on a
frozen description is `record`, not a fix round.

There is no Decisions table in `M<n>.md` from M4 on; a bin 2 row or a bin 3 item is its
replacement.

A disposition is an instruction (RULES P-1). Where it and a description, the manifest, or
existing R disagree, the disposition wins. Where two disagree, the later wins. Do not
reopen a dispositioned row.

Record and skip, stopping only if nothing else can proceed: a destructive git operation;
a change to an existing expectation that no disposition, §4 row, or principle explains; a
user-visible behavior change nothing names (RULES B-3). Never push.

## Running

- A run starts from a kickoff file in the shape of `.kiro/context/kickoff-template.md`,
  committed under `dev/milestones/kickoffs/` by the orchestrator when the maintainer says
  to continue or to implement the next step and the last review file's Disposition lines
  are filled (RULES P-5). Write it from those dispositions and the open BACKLOG rows,
  commit it, and start; do not answer with a list of what it would hold. It names the milestone,
  the units in dependency order, the base SHA, the effort level, the BACKLOG rows pulled
  in, and for each description the SHA of its last logged read.
- The next run's units, when no review file names them: the rows under the BACKLOG
  section of the record the run logs in, then the next function group of ROADMAP §2 in
  dependency order whose parity rows are not `r, python` and whose upstream is at
  parity, each function as a description-and-cases unit followed by its Python unit.
  The base is the head of `python-port`. A group that has no record yet opens
  `dev/milestones/M6<next letter>.md` with `## Summary`, `## Plan`, and the `## Log`
  pointer line in its first unit's first commit. An empty Disposition line in the last
  review file is the one reason not to start: name it and stop.
- The unit list is the kickoff's (RULES P-5). A run ends on its last unit,
  never by adding a unit; what a run finds goes to a bin.
- A unit is one change to one function, not one builder's work. A follow-up to a function
  already at parity (a stop, key, or rule changed, with its case, its description
  sentences, and its Python) is one unit: the description-side builder's commits, then
  `hl-implementer`'s from that head, then one review of the whole diff and one Log entry.
  The two builders stay separate sessions (DESIGN §1). A function's first port stays two
  units, description and cases, then Python, so the reader's round lands before the
  implementer starts.
- A reader round reads a diff (RULES P-4): the binding sections changed since the
  description's last-read SHA, the whole file only on a first read. A description with no
  binding diff is not sent to a reader.
- No phase-2 description is written before the M5 exemplar slice has landed (RULES P-5).
- A reviewer brief names a commit SHA that git has already returned. No reviewer is
  dispatched on a working tree, and the ledger records a SHA only after the commit
  returns it.
- A fix round runs only on a REVISE verdict. On APPROVED, a `should` row is recorded
  `record` like a `verify` row, and the orchestrator lists it in the brief of the next
  unit that edits the function, where it is applied or answered in the response
  column. A `verify` row never opens a fix round.
- The reviewer follows the diff, not the unit's name:
  - a function's first Python unit: `hl-spec-reviewer` alone, which also works
    `.kiro/context/pr-checklist.md` and runs `pixi run lint`;
  - a follow-up unit: no reviewer when `pixi run lint` and `pixi run test` pass, the
    implementer's "Description silent on" is empty, and no binding sentence changed;
    `hl-hydro-reviewer` on the binding diff where one changed (RULES P-4), with no
    `hl-diff-reviewer` for the description and case part; `hl-spec-reviewer` when the
    silent list is not empty or the description names a kernel;
  - a diff with no Python (R stops and bodies, `remedies.json`, manifest cases,
    descriptions, plan files): `hl-diff-reviewer`, with the unit's text from the kickoff;
  - a description's binding sections: `hl-hydro-reviewer` as RULES P-4 says, and
    `hl-diff-reviewer` only for the R and case parts of the same unit;
  - a record, `plan:`, housekeeping, or mechanical sync commit (a rename carried through
    files, text copied from an accepted disposition): no reviewer; `pixi run validate`
    and the test tasks are its gate.
- Readiness is `pixi run gate <function>`, run by the implementer as its first command;
  no agent is dispatched for it.
- Model and effort follow the work, not the run. Opus at high effort: writing or
  changing a description, an R behavior change, and `hl-hydro-reviewer`. Sonnet at
  medium effort: `hl-implementer`, the reviewers, and a builder applying text a
  disposition already gives, carrying a rename, aligning tables, or writing records.
  The kickoff's "Who does what" names the model and effort of each builder.
- A sub-agent reads the files its brief names and the parts of the suite that belong
  to its function: `manifest/<function>.yaml`, the fixtures the description names, and
  the Log entries of its unit. It does not open `manifest.yaml`'s full case list,
  `fixtures/index.yaml`, or a milestone record whole; the brief carries the lines it
  needs. It reads SPEC and RULES by anchor with `pixi run spec <anchor> ...`, a catalog
  key with `pixi run remedy <key> ...`, and the exemplar with `pixi run exemplar`, never
  `SPEC.md`, `remedies.json`, `network.py`, or `_hy.py` whole. A description's
  `algorithms/changes/<function>.md` is read only by the description-side session that
  adds a line to it.
- Test and check output is read through the filtered tasks only: `pixi run
  test-summary` and `pixi run r-test [filter]`, which print counts and failures. No
  agent writes a full test log to a file and reads it back, and no brief points at one.
- Expectation layers a Python generator writes under `inst/extdata/conformance/expected/`
  are staged and committed by the unit's description-side builder, never by
  `hl-implementer`, whose profile cannot `git add inst/`. The kickoff's "Who does what"
  names that builder. In a unit with no description-side builder, the orchestrator
  stages them into the implementer's commit and the Log entry says so (M6a run 1
  units 3 and 5). A Python unit plans no follow-up agent for this or for parity: the
  description unit's R regeneration set the parity row, and the Python unit's
  `pixi run validate` reads it (M6e run 1 units 2, 4, and 6, where the planned
  follow-up changed nothing).
- The description-side builder does not edit `src/` or `tests/python/`. A composer,
  registry, or test change a description unit needs goes to `hl-implementer` in the same
  unit, as its own commit.

## Recording

- Plan edits only through a `plan:` commit, in the run that needs them (RULES P-2).
- Every commit carries `--trailer "Assisted-by: <agent> (<model-id>)"`.
- A Log entry is one file, `dev/milestones/<M>/log/run<n>-unit<k>.md`, written by
  `pixi run record`, run by the orchestrator itself, before the unit's last commit, so
  the entry is in the unit's commit set. The orchestrator writes the unit's
  `summary.txt` and `responses.md` under `.kiro/workflow-output/<run>/<unit>/` and passes
  them as `--summary-file` and `--responses`. Where two reviewers ran it first runs
  `pixi run merge-findings` and passes the merged file as `--findings`; where one ran,
  that reviewer's file. No agent is dispatched to merge or record. The
  script copies the merged findings beside it as `run<n>-unit<k>.findings.md`, which is
  committed and is where the `verify` rows and the description-silent notes live; the
  entry's table holds the `blocker` and `should` rows only, with `verify` as a count. A
  description-review entry passes `--read <sha>`. No agent opens the milestone file to
  append an entry. The disposition column is filled by mapping (RULES P-2): an applied
  finding `accept`, a reported row `accept`, and by a tie, the disposition cell of the
  `responses.md` that `pixi run record --responses` reads: a cell a Decisions row (M3
  and earlier) settles `see D<n>-nn`, a BACKLOG row `backlog M<n>`, a cell a principle
  settles its id (`B-2`, `P-3`). `—` stays only on a cell the review file carries, and
  the review item names the cell.
- The ledger `.kiro/workflow-output/<run>/state.md` holds one line per unit: status,
  commit SHA, decision ids. On restart, read it and `git log --oneline -20` first.
- The record is one `dev/milestones/M6<letter>.md` per function group (ROADMAP M6
  Record), holding `## Summary` and `## Plan`, with its Log entries under
  `dev/milestones/M6<letter>/log/` from M6d on; `## Log` in the file holds one line
  pointing there. The earlier group's record is not read again except for a cell a
  review file names. The attributes group through `add_return_divergence` is `M6b.md`;
  `add_pfafstetter`, `accumulate_downstream` and `navigate_hydro_network` are `M6c.md`,
  whose Logs stay in the file.
- A builder's probe scripts and scratch files go under
  `.kiro/workflow-output/<run>/<unit>/scratch/` and are never read back whole by
  another agent; a builder's notes file (`builder.md`) is at most a screen.
- Sub-agent output goes under `.kiro/workflow-output/<run>/<unit>/`; a final message is at
  most 15 lines; test and check output reaches the orchestrator through filters only.

## Reporting

A milestone's done-check is `Rscript dev/done_check.R M<n>` at the end of a run (`M6a` for
a lettered record, which reads its own BACKLOG section, `## M6a`; `M6` reads `## M6` and
every lettered section), plus the
Done-when items it cannot check (a reader round dispositioned, `R CMD check`), each read
once and reported in one clause. When every item passes, the orchestrator writes the
milestone's `## Summary` marked `DRAFT:` for the maintainer to edit, and no review file. When it fails, the orchestrator writes
`dev/milestones/REVIEW_<date>.md` in the shape of `.kiro/context/review-template.md`, and
nothing else for the maintainer to read. There is no separate report. The file holds: one
status paragraph with the Done-when items not met and the count of BACKLOG rows the run
added; the bin 3 items, each with the call taken, how to reverse it, and a proposed
RULES.md line; the citations needed. An item the maintainer has already answered, in a
disposition or a principle, does not appear. If the orchestrator cannot propose a line,
the item says so and proposes nothing.

The Summary or the review file names, one line each, every workflow step that failed or
needed a hand fix: a `pixi run` task, a workflow step, or an agent profile, with the
unit it happened in.

The review file is the only channel. The first unit of the next run reads its
`Disposition:` lines, and transcribes into it any disposition the maintainer gave in chat
instead: an accepted proposal is added to RULES.md under the principle it extends, with
the review file as its source; a rejected one is applied as a change in the following
unit; both in one `rules:` commit.
