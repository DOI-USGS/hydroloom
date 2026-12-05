# Findings format — every reviewer writes this

File: `.kiro/workflow-output/<function or milestone>/findings-<reviewer>.md`
Final message: the VERDICT line and the counts by severity, not the table; the file holds it.

    # Findings — <subject> — <reviewer> — <ISO date>

    | id | severity | anchor | location | claim | fix |
    |----|----------|--------|----------|-------|-----|
    | S-01 | blocker | SPEC D-3 | src/hydroloom/network.py:88 | `sort_values` without `kind="stable"` | add `kind="stable"` |

    ## Description silent on
    - <a behavior the code had to choose that no binding section decides>
      (spec reviewer and implementer only)

    VERDICT: APPROVED | REVISE

Severity:
- `blocker` — violates a cited anchor; must change before merge.
- `should` — anchored; the fix is reviewer judgment; the implementer may argue in the
  response column.
- `verify` — no anchor; recorded as a count in the Log entry, with this file committed
  beside it, and goes nowhere else unless a disposition or a `dev/plan/RULES.md`
  principle picks it up (RULES P-4); never counts toward REVISE.

Write at most three `verify` rows, the ones you would most want the maintainer to see.
Do not write a `verify` row that restates what lint, mypy, or a passing test already
shows, that confirms something is correct, or that closes an earlier finding. The
"Description silent on" list has no cap; it is the input to description edits.

Anchor forms: `SPEC <rule>`, `description §<section>`, `checklist <item>`,
`pattern <package/module>`, `source <document, section>`, `prose <heading>`.
Location forms: `path:line` for code; `page § heading` or `docstring <function>` for docs.
VERDICT is REVISE if and only if a `blocker` remains. One finding per row; no prose
outside the table except the silent list. Keep each cell to one or two sentences; the
claim says what is wrong and the fix says what to change, without restating the anchor.

`pixi run merge-findings <out> <files>...` merges the files into the three bins and
prints the VERDICT line; `pixi run record` reads the merged file. Both read the table by
its `| id | severity |` header, so keep that header and do not put `|` in a cell.
