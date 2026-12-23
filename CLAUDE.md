# hydroloom — Claude Code

Rules for every agent, R and Python alike, are in `AGENTS.md`; read it first. Before changing `R/` or `tests/testthat/`, also read `.kiro/steering/r-classes.md`, the R class hierarchy and dispatch notes. The rules both packages follow are under `dev/plan/` (SPEC, VERIFICATION, DESIGN, RULES, RELEASE); `CONTRIBUTING.md` says where each kind of change lands.

Commits made in a Claude Code session carry the trailer `Assisted-by: Claude (<model-id>)`, for example:

    git commit -m "<message>" --trailer "Assisted-by: Claude (claude-fable-5-1)"

Never add `Signed-off-by` or `Co-Authored-By`. The maintainer's own commits carry no trailer.
