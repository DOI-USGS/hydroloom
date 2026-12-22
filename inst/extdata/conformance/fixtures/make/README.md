# Per-function fixture builders

One file per function, `<function>.R`, sourced by `../make_fixtures.R` after its helpers, so `fixture()`, `rds()` and `build()` are in scope and nothing else needs defining. A builder for a new function reads and edits only its own file (SPEC S-5, S-6). Functions through `add_return_divergence` keep their fixtures in `make_fixtures.R`.
