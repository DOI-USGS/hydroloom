# hydroloom_name_definitions: Changes

The dated history of `hydroloom_name_definitions.md` (SPEC S-8), one entry per change, tied to the
suite version. Description-side sessions write here; the implementer and the
reviewers of the Python port read the description, not this file.

- 2026-10-25, suite 0.1.0: first description; records R behavior with the object built
  from `hy_vocab.json` at load (M1). No ROADMAP §4 change applies. A-9 gap: R exports an
  object read by name where SPEC A-5 and A-16 give Python a function,
  `name_definitions()`, returning a frame; the description takes the frame's columns as
  exactly `name` and `definition`, which A-16 leaves unstated.
- 2026-10-28, suite 0.1.0: Algorithm no longer cites D-14; the function reads no input
  rows, and its order is the vocabulary file's, held by D-15 (M3 close-out unit 4, D3-177
  disposition "close the gaps now"). No R change touches this function.
