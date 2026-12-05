# Pattern files — read before writing

Name the pattern you will copy from before you write a line. One pattern per concern.

- Routing and representation, public signatures, and kernel shape in this package: the
  hydroloom exemplar. Read it with `pixi run exemplar`, which prints, from the current
  tree, `requires` and `_route` (`_hy.py`), `IndexIds` (`index_ids.py`), and
  `make_index_ids` and `add_pathlength` with their `_impl` helpers (`network.py`);
  `pixi run exemplar kernel` prints `csr.from_edges` and `accumulate.downstream_sum`.
  It outranks the external packages below. Do not open `network.py` or `_hy.py` whole;
  read another definition only when your function calls it, by the line the exemplar
  output or `git diff` gives.
- CSR construction and kernel shape elsewhere: pyflwdir's core flow-direction and path
  kernels — how a kernel takes `indptr`/`indices` and attribute arrays and returns arrays.
- Public signatures elsewhere: pynhd's public functions — frame in, frame out,
  keyword-only options, no classes for stateless operations.
- Harness primitives: `geopandas.testing.assert_geodataframe_equal` and
  `pandas.testing.assert_frame_equal` with `check_dtype=True`.
- Argument conventions in this community: gdptools' public module.
