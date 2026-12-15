# C2.E3 · Compressor selection

**Section 6.7.** Verify ranking by compressed size or LUT count after
datatype, fidelity and resource filtering. The [selector](../../../tools/recommend.py)
adds the separately routed encoder and decoder costs.

From the repository root with [Python 3.10+](../../SETUP.md):

```bash
python3 artifact_evaluation/run.py C2.E3
```

Expect 120 matching rankings across five software models within seconds.
See `C2/E3/selector.log` for the ranking, cost and budget checks.

In [selection_controls.csv](selection_controls.csv), filter by `target`,
`datatype` and input `pattern`. Read the rankings from left to right.

- `objective`: `ratio` favors fewer encoded bytes; `area` favors fewer LUTs.
- `portable_order`: expected ranking for the five included models.
  `order` records the original selector's ranking.
- `constraint`: an extra requirement that rules out every candidate.
  These 12 controls have empty rankings.

The [64 archived XPCS decisions](selection_totals.csv) count how often each
configuration won. `bounded_e1_ratio` allows an absolute error of one.
