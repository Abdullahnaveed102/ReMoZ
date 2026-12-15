# C3.E1 · Modularity and scheduling

**Figures 4–5, Table 4 and §6.3.** Compare serial dispatch, overlapping
the same public ALP stages, and fusing them. Check that the schedule changes
cycle counts without changing encoded bytes or reconstructed words.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C3.E1
```

Expect three protocol tests and 24 [schedule measurements](alp_schedule.csv).
Add `--archives /path/to/archives` for 48 measurements including CESM
and Hurricane. Allow 4–7 minutes after compilation.

Filter the tables by `workload` and `direction`. Each group compares
`modular` (serial), `streamed` (overlapping) and `fused` in that order.

- **Simulation:** In `C3/E1/cycles/report.json`, continuous ALP-RD streaming
  saves 8,192 cycles per 4,096 values in each direction and finishes four
  cycles behind fusion. Decimal-mode cycle counts are unchanged.
- **Replay:** In [alp_board.csv](alp_board.csv), filter to `resident` and
  average the three `host_original_MBps` values for each variant.
  The streamed and fused U280 rates differ by at most 1.1%. See
  [linked-kernel costs](alp_resources.csv) and the [SPM comparison](spm.csv)
  for LUT counts and the effect of fusing the sparse-map path.
