# C3.E3 · Shared optimization

**Figure 7, Table 5 and §6.5.** Check whether changes to shared arithmetic
and storage reduce processing time while preserving the codec outputs.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C3.E3 --jobs 2
```

Allow 3–5 minutes. Inspect `C3/E3/cycles/report.json`:

- **Division:** compare 40 QSM and ZXI1 frames across four variants.
  Encoded lengths and hashes must agree for matching inputs. Low-activity
  QSM takes 32,409 → 23,257 cycles with early exits enabled.
- **Prefetch:** aggregate inverse cycles must decrease for LZ4 and Snappy
  on three generated 4,096-byte inputs. The reference reductions for
  these inputs are 13.78% and 14.70%, respectively.

**Replay.** The paper's [prefetch results](prefetch.csv) use restricted
XPCS data (8.28% and 4.57%). The [divider cycle counts](divider_cycles.csv),
[U280 divider rates](divider_board.csv) and [ALP rates](../E2_fpga_implementation/alp_arithmetic.csv)
support the arithmetic comparisons. Resident speedups range from 1.34× to
2.38×. In the divider tables, `qpc1` and `qpc3` produce one or three quotient
bits per cycle. `early` permits early exit; `fixed` runs every iteration.
