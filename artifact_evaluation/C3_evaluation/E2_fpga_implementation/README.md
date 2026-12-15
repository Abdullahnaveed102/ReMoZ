# C3.E2 · FPGA implementation

**Figure 6 and §6.4.** Measure the effect of FIFO response credits and
multiplier pipelining. Check the timing and resource tables for U280, V80
and ZCU104.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C3.E2 --jobs 2
```

Allow about a minute after compilation. In `C3/E2/summary.csv`, the
256-transfer batches take **386 → 259 cycles** for the [FIFO](fifo.csv)
and **7,936 → 260 cycles** for [FP32 multiplication](multiply.csv).
[ALP throughput](alp_arithmetic.csv) is used in [C3.E3](../E3_shared_optimization/).

## Routing tables

Use `--replay` to check these tables with Python alone. The module rows
follow [modules.csv](../../../library/modules.csv). The compressor rows
follow [profiles.csv](../../../compressors/profiles.csv), with consecutive
encoder and decoder rows for each target.

| File | Rows | Contents |
| --- | ---: | --- |
| [module_routes.csv](module_routes.csv) | 447 | 149 module types per target |
| [compressor_routes.csv](compressor_routes.csv) | 390 | 65 pairs per target, one row per direction |
| [routing/](routing/) | 1,506 repeats | Timing, design-rule checks and placement settings |

Each row describes an out-of-context implementation of the release RTL
at 250 MHz (4 ns). `setup_ns` and `hold_ns` are timing slack in nanoseconds.
`luts`, `ffs`, `bram_tiles`, `uram` and `dsps` count hardware resources.
These are not linked-kernel costs or board rates.

## Optional Vivado run

Use Vivado 2023.2 (build 4029153) for U280 or ZCU104, or 2025.2
(build 6299465) for V80. Install support for the part in the CSV.
After the base build, preview a [single export](../../../tools/emitters.csv)
with fresh output paths:

```bash
out="${REMOZ_WORK:-.work}"
python3 -B tools/emit.py module:BlockCollector "$out/collector"
python3 -B artifact_evaluation/support/scripts/route.py "$out/collector" zcu104 "$out/route"
```

The preview prints two Vivado commands. Append `--run` to the `route.py`
command to implement the design and reopen its checkpoint. Use `--repeat 2`
with another output directory for the second run. For exports marked
`zstd` encoder or decoder, supply `--cores /path/to/cores` and an output
directory outside the repository; see [core setup](../../SETUP.md#external-zstandard-cores).

Check `route/design_4.0ns_summary.csv` and `audit/design_post_route_audit.csv`
for matching, nonnegative setup and hold slack, one clock and no DRC errors
or critical warnings. Compare `route/design_4.0ns_post_route_util.rpt`
with the resource columns in the matching reference row.
