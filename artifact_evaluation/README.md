# ReMoZ artifact evaluation

[ReMoZ: Composing Scientific Data Compressors from Reusable FPGA Modules](../README.md) · FPGA 2027, paper 160

Run from the repository root. **Replay** needs only Python 3.10+ and
checks the inventories and saved measurements for all nine experiments:

```bash
python3 artifact_evaluation/run.py all --replay
```

For **new simulations**, follow the [setup guide](SETUP.md#simulation).
No FPGA is required. Board throughput and routing results come from the
supplied tables; [running Vivado](C3_evaluation/E2_fpga_implementation/README.md#optional-vivado-run)
is a separate step.

## Experiments

| Contribution | E1 | E2 | E3 |
| --- | --- | --- | --- |
| [C1 · Library](C1_library/) | [Module validation](C1_library/E1_module_validation/) | [Interface compatibility](C1_library/E2_interface_compatibility/) | [Module reuse](C1_library/E3_module_reuse/) |
| [C2 · Composition](C2_composition/) | [Construction and extension](C2_composition/E1_construction_extension/) | [Numerical correctness](C2_composition/E2_numerical_correctness/) | [Compressor selection](C2_composition/E3_compressor_selection/) |
| [C3 · Evaluation](C3_evaluation/) | [Modularity and scheduling](C3_evaluation/E1_modularity_scheduling/) | [FPGA implementation](C3_evaluation/E2_fpga_implementation/) | [Shared optimization](C3_evaluation/E3_shared_optimization/) |

Choose a contribution, one experiment or all three contributions with
[public inputs](SETUP.md#public-inputs):

```bash
python3 artifact_evaluation/run.py C1
python3 artifact_evaluation/run.py C3.E2
python3 artifact_evaluation/run.py all --jobs 2 --archives /path/to/archives
```

Allow 15–20 minutes after setup for all three contributions with two workers.
Omit `--archives` to use generated inputs for ALP and skip the 52 public
round trips in C2.E2. Add `--full` for the longer module, codec and datatype
regressions in C1.E1 and C2.E1.

## Reading the results

Each run prints its results directory. The default is `.work/ae/run-*/`
or `$REMOZ_WORK/ae/run-*/` with an external workspace. Each experiment
writes a summary (e.g., `C3/E2/summary.csv`) with expected and observed
values, method and status. Logs and measurements are beside the summary.
Use `--output PATH` to name a new directory under `.work/` or outside
the repository. Reference CSVs stay unchanged.

- **Inventory** counts source entries. **RTL census**, **Software** and
  **Simulation** describe checks executed on this checkout.
- **Replay** checks saved measurements.
- **SKIP** identifies a missing optional input. A failed check stops the
  run with a nonzero exit code.

See [support/](support/) for the experiment sources and tools.
