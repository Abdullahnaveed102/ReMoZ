# C3 · Hardware characterization and optimization

How do scheduling, implementation choices and shared optimizations affect
cycle counts, FPGA resources and delivered throughput?

| Experiment | Paper | Check |
| --- | --- | --- |
| [E1 · Modularity and scheduling](E1_modularity_scheduling/) | Figs. 4–5, Table 4, §6.3 | Compare serialized, streamed and fused pipelines. |
| [E2 · FPGA implementation](E2_fpga_implementation/) | Fig. 6, §6.4 | Measure module cycles and verify three-target timing and resources. |
| [E3 · Shared optimization](E3_shared_optimization/) | Fig. 7, Table 5, §6.5 | Check arithmetic and storage changes across codecs. |

After [setup](../SETUP.md), run `python3 artifact_evaluation/run.py C3 --jobs 2`
from the repository root. Add `--archives /path/to/archives` for CESM and
Hurricane. Simulations run locally; routing and U280 measurements are read
from the supplied CSVs.
