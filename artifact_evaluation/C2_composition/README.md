# C2 · Compressor composition and extension

How do developers combine modules, check numerical behavior and choose
a compressor for a workload?

| Experiment | Paper | Check |
| --- | --- | --- |
| [E1 · Construction and extension](E1_construction_extension/) | Fig. 2, Table 2, §6.2 | Connect an encoder and inverse, extend the library and test state ownership. |
| [E2 · Numerical correctness](E2_numerical_correctness/) | Tables 6–7, §6.6 | Compare public frames with software and exact error bounds. |
| [E3 · Compressor selection](E3_compressor_selection/) | §6.7 | Recalculate rankings under fidelity and resource constraints. |

After [setup](../SETUP.md), run `python3 artifact_evaluation/run.py C2 --archives /path/to/archives`
from the repository root. Without the archives, E2 checks the saved tables only.
