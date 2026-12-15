# C1 · Reusable FPGA compression library

Which operations are available, which connections are legal, and how much
of the library do the compressors share?

| Experiment | Paper | Check |
| --- | --- | --- |
| [E1 · Module validation](E1_module_validation/) | Table 1 | Count public types and exercise a module. |
| [E2 · Interface compatibility](E2_interface_compatibility/) | Table 3, §6.2 | Test legal connections and mismatched declarations. |
| [E3 · Module reuse](E3_module_reuse/) | Fig. 3, §6.1 | Count reachable instances in generated Verilog. |

After [setup](../SETUP.md), run `python3 artifact_evaluation/run.py C1`
from the repository root. Add `--full` for the 424-test module regression.
