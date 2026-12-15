"""Repository paths and the reference tables for each paper experiment."""
from pathlib import Path

SUPPORT = Path(__file__).resolve().parents[1]
AE = SUPPORT.parent
ROOT = AE.parent

EXPERIMENTS = {
    "C1.E1": AE / "C1_library/E1_module_validation",
    "C1.E2": AE / "C1_library/E2_interface_compatibility",
    "C1.E3": AE / "C1_library/E3_module_reuse",
    "C2.E1": AE / "C2_composition/E1_construction_extension",
    "C2.E2": AE / "C2_composition/E2_numerical_correctness",
    "C2.E3": AE / "C2_composition/E3_compressor_selection",
    "C3.E1": AE / "C3_evaluation/E1_modularity_scheduling",
    "C3.E2": AE / "C3_evaluation/E2_fpga_implementation",
    "C3.E3": AE / "C3_evaluation/E3_shared_optimization",
}


def reference(name):
    """Resolve an archived table only inside the experiment folders."""
    matches = [path for folder in EXPERIMENTS.values()
               for path in (folder / f"{name}.csv", folder / "routing" / f"{name}.csv")
               if path.is_file()]
    if len(matches) != 1:
        raise ValueError(f"Expected one reference table for {name}, found {len(matches)}")
    return matches[0]
