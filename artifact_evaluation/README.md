# ReMoZ artifact evaluation

**ReMoZ: Composing Scientific Data Compressors from Reusable FPGA Modules** · FPGA 2027

| Paper contribution | What to verify | Evidence |
| --- | --- | --- |
| [1. Reusable modules](#1-reusable-modules) | Library coverage, reuse and interface contracts | Tables 1–3, Figure 3, §§6.1–6.2 |
| [2. Compressor construction](#2-compressor-construction) | Composition, extension and state ownership | §§6.2 and 6.6, Tables 6–7 |
| [3. Implementation tradeoffs](#3-implementation-tradeoffs) | Scheduling, resource costs and cross-family optimizations | §§6.3–6.5 and 6.7, Figures 4–7, Tables 4–5 |

The checks below run without an FPGA. **Replay** recalculates reported results
from archived measurements. **Simulation** runs the supplied implementation.
New simulations do not measure U280 board throughput.

## Environment setup

Run all commands from the [repository root](../README.md). Use a fresh output
directory for each run. The optional steps below list their additional inputs.

1. **Replay:** Python 3.10 or later, standard library only.
2. **Simulation:** Linux, JDK 17, Bash, GNU Make, a C++ compiler and Verilator 5.
   Each JVM can use up to 8 GiB of heap. Start with one worker on a laptop.
3. **Dependencies:** use the commands below or substitute
   `--mirror /path/to/maven2` for `--download` with an offline Maven mirror.

```bash
python3 -B tools/remoz.py deps --download
python3 -B tools/remoz.py build
python3 -B tools/remoz.py smoke
```

Expect two passing tests. For replay alone, skip these build commands.

## 1. Reusable modules

**Step 1. Check the inventories and recalculate the paper results.**

```bash
python3 -B artifact_evaluation/scripts/checks.py
python3 -B artifact_evaluation/scripts/replay.py
```

Expect 11 checks to pass. Compare the output with the
[module index](../library/modules.csv), [profiles](../compressors/profiles.csv)
and [reuse records](results/reuse.csv). Expect 149 public types in eight
categories and 65 configurations across 19 families. The representative
compositions instantiate 120 types, including 48 used by multiple families.
These counts refer to distinct
implementations, not hardware instances.

**Step 2. Simulate a module.**

```bash
python3 -B tools/check_modules.py --filter 'BlockCollectorSpec$' --output .work/collector-tests
```

Inspect `.work/collector-tests/report.json`. The [collector test](../library/src/test/scala/blocking/BlockCollectorSpec.scala)
checks a full block and a short final block under backpressure.

## 2. Compressor construction

**Step 1. Check interface compatibility and behavior.**

```bash
python3 -B artifact_evaluation/scripts/experiments.py .work/studies
```

The runner compiles the [study sources](experiments/src/) separately from the
standard build. Expect four `PASS` lines and a total of 155 tests in four groups.
Inspect `.work/studies/report.json` and the corresponding logs:

| Log | Tests | What to check |
| --- | ---: | --- |
| `interfaces.log` | 116 | Compare accepted and rejected connections with the structured-Chisel baseline. Look for matching bytes, metadata and transfer traces. |
| `extension.log` | 11 | Follow the tagged XOR extension, signed variable-length codec and multiplier substitution. |
| `lifetime.log` | 25 | Compare normal execution with early release of the raw store. The controls emit 18 bytes; the faulty runs stop at six and trigger the monitor. |
| `dispatch.log` | 3 | Compare serialized, streamed and fused ALP schedules under stalls. |

The [connection inventory](results/graphs.csv) covers 35 direct connections
in 15 selected graphs. The lifetime test illustrates why compatible ports
alone cannot establish correct state ownership.

**Step 2. Check complete codecs and emit a hardware implementation.**

```bash
python3 -B tools/check_codecs.py .work/codecs --codec spm --codec boh --jobs 2
python3 -B tools/emit.py spm:uint16:encoder .work/spm-rtl
```

Expect four sparse-map tests and three block-offset Huffman tests to pass.
Open `.work/spm-rtl/report.json` to locate the generated encoder.
The [signed variable-length example](../compressors/src/main/scala/shared/signedvarint/SignedVarIntCodec.scala)
shows how to combine existing operations in a new codec.

## 3. Implementation tradeoffs

**Step 1. Compare schedules.** Inspect `.work/studies/dispatch.log` from
Contribution 2. To run just this group and print the archived comparisons:

```bash
python3 -B artifact_evaluation/scripts/experiments.py .work/dispatch --case dispatch
python3 -B artifact_evaluation/scripts/replay.py
```

Expect three protocol tests to pass. Compare the [cycle counts](results/alp_schedule.csv)
and [U280 rates](results/alp_board.csv) separately. On continuous 4,096-value
ALP-RD frames, streaming saves 8,192 cycles in each direction and finishes
four cycles behind fusion. All four measured resident throughput comparisons
are within 1.1% of fusion.

**Step 2. Check the remaining comparisons.** Match the replay output to the
following records. Board rates use original-data MB/s; keep HBM-resident
and PCIe-inclusive measurements separate.

| Paper location | Records in [results/](results/) | Expected result |
| --- | --- | --- |
| §6.4 | `module_routes.csv`, `representative_routes.csv`, `typed_routes.csv` | 149 public types meet 250 MHz on each target. Codec timing is recorded separately by configuration. |
| §§6.4–6.5 | `fifo.csv`, `multiply.csv`, `alp_arithmetic.csv`, `divider_board.csv` | 1.49× and 30.52× module batch speedups; 1.34–2.38× resident application speedups. |
| §6.5 | `prefetch.csv` | LZ4 and Snappy inverse cycles fall by 8.28% and 4.57% in RTL simulation. |
| §6.6 | `bol1.csv`, `szp.csv`, `szp_board.csv` | BOL1 codes 1,764 of 1,792 blocks numerically. SZp ratios are 1.779×, 2.223× and 2.709×. |
| §6.7 | `selection_totals.csv`, `selection_controls.csv` | 64 archived decisions and 132 controls, including 12 that return no recommendation. |

The [source map](../compressors/tops.csv) identifies representative top-level
files that have changed since the paper. New runs characterize the supplied
code. The archived tables retain the original measurements, including U280
results at 200 MHz for SZp and 250 MHz for the other board experiments.
Restricted detector data and individual windows are not included.

## Additional experiments

<details>
<summary>Run the full test and export lists</summary>

```bash
python3 -B tools/check_modules.py --output .work/modules --jobs 2
python3 -B tools/check_codecs.py .work/all-codecs --jobs 2
python3 -B tools/check_typed.py .work/typed --jobs 2
python3 -B tools/emit.py all .work/rtl --jobs 2
```

- **Modules:** 424 portable tests; three more with the HPEZ reference trace.
- **Compressors:** [selected suites](../tools/check_codecs.py) cover 19 families.
  MGARD checks raw indices, SZ3 checks staged streams, HPEZ checks prediction
  and SPERR uses a synthetic tile. These are not all complete file tests.
- **Datatypes:** 45 typed encoder/decoder pairs run independently of external
  cores. The SZ3 FP32 file test below covers the remaining pair.
- **Exports:** 149 modules and 130 codec directions. Each successful export
  identifies one matching Verilog top. Linking is a separate step.

For optional fixture tests set `REMOZ_HPEZ_TRACE` to the Q2 reference CSV,
`REMOZ_SPERR_INPUT` to a 16×16 FP32 tile and `REMOZ_SPERR_GOLDEN` to the
directory containing `official_16x16_pwe_0p01.sperr` and
`official_16x16_pwe_0p01.reconstructed.f32`. Use absolute paths to authorized
copies. The [runner](../tools/remoz.py) validates the inputs.

</details>

<details>
<summary>Verify public scientific data (§6.6)</summary>

Obtain the three archives listed in [fields.json](datasets/fields.json) and
retain their original filenames outside the repository. Use Python 3.10+:

```bash
python3 -B artifact_evaluation/datasets/prepare.py /path/to/archives
python3 -B artifact_evaluation/scripts/public_frames.py /path/to/archives
```

The first command checks file identity, shape, datatype and the exact
4,096-value windows. The second checks 24 SZp and 28 BOL1 software round
trips against recorded bytes, reconstructed words and numerical bounds.
It does not measure RTL cycles or board throughput.

</details>

### External Zstandard cores

<details>
<summary>Check the external dependencies and simulate SZ3 FP32</summary>

Use a private directory containing `encoder/` and `decoder/` with the
[expected Verilog and ROM files](hls/expected.json). The first command uses
Python only. The second requires the export list above and Vivado Simulator
2025.2 with `xvlog`, `xelab` and `xsim` on the path.

```bash
python3 -B artifact_evaluation/scripts/check_hls.py /path/to/cores
python3 -B artifact_evaluation/scripts/check_hls.py /path/to/cores --rtl .work/rtl --output .work/hls
```

Expect 309 encoder files and 168 decoder files. The second command elaborates
both directions of SZ3 FP32, SZ3 SInt32, MGARD and HPEZ. Only the
[SZ3 FP32 testbench](hls/sz3_fp32_tb.sv) runs a simulation: five synthetic
frames, 4,290 samples, resets and stalls. Keep generated ROM copies private.

</details>

<details>
<summary>Route a standalone module on ZCU104</summary>

Use Vivado 2023.2 with ZCU104 device support. The example runs out of
context at a 4 ns clock period. Start from the repository root in a clean
shell; the Tcl script also reads Verilog next to the specified top.

```bash
python3 -B tools/emit.py module:BlockCollector .work/collector-rtl
root="$PWD"
rtl="$root/.work/collector-rtl/module-BlockCollector/build/reusable_characterization/block_collector_uint16x64/BlockCollector.v"
scripts="$root/artifact_evaluation/physical"
mkdir .work/route-example
(
  set -e
  cd .work/route-example
  unset MODULAR_ADDITIONAL_VERILOG_DIRS
  vivado -mode batch -source "$scripts/run_ooc_timing.tcl" -tclargs collector "$rtl" 4.0 "$PWD/route" BlockCollector xczu7ev-ffvc1156-2-e
  vivado -mode batch -source "$scripts/audit_post_route_checkpoint.tcl" -tclargs "$PWD/route/collector_4.0ns_post_route.dcp" "$PWD/audit" collector
)
```

Inspect `route/collector_4.0ns_summary.csv` and
`audit/collector_post_route_audit.csv` under `.work/route-example/`.
Check that all routable nets are routed, one clock is present, setup and
hold slack are nonnegative and no design rule errors remain. Review warnings.
The [archived results](results/module_routes.csv) use Vivado 2023.2 for U280
and ZCU104 and 2025.2 for V80.

</details>
