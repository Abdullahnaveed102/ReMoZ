# ReMoZ evaluation setup

Run commands from the [repository root](../). No FPGA, Vivado installation
or third-party Python packages are needed for the portable workflow.

| Task | Requirements |
| --- | --- |
| Inventory, archived results and C2.E3 | Python 3.10+ (standard library) |
| Simulation and RTL generation | Linux, JDK 17, Bash, GNU Make, C++17 and Verilator 5 (tested with 5.020) |
| Public-input runs | [Three archives](#public-inputs) outside the repository |
| Optional implementation | Vivado with the device support listed in [C3.E2](C3_evaluation/E2_fpga_implementation/) |

The default workspace is `.work/`. To keep the checkout clean, run
`export REMOZ_WORK="$HOME/remoz-work"` before setup and keep that setting
for all commands. See [workspace contents](../tools/README.md#build-and-output-directories).

Check the Python installation and local files first:

```bash
python3 --version
python3 -B artifact_evaluation/support/scripts/checks.py
```

Expect `OK`. To review the CSVs without compiling, run
`python3 artifact_evaluation/run.py all --replay`.

## Simulation

Make sure `java`, `make`, `g++` and `verilator` are on `PATH`. Allow 8 GiB
of Java heap per worker, plus space for the compiler and simulator. Start
with one worker; `--jobs 2` runs independent cases in parallel.

```bash
java -version
verilator --version
python3 -B tools/remoz.py deps --download
python3 -B tools/remoz.py build
python3 -B tools/remoz.py smoke
```

Expect 38 verified Maven dependencies and two passing tests. The build
uses Scala 2.13.10, Chisel 3.5.6 and ChiselTest 0.5.6 without sbt.
Experiment sources compile separately on first use.
For an offline build replace `--download` with `--mirror /path/to/maven2`.
Versions and SHA-256 hashes are in [dependencies.lock](../tools/dependencies.lock).

## Public inputs

Download the three `source_url` files in [fields.json](support/datasets/fields.json)
without renaming or extracting them. Keep the archives in one directory:

```bash
data=/path/to/archives
python3 -B artifact_evaluation/support/datasets/prepare.py "$data"
python3 artifact_evaluation/run.py C2.E2 --archives "$data"
python3 artifact_evaluation/run.py C3.E1 --archives "$data"
```

Expect eight verified FP32 views. The loader checks archive and field hashes,
dimensions, little-endian binary32 layout, and centered 4,096-value windows.
The public runs use EXAALT, CESM and Hurricane. Restricted XPCS inputs are
not distributed or required.

## External Zstandard cores

Only the complete SZ3, HPEZ and MGARD paths need these cores. With an
authorized copy, place the `encoder/` and `decoder/` directories outside the
repository. [expected.json](support/hls/expected.json) identifies the files.

```bash
python3 -B artifact_evaluation/support/scripts/check_hls.py /path/to/cores
```

Expect 309 encoder and 168 decoder files. For the optional Vivado Simulator
2025.2 check, use new output paths after the simulation setup:

```bash
out="${REMOZ_WORK:-.work}"
python3 -B tools/emit.py codecs "$out/rtl" --jobs 2
python3 -B artifact_evaluation/support/scripts/check_hls.py /path/to/cores --rtl "$out/rtl" --output "$out/hls"
```

Both directions of SZ3 FP32, SZ3 SInt32, MGARD and HPEZ elaborate. The
SZ3 FP32 simulation checks five frames and 4,290 samples.
