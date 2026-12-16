# ReMoZ

ReMoZ is a Chisel library for building scientific data compressors on FPGAs.
A compressor connects reusable modules for tasks such as prediction, bit
packing and buffering. Its controller decides when each stage runs and
how to assemble the encoded frame.

The library includes **149 module types** and **19 encoder/decoder families**
across **65 codec and datatype combinations**.

## Repository guide

| Directory | What you'll find |
| --- | --- |
| [examples/](examples/README.md) | Encode and decode a small array, connect two stages or define a new record type. |
| [library/](library/README.md) | Find a module by function, inspect its ports and run its tests. |
| [compressors/](compressors/README.md) | Choose a codec and datatype, then find the encoder and decoder. |
| [tools/](tools/README.md) | Build the library, run tests, compare configurations and export Verilog. |
| [project/](project/build.properties) | The sbt version for opening [build.sbt](build.sbt) in an IDE. |
| [artifact_evaluation/](artifact_evaluation/README.md) | Check the FPGA 2027 results or run individual experiments. [Zenodo archive (v1.0.0)](https://doi.org/10.5281/zenodo.25282102) |

## Getting started

On Linux, use Python 3.10+, JDK 17, Bash, GNU Make, a C++17 compiler and
Verilator 5. Run these commands from the repository root. The smoke tests
do not need sbt, Vivado or an FPGA.

```bash
export REMOZ_WORK="$HOME/remoz-work"
python3 -B tools/remoz.py deps --download
python3 -B tools/remoz.py build
python3 -B tools/remoz.py smoke
```

Expect two passing tests. The first collects samples into blocks. The second
checks the encoded bytes against a software reference and prints:

```text
Restored: 0, 7, 0, 0, 12, 0, 0, 0
```

Next, [change the samples or block size](examples/README.md#sparse-map-round-trip).
Keep `REMOZ_WORK` set for later commands. Without it the tools use
`.work/` in the checkout. See [offline builds and outputs](tools/README.md#build-and-output-directories).

## License and acknowledgment

ReMoZ is part of the [SZ compression framework](https://github.com/szcompressor).
The [BSD 3-Clause License](LICENSE) covers ReMoZ's original software and
FPGA design sources.
[HardFloat](library/common/hardfloat/) is distributed under its
[own license](library/common/hardfloat/LICENSE).

This product includes software produced by UChicago Argonne, LLC under
Contract No. DE-AC02-06CH11357 with the Department of Energy.
