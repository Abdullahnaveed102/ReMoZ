# ReMoZ

ReMoZ is a Chisel library for building scientific data compressors on FPGAs.
Its 149 reusable module types implement operations such as blocking, prediction,
quantization and entropy coding. The repository includes encoders and decoders
for 19 compressor families across 65 codec and datatype configurations.

## Repository structure

| Directory | Contents |
| --- | --- |
| [library/](library/) | [Hardware modules](library/src/main/scala/), [tests](library/src/test/scala/) and [shared data types and contracts](library/common/src/main/scala/). |
| [compressors/](compressors/) | [Encoder and decoder implementations](compressors/src/main/scala/) and [tests by family](compressors/src/test/scala/). |
| [examples/](examples/) | A [sparse-map round trip](examples/src/test/scala/SpmConstructionExampleSpec.scala) and a [custom tagged record and transform](examples/src/main/scala/ContributorTaggedXor.scala). |
| [tools/](tools/) | Command-line tools for building, running tests, selecting a configuration and generating Verilog. |
| [project/](project/) | sbt version settings for the [Scala build](build.sbt). |
| [artifact_evaluation/](artifact_evaluation/README.md) | Experiments, reference models and measurements from the FPGA 2027 paper. Not required to build the library. |

## Getting started

Use Linux with Python 3.10 or later, JDK 17, Bash, GNU Make, a C++ compiler
and Verilator 5. Run the following commands from the repository root.
The command-line build uses Scala 2.13.10, Chisel 3.5.6 and ChiselTest 0.5.6.
It does not require sbt, FPGA tools or a board.

```bash
python3 -B tools/remoz.py deps --download
python3 -B tools/remoz.py build
python3 -B tools/remoz.py smoke
```

Both tests should pass. The first collects samples into blocks. The second
encodes eight UInt16 values, compares the bytes with a software reference
and checks that the decoder reconstructs the input.

For an offline build, replace `--download` with `--mirror /path/to/maven2`.
Dependencies and compiled classes are cached in `.work/`. To use another
location, set `REMOZ_WORK` to an absolute path before the first command.
Rerun `build` after changing Scala sources.

## Using the library

### Build a pipeline

Start with the [module index](library/modules.csv). Each entry gives the Scala
package, implementation and test suite. The [composition examples](examples/src/main/scala/NativeContractCompositionExamples.scala)
show how to bind a module's interface to its ports and connect compatible
stages. The parent controller supplies configuration, schedules transfers
and releases shared storage after the last consumer finishes.

### Simulate a compressor

The [sparse-map encoder](compressors/src/main/scala/spm/SparseMapSimpleIntCompressor.scala)
stores each block as raw samples or a bitmap followed by its nonzero values.
The [example](examples/src/test/scala/SpmConstructionExampleSpec.scala) connects
the encoder to its [decoder](compressors/src/main/scala/spm/SparseMapSimpleIntDecompressor.scala).
To exercise a short final block, supply seven samples and a block size of four:

```bash
REMOZ_SPM_WORDS=0,3,0,8,0,0,5 REMOZ_SPM_BLOCK=4 python3 -B tools/remoz.py smoke
```

The example prints the 28-byte frame and `Restored: 0, 3, 0, 8, 0, 0, 5`.
It accepts 1–256 unsigned 16-bit samples and block sizes of 1–8.

### Select a configuration

```bash
python3 -B tools/recommend.py uint16 --device u280 --max-luts 20000 --modules
python3 -B tools/recommend.py uint16 --device v80 --error 1 --demo
```

The first command ranks eligible encoder/decoder pairs by their combined LUT
count and lists representative modules. These costs come from separate
implementations. The second ranks the supported software models by encoded
size for a synthetic sample, allowing an absolute error of one. Replace
`--demo` with `--sample FILE` to use 1–4,096 little-endian integers.

### Generate Verilog

```bash
python3 -B tools/emit.py module:BlockCollector .work/collector
python3 -B tools/emit.py spm:uint16:encoder .work/spm-encoder
```

Use a new directory for each export. Its `report.json` identifies the generated
top and Verilog path. See the [compressor profiles](compressors/profiles.csv)
and [export targets](tools/emitters.csv).
The complete SZ3, HPEZ and MGARD file paths require
[external Zstandard cores](artifact_evaluation/README.md#external-zstandard-cores).
