# Command-line tools

Start with the [build and smoke test](../README.md#getting-started).
Run commands from the repository root. To [compare configurations](#select-a-configuration)
you only need Python 3.10+.

## Build and output directories

`remoz.py` uses Scala 2.13.10, Chisel 3.5.6 and ChiselTest 0.5.6.
For an offline build, replace `deps --download` with
`deps --mirror /path/to/maven2`. Both use [dependencies.lock](dependencies.lock).
Rerun `build` after changing Scala sources.

The default workspace is `.work/`. Set `REMOZ_WORK` to an absolute path
before fetching dependencies to put it elsewhere. Keep the same setting
for subsequent commands.

| Path in the workspace | What to keep |
| --- | --- |
| `jars/`, `classes/` | Keep for faster builds. Recreate with `deps` and `build`. |
| `run-*/` | Private simulation directories. Remove after tests finish if you no longer need traces. |
| `ae/run-*/` | Experiment summaries, logs and generated files. Save any runs you want to compare. |

## Run tests

Copy a module name from [modules.csv](../library/modules.csv) or a codec
from [profiles.csv](../compressors/profiles.csv). Use a new directory for
each report:

```bash
out="${REMOZ_WORK:-.work}"
python3 -B tools/check_modules.py --module BlockCollector --output "$out/block-test"
python3 -B tools/check_typed.py "$out/typed-test" --codec streamvbyte
```

The first command runs one [module suite](../library/README.md#read-the-test-index).
The second checks Stream VByte with 32-bit unsigned integers. Each writes a
log and `report.json`. For the representative profile of a codec, use
[check_codecs.py](../compressors/README.md#test-one-family).

## Select a configuration

```bash
python3 -B tools/recommend.py uint16 --device u280 --max-luts 20000 --modules
python3 -B tools/recommend.py uint16 --device v80 --error 1 --demo
```

The first command ranks pairs by the sum of separately routed encoder and
decoder LUT counts. This is not a fit check for an integrated design.
The second ranks software models by encoded size, allowing an absolute
error of one. Replace `--demo` with `--sample FILE` for 1–4,096 little-endian
integers of the specified type. Neither command needs a build.

## Export Verilog

Copy the `id` from [emitters.csv](emitters.csv). The first 130 rows pair
each encoder with its decoder. The remaining 149 follow the module index.
`top` names the Verilog module; the tool supplies the Scala entry point
(`entry`) and its arguments (`args`) automatically.

```bash
out="${REMOZ_WORK:-.work}"
python3 -B tools/emit.py module:BlockCollector "$out/block-rtl"
python3 -B tools/emit.py spm:uint16:encoder "$out/spm-rtl"
```

Use a new directory for each export. Its `report.json` lists the top module
and the matching Verilog file.
