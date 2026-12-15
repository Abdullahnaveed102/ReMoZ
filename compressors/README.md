# Compressors

A configuration pairs a codec with a datatype. For example, `spm` with
`uint16` encodes blocks of unsigned 16-bit samples. The [encoder](src/main/scala/spm/SparseMapSimpleIntCompressor.scala)
chooses raw samples or a bitmap with nonzero values. The [decoder](src/main/scala/spm/SparseMapSimpleIntDecompressor.scala)
restores the original sequence.

## Find a configuration

| File | How to use it |
| --- | --- |
| [profiles.csv](profiles.csv) | Filter the 65 configurations by `codec` and `datatype`. Check `fidelity` for exact or error-bounded reconstruction and `scope` for format and capacity limits. |
| [tops.csv](tops.csv) | Find the top-level Scala class and source file for each direction of the 19 representative configurations. |
| [emitters.csv](../tools/emitters.csv) | Choose a [Verilog export](../tools/README.md#export-verilog) for any configuration, e.g. `spm:uint16:encoder`. |

Each family has one `representative` profile. The other 46 configurations
are marked `typed` and use additional datatypes. Browse the same codec folder
under [implementations](src/main/scala/) and [tests](src/test/scala/).
[shared/](src/main/scala/shared/) contains helpers used across codecs.

## Test one family

After [building](../README.md#getting-started), run from the repository root:

```bash
python3 -B tools/check_codecs.py "${REMOZ_WORK:-.work}/spm-test" --codec spm
```

Expect four [SPM tests](src/test/scala/spm/SparseMapSimpleIntCodecSpec.scala)
to pass, including a malformed bitmap check. Use a new directory for each
run. It contains the suite log and `report.json`.

To change the input, try the [sparse-map example](../examples/README.md#sparse-map-round-trip).
For other datatypes, see [typed tests](../tools/README.md#run-tests).
The portable SZ3, HPEZ and MGARD tests exercise individual stages.
Complete file compression requires
[external Zstandard cores](../artifact_evaluation/SETUP.md#external-zstandard-cores).
