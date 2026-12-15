# Hardware modules

Start with [modules.csv](modules.csv). Each row describes one public module.
The 149 modules are sorted by category and then by name.

| Category | Types | Typical operation |
| --- | ---: | --- |
| [bitstream-entropy](src/main/scala/coding/) | 42 | Pack bits or encode Huffman symbols |
| [block-scheduling](src/main/scala/blocking/) | 3 | Collect samples into blocks or expand them |
| [format-encapsulation](src/main/scala/formats/) | 2 | Join or split counted byte sections |
| [interface-adapter](src/main/scala/adapters/) | 30 | Convert sample types, bytes and words |
| [prediction-statistics](src/main/scala/prediction/) | 14 | Predict values or find a block minimum |
| [protocol-controller](src/main/scala/protocol/) | 8 | Schedule stages or check error bounds |
| [quantization-transform](src/main/scala/quantization/) | 30 | Quantize values or perform floating-point arithmetic |
| [storage-buffering](src/main/scala/storage/) | 20 | Buffer transfers or store blocks for later reads |

The links open the main source folders. For a specific module, follow
`source` from the repository root. Use `scala_class` for imports and
`test_suites` to find the corresponding `suite` in [tests.csv](tests.csv).
A semicolon separates multiple suites or categories.

## Run one module

After [building](../README.md#getting-started), run from the repository root:

```bash
python3 -B tools/check_modules.py --module BlockCollector --output "${REMOZ_WORK:-.work}/collector-test"
```

[BlockCollector](src/main/scala/blocking/BlockCollector.scala) groups incoming
samples. Its [test](src/test/scala/blocking/BlockCollectorSpec.scala) checks
a full block and a short final block while the receiver stalls. Expect
`Passed: 1`. Use a new output directory for each run.

## Read the test index

Each row is one test case. A suite is a Scala class that groups related cases.
If two modules share a suite, selecting either runs all its available cases.

| Column | Meaning |
| --- | --- |
| `category` | Functions covered by the suite |
| `suite` | Fully qualified ScalaTest class |
| `test` | Exact case name accepted by `tools/remoz.py test` with `--only` |
| `run_mode` | `grouped` runs cases from one suite together; `isolated` starts a separate process for each case |
| `inputs` | `built-in` for 424 portable cases; three require an external `HPEZ trace` |
| `source` | Scala file that defines the suite |

The runner lists the three external cases separately unless you set
`REMOZ_HPEZ_TRACE` to the reference trace file.

For a new connection, see the [scalar types](common/src/main/scala/api/),
[interface definitions](common/src/main/scala/manifest/) and
[worked examples](../examples/README.md#connect-or-extend-a-module).
