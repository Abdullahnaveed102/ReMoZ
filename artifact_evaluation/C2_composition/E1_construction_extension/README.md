# C2.E1 · Compressor construction and extension

**Figure 2, Table 2 and §6.2.** Test a connected sparse-map encoder and
inverse, a tagged XOR transform, signed variable-length coding and the
lifetime of state shared by pipeline stages.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C2.E1
```

Allow 1–2 minutes. In `C2/E1/`, check:

- `spm.log`: the [example](../../../examples/src/test/scala/SpmConstructionExampleSpec.scala)
  encodes seven UInt16 samples in four-sample blocks. The 28-byte frame
  decodes to `0, 3, 0, 8, 0, 0, 5`.
- `studies/report.json`: 11 extension and 25 lifetime tests pass.
  In `studies/lifetime.log` early release stops BOL1 at 6 of 18 bytes;
  both fault-free controls emit all 18.

The [inventory](../../../compressors/profiles.csv) spans 19 families and
65 codec/datatype configurations. Add `--full --jobs 2` to exercise all
19 families and 45 typed pairs (about 25 minutes). See `codecs/report.json`
and `typed/report.json`. MGARD, SZ3 and HPEZ include stage-level tests;
SPERR uses a synthetic tile. See [external cores](../../SETUP.md#external-zstandard-cores)
for the separate Zstandard checks.
