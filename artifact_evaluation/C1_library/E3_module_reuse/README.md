# C1.E3 · Module reuse

**Figure 3 and §6.1.** Generate Verilog for the [38 representative tops](../../../compressors/tops.csv).
Count a public type once per family, even if both directions instantiate it.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C1.E3 --jobs 2
```

Allow 1–3 minutes. Compare `C1/E3/reuse/instances.csv` with the
[paper census](reuse.csv). Filter by `codec_id` and `direction` to see each
instance. A `source_type` used by two or more distinct codecs is shared.

Both use 120 of 149 types. The paper reports
48 shared types; the release has 49 because SZp and SZx now share BOL1's
exact-error checker. SZp also uses binary32 instead of binary64 division.
`C1/E3/reuse/report.json` lists the added and removed type/family pairs.
