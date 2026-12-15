# C2.E2 · Numerical correctness

**Tables 6–7 and §6.6.** Compare encoder bytes and decoded FP32 words with
software references and check reconstruction error using exact arithmetic.

After [simulation setup](../../SETUP.md#simulation) and [input verification](../../SETUP.md#public-inputs),
run from the repository root:

```bash
python3 artifact_evaluation/run.py C2.E2 --archives /path/to/archives
```

Allow 1–3 minutes. Inspect `C2/E2/frames/frames.csv` and `C2/E2/frames.log`.

| Codec | Expected round trips | Aggregate ratios | Reference |
| --- | --- | --- | --- |
| BOL1 | 7 fields × 4 bounds = 28 | 1.884–4.550× | [Frames](bol1_frames.csv), [cycle totals and block choices](bol1.csv) |
| SZp | 8 views × 3 tolerances = 24 | 1.779–2.709× | [Precision, byte counts and errors](szp.csv) |

All 52 frames must match. Sum BOL1's frame sizes at each bound and compare
with `encoded_bytes`. The cycle totals must also agree at each bound.
For SZp, raise 2 to `precision_exponent` to get the encoded precision
(e.g., −14 gives 2⁻¹⁴). Check that `max_error` exceeds neither this
precision nor the requested tolerance. [U280 rates](szp_board.csv) are
replayed at 200 MHz.

For software only, run `python3 -B artifact_evaluation/support/scripts/public_frames.py /path/to/archives`.
