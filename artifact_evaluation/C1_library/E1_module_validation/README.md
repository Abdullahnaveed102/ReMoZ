# C1.E1 · Module validation

**Table 1.** Count distinct [public module types](../../../library/modules.csv)
and categories. Exercise a block collector with both full and partial blocks.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C1.E1
```

Expect 149 types in eight categories and one passing collector test.
The [test index](../../../library/tests.csv) lists 424 cases with
`inputs=built-in`. See the [column guide](../../../library/README.md#read-the-test-index).
To run all 424:

```bash
python3 artifact_evaluation/run.py C1.E1 --full --jobs 2
```

Check `C1/E1/modules/report.json` for 424 passes, zero failures and three
external HPEZ cases listed separately. Allow seconds for the collector
or about 12 minutes for the regression with two workers, excluding compilation.
