# C1.E2 · Interface compatibility

**Table 3 and §6.2.** Compare the ReMoZ and structured-Chisel checks on
legal profiles, incompatible declarations and interface changes. Runtime
oracles also test incorrect implementations with legal declarations.

From the repository root after [simulation setup](../../SETUP.md#simulation):

```bash
python3 artifact_evaluation/run.py C1.E2
```

Expect 116 passing tests in `C1/E2/studies/interfaces.log`, including
rejection of the 18 fault/profile combinations by both methods. Allow
about 2–4 minutes after compilation.

Each row of [graphs.csv](graphs.csv) describes one composition scope.
`edges` counts direct connections (35 across 15 scopes). `parent_owned`
counts ports managed by the controller. A zero in `edges` means the
controller manages all the ports in that scope.
