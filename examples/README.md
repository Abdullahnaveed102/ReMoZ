# Examples

[Build ReMoZ](../README.md#getting-started) first. Run the commands below
from the repository root. The [hardware](src/main/scala/) defines the
connections. The [tests](src/test/scala/) supply inputs and check outputs.

## Sparse-map round trip

Change the smoke test to use seven samples in blocks of four. The last
block contains only three samples.

```bash
REMOZ_SPM_WORDS=0,3,0,8,0,0,5 REMOZ_SPM_BLOCK=4 python3 -B tools/remoz.py smoke
```

The [test](src/test/scala/SpmConstructionExampleSpec.scala) checks the
28-byte frame against a software encoder. Look for:

```text
Restored: 0, 3, 0, 8, 0, 0, 5
```

Try 1–256 unsigned 16-bit samples and a block size of 1–8. To see how the
encoder feeds the decoder, open [SparseMapRoundTripHarness](../compressors/src/test/scala/spm/SparseMapSimpleIntCodecSpec.scala).

## Connect or extend a module

| Start with | What to follow |
| --- | --- |
| [Checked connections](src/main/scala/NativeContractCompositionExamples.scala) · [Tests](src/test/scala/NativeContractCompositionExamplesSpec.scala) | In `NativeFloatingSortableKeyRoundTrip`, follow `ledger.connect` from the encoder output to the decoder input. The next example connects four stages and exposes an error signal. |
| [Tagged XOR](src/main/scala/ContributorTaggedXor.scala) · [Tests](src/test/scala/ContributorTaggedXorSpec.scala) | In `ContributorTaggedXorContracts`, compare the plain and masked records. They share a bit layout, but the decoder must use the encoder's mask. |

```bash
python3 -B tools/remoz.py test \
  modularhwcomp.experiments.NativeContractCompositionExamplesSpec \
  modularhwcomp.experiments.ContributorTaggedXorSpec
```

Expect eight passing tests. Two deliberately send invalid records, so the
console prints two `Assertion failed` messages before `All tests passed.`

Next, [find a library module](../library/README.md) or
[test a complete codec](../compressors/README.md#test-one-family).
