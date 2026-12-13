/*
 * ReMoZ | manifest | SparseEntropyCostNativeContractsSpec
 *
 * - Match every physical record field and shared input payload.
 * - Connect exact native producers but reject altered capacities.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.SparseHuffmanEntropyBitCountResult
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the exact whole-record sparse-Huffman entropy-cost boundary. */
class SparseEntropyCostNativeContractsSpec extends AnyFlatSpec {
  behavior of "native sparse-Huffman entropy-cost contract"

  private def input(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.inputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no input named " + name)
  )

  private def output(
      contract: ModuleContract,
      name: String
  ): PortContract = contract.outputs.find(_.name == name).getOrElse(
    fail(contract.identity.toString + " has no output named " + name)
  )

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  it should "match every physical record field and shared input payload" in {
    val contract = SparseEntropyCostContracts.weightedBitCount(
      symbolBits = 8,
      maxFrameSymbols = 64,
      maxCodeEntries = 16,
      maxCodeBits = 8,
      frameIdBits = 12
    )
    val rtl = new SparseHuffmanEntropyBitCountResult(
      maxFrameSymbols = 64,
      maxEntries = 16,
      maxCodeBits = 8,
      frameIdBits = 12
    )

    assert(contract.inputs.map(_.name) == Vector("histogram", "codebook"))
    assert(contract.outputs.map(_.name) == Vector("out", "error"))
    assert(rtl.elements.keySet ==
      Set("frameId", "symbolCount", "entryCount", "bitCount"))
    assert(rtl.frameId.getWidth == 12)
    assert(rtl.symbolCount.getWidth == 7)
    assert(rtl.entryCount.getWidth == 5)
    assert(rtl.bitCount.getWidth == 10)

    assert(input(contract, "histogram").payload ==
      SparseHuffmanArtifactContracts.sparseHistogram(
        8,
        64,
        16,
        12,
        SparseHuffmanArtifactContracts.uncheckedHistogram
      ))
    assert(input(contract, "codebook").payload ==
      MsbHuffmanContracts.huffmanCodebook(8, 64, 16, 8, 12))
    assert(output(contract, "out").payload ==
      SparseEntropyCostContracts.entropyBitCountResult(
        8, 64, 16, 8, 12))

    val bindings = output(contract, "out").payload
      .asInstanceOf[PayloadType.Record].parameters
      .map(binding => binding.name -> binding.value).toMap
    assert(bindings == Map(
      "aggregation-rule" -> "sum-frequency-times-bit-length",
      "bit-count-bits" -> "10",
      "entry-count-bits" -> "5",
      "frame-id-bits" -> "12",
      "max-code-bits" -> "8",
      "max-code-entries" -> "16",
      "max-entropy-bits" -> "512",
      "max-frame-symbols" -> "64",
      "symbol-count-bits" -> "7"
    ))
    assert(!bindings.contains("symbol-bits"))
  }

  it should "connect exact native producers but reject altered capacities" in {
    val contract = SparseEntropyCostContracts.weightedBitCount(
      8, 64, 16, 8, 12)
    val histogramProducer =
      SparseHistogramContracts.iterative(8, 64, 16, 12)
    val codebookProducer =
      SparseHuffmanArtifactContracts.parentTableCodebook(
        8, 64, 16, 8, 12)

    assert(TypeCompatibility.ports(
      output(histogramProducer, "out"),
      input(contract, "histogram")
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(codebookProducer, "out"),
      input(contract, "codebook")
    ) == TypeCompatibility.Direct)

    val validatedHistogram =
      SparseHuffmanArtifactContracts.histogramRecordValidator(
        8, 64, 16, 12)
    assert(!TypeCompatibility.ports(
      output(validatedHistogram, "out"),
      input(contract, "histogram")
    ).directlyConnectable)

    val otherSymbolWidth =
      SparseEntropyCostContracts.weightedBitCount(9, 64, 16, 8, 12)
    val otherFrameCapacity =
      SparseEntropyCostContracts.weightedBitCount(8, 32, 16, 8, 12)
    val otherEntryCapacity =
      SparseEntropyCostContracts.weightedBitCount(8, 64, 8, 8, 12)
    val otherCodeWidth =
      SparseEntropyCostContracts.weightedBitCount(8, 64, 16, 7, 12)
    Vector(
      input(otherSymbolWidth, "histogram").payload,
      input(otherFrameCapacity, "histogram").payload,
      input(otherEntryCapacity, "histogram").payload
    ).foreach { candidate =>
      assert(!TypeCompatibility.payload(
        input(contract, "histogram").payload, candidate).directlyConnectable)
    }
    assert(!TypeCompatibility.payload(
      input(contract, "codebook").payload,
      input(otherCodeWidth, "codebook").payload).directlyConnectable)
  }

  it should "declare exact frame behavior without a false inverse" in {
    val contract =
      SparseEntropyCostContracts.weightedBitCount(16, 4096, 128, 32)
    val dataSemantics = PortSemantics(
      PortRole.Data,
      TransferProtocol.ReadyValid,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )
    val errorSemantics = PortSemantics(
      PortRole.Status,
      TransferProtocol.ValidPulse,
      BoundarySemantics.Frame,
      OrderingSemantics.InOrder
    )

    assert(contract.identity ==
      SparseEntropyCostContracts.entropyBitCountIdentity)
    assert(contract.category == ModuleCategory.BitstreamEntropy)
    assert(contract.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(contract.stateScope == StateScope.Frame)
    assert(contract.stallBehavior == StallBehavior.InternallyReserved)
    assert(contract.correctness == CorrectnessClass.Exact)
    assert(contract.maxOutputPerInput.contains(1))
    assert(contract.inverse.isEmpty)
    assert(contract.reuseScope == ReuseScope.GenericPrimitive)
    assert(contract.legacy.isEmpty)
    assert(contract.inputs.forall(_.semantics == dataSemantics))
    assert(output(contract, "out").semantics == dataSemantics)
    assert(output(contract, "error").semantics == errorSemantics)
    assert(output(contract, "error").payload ==
      PayloadType.Record("modularhwcomp.record.stream-status"))
    assert(parameters(contract) == Map(
      "frame-id-bits" -> "16",
      "max-code-bits" -> "32",
      "max-code-entries" -> "128",
      "max-frame-symbols" -> "4096",
      "symbol-bits" -> "16"
    ))
    assert(CategoryContractPolicy.validate(contract).isEmpty)
    assert(ModuleRegistry.build(Seq(RegistryEntry(contract))).isRight)

    val other =
      SparseEntropyCostContracts.weightedBitCount(16, 4096, 64, 32)
    assert(ModuleInstanceIdentity.requireForContract("counter", contract)
      .parameterSet !=
      ModuleInstanceIdentity.requireForContract("counter", other).parameterSet)
  }

  it should "state reservation, validation, recovery, and graph limits" in {
    val contract =
      SparseEntropyCostContracts.weightedBitCount(8, 64, 16, 8, 12)

    assert(input(contract, "histogram").description.contains(
      "unchecked provenance"))
    assert(input(contract, "histogram").description.contains(
      "inactive-zero layout remains a typed precondition"))
    assert(input(contract, "codebook").description.contains(
      "independently arriving"))
    assert(input(contract, "codebook").description.contains(
      "prefix-freeness remains a typed precondition"))
    assert(output(contract, "out").description.contains("stable exact"))
    assert(output(contract, "out").description.contains(
      "does not admit a replacement pair on the same edge"))
    assert(output(contract, "error").description.contains("registered one-cycle"))
    assert(output(contract, "error").description.contains(
      "pre-truncation prefix-total"))
    assert(output(contract, "error").description.contains(
      "accepted during the pulse"))
    assert(contract.inverse.isEmpty)
  }

  it should "reject unsafe and semantically impossible capacities" in {
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(0, 8, 4, 4)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(2, 8, 5, 4)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(8, 8, 0, 4)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(8, 8, 9, 4)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(8, 8, 4, 0)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(
        8, 8, 4, 4, frameIdBits = 0)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.entropyBitCountResult(
        31, Int.MaxValue - 1, Int.MaxValue - 1, 1, 16)
    }
    assertThrows[IllegalArgumentException] {
      SparseEntropyCostContracts.weightedBitCount(
        32, Int.MaxValue - 1, 1, 2)
    }
  }
}
