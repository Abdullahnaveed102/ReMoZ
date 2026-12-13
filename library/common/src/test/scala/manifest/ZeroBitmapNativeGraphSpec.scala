/*
 * ReMoZ | manifest | ZeroBitmapNativeGraphSpec
 *
 * - Declare exact stored-pattern records without numeric-zero semantics.
 * - Support arbitrary stored widths for compaction and byte-aligned maps.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class ZeroBitmapNativeGraphSpec extends AnyFlatSpec {
  behavior of "native zero-bitmap contracts"

  private val Binary16 = ScalarFormat.binary16
  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )

  private def input(contract: ModuleContract): PortContract =
    contract.inputs.find(_.name == "in").getOrElse(fail("missing input"))
  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(fail("missing output"))
  private def parameterMap(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(
      ModuleInstanceIdentity.requireForContract(key, contract),
      contract
    )
  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity
  )

  it should "declare exact stored-pattern records without numeric-zero semantics" in {
    val compactor = ZeroBitmapContracts.compactor(Binary16, 64)
    val splitter = ZeroBitmapContracts.splitter(Binary16, 64)
    val joiner = ZeroBitmapContracts.joiner(Binary16, 64)
    val compacted = PayloadType.ScalarBlockRecord(
      ZeroBitmapContracts.zeroCompactedBlockSchema,
      Binary16,
      64,
      Vector(
        RecordParameterBinding("bitmap-indexing", "bit-i-matches-position-i"),
        RecordParameterBinding("bitmap-padding", "zero-above-item-count"),
        RecordParameterBinding("compacted-value-order", "source-order"),
        RecordParameterBinding("distinguished-zero", "all-zero-stored-pattern"),
        RecordParameterBinding("inactive-value-lanes", "canonical-zero"),
        RecordParameterBinding("value-count", "bitmap-popcount")
      )
    )
    val sparse = PayloadType.ScalarBlockRecord(
      ZeroBitmapContracts.sparseMapBlockSchema,
      Binary16,
      64,
      Vector(
        RecordParameterBinding("bitmap-indexing", "bit-i-matches-position-i"),
        RecordParameterBinding("bitmap-padding", "zero-above-item-count"),
        RecordParameterBinding("compacted-value-order", "source-order"),
        RecordParameterBinding("distinguished-zero", "all-zero-stored-pattern"),
        RecordParameterBinding("inactive-value-lanes", "unspecified"),
        RecordParameterBinding(
          "raw-mode",
          "zero-bitmap-and-item-count-values"
        ),
        RecordParameterBinding(
          "sparse-mode",
          "value-count-equals-bitmap-popcount"
        )
      )
    )

    assert(input(compactor).payload == PayloadType.Block(Binary16, 64))
    assert(output(compactor).payload == compacted)
    assert(input(splitter).payload == PayloadType.Block(Binary16, 64))
    assert(output(splitter).payload == sparse)
    assert(input(joiner).payload == sparse)
    assert(output(joiner).payload == PayloadType.Block(Binary16, 64))

    Seq(compactor, splitter, joiner).foreach { contract =>
      assert(input(contract).semantics == blockData)
      assert(output(contract).semantics == blockData)
      assert(contract.category == ModuleCategory.BitstreamEntropy)
      assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
      assert(contract.stateScope == StateScope.Block)
      assert(contract.stallBehavior == StallBehavior.InternallyReserved)
      assert(contract.correctness == CorrectnessClass.Exact)
      assert(contract.maxOutputPerInput.contains(1))
      assert(contract.inverse.isEmpty)
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.legacy.isEmpty)
      assert(contract.schema.revision == ContractSchema.moduleContract.revision)
      assert(contract.schema.capabilities.contains(
        ContractSchema.scalarBlockRecordsCapability
      ))
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(compactor),
      RegistryEntry(splitter),
      RegistryEntry(joiner)
    )).isRight)

    assert(parameterMap(compactor)("zero-predicate") ==
      "all-zero-stored-pattern")
    assert(parameterMap(splitter)("selection-policy") ==
      "strict-smaller-sparse-raw-wins-ties")
    assert(parameterMap(joiner)("validation-policy") ==
      "metadata-and-bitmap-shape")
    assert(!sparse.parameters.exists(_.name == "selection-policy"))
  }

  it should "support arbitrary stored widths for compaction and byte-aligned maps" in {
    val opaque13 = ScalarFormat.Opaque(13, "example.format.packed-sample")
    val opaque16 = ScalarFormat.Opaque(16, "example.format.packed-sample")
    val supportedMaps = Vector[ScalarFormat](
      ScalarFormat.UInt(8),
      ScalarFormat.SInt(16),
      ScalarFormat.Fixed(16, 8, signed = true),
      ScalarFormat.binary16,
      ScalarFormat.binary32,
      ScalarFormat.BFloat16,
      opaque16
    )

    assert(ZeroBitmapContracts.compactor(opaque13, 255).ports.nonEmpty)
    supportedMaps.foreach { format =>
      assert(ZeroBitmapContracts.splitter(format, 64).ports.nonEmpty)
      assert(ZeroBitmapContracts.joiner(format, 64).ports.nonEmpty)
    }

    assertThrows[IllegalArgumentException](
      ZeroBitmapContracts.splitter(ScalarFormat.UInt(7), 64)
    )
    assertThrows[IllegalArgumentException](
      ZeroBitmapContracts.joiner(opaque13, 64)
    )
    assertThrows[IllegalArgumentException](
      ZeroBitmapContracts.compactor(Binary16, 0)
    )
    assertThrows[IllegalArgumentException](
      ZeroBitmapContracts.compactor(Binary16, 256)
    )
    assertThrows[IllegalArgumentException](
      ZeroBitmapContracts.compactor(null, 64)
    )
  }

  it should "require explicit conversion across format or capacity changes" in {
    val binary = output(ZeroBitmapContracts.splitter(Binary16, 64))
    val bfloat = input(ZeroBitmapContracts.joiner(ScalarFormat.BFloat16, 64))
    val bitPattern = output(
      ZeroBitmapContracts.splitter(ScalarFormat.UInt(16), 64)
    )
    val opaque = input(ZeroBitmapContracts.joiner(
      ScalarFormat.Opaque(16, "example.format.packed-sample"),
      64
    ))
    val larger = input(ZeroBitmapContracts.joiner(Binary16, 128))

    assert(TypeCompatibility.ports(
      binary,
      input(ZeroBitmapContracts.joiner(Binary16, 64))
    ) == TypeCompatibility.Direct)

    val numericConversion = TypeCompatibility.ports(binary, bfloat)
    assert(numericConversion
      .isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(numericConversion.toString.contains("changes numeric representation"))

    val bitCast = TypeCompatibility.ports(bitPattern, opaque)
    assert(bitCast.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(bitCast.toString.contains("changes scalar meaning"))

    val capacity = TypeCompatibility.ports(binary, larger)
    assert(capacity.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(capacity.toString.contains("scalar block-size adapter required"))

    val compacted = output(ZeroBitmapContracts.compactor(Binary16, 64)).payload
    val sparse = input(ZeroBitmapContracts.joiner(Binary16, 64)).payload
    assert(TypeCompatibility.payload(compacted, sparse)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "build one-way exact split/join and canonical block graphs" in {
    val splitJoin = requireGraph(
      ZeroBitmapInstanceGraphs.splitJoin(Binary16, 64)
    )
    assert(splitJoin.identity == ZeroBitmapInstanceGraphs.splitJoinIdentity)
    assert(splitJoin.nodeCount == 2)
    assert(splitJoin.edgeCount == 1)
    assert(splitJoin.nativeNodeCount == 2)
    assert(splitJoin.isFullyNative)
    assert(splitJoin.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") ==
      Vector("splitter.out->joiner.in"))

    val roundTrip = requireGraph(
      ZeroBitmapInstanceGraphs.blockRoundTrip(
        ScalarFormat.Opaque(16, "example.format.packed-sample"),
        64
      )
    )
    assert(roundTrip.nodeCount == 4)
    assert(roundTrip.edgeCount == 3)
    assert(roundTrip.nativeNodeCount == 4)
    assert(roundTrip.isFullyNative)
    assert(roundTrip.registry.identities.map(_.instanceKey).toSet ==
      Set("collector", "splitter", "joiner", "expander"))
  }

  it should "reject cross-format graph edges and false instance labels" in {
    val splitter = entry(
      "splitter",
      ZeroBitmapContracts.splitter(Binary16, 64)
    )
    val joiner = entry(
      "joiner",
      ZeroBitmapContracts.joiner(ScalarFormat.BFloat16, 64)
    )
    val invalid = ModuleInstanceGraph.build(
      ZeroBitmapInstanceGraphs.splitJoinIdentity,
      Vector(splitter, joiner),
      Vector(ModuleInstanceEdge(
        splitter.identity,
        "out",
        joiner.identity,
        "in"
      ))
    )
    assert(invalid.isLeft)
    assert(invalid.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("explicit adapter required")
    )))

    val contract = ZeroBitmapContracts.compactor(Binary16, 64)
    val mislabeled = ModuleInstanceIdentity.requireValid(
      "compactor",
      contract.identity,
      ParameterSetIdentity.requireValid(
        "format=bfloat16,max-block-size=64,zero-predicate=all-zero-stored-pattern"
      )
    )
    val registry = ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(mislabeled, contract)
    ))
    assert(registry.isLeft)
    assert(registry.left.toOption.exists(_.exists(
      _.code == "instance-parameter-set-mismatch"
    )))
  }

  it should "not hide QSM field adapters as a direct compactor-to-packer edge" in {
    val compacted = output(
      ZeroBitmapContracts.compactor(ScalarFormat.UInt(16), 64)
    ).payload
    val fixedWidthCodes =
      ExactBlockBitPackingContracts.serialFixedWidthBlockPacker(
        ScalarFormat.UInt(16),
        64,
        codeMeaning =
          ExactBlockBitPackingContracts.zeroAnchorAbsoluteErrorIndexMeaning,
        baseMeaning = ExactBlockBitPackingContracts.zeroAnchorBaseMeaning
      ).inputs.find(_.name == "in").get.payload

    assert(TypeCompatibility.payload(compacted, fixedWidthCodes)
      .isInstanceOf[TypeCompatibility.Incompatible])
  }
}
