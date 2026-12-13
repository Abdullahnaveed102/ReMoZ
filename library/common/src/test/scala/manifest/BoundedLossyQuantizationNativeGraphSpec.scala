/*
 * ReMoZ | manifest | BoundedLossyQuantizationNativeGraphSpec
 *
 * - Declare exact schemas, ports, and selected unsigned block meanings.
 * - Declare reciprocal pairs only when configuration schemas match.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

class BoundedLossyQuantizationNativeGraphSpec extends AnyFlatSpec {
  behavior of "native bounded-lossy quantization contracts"

  private val UInt16 = ScalarFormat.UInt(16)

  private val blockData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Block,
    OrderingSemantics.InOrder
  )
  private val beatData = PortSemantics(
    PortRole.Data,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Beat,
    OrderingSemantics.InOrder
  )
  private val frameConfig = PortSemantics(
    PortRole.Configuration,
    TransferProtocol.ReadyValid,
    BoundarySemantics.Configuration,
    OrderingSemantics.InOrder
  )

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract): PortContract =
    contract.outputs.find(_.name == "out").getOrElse(
      fail(s"${contract.identity} has no output named out")
    )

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

  private def edgeNames(graph: ModuleInstanceGraph): Vector[String] =
    graph.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}")

  it should "declare exact schemas, ports, and selected unsigned block meanings" in {
    val rounded = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    val zero = BoundedLossyQuantizationContracts.ZeroAnchorAbsoluteErrorStep
    val quantizer =
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64, parallelLanes = 4)
    val roundedDequantizer =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16, 64, parallelLanes = 2, profile = rounded)
    val zeroQuantizer =
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
        UInt16, 64, parallelLanes = 4)
    val zeroCoreDequantizer =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16, 64, parallelLanes = 2, profile = zero)
    val zeroWrapperDequantizer =
      BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
        UInt16, 64, parallelLanes = 2)

    assert(BoundedLossyQuantizationContracts.blockStepConfig ==
      PayloadType.NumericRecord(
        BoundedLossyQuantizationContracts.blockStepConfigSchema,
        Vector(
          NumericRecordField("frame_id", ScalarFormat.UInt(16)),
          NumericRecordField("quant_step", ScalarFormat.UInt(32))
        )
      ))
    assert(BoundedLossyQuantizationContracts.derivedAbsoluteErrorStepConfig ==
      PayloadType.NumericRecord(
        BoundedLossyQuantizationContracts.derivedAbsoluteErrorStepConfigSchema,
        Vector(
          NumericRecordField("frame_id", ScalarFormat.UInt(16)),
          NumericRecordField("quant_step", ScalarFormat.UInt(32))
        )
      ))
    assert(BoundedLossyQuantizationContracts.absoluteErrorConfig ==
      PayloadType.NumericRecord(
        BoundedLossyQuantizationContracts.absoluteErrorConfigSchema,
        Vector(
          NumericRecordField("frame_id", ScalarFormat.UInt(16)),
          NumericRecordField("error_bound", ScalarFormat.UInt(32))
        )
      ))

    val roundedCodes = BoundedLossyQuantizationContracts.codeBlock(
      UInt16, 64, rounded)
    val zeroCodes = BoundedLossyQuantizationContracts.codeBlock(
      UInt16, 64, zero)
    assert(roundedCodes == PayloadType.NumericBlockRecord(
      "modularhwcomp.record.fixed-width-code-block",
      ScalarFormat.UInt(16),
      64,
      Vector(
        RecordParameterBinding("base-meaning", "block-minimum"),
        RecordParameterBinding("code-meaning", "rounded-step-index"),
        RecordParameterBinding("source-format", "uint16")
      )
    ))
    assert(zeroCodes == PayloadType.NumericBlockRecord(
      "modularhwcomp.record.fixed-width-code-block",
      ScalarFormat.UInt(16),
      64,
      Vector(
        RecordParameterBinding("base-meaning", "zero-anchor"),
        RecordParameterBinding(
          "code-meaning", "zero-anchor-absolute-error-index"),
        RecordParameterBinding("source-format", "uint16")
      )
    ))

    assert(quantizer.inputs.map(_.name) == Vector("cfg", "in"))
    assert(quantizer.outputs.map(_.name) == Vector("out"))
    assert(input(quantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.blockStepConfig)
    assert(input(quantizer, "in").payload ==
      ExactBlockBitPackingContracts.minMaxBlock(UInt16, 64))
    assert(output(quantizer).payload == roundedCodes)

    assert(input(roundedDequantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.blockStepConfig)
    assert(input(roundedDequantizer, "in").payload == roundedCodes)
    assert(output(roundedDequantizer).payload == PayloadType.Block(UInt16, 64))

    assert(input(zeroQuantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.absoluteErrorConfig)
    assert(input(zeroQuantizer, "in").payload == PayloadType.Block(UInt16, 64))
    assert(output(zeroQuantizer).payload == zeroCodes)

    assert(input(zeroCoreDequantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.derivedAbsoluteErrorStepConfig)
    assert(input(zeroCoreDequantizer, "in").payload == zeroCodes)
    assert(output(zeroCoreDequantizer).payload == PayloadType.Block(UInt16, 64))
    assert(input(zeroWrapperDequantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.absoluteErrorConfig)
    assert(input(zeroWrapperDequantizer, "in").payload == zeroCodes)
    assert(output(zeroWrapperDequantizer).payload ==
      PayloadType.Block(UInt16, 64))

    Vector(quantizer, roundedDequantizer, zeroQuantizer,
      zeroCoreDequantizer, zeroWrapperDequantizer)
      .foreach { contract =>
        assert(input(contract, "cfg").semantics == frameConfig)
        assert(input(contract, "in").semantics == blockData)
        assert(output(contract).semantics == blockData)
        assert(contract.category == ModuleCategory.QuantizationTransform)
        assert(contract.interfaceProfile == InterfaceProfile.BlockTransform)
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(contract.schema.revision == ContractSchema.moduleContract.revision)
        assert(contract.schema.capabilities.contains(
          ContractSchema.numericBlockRecordsCapability))
        assert(contract.legacy.isEmpty)
        assert(CategoryContractPolicy.validate(contract).isEmpty)
      }
  }

  it should "declare reciprocal pairs only when configuration schemas match" in {
    val stepQuantizer =
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64)
    val roundedCore =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(UInt16, 64)
    val zeroQuantizer =
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(UInt16, 64)
    val derivedStepCore =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16,
        64,
        profile =
          BoundedLossyQuantizationContracts.ZeroAnchorAbsoluteErrorStep
      )
    val zeroWrapper =
      BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(UInt16, 64)

    assert(stepQuantizer.inverse.contains(
      BoundedLossyQuantizationContracts.bankedStepDequantizerIdentity))
    assert(roundedCore.inverse.contains(
      BoundedLossyQuantizationContracts.parallelStepQuantizerIdentity))
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(stepQuantizer), RegistryEntry(roundedCore))).isRight)

    assert(zeroQuantizer.inverse.contains(
      BoundedLossyQuantizationContracts.zeroAnchorDequantizerIdentity))
    assert(zeroWrapper.inverse.contains(
      BoundedLossyQuantizationContracts.zeroAnchorQuantizerIdentity))
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(zeroQuantizer), RegistryEntry(zeroWrapper))).isRight)
    assert(derivedStepCore.inverse.isEmpty)

    assert(TypeCompatibility.payload(
      input(zeroQuantizer, "cfg").payload,
      input(zeroWrapper, "cfg").payload) == TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      input(zeroQuantizer, "cfg").payload,
      input(derivedStepCore, "cfg").payload)
      .isInstanceOf[TypeCompatibility.Incompatible])

    assert(stepQuantizer.correctness ==
      CorrectnessClass.AbsoluteErrorBound("floor(quantStep/2)"))
    assert(zeroQuantizer.correctness ==
      CorrectnessClass.AbsoluteErrorBound("E"))
    assert(derivedStepCore.correctness ==
      CorrectnessClass.AbsoluteErrorBound("E when quantStep=2E+1"))
    assert(zeroWrapper.correctness == CorrectnessClass.AbsoluteErrorBound(
      "E for legal codes produced by the matched zero-anchor quantizer under the same frame/E"))
  }

  it should "reject SZx, QSM, and PEH semantic substitution" in {
    val szx = BoundedLossyQuantizationContracts.codeBlock(
      UInt16,
      64,
      BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    )
    val qsm = BoundedLossyQuantizationContracts.codeBlock(
      UInt16,
      64,
      BoundedLossyQuantizationContracts.ZeroAnchorAbsoluteErrorStep
    )
    val peh = PayloadType.Legacy(
      PredictiveEscapeModuleManifests.mapper(
        bits = 16, signed = false, maxFrameSamples = 64).outputs.head.domain
    )

    assert(szx.element == qsm.element)
    assert(szx.maxElements == qsm.maxElements)
    assert(TypeCompatibility.payload(szx, qsm)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(qsm, szx)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(szx, peh)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(qsm, peh)
      .isInstanceOf[TypeCompatibility.Incompatible])

    val qsmQuantizer = entry(
      "qsm-quantizer",
      BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(UInt16, 64)
    )
    val szxDequantizer = entry(
      "szx-dequantizer",
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(UInt16, 64)
    )
    val invalid = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid(
        "modularhwcomp.composition.adversarial-cross-profile-quantization"),
      Vector(qsmQuantizer, szxDequantizer),
      Vector(ModuleInstanceEdge(
        qsmQuantizer.identity, "out", szxDequantizer.identity, "in"))
    )
    assert(invalid.isLeft)
    assert(invalid.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("parameter mismatch"))))
  }

  it should "keep every configuration schema mutually incompatible" in {
    val configs = Vector(
      BoundedLossyQuantizationContracts.blockStepConfig,
      BoundedLossyQuantizationContracts.derivedAbsoluteErrorStepConfig,
      BoundedLossyQuantizationContracts.absoluteErrorConfig
    )

    for {
      (source, sourceIndex) <- configs.zipWithIndex
      (sink, sinkIndex) <- configs.zipWithIndex
      if sourceIndex != sinkIndex
    } {
      val result = TypeCompatibility.payload(source, sink)
      assert(result.isInstanceOf[TypeCompatibility.Incompatible],
        s"configuration $sourceIndex unexpectedly connects to $sinkIndex: $result")
      assert(result.toString.contains("schema mismatch"))
    }
  }

  it should "enforce unsigned widths, lane bounds, and zero-anchor capacity" in {
    assert(BoundedLossyQuantizationContracts
      .parallelIterativeBlockStepQuantizer(ScalarFormat.UInt(24), 257)
      .inputs.exists(_.payload ==
        ExactBlockBitPackingContracts.minMaxBlock(ScalarFormat.UInt(24), 257)))
    Vector(8, 16, 32).foreach { bits =>
      val format = ScalarFormat.UInt(bits)
      assert(BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
        format, 255).outputs.nonEmpty)
      assert(BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
        format, 255).outputs.nonEmpty)
    }

    val rejectedGenericFormats: Vector[ScalarFormat] = Vector(
      ScalarFormat.SInt(16), ScalarFormat.binary16, ScalarFormat.UInt(64)
    )
    rejectedGenericFormats.foreach { format =>
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts
          .parallelIterativeBlockStepQuantizer(format, 64)
      }
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(format, 64)
      }
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(format, 64)
      }
    }
    Vector(ScalarFormat.UInt(1), ScalarFormat.UInt(24)).foreach { format =>
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(format, 64)
      }
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(format, 64)
      }
    }
    Seq(0, 256).foreach { maxBlockSize =>
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.zeroAnchorBlockQuantizer(
          UInt16, maxBlockSize)
      }
      assertThrows[IllegalArgumentException] {
        BoundedLossyQuantizationContracts.zeroAnchorBlockDequantizer(
          UInt16, maxBlockSize)
      }
    }
    assertThrows[IllegalArgumentException] {
      BoundedLossyQuantizationContracts
        .parallelIterativeBlockStepQuantizer(UInt16, 64, parallelLanes = 0)
    }
    assertThrows[IllegalArgumentException] {
      BoundedLossyQuantizationContracts
        .zeroAnchorBlockDequantizer(UInt16, 64, parallelLanes = 0)
    }
    assertThrows[IllegalArgumentException] {
      BoundedLossyQuantizationContracts.codeBlock(
        UInt16,
        0,
        BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
      )
    }
    assertThrows[IllegalArgumentException] {
      BoundedLossyQuantizationInstanceGraphs.roundedStepRoundTrip(
        ScalarFormat.SInt(16), 64)
    }
    assertThrows[IllegalArgumentException] {
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorRoundTrip(
        ScalarFormat.UInt(24), 64)
    }
  }

  it should "make the rounded bit-width-zero choice part of instance identity" in {
    val constantBlock =
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64, zeroWidthForAllZeroCodes = false)
    val allZeroCodes =
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64, zeroWidthForAllZeroCodes = true)
    val constantParameters = parameterMap(constantBlock)
    val zeroParameters = parameterMap(allZeroCodes)

    assert(constantParameters("bit-width-zero-policy") ==
      "constant-source-block")
    assert(zeroParameters("bit-width-zero-policy") == "all-codes-zero")
    assert(constantParameters("zero-width-for-all-zero-codes") == "false")
    assert(zeroParameters("zero-width-for-all-zero-codes") == "true")
    assert(constantBlock.elaborationParameters.map(_.name) ==
      constantBlock.elaborationParameters.map(_.name).sorted)
    assert(allZeroCodes.elaborationParameters.map(_.name) ==
      allZeroCodes.elaborationParameters.map(_.name).sorted)

    // The code representation is unchanged, but the elaborated policy is not.
    assert(TypeCompatibility.ports(
      output(constantBlock),
      input(BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16, 64), "in")) == TypeCompatibility.Direct)
    val constantIdentity =
      ModuleInstanceIdentity.requireForContract("quantizer", constantBlock)
    val zeroIdentity =
      ModuleInstanceIdentity.requireForContract("quantizer", allZeroCodes)
    assert(constantIdentity != zeroIdentity)
    assert(constantIdentity.parameterSet != zeroIdentity.parameterSet)
  }

  it should "distinguish rounded and zero-anchor dequantizer profiles" in {
    val rounded =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16,
        64,
        profile = BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
      )
    val zero =
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(
        UInt16,
        64,
        profile =
          BoundedLossyQuantizationContracts.ZeroAnchorAbsoluteErrorStep
      )
    val roundedParameters = parameterMap(rounded)
    val zeroParameters = parameterMap(zero)

    assert(rounded.identity == zero.identity)
    assert(roundedParameters("quantization-profile") ==
      "block-minimum-rounded-step")
    assert(zeroParameters("quantization-profile") ==
      "zero-anchor-absolute-error")
    assert(roundedParameters("quantization-rounding") == "nearest-ties-up")
    assert(zeroParameters("quantization-rounding") == "nearest-odd-step")
    assert(roundedParameters("bit-width-zero-policy") ==
      "constant-source-block")
    assert(zeroParameters("bit-width-zero-policy") == "all-codes-zero")
    assert(input(rounded, "cfg").payload != input(zero, "cfg").payload)
    assert(TypeCompatibility.payload(
      input(rounded, "in").payload,
      input(zero, "in").payload)
      .isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.payload(
      output(rounded).payload,
      output(zero).payload) == TypeCompatibility.Direct)
    assert(ModuleInstanceIdentity.requireForContract("dequantizer", rounded) !=
      ModuleInstanceIdentity.requireForContract("dequantizer", zero))
  }

  it should "declare the multiplier as an exact UInt32 record to bare UInt64 beat" in {
    val multiplier =
      BoundedLossyQuantizationContracts.pipelinedUnsignedMultiplier32()

    assert(multiplier.inputs.map(_.name) == Vector("in"))
    assert(multiplier.outputs.map(_.name) == Vector("out"))
    assert(input(multiplier, "in").payload == PayloadType.NumericRecord(
      BoundedLossyQuantizationContracts.unsignedMultiplyRequestSchema,
      Vector(
        NumericRecordField("operand_a", ScalarFormat.UInt(32)),
        NumericRecordField("operand_b", ScalarFormat.UInt(32))
      )
    ))
    assert(output(multiplier).payload == PayloadType.Scalar(
      ScalarFormat.UInt(64),
      lanes = 1,
      envelope = ScalarEnvelope.BareDecoupled
    ))
    assert(input(multiplier, "in").semantics == beatData)
    assert(output(multiplier).semantics == beatData)
    assert(multiplier.interfaceProfile == InterfaceProfile.BeatTransform)
    assert(multiplier.stateScope == StateScope.Beat)
    assert(multiplier.correctness == CorrectnessClass.Exact)
    assert(multiplier.inverse.isEmpty)
    assert(multiplier.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(multiplier).isEmpty)
  }

  it should "require an explicit adapter for quantized block capacity changes" in {
    val source = BoundedLossyQuantizationContracts.codeBlock(
      UInt16,
      64,
      BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    )
    val sink = BoundedLossyQuantizationContracts.codeBlock(
      UInt16,
      32,
      BoundedLossyQuantizationContracts.RoundedBlockMinimumStep
    )
    val compatibility = TypeCompatibility.payload(source, sink)
    assert(compatibility
      .isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(compatibility.toString.contains("numeric block-size adapter"))

    val producer = entry(
      "producer",
      BoundedLossyQuantizationContracts.parallelIterativeBlockStepQuantizer(
        UInt16, 64)
    )
    val consumer = entry(
      "consumer",
      BoundedLossyQuantizationContracts.bankedBlockStepDequantizer(UInt16, 32)
    )
    val invalid = ModuleInstanceGraph.build(
      ModuleIdentity.requireValid(
        "modularhwcomp.composition.adversarial-capacity-mismatch"),
      Vector(producer, consumer),
      Vector(ModuleInstanceEdge(
        producer.identity, "out", consumer.identity, "in"))
    )
    assert(invalid.isLeft)
    assert(invalid.left.toOption.exists(_.exists(issue =>
      issue.code == "invalid-edge" &&
        issue.message.contains("explicit adapter required"))))
  }

  it should "build exact fully native rounded and zero-anchor data graphs" in {
    val rounded = requireGraph(
      BoundedLossyQuantizationInstanceGraphs.roundedStepRoundTrip(
        UInt16,
        64,
        quantizerParallelLanes = 4,
        dequantizerParallelLanes = 2
      ))
    assert(rounded.identity ==
      BoundedLossyQuantizationInstanceGraphs.roundedStepGraphIdentity)
    assert(rounded.nodeCount == 5)
    assert(rounded.edgeCount == 4)
    assert(rounded.nativeNodeCount == 5)
    assert(rounded.legacyNodeCount == 0)
    assert(rounded.isFullyNative)
    assert(rounded.registry.identities.map(_.instanceKey) == Vector(
      "collector",
      "expander",
      "min-max",
      "rounded-step-dequantizer",
      "rounded-step-quantizer"
    ))
    assert(edgeNames(rounded) == Vector(
      "collector.out->min-max.in",
      "min-max.out->rounded-step-quantizer.in",
      "rounded-step-quantizer.out->rounded-step-dequantizer.in",
      "rounded-step-dequantizer.out->expander.in"
    ))
    val roundedEntries =
      rounded.registry.identities.flatMap(rounded.registry.entry)
    assert(roundedEntries.forall(_.contract.legacy.isEmpty))
    assert(parameterMap(roundedEntries.find(_.identity.instanceKey ==
      "rounded-step-quantizer").get.contract)("parallel-lanes") == "4")
    assert(parameterMap(roundedEntries.find(_.identity.instanceKey ==
      "rounded-step-dequantizer").get.contract)("parallel-lanes") == "2")
    assert(rounded.edges.forall(edge =>
      edge.outputName == "out" && edge.inputName == "in"))

    val zero = requireGraph(
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorFixedWidthPacking(
        UInt16, 64, parallelLanes = 4))
    assert(zero.identity ==
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorPackingGraphIdentity)
    assert(zero.nodeCount == 3)
    assert(zero.edgeCount == 2)
    assert(zero.nativeNodeCount == 3)
    assert(zero.legacyNodeCount == 0)
    assert(zero.isFullyNative)
    assert(zero.registry.identities.map(_.instanceKey) == Vector(
      "collector", "fixed-width-packer", "zero-anchor-quantizer"))
    assert(edgeNames(zero) == Vector(
      "collector.out->zero-anchor-quantizer.in",
      "zero-anchor-quantizer.out->fixed-width-packer.in"
    ))
    val zeroEntries = zero.registry.identities.flatMap(zero.registry.entry)
    assert(zeroEntries.forall(_.contract.legacy.isEmpty))
    val packer = zeroEntries.find(_.identity.instanceKey ==
      "fixed-width-packer").get.contract
    assert(parameterMap(packer)("code-meaning") ==
      "zero-anchor-absolute-error-index")
    assert(parameterMap(packer)("base-meaning") == "zero-anchor")
  }

  it should "build bounded zero-anchor round-trip and inverse-side data graphs" in {
    val roundTrip = requireGraph(
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorRoundTrip(
        UInt16,
        64,
        quantizerParallelLanes = 4,
        dequantizerParallelLanes = 2
      ))
    assert(roundTrip.identity ==
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorRoundTripGraphIdentity)
    assert(roundTrip.nodeCount == 4)
    assert(roundTrip.edgeCount == 3)
    assert(roundTrip.nativeNodeCount == 4)
    assert(roundTrip.legacyNodeCount == 0)
    assert(roundTrip.isFullyNative)
    assert(roundTrip.registry.identities.map(_.instanceKey) == Vector(
      "collector",
      "expander",
      "zero-anchor-dequantizer",
      "zero-anchor-quantizer"
    ))
    assert(edgeNames(roundTrip) == Vector(
      "collector.out->zero-anchor-quantizer.in",
      "zero-anchor-quantizer.out->zero-anchor-dequantizer.in",
      "zero-anchor-dequantizer.out->expander.in"
    ))
    val roundTripEntries =
      roundTrip.registry.identities.flatMap(roundTrip.registry.entry)
    val quantizer = roundTripEntries.find(_.identity.instanceKey ==
      "zero-anchor-quantizer").get.contract
    val dequantizer = roundTripEntries.find(_.identity.instanceKey ==
      "zero-anchor-dequantizer").get.contract
    assert(parameterMap(quantizer)("parallel-lanes") == "4")
    assert(parameterMap(dequantizer)("parallel-lanes") == "2")
    assert(input(quantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.absoluteErrorConfig)
    assert(input(dequantizer, "cfg").payload ==
      BoundedLossyQuantizationContracts.absoluteErrorConfig)
    assert(roundTrip.edges.forall(edge =>
      edge.outputName == "out" && edge.inputName == "in"))

    val inverse = requireGraph(
      BoundedLossyQuantizationInstanceGraphs.zeroAnchorFixedWidthInverse(
        UInt16, 64, parallelLanes = 2))
    assert(inverse.identity == BoundedLossyQuantizationInstanceGraphs
      .zeroAnchorFixedWidthInverseGraphIdentity)
    assert(inverse.nodeCount == 3)
    assert(inverse.edgeCount == 2)
    assert(inverse.nativeNodeCount == 3)
    assert(inverse.legacyNodeCount == 0)
    assert(inverse.isFullyNative)
    assert(inverse.registry.identities.map(_.instanceKey) == Vector(
      "expander", "fixed-width-unpacker", "zero-anchor-dequantizer"))
    assert(edgeNames(inverse) == Vector(
      "fixed-width-unpacker.out->zero-anchor-dequantizer.in",
      "zero-anchor-dequantizer.out->expander.in"
    ))
    val inverseEntries = inverse.registry.identities.flatMap(inverse.registry.entry)
    val unpacker = inverseEntries.find(_.identity.instanceKey ==
      "fixed-width-unpacker").get.contract
    assert(parameterMap(unpacker)("code-meaning") ==
      "zero-anchor-absolute-error-index")
    assert(parameterMap(unpacker)("base-meaning") == "zero-anchor")
    assert(!inverse.registry.identities.exists(_.instanceKey.contains("bitmap")))
  }
}
