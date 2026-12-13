/*
 * ReMoZ | manifest | StructuralNativeContractsSpec
 *
 * - Describe every physical BlockScheduler port including configuration.
 * - Connect the exact scheduler, collector, and expander shapes.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry.{
  ModuleInstanceEntry,
  ModuleInstanceIdentity,
  ModuleInstanceRegistry,
  ModuleRegistry,
  RegistryEntry
}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Focused regression for the first native structural contracts. */
class StructuralNativeContractsSpec extends AnyFlatSpec {
  behavior of "native structural contracts"

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no input named $name")
    )

  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(
      fail(s"${contract.identity} has no output named $name")
    )

  private def registry(contracts: ModuleContract*): ModuleRegistry =
    ModuleRegistry.build(contracts.map(RegistryEntry(_))).fold(
      issues => fail(issues.map(issue => issue.code + ": " + issue.message).mkString("; ")),
      identity
    )

  it should "describe every physical BlockScheduler port including configuration" in {
    val scheduler = BlockOrchestrationContracts.scheduler(
      ScalarFormat.binary16,
      maxBlockSize = 64
    )

    assert(scheduler.inputs.map(_.name) == Vector("cfg", "in"))
    assert(scheduler.outputs.map(_.name) == Vector("out"))
    assert(input(scheduler, "cfg").payload == PayloadType.Record(
      "modularhwcomp.record.block-config",
      Vector(
        RecordParameterBinding("block-size-bits", "7"),
        RecordParameterBinding("frame-id-bits", "16"),
        RecordParameterBinding("max-block-size", "64")
      )
    ))
    assert(input(scheduler, "in").payload == PayloadType.Scalar(
      ScalarFormat.binary16,
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
    assert(output(scheduler, "out").payload ==
      PayloadType.BlockSample(ScalarFormat.binary16, 64))
    assert(input(scheduler, "cfg").semantics.role == PortRole.Configuration)
    assert(input(scheduler, "cfg").semantics.boundary ==
      BoundarySemantics.Configuration)
    assert(output(scheduler, "out").semantics.boundary == BoundarySemantics.Block)
    assert(scheduler.stateScope == StateScope.Frame)
    assert(scheduler.maxOutputPerInput.contains(1))
    assert(CategoryContractPolicy.validate(scheduler).isEmpty)
  }

  it should "connect the exact scheduler, collector, and expander shapes" in {
    val format = ScalarFormat.UInt(16)
    val scheduler = BlockOrchestrationContracts.scheduler(format, 64)
    val collector = BlockOrchestrationContracts.collector(format, 64)
    val expander = BlockOrchestrationContracts.expander(format, 64)
    val modules = registry(scheduler, collector, expander)

    assert(modules.connect(
      BlockOrchestrationContracts.schedulerIdentity,
      "out",
      BlockOrchestrationContracts.collectorIdentity,
      "in"
    ).isRight)
    assert(modules.connect(
      BlockOrchestrationContracts.collectorIdentity,
      "out",
      BlockOrchestrationContracts.expanderIdentity,
      "in"
    ).isRight)
    assert(output(collector, "out").payload == PayloadType.Block(format, 64))
    assert(output(expander, "out").payload == PayloadType.Scalar(
      format,
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    ))
    assert(collector.stateScope == StateScope.Block)
    assert(expander.stateScope == StateScope.Block)
    assert(expander.maxOutputPerInput.contains(64))
    Seq(scheduler, collector, expander).foreach { contract =>
      assert(contract.reuseScope == ReuseScope.GenericPrimitive)
      assert(contract.correctness == CorrectnessClass.Structural)
      assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
  }

  it should "reject a block-capacity mismatch before composition" in {
    val scheduler = BlockOrchestrationContracts.scheduler(ScalarFormat.UInt(16), 64)
    val collector = BlockOrchestrationContracts.collector(ScalarFormat.UInt(16), 32)
    val modules = registry(scheduler, collector)

    val edge = modules.connect(
      BlockOrchestrationContracts.schedulerIdentity,
      "out",
      BlockOrchestrationContracts.collectorIdentity,
      "in"
    )
    assert(edge.isLeft)
    assert(edge.left.toOption.exists(
      _.contains("annotated block-capacity adapter required: 64 to 32")
    ))

    val cfgMismatch = TypeCompatibility.payload(
      input(scheduler, "cfg").payload,
      input(BlockOrchestrationContracts.scheduler(ScalarFormat.UInt(16), 32), "cfg").payload
    )
    assert(cfgMismatch.isInstanceOf[TypeCompatibility.Incompatible])
    assert(cfgMismatch.toString.contains("record parameter mismatch"))
  }

  it should "reject equal-width scalar reinterpretation inside block records" in {
    val uintCollector =
      BlockOrchestrationContracts.collector(ScalarFormat.UInt(16), 64)
    val floatCollector =
      BlockOrchestrationContracts.collector(ScalarFormat.binary16, 64)
    val uintExpander =
      BlockOrchestrationContracts.expander(ScalarFormat.UInt(16), 64)
    val floatExpander =
      BlockOrchestrationContracts.expander(ScalarFormat.binary16, 64)

    val annotated = TypeCompatibility.payload(
      input(uintCollector, "in").payload,
      input(floatCollector, "in").payload
    )
    val complete = TypeCompatibility.payload(
      input(uintExpander, "in").payload,
      input(floatExpander, "in").payload
    )

    Seq(annotated, complete).foreach { mismatch =>
      assert(mismatch.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
      assert(!mismatch.directlyConnectable)
      assert(mismatch.toString.contains("changes numeric representation"))
    }
  }

  it should "preserve an arbitrary typed payload through ElasticBuffer" in {
    val payload = PayloadType.Scalar(
      ScalarFormat.binary32,
      lanes = 1,
      envelope = ScalarEnvelope.FramedSampleBeat
    )
    val buffer = ElasticBufferContracts.buffer(
      payload,
      boundary = BoundarySemantics.Frame,
      entries = 2,
      isolateReady = true
    )
    val modules = registry(buffer)

    assert(buffer.inputs.head.payload == payload)
    assert(buffer.outputs.head.payload == payload)
    assert(buffer.inputs.head.semantics == buffer.outputs.head.semantics)
    assert(buffer.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(buffer.stateScope == StateScope.Beat)
    assert(buffer.maxOutputPerInput.contains(1))
    assert(buffer.inverse.contains(ElasticBufferContracts.identity))
    assert(CategoryContractPolicy.validate(buffer).isEmpty)
    assert(modules.connect(
      ElasticBufferContracts.identity,
      "out",
      ElasticBufferContracts.identity,
      "in"
    ).isRight)
  }

  it should "keep ElasticBuffer identity stable while rejecting invalid instances" in {
    val bytes = ElasticBufferContracts.buffer(
      PayloadType.Bytes(1, Some("example.format.byte-frame")),
      boundary = BoundarySemantics.Frame,
      entries = 1
    )
    val blocks = ElasticBufferContracts.buffer(
      PayloadType.Block(ScalarFormat.UInt(8), 32),
      boundary = BoundarySemantics.Block,
      entries = 4
    )

    assert(bytes.identity == blocks.identity)
    assert(bytes.inputs.head.payload != blocks.inputs.head.payload)
    assertThrows[IllegalArgumentException] {
      ElasticBufferContracts.buffer(PayloadType.Bytes(1), entries = 0)
    }
    assertThrows[IllegalArgumentException] {
      ElasticBufferContracts.buffer(
        PayloadType.Bytes(1),
        entries = 1,
        isolateReady = true
      )
    }
    assertThrows[IllegalArgumentException] {
      ElasticBufferContracts.buffer(
        PayloadType.Bytes(1),
        boundary = BoundarySemantics.Configuration
      )
    }
    assertThrows[IllegalArgumentException] {
      ElasticBufferContracts.buffer(
        PayloadType.Legacy(ByteDomain(1))
      )
    }
  }

  it should "describe a reciprocal byte-frame pass-through without erasing grammar" in {
    val formatIdentity = "example.format.detector-byte-frame"
    val pass = FramePassThroughContracts.passThrough(
      busBytes = 4,
      moduleId = 77,
      formatIdentity = Some(formatIdentity)
    )
    val modules = registry(pass)

    assert(pass.inputs.map(_.name) == Vector("cfg", "in"))
    assert(pass.outputs.map(_.name) == Vector("out", "result"))
    val bytes = PayloadType.Bytes(4, Some(formatIdentity))
    assert(input(pass, "in").payload == bytes)
    assert(output(pass, "out").payload == bytes)
    assert(input(pass, "cfg").payload == PayloadType.Record(
      "modularhwcomp.record.frame-command",
      Vector(
        RecordParameterBinding("bus-bytes", "4"),
        RecordParameterBinding("contract-version-bits", "8"),
        RecordParameterBinding("count-bits", "64"),
        RecordParameterBinding("element-bits-field-bits", "7"),
        RecordParameterBinding("flags-bits", "8"),
        RecordParameterBinding("frame-id-bits", "16")
      )
    ))
    assert(input(pass, "cfg").semantics.role == PortRole.Configuration)
    assert(input(pass, "in").semantics == output(pass, "out").semantics)
    assert(output(pass, "result").semantics.role == PortRole.Status)
    assert(pass.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(pass.stateScope == StateScope.Frame)
    assert(pass.correctness == CorrectnessClass.Exact)
    assert(pass.maxOutputPerInput.contains(1))
    assert(pass.inverse.contains(FramePassThroughContracts.identity))
    assert(pass.reuseScope == ReuseScope.GenericPrimitive)
    assert(CategoryContractPolicy.validate(pass).isEmpty)
    assert(modules.connect(
      FramePassThroughContracts.identity,
      "out",
      FramePassThroughContracts.identity,
      "in"
    ).isRight)
  }

  it should "reject byte width and grammar changes around frame pass-through" in {
    val alpha4 = FramePassThroughContracts.passThrough(
      4, formatIdentity = Some("example.format.alpha"))
    val alpha8 = FramePassThroughContracts.passThrough(
      8, formatIdentity = Some("example.format.alpha"))
    val beta4 = FramePassThroughContracts.passThrough(
      4, formatIdentity = Some("example.format.beta"))

    val width = TypeCompatibility.ports(
      output(alpha4, "out"), input(alpha8, "in"))
    val grammar = TypeCompatibility.ports(
      output(alpha4, "out"), input(beta4, "in"))
    assert(width.isInstanceOf[TypeCompatibility.ExplicitAdapterRequired])
    assert(width.toString.contains("byte-width adapter required"))
    assert(grammar.isInstanceOf[TypeCompatibility.Incompatible])
    assert(grammar.toString.contains("encoded format mismatch"))
    assert(input(alpha4, "cfg").payload != input(alpha8, "cfg").payload)

    assertThrows[IllegalArgumentException] {
      FramePassThroughContracts.passThrough(busBytes = 0)
    }
    assertThrows[IllegalArgumentException] {
      FramePassThroughContracts.passThrough(moduleId = -1)
    }
    assertThrows[IllegalArgumentException] {
      FramePassThroughContracts.passThrough(moduleId = 1 << 16)
    }
    assertThrows[IllegalArgumentException] {
      FramePassThroughContracts.passThrough(
        formatIdentity = Some("not a canonical identity"))
    }
  }

  it should "derive a truthful instance identity for an Opaque block format" in {
    val format = ScalarFormat.Opaque(24, "example.scalar.detector-word")
    val contract = BlockOrchestrationContracts.collector(format, 17)
    val formatBinding = contract.elaborationParameters.find(_.name == "format")
    val instance = ModuleInstanceIdentity.requireForContract(
      "blocking.opaque.collector",
      contract
    )

    assert(formatBinding.exists(
      _.value == "opaque:example.scalar.detector-word:24"
    ))
    assert(instance.parameterSet.value.contains(
      "format=opaque:example.scalar.detector-word:24"
    ))
    assert(ModuleInstanceRegistry.build(Seq(
      ModuleInstanceEntry(instance, contract)
    )).isRight)
  }

  it should "describe the atomic fork as one stored input and two exact outputs" in {
    val payload = DenseSideContracts.atomPayload(denseBits = 7, sideBits = 16)
    val fork = DecoupledFork2Contracts.fork(
      payload,
      boundary = BoundarySemantics.Frame
    )

    assert(fork.inputs.map(_.name) == Vector("in"))
    assert(fork.outputs.map(_.name) == Vector("first", "second"))
    assert(fork.ports.forall(_.payload == payload))
    assert(fork.ports.forall(
      _.semantics.transfer == TransferProtocol.ReadyValid
    ))
    assert(fork.ports.forall(
      _.semantics.boundary == BoundarySemantics.Frame
    ))
    assert(fork.category == ModuleCategory.StorageBuffering)
    assert(fork.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(fork.stateScope == StateScope.Beat)
    assert(fork.stallBehavior == StallBehavior.InternallyReserved)
    assert(fork.correctness == CorrectnessClass.Structural)
    assert(fork.maxOutputPerInput.contains(2))
    assert(fork.inverse.isEmpty)
    assert(CategoryContractPolicy.validate(fork).isEmpty)
    assert(TypeCompatibility.ports(
      output(fork, "first"),
      input(fork, "in")
    ) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      output(fork, "second"),
      input(fork, "in")
    ) == TypeCompatibility.Direct)
    assert(fork.elaborationParameters.map(_.name) ==
      Vector("boundary", "payload"))
  }

  it should "bind fork boundary and payload identity and reject untyped shapes" in {
    val byteFork = DecoupledFork2Contracts.fork(PayloadType.Bytes(1))
    val wordFork = DecoupledFork2Contracts.fork(PayloadType.Bits(
      bitsPerBeat = 64,
      order = BitOrder.LeastSignificantFirst
    ))

    assert(byteFork.identity == wordFork.identity)
    assert(byteFork.elaborationParameters != wordFork.elaborationParameters)
    assertThrows[IllegalArgumentException] {
      DecoupledFork2Contracts.fork(
        PayloadType.Bytes(1),
        boundary = BoundarySemantics.Configuration
      )
    }
    assertThrows[IllegalArgumentException] {
      DecoupledFork2Contracts.fork(PayloadType.Legacy(ByteDomain(1)))
    }
  }
}
