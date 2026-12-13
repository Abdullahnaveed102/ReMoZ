/*
 * ReMoZ | manifest | CcsdsMappedBlockReplayNativeContractsSpec
 *
 * - Publish one generic owner and one format-specific scheduler.
 * - Build a fully native bidirectional addressed ownership graph.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks artifact ownership, direct graph edges, and selected-phase schemas. */
class CcsdsMappedBlockReplayNativeContractsSpec extends AnyFlatSpec {
  behavior of "CCSDS mapped-block owner and replay contracts"

  private def port(
      contract: ModuleContract,
      direction: PortDirection,
      name: String): PortContract = contract.ports.find(item =>
    item.direction == direction && item.name == name).getOrElse(
    fail(s"${contract.identity} has no $direction port $name"))

  private def graph(
      value: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = value.fold(
    issues => fail(issues.map(issue =>
      s"${issue.code}: ${issue.message}").mkString("; ")),
    identity)

  it should "publish one generic owner and one format-specific scheduler" in {
    val format = ScalarFormat.UInt(16)
    val owner = CcsdsMappedBlockReplayContracts.store(format)
    val scheduler = CcsdsMappedBlockReplayContracts.scheduler(format)

    assert(owner.category == ModuleCategory.StorageBuffering)
    assert(owner.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(owner.reuseScope == ReuseScope.GenericPrimitive)
    assert(owner.stateScope == StateScope.Block)
    assert(owner.correctness == CorrectnessClass.Exact)

    assert(scheduler.category == ModuleCategory.ProtocolController)
    assert(scheduler.interfaceProfile == InterfaceProfile.ProtocolControl)
    assert(scheduler.reuseScope ==
      ReuseScope.FormatBoundary("ccsds121-basic"))
    assert(scheduler.stateScope == StateScope.Block)
    assert(scheduler.correctness == CorrectnessClass.Exact)

    Vector(owner, scheduler).foreach { contract =>
      val issues = CategoryContractPolicy.validate(contract)
      assert(issues.isEmpty, s"${contract.identity}: $issues")
    }
    assert(ModuleRegistry.build(Vector(
      RegistryEntry(owner), RegistryEntry(scheduler))).isRight)
  }

  it should "build a fully native bidirectional addressed ownership graph" in {
    val value = graph(CcsdsMappedBlockReplayContracts.ownerAndScheduler(
      ScalarFormat.UInt(16)))
    assert(value.nodeCount == 2)
    assert(value.edgeCount == 3)
    assert(value.nativeNodeCount == 2)
    assert(value.isFullyNative)
    assert(value.edges.map(edge =>
      s"${edge.producer.instanceKey}.${edge.outputName}->" +
        s"${edge.consumer.instanceKey}.${edge.inputName}") == Vector(
      "owner.descriptor->scheduler.descriptor",
      "scheduler.read->owner.read",
      "owner.read_out->scheduler.read_in"))
  }

  it should "connect selected outputs directly to existing Rice and format ports" in {
    val format = ScalarFormat.UInt(16)
    val scheduler = CcsdsMappedBlockReplayContracts.scheduler(format)
    val unary = CcsdsRiceFieldContracts.unaryEncoder(format)
    val remainder = CcsdsRiceFieldContracts.remainderEncoder(format)
    val formatter = CcsdsBasicBlockContracts.formatter(format)

    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "quotient"),
      port(unary, PortDirection.Input, "in")) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "unary_cfg"),
      port(unary, PortDirection.Input, "cfg")) == TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "remainder"),
      port(remainder, PortDirection.Input, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "remainder_cfg"),
      port(remainder, PortDirection.Input, "cfg")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "raw"),
      port(formatter, PortDirection.Input, "raw")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(scheduler, PortDirection.Output, "format_cfg"),
      port(formatter, PortDirection.Input, "cfg")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(unary, PortDirection.Output, "out"),
      port(formatter, PortDirection.Input, "unary")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(remainder, PortDirection.Output, "out"),
      port(formatter, PortDirection.Input, "remainder")) ==
      TypeCompatibility.Direct)
  }

  it should "distinguish local reference blocks from residual-only replay" in {
    val format = ScalarFormat.UInt(16)
    val owner = CcsdsMappedBlockReplayContracts.store(format)
    val scheduler = CcsdsMappedBlockReplayContracts.scheduler(format)
    val block = port(owner, PortDirection.Input, "in").payload
      .asInstanceOf[PayloadType.FramedNumericRecord]
    val raw = port(scheduler, PortDirection.Output, "raw").payload
      .asInstanceOf[PayloadType.FramedNumericRecord]
    val blockBindings = block.parameters.map(item =>
      item.name -> item.value).toMap
    val rawBindings = raw.parameters.map(item =>
      item.name -> item.value).toMap

    assert(block.schemaIdentity ==
      CcsdsMappedBlockReplayContracts.mappedBlockSchema)
    assert(blockBindings("frame-domain") ==
      "one-local-reference-then-zero-or-more-mapped-residuals")
    assert(rawBindings("frame-domain") ==
      "residuals-only-no-reference")
    assert(block != raw)
  }

  it should "reject signed, floating, null, and invalid elaboration domains" in {
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.store(ScalarFormat.SInt(16)))
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.scheduler(ScalarFormat.binary32))
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.store(null))
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.scheduler(
        ScalarFormat.UInt(16), maxCodes = 0))
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.scheduler(
        ScalarFormat.UInt(16), maxK = 16))
    assertThrows[IllegalArgumentException](
      CcsdsMappedBlockReplayContracts.scheduler(
        ScalarFormat.UInt(16), frameIdBits = 8))
  }
}
