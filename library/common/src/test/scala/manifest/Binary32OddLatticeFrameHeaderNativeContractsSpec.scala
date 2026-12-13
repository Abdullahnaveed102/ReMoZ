/*
 * ReMoZ | manifest | Binary32OddLatticeFrameHeaderNativeContractsSpec
 *
 * - Match the physical typed-header fields and widths exactly.
 * - Publish deterministic schema-1.7 paired format-boundary contracts.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.formats.binary32oddlattice.Binary32OddLatticeFrameHeader
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the physical and native-schema boundaries of the 20-byte BOL1 pair. */
class Binary32OddLatticeFrameHeaderNativeContractsSpec extends AnyFlatSpec {
  behavior of "native BOL1 binary32 odd-lattice header contracts"

  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))
  private def bindings(payload: PayloadType.Record): Map[String, String] =
    payload.parameters.map(binding => binding.name -> binding.value).toMap

  it should "match the physical typed-header fields and widths exactly" in {
    val physical = new Binary32OddLatticeFrameHeader(MaxBlockSize)
    assert(physical.elements.keys.toVector ==
      Vector("sourceItemCount", "errorBoundBits", "blockSize"))
    assert(physical.blockSize.getWidth == 7)
    assert(physical.errorBoundBits.getWidth == 32)
    assert(physical.sourceItemCount.getWidth == 64)

    val payload = Binary32OddLatticeFrameHeaderContracts.header(MaxBlockSize)
    assert(payload.schemaIdentity ==
      Binary32OddLatticeFrameHeaderContracts.headerRecordIdentity)
    assert(bindings(payload) == Map(
      "block-size-bits" -> "7",
      "block-size-domain" -> "one-through-64",
      "error-bound-format" -> ScalarFormat.binary32.canonicalName,
      "error-bound-domain" -> "positive-finite-nonzero-normal-or-subnormal",
      "field-00" -> "block-size-uint7",
      "field-01" -> "error-bound-binary32-stored-bits",
      "field-02" -> "source-item-count-uint64",
      "source-item-count-domain" -> "zero-through-block-size-times-two-to-32"
    ))
  }

  it should "publish deterministic schema-1.7 paired format-boundary contracts" in {
    val serializer =
      Binary32OddLatticeFrameHeaderContracts.serializer(MaxBlockSize)
    val parser = Binary32OddLatticeFrameHeaderContracts.parser(MaxBlockSize)

    assert(serializer.schema == ContractSchema.moduleContract17)
    assert(parser.schema == ContractSchema.moduleContract17)
    assert(serializer.schema.revision == SchemaRevision(1, 7))
    assert(serializer.contractRevision == SchemaRevision(1, 1))
    assert(parser.contractRevision == SchemaRevision(1, 1))
    assert(serializer.inputs.map(_.name) == Vector("in"))
    assert(serializer.outputs.map(_.name) == Vector("out", "done", "error"))
    assert(parser.inputs.map(_.name) == Vector("in"))
    assert(parser.outputs.map(_.name) == Vector("out", "error"))
    assert(serializer.category == ModuleCategory.InterfaceAdapter)
    assert(parser.category == ModuleCategory.InterfaceAdapter)
    assert(serializer.interfaceProfile == InterfaceProfile.FormatBoundary)
    assert(parser.interfaceProfile == InterfaceProfile.FormatBoundary)
    Vector(input(serializer, "in"), output(serializer, "out"),
      input(parser, "in"), output(parser, "out")).foreach { port =>
      assert(port.semantics.role == PortRole.Data)
      assert(port.semantics.transfer == TransferProtocol.ReadyValid)
      assert(port.semantics.boundary == BoundarySemantics.Frame)
      assert(port.semantics.ordering == OrderingSemantics.InOrder)
    }
    assert(serializer.stateScope == StateScope.Frame)
    assert(parser.stateScope == StateScope.Frame)
    assert(serializer.stallBehavior == StallBehavior.InternallyReserved)
    assert(parser.stallBehavior == StallBehavior.InternallyReserved)
    assert(serializer.correctness == CorrectnessClass.Exact)
    assert(parser.correctness == CorrectnessClass.Exact)
    assert(serializer.maxOutputPerInput.contains(20))
    assert(parser.maxOutputPerInput.contains(1))
    assert(serializer.inverse.isEmpty)
    assert(parser.inverse.isEmpty)
    assert(serializer.reuseScope ==
      ReuseScope.FormatBoundary("binary32-odd-lattice-bol1"))
    assert(parser.reuseScope == serializer.reuseScope)
    assert(serializer.elaborationParameters == parser.elaborationParameters)
    assert(serializer.elaborationParameters == ElaborationParameterBinding.canonical(
      "format" -> ScalarFormat.binary32.canonicalName,
      "header-bytes" -> "20",
      "max-block-size" -> "64"
    ))
    assert(serializer.numericOperationPolicy.isEmpty)
    assert(parser.numericOperationPolicy.isEmpty)
    assert(serializer.legacy.isEmpty && parser.legacy.isEmpty)
    Vector(serializer, parser).foreach { contract =>
      assert(CategoryContractPolicy.validate(contract).isEmpty,
        CategoryContractPolicy.validate(contract).mkString(", "))
    }
    assert(ModuleRegistry.build(Seq(
      RegistryEntry(serializer), RegistryEntry(parser))).isRight)
  }

  it should "freeze the exact formatted byte type and direct prefix edge" in {
    val serializer =
      Binary32OddLatticeFrameHeaderContracts.serializer(MaxBlockSize)
    val parser = Binary32OddLatticeFrameHeaderContracts.parser(MaxBlockSize)
    val expectedBytes = PayloadType.Bytes(
      1,
      Some("modularhwcomp.format.binary32-odd-lattice.bol1")
    )

    assert(Binary32OddLatticeFrameHeaderContracts.formatIdentity ==
      "modularhwcomp.format.binary32-odd-lattice.bol1")
    assert(Binary32OddLatticeFrameHeaderContracts.bytes == expectedBytes)
    assert(output(serializer, "out").payload == expectedBytes)
    assert(input(parser, "in").payload == expectedBytes)
    assert(input(serializer, "in").payload == output(parser, "out").payload)
    assert(TypeCompatibility.ports(
      output(serializer, "out"), input(parser, "in")) ==
      TypeCompatibility.Direct)
    assert(TypeCompatibility.payload(
      expectedBytes, PayloadType.Bytes(1, None))
      .isInstanceOf[TypeCompatibility.Incompatible])
  }

  it should "state every fixed byte, validation rule, marker, and reject behavior" in {
    val serializer =
      Binary32OddLatticeFrameHeaderContracts.serializer(MaxBlockSize)
    val parser = Binary32OddLatticeFrameHeaderContracts.parser(MaxBlockSize)
    val serializerIn = input(serializer, "in").description.toLowerCase
    val serializerOut = output(serializer, "out").description.toLowerCase
    val serializerDone = output(serializer, "done").description.toLowerCase
    val serializerError = output(serializer, "error").description.toLowerCase
    val parserIn = input(parser, "in").description.toLowerCase
    val parserOut = output(parser, "out").description.toLowerCase
    val parserError = output(parser, "error").description.toLowerCase

    Vector("blocksize in [1,maxblocksize]", "positive finite nonzero",
      "normal or subnormal", "zero is legal", "unsupportedconfig",
      "blocksize*2^32", "uint32 blockindex", "emits no byte")
      .foreach(p => assert(serializerIn.contains(p), p))
    Vector("exactly 20 scalar bytes", "ascii b,o,l,1", "literal 32",
      "literal zero flags and reserved", "u32 little-endian",
      "u64 little-endian", "only offset zero asserts framestart",
      "offset 19 asserts frameend if and only if sourceitemcount is zero",
      "nonempty frame continues with block payload bytes",
      "stable under backpressure")
      .foreach(p => assert(serializerOut.contains(p), p))
    assert(serializerDone.contains("canonical byte 19"))
    assert(serializerDone.contains("regardless of whether"))
    assert(serializerDone.contains("not a throughput claim"))
    assert(serializerError.contains("next-cycle one-shot unsupportedconfig"))
    assert(serializerError.contains("no prefix"))

    Vector("inline 20-byte frame prefix", "nbytes equal to one",
      "exact bol1 magic", "zero flags and reserved", "blocksize in [1,maxblocksize]",
      "frameend at offset 19 if and only if", "positive finite nonzero",
      "sourceitemcount no greater than blocksize*2^32",
      "little-endian multibyte fields")
      .foreach(p => assert(parserIn.contains(p), p))
    Vector("only after all 20 bytes", "every static, marker, capacity",
      "uint32 blockindex representability", "sourceitemcount zero remains legal", "never leak partial metadata")
      .foreach(p => assert(parserOut.contains(p), p))
    Vector("next-cycle one-shot malformedstream", "eventual asserted frame-end marker",
      "canonical fresh bol1 start", "retained as the next byte zero",
      "no decoded header is emitted").foreach(p => assert(parserError.contains(p), p))
  }

  it should "limit reciprocity and avoid complete-codec or performance claims" in {
    val serializer =
      Binary32OddLatticeFrameHeaderContracts.serializer(MaxBlockSize)
    val parser = Binary32OddLatticeFrameHeaderContracts.parser(MaxBlockSize)
    val allText = (serializer.ports ++ parser.ports)
      .map(_.description.toLowerCase).mkString(" ")

    assert(input(serializer, "in").description.toLowerCase.contains(
      "one typed header command"))
    assert(output(parser, "out").description.toLowerCase.contains(
      "one atomic stable backpressured typed header"))
    assert(!allText.contains("compression ratio is"))
    assert(!allText.contains("samples per cycle"))
    assert(!allText.contains("bounded-lossy codec"))
    assert(!allText.contains("complete codec"))
  }

  it should "build a native prefix connection without claiming a codec round trip" in {
    val graph = Binary32OddLatticeFrameHeaderInstanceGraphs.prefixConnection64
      .fold(issues => fail(issues.mkString(", ")), identity)
    assert(graph.identity ==
      Binary32OddLatticeFrameHeaderInstanceGraphs.prefixConnection64Identity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("serializer64", "parser64"))
    val edge = graph.edges.head
    assert(edge.producer.instanceKey == "serializer64")
    assert(edge.outputName == "out")
    assert(edge.consumer.instanceKey == "parser64")
    assert(edge.inputName == "in")
    assert(!graph.identity.value.contains("round-trip"))
  }

  it should "enforce the implementation block-capacity domain" in {
    assertThrows[IllegalArgumentException] {
      Binary32OddLatticeFrameHeaderContracts.serializer(0)
    }
    assertThrows[IllegalArgumentException] {
      Binary32OddLatticeFrameHeaderContracts.parser(65)
    }
    val narrow = Binary32OddLatticeFrameHeaderContracts.header(16)
    assert(bindings(narrow)("block-size-bits") == "5")
    assert(bindings(narrow)("block-size-domain") == "one-through-16")
  }
}
