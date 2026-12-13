/*
 * ReMoZ | manifest | DenseSideFrameStorageNativeContractsSpec
 *
 * - Declare exact physical ports, profiles, parameters, and inverses.
 * - Type canonical, sentinel, sequential, and owner records separately.
 */

package modularhwcomp.manifest

import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the four physical dense/side storage boundaries and honest graphs. */
class DenseSideFrameStorageNativeContractsSpec extends AnyFlatSpec {
  behavior of "dense/side frame storage native contracts"

  private def port(contract: ModuleContract, name: String): PortContract =
    contract.ports.find(_.name == name).getOrElse(
      fail("missing port " + name))

  private def bindings(payload: PayloadType): Map[String, String] =
    payload.asInstanceOf[PayloadType.Record].parameters.map(binding =>
      binding.name -> binding.value).toMap

  private def parameters(contract: ModuleContract): Map[String, String] =
    contract.elaborationParameters.map(binding =>
      binding.name -> binding.value).toMap

  private def requireGraph(
      result: Either[Vector[ModuleInstanceGraphIssue], ModuleInstanceGraph]
  ): ModuleInstanceGraph = result.fold(
    issues => fail(issues.map(issue =>
      issue.code + ": " + issue.message).mkString("; ")),
    identity
  )

  private val writer =
    DenseSideFrameStorageContracts.frameWriter(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 64,
      maxSideItems = 64,
      frameIdBits = 16,
      metadataBits = 39
    )

  private val reader =
    DenseSideFrameStorageContracts.frameReader(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 64,
      maxSideItems = 64,
      frameIdBits = 16,
      metadataBits = 39
    )

  private val addressedReader =
    DenseSideFrameStorageContracts.frameReaderAddressed(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 64,
      maxSideItems = 64,
      frameIdBits = 16,
      metadataBits = 39,
      sideSentinel = None,
      useExplicitBlockRam = true
    )

  private val sentinelReader =
    DenseSideFrameStorageContracts.frameReaderAddressed(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 64,
      maxSideItems = 64,
      frameIdBits = 16,
      metadataBits = 39,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )

  private val addressedStore =
    DenseSideFrameStorageContracts.frameStoreAddressed(
      denseBits = 7,
      sideBits = 16,
      maxDenseItems = 64,
      maxSideItems = 64,
      frameIdBits = 16,
      metadataBits = 39,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )

  it should "declare exact physical ports, profiles, parameters, and inverses" in {
    assert(writer.identity == DenseSideFrameStorageContracts.writerIdentity)
    assert(reader.identity == DenseSideFrameStorageContracts.readerIdentity)
    assert(addressedReader.identity ==
      DenseSideFrameStorageContracts.addressedReaderIdentity)
    assert(addressedStore.identity ==
      DenseSideFrameStorageContracts.addressedStoreIdentity)

    Vector(writer, reader, addressedReader, addressedStore).foreach {
      contract =>
        assert(contract.category == ModuleCategory.StorageBuffering)
        assert(contract.stateScope == StateScope.Frame)
        assert(contract.stallBehavior == StallBehavior.InternallyReserved)
        assert(contract.correctness == CorrectnessClass.Structural)
        assert(contract.reuseScope == ReuseScope.GenericPrimitive)
        assert(CategoryContractPolicy.validate(contract).isEmpty)
    }
    assert(writer.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(reader.interfaceProfile == InterfaceProfile.FrameTransform)
    assert(addressedReader.interfaceProfile ==
      InterfaceProfile.FrameTransform)
    assert(addressedStore.interfaceProfile == InterfaceProfile.AddressedStore)

    assert(writer.ports.map(_.name) ==
      Vector("cfg", "dense", "side", "out", "error"))
    assert(reader.ports.map(_.name) ==
      Vector("in", "metadata", "dense", "side", "error"))
    assert(addressedReader.ports.map(_.name) ==
      Vector("in", "metadata", "dense", "side", "error"))
    assert(addressedStore.ports.map(_.name) == Vector(
      "cfg",
      "dense_in",
      "side_in",
      "descriptor",
      "dense_read",
      "dense_out",
      "side_read",
      "side_out",
      "release",
      "error"
    ))

    assert(writer.maxOutputPerInput.contains(1))
    assert(reader.maxOutputPerInput.contains(129))
    assert(addressedReader.maxOutputPerInput.contains(129))
    assert(addressedStore.maxOutputPerInput.isEmpty)
    assert(writer.inverse.contains(
      DenseSideFrameStorageContracts.readerIdentity))
    assert(reader.inverse.contains(
      DenseSideFrameStorageContracts.writerIdentity))
    assert(addressedReader.inverse.isEmpty)
    assert(addressedStore.inverse.isEmpty)

    assert(parameters(writer) == Map(
      "dense-bits" -> "7",
      "frame-id-bits" -> "16",
      "max-dense-items" -> "64",
      "max-side-items" -> "64",
      "metadata-bits" -> "39",
      "side-bits" -> "16"
    ))
    assert(parameters(reader) == parameters(writer) +
      ("capture-before-validation" -> "false"))
    assert(parameters(addressedReader) == Map(
      "dense-bits" -> "7",
      "frame-id-bits" -> "16",
      "max-dense-items" -> "64",
      "max-side-items" -> "64",
      "metadata-bits" -> "39",
      "side-bits" -> "16",
      "side-sentinel" -> "none",
      "use-block-ram-hint" -> "false",
      "use-explicit-block-ram" -> "true"
    ))
    assert(parameters(addressedStore)("side-sentinel") == "0")
    assert(parameters(addressedStore)("use-explicit-block-ram") == "true")
  }

  it should "type canonical, sentinel, sequential, and owner records separately" in {
    assert(TypeCompatibility.ports(
      port(writer, "out"), port(reader, "in")) ==
        TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(writer, "out"), port(addressedReader, "in")) ==
        TypeCompatibility.Direct)
    assert(TypeCompatibility.ports(
      port(writer, "out"), port(sentinelReader, "in")
    ).isInstanceOf[TypeCompatibility.Incompatible])

    assert(bindings(port(writer, "out").payload)(
      "sentinel-relation") == "not-required")
    assert(bindings(port(sentinelReader, "in").payload)(
      "sentinel-relation") ==
        "dense-equals-sentinel-iff-needs-side")
    assert(bindings(port(sentinelReader, "in").payload)(
      "sentinel-value") == "0")
    assert(port(sentinelReader, "in").payload ==
      DenseSideFrameStorageContracts.canonicalStoredFrame(
        7, 16, 64, 64, 16, 39, Some(0)))

    assert(port(reader, "metadata").payload !=
      port(addressedStore, "descriptor").payload)
    assert(bindings(port(addressedStore, "descriptor").payload)(
      "ownership") == "retained-until-exact-frame-id-release")
    assert(bindings(port(addressedStore, "descriptor").payload)(
      "capture-validation") ==
        "markers-cardinality-capacity-and-configured-sentinel")

    val joiner = DenseSideContracts.joiner(7, 16)
    assert(TypeCompatibility.ports(
      port(addressedStore, "dense_out"), port(joiner, "dense")
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(TypeCompatibility.ports(
      port(addressedStore, "side_out"), port(joiner, "side")
    ).isInstanceOf[TypeCompatibility.Incompatible])
    assert(port(addressedStore, "dense_read").payload !=
      port(addressedStore, "side_read").payload)

    val inferredStore =
      DenseSideFrameStorageContracts.frameStoreAddressed(
        7, 16, 64, 64, metadataBits = 39, sideSentinel = Some(0))
    assert(port(inferredStore, "descriptor").payload ==
      port(addressedStore, "descriptor").payload)
    assert(ModuleInstanceIdentity.requireForContract(
      "inferred", inferredStore).parameterSet !=
      ModuleInstanceIdentity.requireForContract(
        "explicit", addressedStore).parameterSet)
  }

  it should "lock validation, reservation, no-timeout, and ownership lifecycle" in {
    assert(port(writer, "cfg").description.contains(
      "data cannot transfer on the config acceptance edge"))
    assert(port(writer, "dense").description.contains(
      "without assigning a sentinel meaning"))
    assert(port(writer, "side").description.contains(
      "missing required tail has no timeout"))
    assert(port(writer, "out").description.contains(
      "canonical zero-padded record"))
    assert(port(writer, "error").description.contains(
      "aborts the partial frame"))

    assert(port(reader, "in").description.contains(
      "checked before any output is exposed"))
    assert(port(reader, "metadata").description.contains(
      "before either replay stream"))
    assert(port(reader, "dense").description.contains(
      "independently stalled from side replay"))
    assert(port(reader, "error").description.contains(
      "no metadata, dense, or side prefix is exposed"))

    assert(port(addressedReader, "in").description.contains(
      "ready is delayed until final capture"))
    assert(port(addressedReader, "in").description.contains(
      "withdrawn source has no timeout"))
    assert(port(addressedReader, "metadata").description.contains(
      "optional sentinel relation all validate"))
    assert(port(addressedReader, "error").description.contains(
      "no partial output leaks"))

    assert(port(addressedStore, "descriptor").description.contains(
      "no read is admitted until it transfers"))
    assert(port(addressedStore, "dense_read").description.contains(
      "asserted read has priority over release"))
    assert(port(addressedStore, "dense_read").description.contains(
      "invalid requests are consumed with no response"))
    assert(port(addressedStore, "dense_read").description.contains(
      "initiation interval is two cycles"))
    assert(port(addressedStore, "side_read").description.contains(
      "one in-range side address may be outstanding independently"))
    assert(port(addressedStore, "side_read").description.contains(
      "initiation interval is two cycles"))
    assert(port(addressedStore, "release").description.contains(
      "held responses clear"))
    assert(port(addressedStore, "release").description.contains(
      "mismatch retains it"))
    assert(port(addressedStore, "error").description.contains(
      "wrong release preserve the published owner"))
  }

  it should "build the native two-node writer-reader graph" in {
    val graph = requireGraph(
      DenseSideFrameStorageInstanceGraphs.writerReader(
        7, 16, 64, 64, metadataBits = 39))
    assert(graph.identity ==
      DenseSideFrameStorageInstanceGraphs.writerReaderIdentity)
    assert(graph.nodeCount == 2)
    assert(graph.edgeCount == 1)
    assert(graph.nativeNodeCount == 2)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("writer", "reader"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) ==
      Vector("writer.out->reader.in"))
    assert(!graph.registry.identities.exists(
      _.module == DenseSideFrameStorageContracts.addressedStoreIdentity))
  }

  it should "build the native split-writer-reader-join graph" in {
    val graph = requireGraph(
      DenseSideFrameStorageInstanceGraphs.splitStoreReplayJoin(
        7, 16, 64, 64, metadataBits = 39))
    assert(graph.identity ==
      DenseSideFrameStorageInstanceGraphs.splitStoreReplayJoinIdentity)
    assert(graph.nodeCount == 4)
    assert(graph.edgeCount == 5)
    assert(graph.nativeNodeCount == 4)
    assert(graph.legacyNodeCount == 0)
    assert(graph.isFullyNative)
    assert(graph.registry.identities.map(_.instanceKey).toSet ==
      Set("splitter", "writer", "reader", "joiner"))
    assert(graph.edges.map(edge =>
      edge.producer.instanceKey + "." + edge.outputName + "->" +
        edge.consumer.instanceKey + "." + edge.inputName) == Vector(
      "splitter.dense->writer.dense",
      "splitter.side->writer.side",
      "writer.out->reader.in",
      "reader.dense->joiner.dense",
      "reader.side->joiner.side"
    ))
    assert(!graph.registry.identities.exists(
      _.module == DenseSideFrameStorageContracts.addressedStoreIdentity))
  }

  it should "reject unsafe bounds, sentinel values, and capacity mismatches" in {
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameWriter(
        0, 16, 64, 64))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameWriter(
        7, 0, 64, 64))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameWriter(
        7, 16, Int.MaxValue, 64))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameWriter(
        7, 16, 64, 65))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameReader(
        7, 16, Int.MaxValue - 2, 2))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameReaderAddressed(
        7, 16, 1, 1))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameReaderAddressed(
        7, 16, 64, 64, sideSentinel = Some(-1)))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameReaderAddressed(
        7, 16, 64, 64, sideSentinel = Some(128)))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameReaderAddressed(
        7, 16, 64, 64,
        useBlockRamHint = true,
        useExplicitBlockRam = true))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameStoreAddressed(
        7, 16, 64, 64, frameIdBits = 0))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.frameStoreAddressed(
        7, 16, 64, 64, metadataBits = 0))
    assertThrows[IllegalArgumentException](
      DenseSideFrameStorageContracts.release(0))

    val smaller = DenseSideFrameStorageContracts.frameReader(
      7, 16, 32, 32, metadataBits = 39)
    assert(TypeCompatibility.payload(
      port(writer, "out").payload,
      port(smaller, "in").payload
    ).isInstanceOf[TypeCompatibility.Incompatible])
  }
}
