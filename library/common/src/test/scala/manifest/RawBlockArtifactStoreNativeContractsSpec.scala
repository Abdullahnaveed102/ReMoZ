/*
 * ReMoZ | manifest | RawBlockArtifactStoreNativeContractsSpec
 *
 * - Match every physical descriptor, read, response, and release field.
 * - Publish a deterministic schema-1.7 generic addressed-store contract.
 */

package modularhwcomp.manifest

import modularhwcomp.api.ScalarFormat
import modularhwcomp.conformance.CategoryContractPolicy
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the physical/native boundary of the generic exact raw owner. */
class RawBlockArtifactStoreNativeContractsSpec extends AnyFlatSpec {
  behavior of "native raw block artifact store contract"

  private val Format = ScalarFormat.binary32
  private val MaxBlockSize = 64

  private def input(contract: ModuleContract, name: String): PortContract =
    contract.inputs.find(_.name == name).getOrElse(fail(s"missing input $name"))
  private def output(contract: ModuleContract, name: String): PortContract =
    contract.outputs.find(_.name == name).getOrElse(fail(s"missing output $name"))

  it should "match every physical descriptor, read, response, and release field" in {
    val descriptor = new RawBlockArtifactDescriptor(MaxBlockSize)
    val read = new RawBlockArtifactReadRequest(MaxBlockSize)
    val response = new RawBlockArtifactReadResponse(32, MaxBlockSize)
    val release = new RawBlockArtifactRelease

    assert(descriptor.elements.keys.toVector == Vector(
      "selectionStatus", "artifactAvailable", "tag"))
    assert(descriptor.selectionStatus.getWidth == 4)
    assert(descriptor.artifactAvailable.getWidth == 1)
    assert(descriptor.tag.elements.keys.toVector ==
      Vector("lastBlock", "itemCount", "blockIndex", "frameId"))

    assert(read.elements.keys.toVector == Vector("position", "tag"))
    assert(read.position.getWidth == 6)
    assert(response.elements.keys.toVector ==
      Vector("storedBits", "position", "tag"))
    assert(response.storedBits.getWidth == 32)
    assert(response.position.getWidth == 6)
    assert(release.elements.keys.toVector == Vector("tag"))

    val blockOneRead = new RawBlockArtifactReadRequest(1)
    val blockOneResponse = new RawBlockArtifactReadResponse(16, 1)
    assert(blockOneRead.position.getWidth == 1)
    assert(blockOneResponse.position.getWidth == 1)

    val contract = RawBlockArtifactStoreContracts.store(Format, MaxBlockSize)
    assert(input(contract, "cfg").payload ==
      RawBlockArtifactStoreContracts.blockTag(MaxBlockSize))
    assert(input(contract, "in").payload ==
      RawBlockArtifactStoreContracts.scalarInput(Format, MaxBlockSize))
    assert(output(contract, "descriptor").payload ==
      RawBlockArtifactStoreContracts.descriptor(Format, MaxBlockSize))
    assert(input(contract, "read").payload ==
      RawBlockArtifactStoreContracts.readRequest(Format, MaxBlockSize))
    assert(output(contract, "read_out").payload ==
      RawBlockArtifactStoreContracts.readResponse(Format, MaxBlockSize))
    assert(input(contract, "release").payload ==
      RawBlockArtifactStoreContracts.release(Format, MaxBlockSize))
  }

  it should "publish a deterministic schema-1.7 generic addressed-store contract" in {
    val first = RawBlockArtifactStoreContracts.store(Format, MaxBlockSize)
    val second = RawBlockArtifactStoreContracts.store(Format, MaxBlockSize)

    assert(first == second)
    assert(first.schema == ContractSchema.moduleContract17)
    assert(first.schema.revision == SchemaRevision(1, 7))
    assert(first.contractRevision == SchemaRevision(1, 0))
    assert(first.identity == RawBlockArtifactStoreContracts.identity)
    assert(first.category == ModuleCategory.StorageBuffering)
    assert(first.interfaceProfile == InterfaceProfile.AddressedStore)
    assert(first.ports.map(_.name) == Vector(
      "cfg", "in", "descriptor", "read", "read_out", "release",
      "error", "busy"
    ))
    assert(first.stateScope == StateScope.Block)
    assert(first.stallBehavior == StallBehavior.InternallyReserved)
    assert(first.correctness == CorrectnessClass.Exact)
    assert(first.maxOutputPerInput.isEmpty)
    assert(first.inverse.isEmpty)
    assert(first.reuseScope == ReuseScope.GenericPrimitive)
    assert(first.elaborationParameters == ElaborationParameterBinding.canonical(
      "format" -> Format.canonicalName,
      "max-block-size" -> "64",
      "storage" -> "sync-read-memory"
    ))
    assert(first.numericOperationPolicy.isEmpty)
    assert(first.legacy.isEmpty)
    assert(CategoryContractPolicy.validate(first).isEmpty,
      CategoryContractPolicy.validate(first).mkString(", "))
    assert(ModuleRegistry.build(Seq(RegistryEntry(first))).isRight)
  }

  it should "state one outcome, atomic publication, and exact full-tag lifetime" in {
    val contract = RawBlockArtifactStoreContracts.store(Format, MaxBlockSize)
    val cfgText = input(contract, "cfg").description.toLowerCase
    val inText = input(contract, "in").description.toLowerCase
    val descriptorText = output(contract, "descriptor").description.toLowerCase
    val readText = input(contract, "read").description.toLowerCase
    val responseText = output(contract, "read_out").description.toLowerCase
    val releaseText = input(contract, "release").description.toLowerCase
    val errorText = output(contract, "error").description.toLowerCase

    Vector("every accepted", "exactly one stable descriptor",
      "non-owning").foreach(text => assert(cfgText.contains(text), text))
    Vector("exactly cfg.itemcount", "complete commanded extent",
      "no partial read service").foreach(text =>
      assert(inText.contains(text), text))
    Vector("exact cfg tag", "reads remain hidden", "owns no readable state")
      .foreach(text => assert(descriptorText.contains(text), text))
    Vector("exact full-tag identity", "asserted request fences release",
      "preserving the live artifact").foreach(text =>
      assert(readText.contains(text), text))
    Vector("exact retained", "stable under backpressure").foreach(text =>
      assert(responseText.contains(text), text))
    Vector("no read is asserted", "exact full-tag match",
      "preserves the live artifact").foreach(text =>
      assert(releaseText.contains(text), text))
    Vector("next-cycle", "authoritative transaction outcome").foreach(text =>
      assert(errorText.contains(text), text))
  }

  it should "keep equal-width scalar meanings distinct while sharing one RTL contract" in {
    val uint32 = RawBlockArtifactStoreContracts.store(ScalarFormat.UInt(32), 64)
    val binary32 = RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 64)
    assert(input(uint32, "in").payload != input(binary32, "in").payload)
    assert(output(uint32, "read_out").payload !=
      output(binary32, "read_out").payload)
    assert(uint32.identity == binary32.identity)
    assert(uint32.reuseScope == ReuseScope.GenericPrimitive)
  }

  it should "build one fully native service node with no fictitious edge" in {
    val service =
      RawBlockArtifactStoreInstanceGraphs.serviceBinary32Block64
        .fold(issues => fail(issues.mkString(", ")), identity)
    assert(service.identity ==
      RawBlockArtifactStoreInstanceGraphs.serviceBinary32Block64Identity)
    assert(service.nodeCount == 1)
    assert(service.edgeCount == 0)
    assert(service.nativeNodeCount == 1)
    assert(service.isFullyNative)
    assert(service.registry.identities.map(_.instanceKey) == Vector("rawstore64"))
  }

  it should "reject unsupported constructor and contract parameters" in {
    assertThrows[IllegalArgumentException] {
      new RawBlockArtifactDescriptor(0)
    }
    assertThrows[IllegalArgumentException] {
      new RawBlockArtifactReadResponse(0, 1)
    }
    assertThrows[IllegalArgumentException] {
      RawBlockArtifactStoreContracts.store(Format, 0)
    }
    assertThrows[IllegalArgumentException] {
      RawBlockArtifactStoreContracts.store(Format, 4097)
    }
    assertThrows[IllegalArgumentException] {
      RawBlockArtifactStoreContracts.store(null, 64)
    }
  }
}
