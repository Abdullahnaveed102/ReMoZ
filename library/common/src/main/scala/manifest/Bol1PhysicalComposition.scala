/*
 * ReMoZ | manifest | Bol1PhysicalComposition
 *
 * Contributor-owned BOL1 layouts: immutable metadata, never inferred from IO.
 * - Methods: entry, forwardEntries, inverseEntries.
 */

package modularhwcomp.manifest

import chisel3._
import chisel3.experimental.BaseModule
import chisel3.util.{DecoupledIO, log2Ceil}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/** Contributor-owned BOL1 layouts: immutable metadata, never inferred from IO. */
object Bol1PhysicalComposition {
  import PhysicalRecordLayout._

  val status: PhysicalRecordLayout = EnumLeaf(4, "modularhwcomp.protocol.StreamStatus",
    Vector("Success", "UnsupportedConfig", "ProtocolViolation", "ArithmeticOverflow",
      "CapacityExceeded", "MalformedStream", "LengthMismatch", "InvalidOffset",
      "ChecksumMismatch", "ErrorBoundViolation", "InternalError").zipWithIndex
      .map { case (name, value) => name -> BigInt(value) })
  val tag: PhysicalRecordLayout = bundle(Vector(
    "frameId" -> UIntLeaf(16), "blockIndex" -> UIntLeaf(32),
    "itemCount" -> UIntLeaf(32), "lastBlock" -> BoolLeaf))
  private val release = bundle(Vector("tag" -> tag))
  private val numericFields = Vector(
    "scale" -> SIntLeaf(9), "base" -> SIntLeaf(64), "step" -> UIntLeaf(64))
  private val extentFields = Vector("nSamples" -> UIntLeaf(1),
    "frameStart" -> BoolLeaf, "frameEnd" -> BoolLeaf)

  def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)

  def forwardEntries(n: Int): Vector[ModuleInstanceEntry] = Vector(
    entry("rawstore64", RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, n)),
    entry("splitter1", FramedFloatingDomainBoundaryContracts.splitter(ScalarFormat.binary32, 1)),
    entry("dyadic1", FramedBinary32DyadicContracts.encoder(1)),
    entry("scaler64", FramedBinary32BlockScaledInt64Contracts.scaler(n)),
    entry("proof64", Binary32OddLatticeProofBlockContracts.block(n)),
    entry("candidatestore64", Binary32OddLatticeCandidateArtifactStoreContracts.store(n)),
    entry("cost64", Binary32OddLatticeBlockCostContracts.calculator(n)),
    entry("selector64", Binary32OddLatticeBlockStrictSelectorContracts.selector(n)),
    entry("scheduled64", Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(n)))

  def inverseEntries(n: Int): Vector[ModuleInstanceEntry] = Vector(
    entry("parser64", Binary32OddLatticeBlockPayloadParserAddressedContracts.parser(n)),
    entry("reconstructor64", Binary32OddLatticeBlockReconstructorAddressedContracts.reconstructor(n)))

  def frameEntries(n: Int, inverse: Boolean): Vector[ModuleInstanceEntry] =
    if (inverse) Vector(
      entry("header", Binary32OddLatticeFrameHeaderContracts.parser(n)),
      entry("block", Binary32OddLatticeBlockPayloadDecompressorAddressedContracts.decompressor(n)))
    else Vector(
      entry("header", Binary32OddLatticeFrameHeaderContracts.serializer(n)),
      entry("block", Binary32OddLatticeBlockCompressorAddressedContracts.compressor(n)))

  /** Register exact payload identities; width equality alone cannot select a layout. */
  def layouts(n: Int): PhysicalRecordLayoutRegistry = {
    require(n >= 1 && n <= 64)
    val count = UIntLeaf(log2Ceil(n + 1))
    val position = UIntLeaf(math.max(1, log2Ceil(n)))
    val addressed = Vector("tag" -> tag, "position" -> position)
    val candidateFields = Vector("code" -> UIntLeaf(64),
      "bypassBits" -> UIntLeaf(32), "bypass" -> BoolLeaf)
    val proofFields = Vector("tag" -> tag, "candidateAvailable" -> BoolLeaf,
      "selectionStatus" -> status) ++ numericFields
    val formatFields = numericFields ++ Vector("bitWidth" -> UIntLeaf(7),
      "bypassCount" -> count)
    val byteCounts = Vector("bitmapByteCount", "codeBitCount", "codeByteCount",
      "bypassByteCount", "rawBlockByteCount", "candidateBlockByteCount")
      .map(_ -> UIntLeaf(64))
    val scaleDecision = bundle(Vector("tag" -> tag,
      "candidateAvailable" -> BoolLeaf, "selectionStatus" -> status,
      "scale" -> SIntLeaf(9)))
    val commit = bundle(Vector("rawTag" -> tag, "candidateTag" -> tag,
      "status" -> status, "serialized" -> BoolLeaf,
      "committedByteCount" -> UIntLeaf(64), "rawOwnerReleased" -> BoolLeaf,
      "candidateOwnerReleased" -> BoolLeaf))
    val reconstruction = bundle(Vector("tag" -> tag,
      "reconstructedAvailable" -> BoolLeaf, "reconstructionStatus" -> status))
    val registrations: Vector[(PayloadType, PhysicalRecordLayout)] = Vector(
      FramedFloatingDomainBoundaryContracts.splitRecord(ScalarFormat.binary32, 1) ->
        bundle(Vector("finiteNormalBits" -> VectorOf(1, UIntLeaf(32)),
          "bypassBits" -> VectorOf(1, UIntLeaf(32)), "bypassMask" -> UIntLeaf(1)) ++ extentFields),
      FramedBinary32DyadicContracts.dyadicRecord(1) ->
        bundle(Vector("coefficient" -> VectorOf(1, SIntLeaf(25)),
          "binaryExponent" -> VectorOf(1, SIntLeaf(9)),
          "bypassBits" -> VectorOf(1, UIntLeaf(32)), "bypassMask" -> UIntLeaf(1)) ++ extentFields),
      FramedBinary32BlockScaledInt64Contracts.scaledRecord(n) ->
        bundle(Vector("scaledValue" -> SIntLeaf(64),
          "bypassBits" -> UIntLeaf(32), "bypass" -> BoolLeaf) ++ extentFields),
      FramedBinary32BlockScaledInt64Contracts.blockTag(n) -> tag,
      FramedBinary32BlockScaledInt64Contracts.decision(n) -> scaleDecision,
      Binary32OddLatticeProofBlockContracts.command(n) ->
        bundle(Vector("scaleDecision" -> scaleDecision, "errorBoundBits" -> UIntLeaf(32))),
      Binary32OddLatticeProofBlockContracts.decision(n) -> bundle(proofFields),
      Binary32OddLatticeProofBlockContracts.candidate(n) -> bundle(candidateFields ++ extentFields),
      Binary32OddLatticeCandidateArtifactStoreContracts.descriptor(n) ->
        bundle(proofFields ++ Vector("bitWidth" -> UIntLeaf(7), "bypassCount" -> count)),
      Binary32OddLatticeCandidateArtifactStoreContracts.readRequest(n) -> bundle(addressed),
      Binary32OddLatticeCandidateArtifactStoreContracts.readResponse(n) -> bundle(addressed ++ candidateFields),
      Binary32OddLatticeCandidateArtifactStoreContracts.release(n) -> release,
      RawBlockArtifactStoreContracts.descriptor(ScalarFormat.binary32, n) ->
        bundle(Vector("tag" -> tag, "artifactAvailable" -> BoolLeaf, "selectionStatus" -> status)),
      RawBlockArtifactStoreContracts.readRequest(ScalarFormat.binary32, n) -> bundle(addressed),
      RawBlockArtifactStoreContracts.release(ScalarFormat.binary32, n) -> release,
      Binary32OddLatticeBlockCostContracts.result(n) -> bundle(
        Vector("tag" -> tag, "rawCostAvailable" -> BoolLeaf, "candidateOwnerLive" -> BoolLeaf,
          "candidateCostAvailable" -> BoolLeaf, "selectionStatus" -> status) ++ formatFields ++
          Vector("candidateMode" -> UIntLeaf(8), "numericCount" -> count) ++ byteCounts),
      Binary32OddLatticeBlockStrictSelectorContracts.result(n) -> bundle(
        Vector("rawTag" -> tag, "candidateTag" -> tag, "rawOwnerLive" -> BoolLeaf,
          "candidateOwnerLive" -> BoolLeaf, "serializeAvailable" -> BoolLeaf,
          "selectionStatus" -> status, "candidateStatus" -> status, "selectedMode" -> UIntLeaf(8)) ++
          formatFields ++ Vector("numericCount" -> count) ++ byteCounts ++
          Vector("selectedBlockByteCount" -> UIntLeaf(64))),
      Binary32OddLatticeBlockPayloadParserAddressedContracts.command(n) ->
        bundle(Vector("tag" -> tag, "errorBoundBits" -> UIntLeaf(32))),
      Binary32OddLatticeBlockPayloadParserAddressedContracts.descriptor(n) -> bundle(
        Vector("tag" -> tag, "artifactAvailable" -> BoolLeaf, "parseStatus" -> status,
          "mode" -> UIntLeaf(8)) ++ formatFields ++ Vector("numericCount" -> count,
          "parsedBlockByteCount" -> UIntLeaf(64))),
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readRequest(n) -> bundle(addressed),
      Binary32OddLatticeBlockPayloadParserAddressedContracts.readResponse(n) ->
        bundle(addressed ++ Vector("rawBits" -> UIntLeaf(32)) ++ candidateFields),
      Binary32OddLatticeBlockPayloadParserAddressedContracts.release(n) -> release,
      Binary32OddLatticeBlockReconstructorAddressedContracts.decision(n) -> reconstruction,
      Binary32OddLatticeBlockCompressorAddressedContracts.command(n) ->
        bundle(Vector("tag" -> tag, "errorBoundBits" -> UIntLeaf(32))),
      Binary32OddLatticeBlockCompressorAddressedContracts.completion -> commit,
      Binary32OddLatticeFrameHeaderContracts.header(n) -> bundle(Vector(
        "blockSize" -> count, "errorBoundBits" -> UIntLeaf(32), "sourceItemCount" -> UIntLeaf(64))))
    registrations.foldLeft(PhysicalRecordLayoutRegistry.empty) {
      case (registry, (payload, layout)) => registry.register(payload, layout)
    }
  }

  /** Elaboration-only switch provides a matched ordinary-wiring control. */
  final class Wiring(
      identity: ModuleIdentity, val entries: Vector[ModuleInstanceEntry],
      n: Int, enabled: Boolean) {
    private val ledger = new ContractCheckedConnectionLedger(identity, entries,
      layouts(n), requireVerifiedPayloadShapes = true)
    def instance(key: String): ModuleInstanceEntry = entries.find(_.identity.instanceKey == key).get
    def connect[T <: Data](producer: BaseModule with ContractBoundModule,
        out: DecoupledIO[T], producerKey: String, outName: String,
        consumer: BaseModule with ContractBoundModule,
        in: DecoupledIO[T], consumerKey: String, inName: String): Unit = {
      if (enabled) ledger.connect(
        ledger.bindOutput(producer, out, instance(producerKey), outName),
        ledger.bindInput(consumer, in, instance(consumerKey), inName))
      else in <> out
    }
    def parentIn[T <: Data](owner: BaseModule with ContractBoundModule,
        port: DecoupledIO[T], key: String, name: String, reason: String): Unit =
      if (enabled) ledger.parentOwned(ledger.bindInput(owner, port, instance(key), name), reason)
    def parentOut[T <: Data](owner: BaseModule with ContractBoundModule,
        port: DecoupledIO[T], key: String, name: String, reason: String): Unit =
      if (enabled) ledger.parentOwned(ledger.bindOutput(owner, port, instance(key), name), reason)
    def externalIn[T <: Data](owner: BaseModule with ContractBoundModule,
        port: DecoupledIO[T], key: String, name: String, reason: String): Unit =
      if (enabled) ledger.externallyExposed(ledger.bindInput(owner, port, instance(key), name), reason)
    def externalOut[T <: Data](owner: BaseModule with ContractBoundModule,
        port: DecoupledIO[T], key: String, name: String, reason: String): Unit =
      if (enabled) ledger.externallyExposed(ledger.bindOutput(owner, port, instance(key), name), reason)
    def account(key: String, direction: PortDirection, name: String, reason: String): Unit =
      if (enabled) ledger.parentOwned(instance(key), direction, name, reason)
    def inapplicable(key: String, direction: PortDirection, name: String, reason: String): Unit =
      if (enabled) ledger.inapplicable(instance(key), direction, name, reason)
    def seal(): Option[CheckedPhysicalConnectionGraph] = if (enabled) Some(ledger.seal()) else None
  }
}
