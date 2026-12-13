/*
 * ReMoZ | experiments | NativeCompleteCodecCompositions
 *
 * Immutable contributor-side record descriptions.
 * - Methods: registry, wire.
 */

package modularhwcomp.experiments.nativecodec

import chisel3._
import chisel3.experimental.BaseModule
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.manifest.{BytePackingContracts, ElasticBufferContracts, SparseMapNativeContracts, SzpFp32CodecContracts}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.sparsemap.{SparseMapSimpleIntCompressor, SparseMapSimpleIntDecompressor}
import modularhwcomp.pipelines.szp.{SzpFp32Compressor, SzpFp32Decompressor}
import modularhwcomp.protocol._

/**
  * Immutable contributor-side record descriptions. No core registry edits are
  * needed to check the complete-codec configuration and result boundaries.
  * These layouts check field order/kind/width, not runtime count/error policy.
  */
object NativeCodecRecordLayouts {
  import PhysicalRecordLayout._

  val command = bundle(Vector(
    "contractVersion" -> UIntLeaf(8), "frameId" -> UIntLeaf(16),
    "inputCountKnown" -> BoolLeaf, "inputItemCount" -> UIntLeaf(64),
    "sourceCountKnown" -> BoolLeaf, "sourceItemCount" -> UIntLeaf(64),
    "elementBits" -> UIntLeaf(7), "signedData" -> BoolLeaf,
    "flags" -> UIntLeaf(8)))
  val status = EnumLeaf(4, "modularhwcomp.protocol.StreamStatus",
    Vector("Success", "UnsupportedConfig", "ProtocolViolation", "ArithmeticOverflow",
      "CapacityExceeded", "MalformedStream", "LengthMismatch", "InvalidOffset",
      "ChecksumMismatch", "ErrorBoundViolation", "InternalError").zipWithIndex
      .map { case (name, encoding) => name -> BigInt(encoding) })
  val result = bundle(Vector(
    "frameId" -> UIntLeaf(16), "status" -> status,
    "sourceId" -> UIntLeaf(16), "inputItems" -> UIntLeaf(64),
    "outputItems" -> VectorOf(1, UIntLeaf(64)),
    "outputBytes" -> VectorOf(1, UIntLeaf(64)),
    "blockCount" -> UIntLeaf(32)))

  def registry(entries: Vector[ModuleInstanceEntry], maxBlockSize: Int):
      PhysicalRecordLayoutRegistry = {
    val recordPayloads = entries.flatMap(_.contract.ports.map(_.payload))
      .collect { case record: PayloadType.Record => record }.distinct
    recordPayloads.foldLeft(PhysicalRecordLayoutRegistry.empty) { (registry, payload) =>
      val layout = payload.schemaIdentity match {
        case "modularhwcomp.record.frame-command" => command
        case "modularhwcomp.record.frame-result" => result
        case "modularhwcomp.record.spm-codec-config" =>
          bundle(Vector("frame" -> command,
            "blockSize" -> UIntLeaf(log2Ceil(maxBlockSize + 1))))
        case "modularhwcomp.record.szp-upstream-binary32-codec-config" =>
          bundle(Vector("frame" -> command, "errorBoundBits" -> UIntLeaf(32)))
        case other => throw new IllegalArgumentException(
          s"R72 complete-codec wrapper has no registered record layout for $other")
      }
      registry.register(payload, layout)
    }
  }
}

/**
  * A reciprocal complete-codec experiment, not a replacement production API.
  * The caller commands both children before input and drains both terminal
  * results before the next frame. Configuration agreement, legal samples,
  * exact format validation, and codec numeric/error policies remain explicit
  * caller/child responsibilities rather than claims of the static ledger.
  * On a codec error or caller abort, the caller resets this wrapper to discard
  * buffered traffic; a cross-child cancellation/recovery controller is outside
  * this example's scope. Both terminal success results precede frame reuse.
  *
  * `encoded`/`packed` are passive fire taps, not independently stallable forks.
  * Their bytes are observable only on transfers accepted by the real pipeline.
  */
class NativeCodecCompositionIO[C <: Data](cfg: C, sampleBits: Int) extends Bundle {
  val forwardCfg = Flipped(Decoupled(cfg))
  val inverseCfg = Flipped(Decoupled(new FrameCommand))
  val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
  val out = Decoupled(new SampleBeat(1, sampleBits))
  val forwardResult = Decoupled(new FrameResult(1))
  val inverseResult = Decoupled(new FrameResult(1))
  val encoded = Valid(new ByteBeat(1))
  val packed = Valid(new ByteBeat(4))
}

private[nativecodec] object NativeCodecGlue {
  /**
    * The unchanged ledger seals connected ready/valid evidence only. Keep its
    * graph intact and retain the six actual strict-bound non-edge tokens from
    * this local wire() invocation separately. This private constructor is not
    * a general cross-ledger aggregation API: registry-private ledger tokens
    * are never inspected or recreated by the wrapper.
    */
  final class Evidence private[NativeCodecGlue] (
      val connectedGraph: CheckedPhysicalConnectionGraph,
      private val nonEdgeTokens: Vector[BoundReadyValidEndpoint[_ <: Data]]) {
    private val expectedNonEdges = connectedGraph.endpointDispositions.collect {
      case (endpoint, _: EndpointDisposition.ParentOwned) => endpoint
      case (endpoint, _: EndpointDisposition.ExternallyExposed) => endpoint
    }.toSet
    private val nonEdgeKeys = nonEdgeTokens.map(_.endpoint)
    require(nonEdgeTokens.size == 6 && nonEdgeKeys.distinct.size == 6,
      "R72 requires six unique actual parent/exposed binding tokens")
    require(nonEdgeKeys.toSet == expectedNonEdges &&
        (nonEdgeKeys.toSet intersect connectedGraph.physicalBindings.keySet).isEmpty,
      "R72 non-edge tokens must exactly complement the sealed direct bindings")
    require(nonEdgeTokens.forall(token => token.physicalPath.nonEmpty &&
      token.physicalPayloadShape.verified),
      "R72 non-edge bindings must retain verified actual physical facts")

    val physicalBindings: Map[PhysicalEndpoint, Vector[String]] =
      connectedGraph.physicalBindings ++ nonEdgeTokens.map(token =>
        token.endpoint -> Vector(token.physicalPath))
    val physicalPayloadShapes: Map[PhysicalEndpoint, PhysicalPayloadShapeEvidence] =
      connectedGraph.physicalPayloadShapes ++ nonEdgeTokens.map(token =>
        token.endpoint -> token.physicalPayloadShape)
    require(physicalBindings.keySet == connectedGraph.endpointDispositions.keySet &&
        physicalPayloadShapes.keySet == physicalBindings.keySet,
      "R72 aggregate binding/shape facts must close every advertised endpoint")
    val boundEndpointCount: Int = physicalBindings.size
    val shapeVerifiedEndpointCount: Int = physicalPayloadShapes.values.count(_.verified)
    val shapeUnavailableEndpointCount: Int = physicalPayloadShapes.values.count(!_.verified)
    val strictParentExternalEndpointCount: Int = nonEdgeTokens.size
    def origin(endpoint: PhysicalEndpoint): String =
      if (connectedGraph.physicalBindings.contains(endpoint)) "ledger-edge"
      else {
        require(expectedNonEdges.contains(endpoint), "unknown R72 physical endpoint")
        "strict-parent/external-token"
      }
  }

  final case class Ports[C <: Data](
      owner: BaseModule with ContractBoundModule, cfg: DecoupledIO[C],
      in: DecoupledIO[SampleBeat], out: DecoupledIO[ByteBeat],
      result: DecoupledIO[FrameResult])
  final case class InversePorts(
      owner: BaseModule with ContractBoundModule, cfg: DecoupledIO[FrameCommand],
      in: DecoupledIO[ByteBeat], out: DecoupledIO[SampleBeat],
      result: DecoupledIO[FrameResult])

  private def entry(name: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(name, contract), contract)

  /**
    * Same actual wiring in checked/plain variants. Four generic instances add
    * real buffering and width conversion; only the ledger is metadata-only.
    */
  def wire[C <: Data](
      io: NativeCodecCompositionIO[C], format: ScalarFormat,
      forward: Ports[C], inverse: InversePorts,
      forwardContract: ModuleContract, inverseContract: ModuleContract,
      identity: ModuleIdentity, maxBlockSize: Int, checked: Boolean):
      Option[Evidence] = {
    val scalar = forwardContract.ports.find(_.name == "in").get.payload
    val bytePayload = forwardContract.ports.find(_.name == "out").get.payload
      .asInstanceOf[PayloadType.Bytes]
    require(bytePayload.bytesPerBeat == 1,
      "R72 wrapper normalizes an exact scalar-byte codec boundary")
    val bufferContract = ElasticBufferContracts.buffer(
      scalar, BoundarySemantics.Frame, entries = 2, isolateReady = true)
    val packContract = BytePackingContracts.packer(4, bytePayload.formatIdentity)
    val unpackContract = BytePackingContracts.unpacker(4, bytePayload.formatIdentity)
    val ingressEntry = entry("ingress", bufferContract)
    val forwardEntry = entry("compressor", forwardContract)
    val packEntry = entry("packer", packContract)
    val unpackEntry = entry("unpacker", unpackContract)
    val inverseEntry = entry("decompressor", inverseContract)
    val egressEntry = entry("egress", bufferContract)
    val entries = Vector(ingressEntry, forwardEntry, packEntry,
      unpackEntry, inverseEntry, egressEntry)

    val ingress = Module(new ElasticBuffer(new SampleBeat(1, format.storageBits),
      entries = 2, isolateReady = true) with ContractBoundModule {
      override val nativeModuleContract = bufferContract
    })
    val packer = Module(new BytePacker(4) with ContractBoundModule {
      override val nativeModuleContract = packContract
    })
    val unpacker = Module(new ByteUnpacker(4) with ContractBoundModule {
      override val nativeModuleContract = unpackContract
    })
    val egress = Module(new ElasticBuffer(new SampleBeat(1, format.storageBits),
      entries = 2, isolateReady = true) with ContractBoundModule {
      override val nativeModuleContract = bufferContract
    })

    val graph = if (checked) {
      val ledger = new ContractCheckedConnectionLedger(identity, entries,
        NativeCodecRecordLayouts.registry(entries, maxBlockSize),
        requireVerifiedPayloadShapes = true)
      ledger.connect(ledger.bindOutput(ingress, ingress.io.out, ingressEntry, "out"),
        ledger.bindInput(forward.owner, forward.in, forwardEntry, "in"))
      ledger.connect(ledger.bindOutput(forward.owner, forward.out, forwardEntry, "out"),
        ledger.bindInput(packer, packer.io.in, packEntry, "in"))
      ledger.connect(ledger.bindOutput(packer, packer.io.out, packEntry, "out"),
        ledger.bindInput(unpacker, unpacker.io.in, unpackEntry, "in"))
      ledger.connect(ledger.bindOutput(unpacker, unpacker.io.out, unpackEntry, "out"),
        ledger.bindInput(inverse.owner, inverse.in, inverseEntry, "in"))
      ledger.connect(ledger.bindOutput(inverse.owner, inverse.out, inverseEntry, "out"),
        ledger.bindInput(egress, egress.io.in, egressEntry, "in"))

      // All advertised endpoints have actual owner-bound shape evidence,
      // including the configurations/results that are not direct graph edges.
      val ingressBinding = ledger.bindInput(ingress, ingress.io.in, ingressEntry, "in")
      ledger.externallyExposed(ingressEntry, PortDirection.Input, "in",
        "caller supplies canonical samples only after both configurations commit")
      val egressBinding = ledger.bindOutput(egress, egress.io.out, egressEntry, "out")
      ledger.externallyExposed(egressEntry, PortDirection.Output, "out",
        "caller drains samples with arbitrary legal backpressure")
      val forwardCfgBinding = ledger.bindInput(forward.owner, forward.cfg, forwardEntry, "cfg")
      ledger.parentOwned(forwardEntry, PortDirection.Input, "cfg",
        "caller owns legal forward datatype, sample count, block/error policy")
      val inverseCfgBinding = ledger.bindInput(inverse.owner, inverse.cfg, inverseEntry, "cfg")
      ledger.parentOwned(inverseEntry, PortDirection.Input, "cfg",
        "caller owns matching source count and optional encoded extent")
      val forwardResultBinding = ledger.bindOutput(forward.owner, forward.result, forwardEntry, "result")
      ledger.parentOwned(forwardEntry, PortDirection.Output, "result",
        "caller checks/drains forward success; on failure resets the whole wrapper")
      val inverseResultBinding = ledger.bindOutput(inverse.owner, inverse.result, inverseEntry, "result")
      ledger.parentOwned(inverseEntry, PortDirection.Output, "result",
        "caller checks/drains inverse success; on failure resets the whole wrapper")
      Some(new Evidence(ledger.seal(), Vector[BoundReadyValidEndpoint[_ <: Data]](
        ingressBinding, egressBinding, forwardCfgBinding, inverseCfgBinding,
        forwardResultBinding, inverseResultBinding)))
    } else {
      forward.in <> ingress.io.out
      packer.io.in <> forward.out
      unpacker.io.in <> packer.io.out
      inverse.in <> unpacker.io.out
      egress.io.in <> inverse.out
      None
    }
    ingress.io.in <> io.in
    io.out <> egress.io.out
    forward.cfg <> io.forwardCfg
    inverse.cfg <> io.inverseCfg
    io.forwardResult <> forward.result
    io.inverseResult <> inverse.result
    io.encoded.valid := forward.out.fire
    io.encoded.bits := forward.out.bits
    io.packed.valid := packer.io.out.fire
    io.packed.bits := packer.io.out.bits
    graph
  }
}

/** Lossless adaptive raw/zero-bitmap UInt16 production codec and exact inverse. */
class NativeSpmUInt16Composition(val checked: Boolean = true) extends Module {
  val io = IO(new NativeCodecCompositionIO(new SparseMapCodecConfig(16), 16))
  private val forwardContract = SparseMapNativeContracts.compressor(ScalarFormat.UInt(16), 16, 1)
  private val inverseContract = SparseMapNativeContracts.decompressor(ScalarFormat.UInt(16), 16, 1)
  val compressor = Module(new SparseMapSimpleIntCompressor(16, 16, 1)
      with ContractBoundModule {
    override val nativeModuleContract = forwardContract
  })
  val decompressor = Module(new SparseMapSimpleIntDecompressor(16, 16, 1)
      with ContractBoundModule {
    override val nativeModuleContract = inverseContract
  })
  private[nativecodec] val checkedEvidence = NativeCodecGlue.wire(io, ScalarFormat.UInt(16),
    NativeCodecGlue.Ports(compressor, compressor.io.cfg, compressor.io.in,
      compressor.io.out, compressor.io.result),
    NativeCodecGlue.InversePorts(decompressor, decompressor.io.cfg,
      decompressor.io.in, decompressor.io.out, decompressor.io.result),
    forwardContract, inverseContract,
    ModuleIdentity.requireValid("modularhwcomp.experiment.r72.spm-u16-native-roundtrip"),
    16, checked)
  val checkedGraph = checkedEvidence.map(_.connectedGraph)
}

/** Upstream-aligned SZp FP32 numeric/format production codec and exact inverse. */
class NativeSzpFp32Composition(val checked: Boolean = true) extends Module {
  val io = IO(new NativeCodecCompositionIO(new SzpFp32CodecConfig, 32))
  private val forwardContract = SzpFp32CodecContracts.compressor(128)
  private val inverseContract = SzpFp32CodecContracts.decompressor(128)
  val compressor = Module(new SzpFp32Compressor(128, 1)
      with ContractBoundModule {
    override val nativeModuleContract = forwardContract
  })
  val decompressor = Module(new SzpFp32Decompressor(128, 1)
      with ContractBoundModule {
    override val nativeModuleContract = inverseContract
  })
  private[nativecodec] val checkedEvidence = NativeCodecGlue.wire(io, ScalarFormat.binary32,
    NativeCodecGlue.Ports(compressor, compressor.io.cfg, compressor.io.in,
      compressor.io.out, compressor.io.result),
    NativeCodecGlue.InversePorts(decompressor, decompressor.io.cfg,
      decompressor.io.in, decompressor.io.out, decompressor.io.result),
    forwardContract, inverseContract,
    ModuleIdentity.requireValid("modularhwcomp.experiment.r72.szp-fp32-native-roundtrip"),
    16, checked)
  val checkedGraph = checkedEvidence.map(_.connectedGraph)
}

/** Explicit entry point used by the R72 artifact/route campaign. */
object EmitNativeCompleteCodecComposition extends App {
  require(args.length == 3,
    "usage: EmitNativeCompleteCodecComposition spm|szp checked|plain target-dir")
  require(Set("spm", "szp").contains(args(0)))
  require(Set("checked", "plain").contains(args(1)))
  val checked = args(1) == "checked"
  val stage = new chisel3.stage.ChiselStage
  if (args(0) == "spm") stage.emitVerilog(new NativeSpmUInt16Composition(checked),
    Array("--target-dir", args(2)))
  else stage.emitVerilog(new NativeSzpFp32Composition(checked),
    Array("--target-dir", args(2)))
}
