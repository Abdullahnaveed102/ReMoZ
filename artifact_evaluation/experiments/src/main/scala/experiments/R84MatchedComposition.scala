/*
 * ReMoZ | experiments | R84MatchedComposition
 *
 * Same six production children and public IO in both methods.
 * - Definitions: R84Profile, R84Profiles, R84CompositionIO.
 */

package modularhwcomp.experiments.r84

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.experiments.nativecodec.NativeCodecRecordLayouts
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.manifest.{BytePackingContracts, ElasticBufferContracts, SparseMapNativeContracts}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.sparsemap.{SparseMapSimpleIntCompressor, SparseMapSimpleIntDecompressor}
import modularhwcomp.protocol._

final case class R84Profile(id: String, sampleBits: Int, busBytes: Int) {
  require(Set(16, 32)(sampleBits) && Set(4, 8)(busBytes))
  val blockSize = 16
}
object R84Profiles {
  // The predefined extension changes only these two numeric parameters. Both
  // integration arms use this shared, immutable profile without checker edits.
  val base = R84Profile("base-u16-bus4", sampleBits = 16, busBytes = 4)
  val extended = R84Profile("extension-u32-bus8", sampleBits = 32, busBytes = 8)
  val all = Vector(base, extended)
  val methods = Vector("como", "structured-chisel")
  val faults = Vector("grammar", "numeric", "boundary", "ordering", "physical-width",
    "config-shape", "owner", "duplicate", "unaccounted")
}

class R84CompositionIO(bits: Int, bus: Int) extends Bundle {
  val forwardCfg = Flipped(Decoupled(new SparseMapCodecConfig(16)))
  val inverseCfg = Flipped(Decoupled(new FrameCommand))
  val in = Flipped(Decoupled(new SampleBeat(1, bits)))
  val out = Decoupled(new SampleBeat(1, bits))
  val forwardResult = Decoupled(new FrameResult(1))
  val inverseResult = Decoupled(new FrameResult(1))
  val encoded = Valid(new ByteBeat(1))
  val packed = Valid(new ByteBeat(bus))
}

/** Same six production children and public IO in both methods. Differences are
  * elaboration-time declarations/checks only. The injected faults alter one
  * declaration or accounting action, not the codec datapath. Production core
  * internal checks are common infrastructure and explicitly outside the study.
  */
class R84MatchedComposition(val method: String, val profile: R84Profile,
    val fault: String = "none") extends Module {
  require(R84Profiles.methods.contains(method))
  require(fault == "none" || R84Profiles.faults.contains(fault))
  val io = IO(new R84CompositionIO(profile.sampleBits, profile.busBytes))
  private val format = ScalarFormat.UInt(profile.sampleBits)
  private val fc = SparseMapNativeContracts.compressor(format, 16, 1)
  private val ic = SparseMapNativeContracts.decompressor(format, 16, 1)
  private val sample = fc.ports.find(_.name == "in").get.payload
  private val grammar = SparseMapNativeContracts.frameFormatIdentity(format, 16)
  private val bc = ElasticBufferContracts.buffer(sample, BoundarySemantics.Frame, 2, true)
  private val pc = BytePackingContracts.packer(profile.busBytes, Some(grammar))
  private val uc = BytePackingContracts.unpacker(profile.busBytes, Some(grammar))

  private def changePort(contract: ModuleContract, name: String)
      (f: PortContract => PortContract): ModuleContract =
    contract.copy(ports = contract.ports.map(p => if (p.name == name) f(p) else p))
  // Fault declarations are confined to the experiment, not production manifests.
  private val ingressContract = fault match {
    case "numeric" => changePort(bc, "out")(_.copy(payload =
      PayloadType.Scalar(ScalarFormat.SInt(profile.sampleBits), 1)))
    case "physical-width" => changePort(bc, "out")(_.copy(payload =
      PayloadType.Scalar(ScalarFormat.UInt(if (profile.sampleBits == 16) 32 else 16), 1)))
    case _ => bc
  }
  private val packContract = fault match {
    case "grammar" => changePort(pc, "in")(_.copy(payload =
      PayloadType.Bytes(1, Some("modularhwcomp.format.not-spm"))))
    case "boundary" => changePort(pc, "in")(p => p.copy(semantics =
      p.semantics.copy(boundary = BoundarySemantics.Block)))
    case "ordering" => changePort(pc, "in")(p => p.copy(semantics =
      p.semantics.copy(ordering = OrderingSemantics.Unordered)))
    case _ => pc
  }

  // R84_REGION shared-production-children BEGIN
  val ingress = Module(new ElasticBuffer(new SampleBeat(1, profile.sampleBits), 2, true)
      with ContractBoundModule { override val nativeModuleContract = ingressContract })
  val compressor = Module(new SparseMapSimpleIntCompressor(profile.sampleBits, 16, 1)
      with ContractBoundModule { override val nativeModuleContract = fc })
  val packer = Module(new BytePacker(profile.busBytes)
      with ContractBoundModule { override val nativeModuleContract = packContract })
  val unpacker = Module(new ByteUnpacker(profile.busBytes)
      with ContractBoundModule { override val nativeModuleContract = uc })
  val decompressor = Module(new SparseMapSimpleIntDecompressor(profile.sampleBits, 16, 1)
      with ContractBoundModule { override val nativeModuleContract = ic })
  val egress = Module(new ElasticBuffer(new SampleBeat(1, profile.sampleBits), 2, true)
      with ContractBoundModule { override val nativeModuleContract = bc })
  // R84_REGION shared-production-children END

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)

  // R84_REGION como-composition BEGIN
  private def comoConnect(): (Int, Int) = {
    val ie = entry("ingress", ingressContract)
    val ce = entry("compressor", fc)
    val pe = entry("packer", packContract)
    val ue = entry("unpacker", uc)
    val de = entry("decompressor", ic)
    val ee = entry("egress", bc)
    val entries = Vector(ie, ce, pe, ue, de, ee)
    val layouts = NativeCodecRecordLayouts.registry(entries, if (fault == "config-shape") 64 else 16)
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r84.matched-spm"), entries,
      layouts, requireVerifiedPayloadShapes = true)
    val ingressOut = ledger.bindOutput(if (fault == "owner") egress else ingress,
      ingress.io.out, ie, "out")
    val compressorIn = ledger.bindInput(compressor, compressor.io.in, ce, "in")
    ledger.connect(ingressOut, compressorIn)
    if (fault == "duplicate") ledger.connect(ingressOut, compressorIn)
    ledger.connect(ledger.bindOutput(compressor, compressor.io.out, ce, "out"),
      ledger.bindInput(packer, packer.io.in, pe, "in"))
    ledger.connect(ledger.bindOutput(packer, packer.io.out, pe, "out"),
      ledger.bindInput(unpacker, unpacker.io.in, ue, "in"))
    ledger.connect(ledger.bindOutput(unpacker, unpacker.io.out, ue, "out"),
      ledger.bindInput(decompressor, decompressor.io.in, de, "in"))
    ledger.connect(ledger.bindOutput(decompressor, decompressor.io.out, de, "out"),
      ledger.bindInput(egress, egress.io.in, ee, "in"))
    ledger.externallyExposed(ledger.bindInput(ingress, ingress.io.in, ie, "in"), "caller samples")
    ledger.externallyExposed(ledger.bindOutput(egress, egress.io.out, ee, "out"), "caller samples")
    ledger.parentOwned(ledger.bindInput(compressor, compressor.io.cfg, ce, "cfg"), "forward command")
    ledger.parentOwned(ledger.bindInput(decompressor, decompressor.io.cfg, de, "cfg"), "inverse command")
    ledger.parentOwned(ledger.bindOutput(compressor, compressor.io.result, ce, "result"), "forward result")
    if (fault != "unaccounted") ledger.parentOwned(
      ledger.bindOutput(decompressor, decompressor.io.result, de, "result"), "inverse result")
    val graph = ledger.seal()
    (graph.graph.edgeCount, graph.physicallyShapeVerifiedEndpointCount)
  }
  // R84_REGION como-composition END

  // R84_REGION structured-composition BEGIN
  private def structuredConnect(): (Int, Int) = {
    import StructuredChiselChecks._
    val expected = Set("ingress.in", "ingress.out", "compressor.in", "compressor.out",
      "compressor.cfg", "compressor.result", "packer.in", "packer.out", "unpacker.in",
      "unpacker.out", "decompressor.in", "decompressor.out", "decompressor.cfg",
      "decompressor.result", "egress.in", "egress.out")
    val checker = new Checker(expected)
    val samples = Meaning(s"uint${profile.sampleBits}", "", "data", "frame")
    val bytes = Meaning("", s"modularhwcomp.format.spm1.uint${profile.sampleBits}.block-16", "data", "frame")
    val command = Meaning("", "frame-command", "configuration", "configuration")
    val config = command.copy(grammar = "spm-codec-config")
    val result = Meaning("", "frame-result", "status", "frame")
    val sampleBits = new SampleBeat(1, profile.sampleBits)
    val byteBits = new ByteBeat(1)
    val wideBits = new ByteBeat(profile.busBytes)
    val ingressMeaning = if (fault == "numeric") samples.copy(numeric = s"sint${profile.sampleBits}") else samples
    val ingressShape = if (fault == "physical-width")
      new SampleBeat(1, if (profile.sampleBits == 16) 32 else 16) else sampleBits
    val packMeaning = fault match {
      case "grammar" => bytes.copy(grammar = "modularhwcomp.format.not-spm")
      case "boundary" => bytes.copy(boundary = "block")
      case "ordering" => bytes.copy(ordering = "unordered")
      case _ => bytes
    }
    val ingressOut = checker.bind(if (fault == "owner") egress else ingress,
      "ingress.out", ingress.io.out, true, ingressMeaning, ingressShape)
    val compressorIn = checker.bind(compressor, "compressor.in", compressor.io.in, false, samples, sampleBits)
    checker.connect(ingressOut, compressorIn)
    if (fault == "duplicate") checker.connect(ingressOut, compressorIn)
    checker.connect(checker.bind(compressor, "compressor.out", compressor.io.out, true, bytes, byteBits),
      checker.bind(packer, "packer.in", packer.io.in, false, packMeaning, byteBits))
    checker.connect(checker.bind(packer, "packer.out", packer.io.out, true, bytes, wideBits),
      checker.bind(unpacker, "unpacker.in", unpacker.io.in, false, bytes, wideBits))
    checker.connect(checker.bind(unpacker, "unpacker.out", unpacker.io.out, true, bytes, byteBits),
      checker.bind(decompressor, "decompressor.in", decompressor.io.in, false, bytes, byteBits))
    checker.connect(checker.bind(decompressor, "decompressor.out", decompressor.io.out, true, samples, sampleBits),
      checker.bind(egress, "egress.in", egress.io.in, false, samples, sampleBits))
    checker.parentOrExternal(checker.bind(ingress, "ingress.in", ingress.io.in, false, samples, sampleBits))
    checker.parentOrExternal(checker.bind(egress, "egress.out", egress.io.out, true, samples, sampleBits))
    checker.parentOrExternal(checker.bind(compressor, "compressor.cfg", compressor.io.cfg, false, config,
      new SparseMapCodecConfig(if (fault == "config-shape") 64 else 16)))
    checker.parentOrExternal(checker.bind(decompressor, "decompressor.cfg", decompressor.io.cfg, false,
      command, new FrameCommand))
    checker.parentOrExternal(checker.bind(compressor, "compressor.result", compressor.io.result, true,
      result, new FrameResult(1)))
    if (fault != "unaccounted") checker.parentOrExternal(checker.bind(decompressor,
      "decompressor.result", decompressor.io.result, true, result, new FrameResult(1)))
    checker.seal()
  }
  // R84_REGION structured-composition END
  val checkedCounts: (Int, Int) = if (method == "como") comoConnect() else structuredConnect()

  // R84_REGION shared-parent-glue BEGIN
  ingress.io.in <> io.in
  io.out <> egress.io.out
  compressor.io.cfg <> io.forwardCfg
  decompressor.io.cfg <> io.inverseCfg
  io.forwardResult <> compressor.io.result
  io.inverseResult <> decompressor.io.result
  io.encoded.valid := compressor.io.out.fire
  io.encoded.bits := compressor.io.out.bits
  io.packed.valid := packer.io.out.fire
  io.packed.bits := packer.io.out.bits
  // R84_REGION shared-parent-glue END
}
