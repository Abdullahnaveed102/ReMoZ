/*
 * ReMoZ | experiments | R85InterfaceEvolution
 *
 * CoMo's provider publishes semantic schema and immutable physical layout.
 * - Methods: revisions, id, version.
 */

package modularhwcomp.experiments.r85

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.experiments.r84.StructuredChiselChecks
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.manifest.BytePackingContracts
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.signedvarint.{SignedVarIntCompressor, SignedVarIntDecompressor}
import modularhwcomp.pipelines.sparsemap.{SparseMapSimpleIntCompressor, SparseMapSimpleIntDecompressor}
import modularhwcomp.protocol._

final case class R85Consumer(id: String, bits: Int, bus: Int, signed: Boolean) {
  val grammar = if (signed) "modularhwcomp.format.uleb128.uint-33"
    else s"modularhwcomp.format.spm1.uint$bits.block-16"
}
object R85Study {
  val consumers = Vector(R85Consumer("spm-uint16-bus4", 16, 4, false),
    R85Consumer("spm-uint32-bus8", 32, 8, false),
    R85Consumer("signed-varint-sint32-bus4", 32, 4, true))
  val methods = Vector("como", "structured-chisel")
  val positiveCases = Vector("old-old", "record-new-new", "semantic-new-new", "explicit-migration-adapter")
  val staticFaults = Vector("stale-layout", "stale-semantic", "stale-owner-declaration")
  def revisions(scenario: String): (R85Revision, R85Revision) = scenario match {
    case "old-old" => (R85Revision.flatLow, R85Revision.flatLow)
    case "record-new-new" => (R85Revision.nestedLow, R85Revision.nestedLow)
    case "semantic-new-new" => (R85Revision.nestedHigh, R85Revision.nestedHigh)
    case "explicit-migration-adapter" => (R85Revision.nestedHigh, R85Revision.flatLow)
  }
}
final case class R85Revision(id: String, nested: Boolean, high: Boolean)
object R85Revision {
  val flatLow = R85Revision("flat-low", false, false)
  val nestedLow = R85Revision("nested-low", true, false)
  val nestedHigh = R85Revision("nested-high", true, true)
}
class R85FrameIdentity extends Bundle {
  val frameId = UInt(16.W)
  val schemaVersion = UInt(8.W)
}
class R85Envelope(val bus: Int, val revision: R85Revision) extends Bundle {
  val payload = new ByteBeat(bus)
  val frameId = if (!revision.nested) Some(UInt(16.W)) else None
  val identity = if (revision.nested) Some(new R85FrameIdentity) else None
  def id: UInt = if (revision.nested) identity.get.frameId else frameId.get
  def version: UInt = if (revision.nested) identity.get.schemaVersion else 0.U(8.W)
}

/** CoMo's provider publishes semantic schema and immutable physical layout. */
object R85ComoProvider {
  import PhysicalRecordLayout._
  def payload(c: R85Consumer, r: R85Revision): PayloadType.Record = PayloadType.Record(
    "modularhwcomp.experiment.r85.byte-envelope", Vector(
      RecordParameterBinding("bus-bytes", c.bus.toString),
      RecordParameterBinding("codec-grammar", c.grammar.replace('.', '-')),
      RecordParameterBinding("frame-layout", if (r.nested) "nested-identity" else "flat-identity"),
      RecordParameterBinding("lane-placement", if (r.high) "high-lanes" else "low-lanes")))
  def layout(c: R85Consumer, r: R85Revision): PhysicalRecordLayout = {
    val beat = bundle(Vector("data" -> UIntLeaf(c.bus * 8),
      "nBytes" -> UIntLeaf(log2Ceil(c.bus + 1)),
      "frameStart" -> BoolLeaf, "frameEnd" -> BoolLeaf))
    val identity = if (r.nested) "identity" -> bundle(Vector(
      "frameId" -> UIntLeaf(16), "schemaVersion" -> UIntLeaf(8)))
      else "frameId" -> UIntLeaf(16)
    bundle(Vector("payload" -> beat, identity))
  }
  def contract(kind: String, c: R85Consumer, input: R85Revision, output: R85Revision): ModuleContract = {
    val envelopeIn = payload(c, input)
    val envelopeOut = payload(c, output)
    val bytes = PayloadType.Bytes(c.bus, Some(c.grammar))
    val base = BytePackingContracts.packer(c.bus, Some(c.grammar))
    base.copy(identity = ModuleIdentity.requireValid(s"modularhwcomp.experiment.r85.$kind"),
      displayName = s"R85 byte envelope $kind", inverse = None,
      ports = Vector(base.ports(0).copy(payload = if (kind == "annotator") bytes else envelopeIn),
        base.ports(1).copy(payload = if (kind == "receiver") bytes else envelopeOut)),
      elaborationParameters = ElaborationParameterBinding.canonical(
        "bus-bytes" -> c.bus.toString, "codec-grammar" -> c.grammar,
        "input-profile" -> input.id, "output-profile" -> output.id))
  }
}

/** Baseline is allowed equally centralized provider meanings and type factories.
  * It does not derive meanings or shape templates from CoMo schemas/layouts.
  */
object R85StructuredProvider {
  import StructuredChiselChecks._
  final case class Spec(meaning: Meaning, bits: () => Data)
  def envelope(c: R85Consumer, r: R85Revision): Spec = Spec(
    Meaning("", s"${c.grammar}:bus${c.bus}:${r.id}", "data", "frame"),
    () => new R85Envelope(c.bus, r))
  def bytes(c: R85Consumer): Spec = Spec(
    Meaning("", c.grammar, "data", "frame"), () => new ByteBeat(c.bus))
  def declarations(kind: String, c: R85Consumer, in: R85Revision, out: R85Revision): Map[String, Spec] =
    Map("in" -> (if (kind == "annotator") bytes(c) else envelope(c, in)),
      "out" -> (if (kind == "receiver") bytes(c) else envelope(c, out)))
  def same(a: Spec, b: Spec): Boolean = a.meaning == b.meaning && shape(a.bits()) == shape(b.bits())
  def bind[T <: Data](checker: Checker, owner: Module with R85OwnedProvider,
      key: String, port: DecoupledIO[T], output: Boolean, spec: Spec): Endpoint[T] = {
    val name = key.split('.').last
    require(same(owner.baselineDeclarations(name), spec), s"stale provider declaration for $key")
    checker.bind(owner, key, port, output, spec.meaning, spec.bits())
  }
}
trait R85OwnedProvider extends ContractBoundModule {
  this: chisel3.experimental.BaseModule =>
  val baselineDeclarations: Map[String, R85StructuredProvider.Spec]
}
private[r85] object R85Datapath {
  def reverse(data: UInt, bus: Int): UInt = Cat((0 until bus).map(i => data(8 * i + 7, 8 * i)))
  def fillIdentity(out: R85Envelope, frameId: UInt): Unit = {
    out.id := frameId
    if (out.revision.nested) out.identity.get.schemaVersion := 2.U
  }
}
class R85Annotator(c: R85Consumer, r: R85Revision, wrongLaneBehavior: Boolean = false)
    extends Module with R85OwnedProvider {
  val nativeModuleContract = R85ComoProvider.contract("annotator", c, r, r)
  val baselineDeclarations = R85StructuredProvider.declarations("annotator", c, r, r)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(c.bus)))
    val out = Decoupled(new R85Envelope(c.bus, r))
    val frameId = Input(UInt(16.W))
  })
  io.out.valid := io.in.valid
  io.in.ready := io.out.ready
  io.out.bits.payload := io.in.bits
  if (r.high && !wrongLaneBehavior) io.out.bits.payload.data := R85Datapath.reverse(io.in.bits.data, c.bus)
  R85Datapath.fillIdentity(io.out.bits, io.frameId)
}
class R85Relay(c: R85Consumer, r: R85Revision) extends Module with R85OwnedProvider {
  val nativeModuleContract = R85ComoProvider.contract("relay", c, r, r)
  val baselineDeclarations = R85StructuredProvider.declarations("relay", c, r, r)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new R85Envelope(c.bus, r)))
    val out = Decoupled(new R85Envelope(c.bus, r))
  })
  val queue = Module(new ElasticBuffer(new R85Envelope(c.bus, r), 2, true))
  queue.io.in <> io.in
  io.out <> queue.io.out
}
class R85Receiver(c: R85Consumer, r: R85Revision) extends Module with R85OwnedProvider {
  val nativeModuleContract = R85ComoProvider.contract("receiver", c, r, r)
  val baselineDeclarations = R85StructuredProvider.declarations("receiver", c, r, r)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new R85Envelope(c.bus, r)))
    val out = Decoupled(new ByteBeat(c.bus))
  })
  io.out.valid := io.in.valid
  io.in.ready := io.out.ready
  io.out.bits := io.in.bits.payload
  if (r.high) io.out.bits.data := R85Datapath.reverse(io.in.bits.payload.data, c.bus)
}
/** The explicit migration adapter maps both the nested record and lane policy.
  * Downgrade is defined only for the fixed schemaVersion=2 profile in this study.
  */
class R85MigrationAdapter(c: R85Consumer, from: R85Revision, to: R85Revision)
    extends Module with R85OwnedProvider {
  val nativeModuleContract = R85ComoProvider.contract("migration-adapter", c, from, to)
  val baselineDeclarations = R85StructuredProvider.declarations("migration-adapter", c, from, to)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new R85Envelope(c.bus, from)))
    val out = Decoupled(new R85Envelope(c.bus, to))
  })
  io.out.valid := io.in.valid
  io.in.ready := io.out.ready
  io.out.bits.payload := io.in.bits.payload
  if (from.high != to.high) io.out.bits.payload.data := R85Datapath.reverse(io.in.bits.payload.data, c.bus)
  R85Datapath.fillIdentity(io.out.bits, io.in.bits.id)
  if (from.nested) when(io.in.valid) {
    assert(io.in.bits.identity.get.schemaVersion === 2.U, "unsupported envelope schema version")
  }
}

class R85EvolutionIO(bits: Int, bus: Int) extends Bundle {
  val forwardCfg = Flipped(Decoupled(new SparseMapCodecConfig(16)))
  val inverseCfg = Flipped(Decoupled(new FrameCommand))
  val in = Flipped(Decoupled(new SampleBeat(1, bits)))
  val out = Decoupled(new SampleBeat(1, bits))
  val forwardResult = Decoupled(new FrameResult(1))
  val inverseResult = Decoupled(new FrameResult(1))
  val encoded = Valid(new ByteBeat(bus))
  val transported = Valid(new ByteBeat(bus))
  val received = Valid(new ByteBeat(bus))
  val transportFrameId = Output(UInt(16.W))
  val transportSchemaVersion = Output(UInt(8.W))
  val receivedFrameId = Output(UInt(16.W))
  val receivedSchemaVersion = Output(UInt(8.W))
  val transportValid = Output(Vec(2, Bool()))
  val transportReady = Output(Vec(2, Bool()))
  val transportPayload = Output(Vec(2, UInt((bus * 8 + log2Ceil(bus + 1) + 26).W)))
}

/** Shared integration source for both comparison arms and all three consumers.
  * Existing production codec parent checks remain common infrastructure. This
  * experiment checks the evolving transport's actual child ports explicitly.
  */
class R85EvolutionComposition(val method: String, val consumer: R85Consumer,
    val scenario: String, val fault: String = "none") extends Module {
  require(R85Study.methods.contains(method) && R85Study.positiveCases.contains(scenario))
  require(fault == "none" || fault == "declared-high-behaves-low" || R85Study.staticFaults.contains(fault))
  val io = IO(new R85EvolutionIO(consumer.bits, consumer.bus))
  private val selected = R85Study.revisions(scenario)
  val txRevision = selected._1
  val rxRevision = if (fault == "stale-semantic") R85Revision.nestedLow else selected._2
  val annotator = Module(new R85Annotator(consumer, txRevision, fault == "declared-high-behaves-low"))
  val relay = Module(new R85Relay(consumer, rxRevision))
  val receiver = Module(new R85Receiver(consumer, rxRevision))
  val adapter = if (scenario == "explicit-migration-adapter")
    Some(Module(new R85MigrationAdapter(consumer, txRevision, rxRevision))) else None
  private val declaredTx = if (fault == "stale-owner-declaration") R85Revision.flatLow else txRevision

  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)
  private def comoConnect(): (Int, Int) = {
    val ae = entry("annotator", R85ComoProvider.contract("annotator", consumer, declaredTx, declaredTx))
    val re = entry("relay", relay.nativeModuleContract)
    val de = entry("receiver", receiver.nativeModuleContract)
    val xe = adapter.map(x => entry("adapter", x.nativeModuleContract))
    val entries = Vector(ae, re, de) ++ xe.toVector
    val records = entries.flatMap(_.contract.ports.map(_.payload)).collect {
      case p: PayloadType.Record => p }.distinct
    val layouts = records.foldLeft(PhysicalRecordLayoutRegistry.empty) { (registry, payload) =>
      val declared = if (payload == R85ComoProvider.payload(consumer, txRevision)) txRevision else rxRevision
      val layoutRevision = if (fault == "stale-layout") R85Revision.flatLow else declared
      registry.register(payload, R85ComoProvider.layout(consumer, layoutRevision))
    }
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r85.shared-envelope"),
      entries, layouts, requireVerifiedPayloadShapes = true)
    val ao = ledger.bindOutput(annotator, annotator.io.out, ae, "out")
    adapter match {
      case Some(x) =>
        ledger.connect(ao, ledger.bindInput(x, x.io.in, xe.get, "in"))
        ledger.connect(ledger.bindOutput(x, x.io.out, xe.get, "out"),
          ledger.bindInput(relay, relay.io.in, re, "in"))
      case None => ledger.connect(ao, ledger.bindInput(relay, relay.io.in, re, "in"))
    }
    ledger.connect(ledger.bindOutput(relay, relay.io.out, re, "out"),
      ledger.bindInput(receiver, receiver.io.in, de, "in"))
    ledger.parentOwned(ledger.bindInput(annotator, annotator.io.in, ae, "in"), "production encoded-byte stream")
    ledger.parentOwned(ledger.bindOutput(receiver, receiver.io.out, de, "out"), "production inverse-byte stream")
    val graph = ledger.seal()
    (graph.graph.edgeCount, graph.physicallyShapeVerifiedEndpointCount)
  }
  private def structuredConnect(): (Int, Int) = {
    import StructuredChiselChecks._
    import R85StructuredProvider.{bind, declarations, Spec}
    val inventory = Vector("annotator", "relay", "receiver") ++ adapter.toVector.map(_ => "adapter")
    val checker = new Checker(inventory.flatMap(k => Vector(s"$k.in", s"$k.out")).toSet)
    def spec(kind: String, port: String, in: R85Revision, out: R85Revision): Spec = {
      val expected = declarations(kind, consumer, in, out)(port)
      // Equal semantic metadata with an obsolete physical layout is distinct
      // from an obsolete provider declaration and must fail physical binding.
      if (fault == "stale-layout" && expected.bits().isInstanceOf[R85Envelope])
        expected.copy(bits = () => new R85Envelope(consumer.bus, R85Revision.flatLow)) else expected
    }
    def checked[T <: Data](owner: Module with R85OwnedProvider, key: String, port: DecoupledIO[T],
        output: Boolean, expected: Spec): Endpoint[T] = {
      if (fault == "stale-layout") checker.bind(owner, key, port, output, expected.meaning, expected.bits())
      else bind(checker, owner, key, port, output, expected)
    }
    val ao = checked(annotator, "annotator.out", annotator.io.out, true,
      spec("annotator", "out", declaredTx, declaredTx))
    adapter match {
      case Some(x) =>
        checker.connect(ao, checked(x, "adapter.in", x.io.in, false,
          spec("migration-adapter", "in", txRevision, rxRevision)))
        checker.connect(checked(x, "adapter.out", x.io.out, true,
          spec("migration-adapter", "out", txRevision, rxRevision)),
          checked(relay, "relay.in", relay.io.in, false, spec("relay", "in", rxRevision, rxRevision)))
      case None => checker.connect(ao, checked(relay, "relay.in", relay.io.in, false,
        spec("relay", "in", rxRevision, rxRevision)))
    }
    checker.connect(checked(relay, "relay.out", relay.io.out, true,
      spec("relay", "out", rxRevision, rxRevision)),
      checked(receiver, "receiver.in", receiver.io.in, false,
        spec("receiver", "in", rxRevision, rxRevision)))
    checker.parentOrExternal(checked(annotator, "annotator.in", annotator.io.in, false,
      spec("annotator", "in", declaredTx, declaredTx)))
    checker.parentOrExternal(checked(receiver, "receiver.out", receiver.io.out, true,
      spec("receiver", "out", rxRevision, rxRevision)))
    checker.seal()
  }
  val checkedCounts = if (method == "como") comoConnect() else structuredConnect()

  private val frameIdReg = RegInit(0.U(16.W))
  when(io.forwardCfg.fire) { frameIdReg := io.forwardCfg.bits.frame.frameId }
  annotator.io.frameId := frameIdReg
  if (consumer.signed) {
    val forward = Module(new SignedVarIntCompressor(consumer.bits, consumer.bus))
    val inverse = Module(new SignedVarIntDecompressor(consumer.bits, consumer.bus))
    forward.io.cfg.valid := io.forwardCfg.valid
    forward.io.cfg.bits := io.forwardCfg.bits.frame
    io.forwardCfg.ready := forward.io.cfg.ready
    inverse.io.cfg <> io.inverseCfg
    forward.io.in <> io.in
    io.out <> inverse.io.out
    io.forwardResult <> forward.io.result
    io.inverseResult <> inverse.io.result
    annotator.io.in <> forward.io.out
    inverse.io.in <> receiver.io.out
  } else {
    val forward = Module(new SparseMapSimpleIntCompressor(consumer.bits, 16, 1))
    val inverse = Module(new SparseMapSimpleIntDecompressor(consumer.bits, 16, 1))
    val packer = Module(new BytePacker(consumer.bus))
    val unpacker = Module(new ByteUnpacker(consumer.bus))
    forward.io.cfg <> io.forwardCfg
    inverse.io.cfg <> io.inverseCfg
    forward.io.in <> io.in
    io.out <> inverse.io.out
    io.forwardResult <> forward.io.result
    io.inverseResult <> inverse.io.result
    packer.io.in <> forward.io.out
    annotator.io.in <> packer.io.out
    unpacker.io.in <> receiver.io.out
    inverse.io.in <> unpacker.io.out
  }
  io.encoded.valid := annotator.io.in.fire
  io.encoded.bits := annotator.io.in.bits
  io.transported.valid := annotator.io.out.fire
  io.transported.bits := annotator.io.out.bits.payload
  io.transportFrameId := annotator.io.out.bits.id
  io.transportSchemaVersion := annotator.io.out.bits.version
  io.received.valid := receiver.io.out.fire
  io.received.bits := receiver.io.out.bits
  io.receivedFrameId := receiver.io.in.bits.id
  io.receivedSchemaVersion := receiver.io.in.bits.version
  Vector(annotator.io.out, relay.io.out).zipWithIndex.foreach { case (port, index) =>
    io.transportValid(index) := port.valid
    io.transportReady(index) := port.ready
    io.transportPayload(index) := port.bits.asUInt
  }
}
