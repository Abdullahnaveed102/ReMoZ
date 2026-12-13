/*
 * ReMoZ | experiments | ContributorTaggedXor
 *
 * Held-out contributor example of a new record and an exact inverse.
 * - Methods: payload, layout, layouts.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util._
import modularhwcomp.manifest.{CorrectnessClass, ReuseScope, StallBehavior, StateScope}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._

/**
  * Held-out contributor example of a new record and an exact inverse.
  *
  * The XOR transform is intentionally small and is not a compression algorithm.
  * Its purpose is to demonstrate that a contributor can describe a nested,
  * lane-aware record, publish reciprocal native contracts, and connect real
  * ports under strict field checking without adding a core schema switch case.
  * The layout descriptor and registry are pure metadata; this datapath is
  * stateless and all forwarding logic comes from the transform itself.
  */
class ContributorTaggedXorTag extends Bundle {
  val frameId = UInt(16.W)
  val position = UInt(32.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

class ContributorTaggedXorBeat(val lanes: Int, val valueBits: Int) extends Bundle {
  val tag = new ContributorTaggedXorTag
  val values = Vec(lanes, UInt(valueBits.W))
  val count = UInt(log2Ceil(lanes + 1).W)
}

object ContributorTaggedXorContracts {
  import PhysicalRecordLayout._

  val encoderIdentity = ModuleIdentity.requireValid("contributor.example.tagged-xor-encoder")
  val decoderIdentity = ModuleIdentity.requireValid("contributor.example.tagged-xor-decoder")
  val graphIdentity = ModuleIdentity.requireValid("contributor.example.tagged-xor-roundtrip")

  private def parameters(lanes: Int, valueBits: Int, mask: BigInt)
      : Vector[RecordParameterBinding] = {
    require(lanes >= 1, "contributor tagged XOR requires positive lanes")
    require(valueBits >= 1, "contributor tagged XOR requires positive value width")
    require(mask >= 0 && mask.bitLength <= valueBits, "contributor XOR mask must fit its width")
    Vector("lanes" -> lanes.toString, "value-bits" -> valueBits.toString,
      "xor-mask" -> mask.toString(16)).sortBy(_._1).map {
      case (name, value) => RecordParameterBinding(name, value)
    }
  }

  def payload(lanes: Int, valueBits: Int, mask: BigInt, encoded: Boolean): PayloadType.Record =
    PayloadType.Record(
      if (encoded) "contributor.record.tagged-xor-masked" else "contributor.record.tagged-xor-plain",
      parameters(lanes, valueBits, mask))

  def layout(lanes: Int, valueBits: Int): PhysicalRecordLayout = bundle(Vector(
    "tag" -> bundle(Vector(
      "frameId" -> UIntLeaf(16), "position" -> UIntLeaf(32),
      "frameStart" -> BoolLeaf, "frameEnd" -> BoolLeaf)),
    "values" -> VectorOf(lanes, UIntLeaf(valueBits)),
    "count" -> UIntLeaf(log2Ceil(lanes + 1))))

  /** Return an independent registry for exactly this parameter instantiation. */
  def layouts(lanes: Int, valueBits: Int, mask: BigInt): PhysicalRecordLayoutRegistry =
    PhysicalRecordLayoutRegistry.empty
      .register(payload(lanes, valueBits, mask, encoded = false), layout(lanes, valueBits))
      .register(payload(lanes, valueBits, mask, encoded = true), layout(lanes, valueBits))

  def contract(lanes: Int, valueBits: Int, mask: BigInt, decode: Boolean): ModuleContract = {
    val data = PortSemantics(PortRole.Data, TransferProtocol.ReadyValid,
      BoundarySemantics.Frame, OrderingSemantics.InOrder)
    ModuleContract(
      identity = if (decode) decoderIdentity else encoderIdentity,
      displayName = if (decode) "Contributor tagged XOR decoder" else "Contributor tagged XOR encoder",
      schema = ContractSchema.moduleContract,
      contractRevision = SchemaRevision(1, 0),
      category = ModuleCategory.InterfaceAdapter,
      interfaceProfile = InterfaceProfile.BeatTransform,
      ports = Vector(
        PortContract("in", PortDirection.Input, payload(lanes, valueBits, mask, encoded = decode),
          data, "active prefix count is 1..lanes; inactive values are zero; frame tags are explicit"),
        PortContract("out", PortDirection.Output, payload(lanes, valueBits, mask, encoded = !decode),
          data, "active values XOR the exact mask; count and tags preserved; inactive values are zero")),
      stateScope = StateScope.Stateless,
      stallBehavior = StallBehavior.FullyStallable,
      correctness = CorrectnessClass.Exact,
      maxOutputPerInput = Some(1),
      inverse = Some(if (decode) encoderIdentity else decoderIdentity),
      reuseScope = ReuseScope.GenericPrimitive,
      elaborationParameters = ElaborationParameterBinding.canonical(
        "lanes" -> lanes.toString, "value-bits" -> valueBits.toString,
        "xor-mask" -> mask.toString(16)))
  }
}

/** Stateless stored-bit transform: every legal record has an exact inverse. */
class ContributorTaggedXorTransform(
    val lanes: Int,
    val valueBits: Int,
    val mask: BigInt,
    val decode: Boolean
) extends Module with ContractBoundModule {
  override val nativeModuleContract = ContributorTaggedXorContracts.contract(lanes, valueBits, mask, decode)
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ContributorTaggedXorBeat(lanes, valueBits)))
    val out = Decoupled(new ContributorTaggedXorBeat(lanes, valueBits))
  })

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.tag := io.in.bits.tag
  io.out.bits.count := io.in.bits.count
  for (lane <- 0 until lanes) {
    val active = lane.U < io.in.bits.count
    io.out.bits.values(lane) := Mux(active, io.in.bits.values(lane) ^ mask.U(valueBits.W), 0.U)
    when(io.in.fire && !active) {
      assert(io.in.bits.values(lane) === 0.U, "contributor inactive values must be canonical zero")
    }
  }
  when(io.in.fire) {
    assert(io.in.bits.count >= 1.U && io.in.bits.count <= lanes.U,
      "contributor count must be inside the declared lane capacity")
  }
}

/** A new-record round trip whose only direct edge requires a verified layout. */
class ContributorTaggedXorRoundTrip(
    val lanes: Int = 3,
    val valueBits: Int = 16,
    val mask: BigInt = BigInt(0x5a)
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ContributorTaggedXorBeat(lanes, valueBits)))
    val out = Decoupled(new ContributorTaggedXorBeat(lanes, valueBits))
  })
  private val encoder = Module(new ContributorTaggedXorTransform(lanes, valueBits, mask, decode = false))
  private val decoder = Module(new ContributorTaggedXorTransform(lanes, valueBits, mask, decode = true))
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)
  private val encoderEntry = entry("forward.xor", encoder.nativeModuleContract)
  private val decoderEntry = entry("inverse.xor", decoder.nativeModuleContract)
  private val ledger = new ContractCheckedConnectionLedger(
    ContributorTaggedXorContracts.graphIdentity, Vector(encoderEntry, decoderEntry),
    ContributorTaggedXorContracts.layouts(lanes, valueBits, mask),
    requireVerifiedPayloadShapes = true)
  ledger.connect(ledger.bindOutput(encoder, encoder.io.out, encoderEntry, "out"),
    ledger.bindInput(decoder, decoder.io.in, decoderEntry, "in"))
  ledger.externallyExposed(encoderEntry, PortDirection.Input, "in", "caller supplies legal tagged plain records")
  ledger.externallyExposed(decoderEntry, PortDirection.Output, "out", "exact stored-bit reconstruction")
  val checkedPhysicalRoundTrip: CheckedPhysicalConnectionGraph = ledger.seal()
  encoder.io.in <> io.in
  io.out <> decoder.io.out
}
