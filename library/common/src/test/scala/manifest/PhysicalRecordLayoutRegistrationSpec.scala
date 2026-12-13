/*
 * ReMoZ | manifest | PhysicalRecordLayoutRegistrationSpec
 *
 * - Retain independent immutable registries rather than global schema state.
 * - Verify nested tags and lane matrices without changing a built-in schema case.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.experimental.DataMirror
import chisel3.stage.ChiselStage
import chisel3.util.Decoupled
import modularhwcomp.api.ScalarFormat
import modularhwcomp.experiments.{ContributorTaggedXorBeat, ContributorTaggedXorContracts, ContributorTaggedXorRoundTrip, ContributorTaggedXorTransform}
import modularhwcomp.manifest.{DenseSideFrameStorageContracts, RawBlockBinary32NumericViewContracts}
import modularhwcomp.manifest.schema._
import org.scalatest.flatspec.AnyFlatSpec

/** Contributor extensions and mutations are independent of built-in templates. */
class PhysicalRecordLayoutRegistrationSpec extends AnyFlatSpec {
  import PhysicalRecordLayout._

  private val lanes = 3
  private val bits = 16
  private val mask = BigInt(0x5a)
  private val payload = ContributorTaggedXorContracts.payload(lanes, bits, mask, encoded = true)
  private val layout = ContributorTaggedXorContracts.layout(lanes, bits)
  private val registry = PhysicalRecordLayoutRegistry.empty.register(payload, layout)

  private def check(build: => Data, declared: PayloadType = payload,
      layouts: PhysicalRecordLayoutRegistry = registry): Either[String, PhysicalPayloadShapeEvidence] = {
    var result: Option[Either[String, PhysicalPayloadShapeEvidence]] = None
    (new ChiselStage).emitChirrtl(new Module {
      val io = IO(new Bundle { val out = build })
      result = Some(PhysicalRecordShapeValidator.validate(io.out, declared, layouts))
      def initialize(data: Data): Unit = data match {
        case record: Record => record.elements.values.foreach(initialize)
        case vector: Vec[_] => vector.foreach(initialize)
        case leaf if DataMirror.directionOf(leaf) == ActualDirection.Output => leaf := 0.U.asTypeOf(leaf)
        case _ => ()
      }
      initialize(io.out)
    }, Array("--target-dir", "test_run_dir/contributor_record_layout"))
    result.getOrElse(fail("contributor layout harness did not execute"))
  }

  private def rejected(build: => Data, reason: String): Unit = {
    val result = check(build)
    assert(result.isLeft, s"bad contributor layout accepted: $result")
    assert(result.left.toOption.get.contains(reason), result.toString)
  }

  private class WrongTag extends Bundle {
    val frameId = UInt(32.W)
    val position = UInt(16.W)
    val frameStart = Bool()
    val frameEnd = Bool()
  }
  private class WrongTagBeat extends Bundle {
    val tag = new WrongTag
    val values = Vec(lanes, UInt(bits.W))
    val count = UInt(2.W)
  }
  private class ReorderedBeat extends Bundle {
    val count = UInt(2.W)
    val values = Vec(lanes, UInt(bits.W))
    val tag = new modularhwcomp.experiments.ContributorTaggedXorTag
  }
  private class WrongMarkerTag extends Bundle {
    val frameId = UInt(16.W)
    val position = UInt(32.W)
    val frameStart = UInt(1.W)
    val frameEnd = Bool()
  }
  private class WrongMarkerBeat extends Bundle {
    val tag = new WrongMarkerTag
    val values = Vec(lanes, UInt(bits.W))
    val count = UInt(2.W)
  }
  private class SignedValueBeat extends Bundle {
    val tag = new modularhwcomp.experiments.ContributorTaggedXorTag
    val values = Vec(lanes, SInt(bits.W))
    val count = UInt(2.W)
  }
  private class MixedDirectionBeat extends Bundle {
    val tag = new modularhwcomp.experiments.ContributorTaggedXorTag
    val values = Flipped(Vec(lanes, UInt(bits.W)))
    val count = UInt(2.W)
  }
  private class SignedLeafRecord extends Bundle { val value = SInt(9.W) }

  behavior of "contributor record layout registration"

  it should "retain independent immutable registries rather than global schema state" in {
    val empty = PhysicalRecordLayoutRegistry.empty
    val registered = empty.register(payload, layout)
    assert(empty.registrations.isEmpty)
    assert(registered.registrations == Vector(payload -> layout))
    assert(check(new ContributorTaggedXorBeat(lanes, bits), layouts = empty)
      .exists(_.id == "schema-unavailable"))
    assert(check(new ContributorTaggedXorBeat(lanes, bits), layouts = registered)
      .exists(_.verified))
  }

  it should "verify nested tags and lane matrices without changing a built-in schema case" in {
    for (capacity <- Vector(1, 3, 4); valueBits <- Vector(8, 16, 32)) {
      val declared = ContributorTaggedXorContracts.payload(capacity, valueBits, mask, encoded = true)
      val layouts = ContributorTaggedXorContracts.layouts(capacity, valueBits, mask)
      assert(check(new ContributorTaggedXorBeat(capacity, valueBits), declared, layouts).exists(_.verified))
    }
  }

  it should "bind full payload parameters instead of granting all instances of a schema approval" in {
    val differentMask = ContributorTaggedXorContracts.payload(lanes, bits, mask + 1, encoded = true)
    val differentCapacity = ContributorTaggedXorContracts.payload(lanes + 1, bits, mask, encoded = true)
    val differentWidth = ContributorTaggedXorContracts.payload(lanes, bits + 1, mask, encoded = true)
    for (changed <- Vector(differentMask, differentCapacity, differentWidth))
      assert(check(new ContributorTaggedXorBeat(lanes, bits), changed).exists(!_.verified))
  }

  it should "reject repeated registrations including conflicting widths" in {
    val duplicate = intercept[IllegalArgumentException] { registry.register(payload, layout) }
    assert(duplicate.getMessage.contains("duplicate"))
    val conflict = intercept[IllegalArgumentException] { registry.register(payload, UIntLeaf(1)) }
    assert(conflict.getMessage.contains("conflicting"))
  }

  it should "prevent authoritative built-in schemas from being shadowed" in {
    for (declared <- Vector(
        DenseSideFrameStorageContracts.denseReadRequest(256),
        RawBlockBinary32NumericViewContracts.numericResponse(128))) {
      val error = intercept[IllegalArgumentException] {
        PhysicalRecordLayoutRegistry.empty.register(declared, UIntLeaf(1))
      }
      assert(error.getMessage.contains("cannot shadow"))
    }
  }

  it should "reject nonrecord registrations and malformed descriptors" in {
    intercept[IllegalArgumentException] {
      PhysicalRecordLayoutRegistry.empty.register(PayloadType.Block(ScalarFormat.UInt(8), 3), layout)
    }
    intercept[IllegalArgumentException] { PhysicalRecordLayoutRegistry.empty.register(payload, null) }
    intercept[IllegalArgumentException] { UIntLeaf(0) }
    intercept[IllegalArgumentException] { SIntLeaf(0) }
    intercept[IllegalArgumentException] { VectorOf(0, BoolLeaf) }
    intercept[IllegalArgumentException] { VectorOf(3, null) }
    intercept[IllegalArgumentException] { OrderedRecord(Vector.empty) }
    intercept[IllegalArgumentException] { OrderedRecord(Vector("a" -> BoolLeaf, "a" -> UIntLeaf(1))) }
  }

  it should "reject same-total-width nested tag mutations" in {
    rejected(new WrongTagBeat, "payload.tag")
  }

  it should "reject same-total-width field order changes" in {
    rejected(new ReorderedBeat, "ordered fields")
  }

  it should "reject altered lane count and element width" in {
    rejected(new ContributorTaggedXorBeat(lanes - 1, bits), "vector length")
    rejected(new ContributorTaggedXorBeat(lanes, bits - 1), "UInt width")
  }

  it should "reject a UInt marker and signed lane reinterpretation despite equal widths" in {
    rejected(new WrongMarkerBeat, "expected Bool")
    rejected(new SignedValueBeat, "expected UInt")
  }

  it should "reject mixed contributor field directions" in {
    rejected(new MixedDirectionBeat, "mixed physical payload directions")
  }

  it should "support explicit signed and scalar-address layouts for new exact record payloads" in {
    val signed = PayloadType.NumericRecord("contributor.record.signed-number",
      Vector(NumericRecordField("value", ScalarFormat.SInt(9))))
    val signedRegistry = PhysicalRecordLayoutRegistry.empty.register(signed,
      OrderedRecord(Vector("value" -> SIntLeaf(9))))
    assert(check(new SignedLeafRecord, signed, signedRegistry).exists(_.verified))
    val address = PayloadType.Record("contributor.record.address")
    val addressRegistry = PhysicalRecordLayoutRegistry.empty.register(address, UIntLeaf(7))
    assert(check(UInt(7.W), address, addressRegistry).exists(_.verified))
  }

  private class RecordProducer extends Module with ContractBoundModule {
    override val nativeModuleContract = ContributorTaggedXorContracts.contract(lanes, bits, mask, decode = false)
    val io = IO(new Bundle { val out = Decoupled(new ContributorTaggedXorBeat(lanes, bits)) })
    io.out.valid := false.B
    io.out.bits := 0.U.asTypeOf(io.out.bits)
  }

  private def strictBinding(layouts: PhysicalRecordLayoutRegistry, strict: Boolean): Unit =
    (new ChiselStage).emitChirrtl(new Module {
      val io = IO(new Bundle {})
      val producer = Module(new RecordProducer)
      producer.io.out.ready := false.B
      val entry = ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(
        "contributor.source", producer.nativeModuleContract), producer.nativeModuleContract)
      val ledger = new ContractCheckedConnectionLedger(
        ModuleIdentity.requireValid("contributor.example.binding"), Vector(entry), layouts,
        requireVerifiedPayloadShapes = strict)
      ledger.bindOutput(producer, producer.io.out, entry, "out")
    }, Array("--target-dir", "test_run_dir/contributor_strict_binding"))

  it should "refuse unknown layouts in strict ledgers while keeping legacy default behavior explicit" in {
    strictBinding(PhysicalRecordLayoutRegistry.empty, strict = false)
    val error = intercept[IllegalArgumentException] {
      strictBinding(PhysicalRecordLayoutRegistry.empty, strict = true)
    }
    assert(error.getMessage.contains("strict physical payload verification"))
    strictBinding(registry, strict = true)
  }

  it should "refuse an incorrectly registered contributor layout at the actual child binding" in {
    val incorrect = PhysicalRecordLayoutRegistry.empty.register(payload, UIntLeaf(100))
    val error = intercept[IllegalArgumentException] { strictBinding(incorrect, strict = true) }
    assert(error.getMessage.contains("physical payload shape mismatch"))
  }

  it should "seal reciprocal contracts with verified direct shapes and no added RTL registers" in {
    var graph: Option[CheckedPhysicalConnectionGraph] = None
    val chirrtl = (new ChiselStage).emitChirrtl({
      val module = new ContributorTaggedXorRoundTrip
      graph = Some(module.checkedPhysicalRoundTrip)
      module
    }, Array("--target-dir", "test_run_dir/contributor_checked_roundtrip"))
    val evidence = graph.getOrElse(fail("contributor graph was not sealed"))
    assert(evidence.directEndpointCount == 2)
    assert(evidence.physicallyShapeVerifiedEndpointCount == 2)
    assert(evidence.physicalShapeUnavailableEndpointCount == 0)
    assert(evidence.endpointCount == 4)
    assert(!chirrtl.linesIterator.exists(_.trim.startsWith("reg ")))
    val entries = evidence.graph.registry.identities.flatMap(evidence.graph.registry.entry)
    val encoder = entries.find(_.contract.identity == ContributorTaggedXorContracts.encoderIdentity).get
    val decoder = entries.find(_.contract.identity == ContributorTaggedXorContracts.decoderIdentity).get
    assert(encoder.contract.inverse.contains(decoder.contract.identity))
    assert(decoder.contract.inverse.contains(encoder.contract.identity))
  }

  /** Both configurations use the same real child datapath and wire ordering. */
  private class MetadataCostHarness(checked: Boolean) extends Module {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ContributorTaggedXorBeat(lanes, bits)))
      val out = Decoupled(new ContributorTaggedXorBeat(lanes, bits))
    })
    val encoder = Module(new ContributorTaggedXorTransform(lanes, bits, mask, decode = false))
    val decoder = Module(new ContributorTaggedXorTransform(lanes, bits, mask, decode = true))
    if (checked) {
      def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
        ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)
      val forward = entry("forward.xor", encoder.nativeModuleContract)
      val inverse = entry("inverse.xor", decoder.nativeModuleContract)
      val ledger = new ContractCheckedConnectionLedger(ContributorTaggedXorContracts.graphIdentity,
        Vector(forward, inverse), ContributorTaggedXorContracts.layouts(lanes, bits, mask),
        requireVerifiedPayloadShapes = true)
      ledger.connect(ledger.bindOutput(encoder, encoder.io.out, forward, "out"),
        ledger.bindInput(decoder, decoder.io.in, inverse, "in"))
      ledger.externallyExposed(forward, PortDirection.Input, "in", "test input")
      ledger.externallyExposed(inverse, PortDirection.Output, "out", "test output")
      ledger.seal()
    } else decoder.io.in <> encoder.io.out
    encoder.io.in <> io.in
    io.out <> decoder.io.out
  }

  it should "emit identical datapath Verilog with and without strict layout metadata" in {
    def emit(checked: Boolean): String = (new ChiselStage).emitVerilog(new MetadataCostHarness(checked),
      Array("--target-dir", s"../evaluation/results/r70_contributor_record_extension_20261004/rtl_$checked"))
      .linesIterator.map(_.replaceAll("//.*$", "").trim).filter(_.nonEmpty).mkString("\n")
    assert(emit(checked = true) == emit(checked = false),
      "strict contributor schema metadata changed emitted datapath Verilog")
  }
}
