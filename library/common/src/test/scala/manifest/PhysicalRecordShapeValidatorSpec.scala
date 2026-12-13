/*
 * ReMoZ | manifest | PhysicalRecordShapeValidatorSpec
 *
 * - Check sample blocks and scheduler annotations across representations and capacities.
 * - Check raw-or-sparse bitmap lanes and tags across supported stored widths.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.experimental.DataMirror
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest.{BlockDeltaZigZagContracts, DenseSideFrameStorageContracts, ExactBlockBitPackingContracts, RawBlockArtifactStoreContracts, RawBlockBinary32NumericViewContracts, ZeroBitmapContracts}
import modularhwcomp.manifest.schema.{ModuleIdentity, PayloadType, RecordParameterBinding}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Positive parameter matrices and adversarial same-width layout mutations. */
class PhysicalRecordShapeValidatorSpec extends AnyFlatSpec {
  private class WrongWidthTag extends Bundle {
    val frameId = UInt(32.W)
    val blockIndex = UInt(16.W)
    val itemCount = UInt(32.W)
    val lastBlock = Bool()
  }
  private class WrongTagSamples extends Bundle {
    val tag = new WrongWidthTag
    val samples = Vec(16, UInt(16.W))
  }
  private class SignedStoredSamples extends Bundle {
    val tag = new BlockTag
    val samples = Vec(16, SInt(16.W))
  }
  private class ReorderedSparseMap extends Bundle {
    val values = Vec(64, UInt(16.W))
    val valueCount = UInt(7.W)
    val bitmap = UInt(64.W)
    val raw = Bool()
    val tag = new BlockTag
  }
  private class MissingDenseMarker extends Bundle {
    val data = UInt(16.W)
    val needsSide = Bool()
    val frameStart = Bool()
  }
  private class ExtraDenseMarker extends Bundle {
    val data = UInt(16.W)
    val needsSide = Bool()
    val frameStart = Bool()
    val frameEnd = Bool()
    val reserved = Bool()
  }
  private class WrongMarkerKind extends Bundle {
    val data = UInt(16.W)
    val needsSide = UInt(1.W)
    val frameStart = Bool()
    val frameEnd = Bool()
  }
  private class AddressRecord extends Bundle { val address = UInt(8.W) }
  private class MixedDenseDirections extends Bundle {
    val data = UInt(16.W)
    val needsSide = Flipped(Bool())
    val frameStart = Bool()
    val frameEnd = Bool()
  }

  private def check(build: => Data, payload: PayloadType)
      : Either[String, PhysicalPayloadShapeEvidence] = {
    var result: Option[Either[String, PhysicalPayloadShapeEvidence]] = None
    (new ChiselStage).emitChirrtl(new Module {
      val io = IO(new Bundle { val out = build })
      require(io.out.getWidth > 0, "mutation harness must contain actual fields")
      result = Some(PhysicalRecordShapeValidator.validate(io.out, payload))
      def initialize(data: Data): Unit = data match {
        case record: Record => record.elements.values.foreach(initialize)
        case vector: Vec[_] => vector.foreach(initialize)
        case leaf if DataMirror.directionOf(leaf) == ActualDirection.Output =>
          leaf := 0.U.asTypeOf(leaf)
        case _ => ()
      }
      initialize(io.out)
    }, Array("--target-dir", "test_run_dir/physical_record_shapes"))
    result.getOrElse(fail("layout harness did not execute"))
  }

  private def verified(build: => Data, payload: PayloadType): Unit =
    assert(check(build, payload).exists(_.verified))

  private def rejected(build: => Data, payload: PayloadType, reason: String): Unit = {
    val result = check(build, payload)
    assert(result.isLeft, s"bad layout accepted: $result")
    assert(result.left.toOption.get.contains(reason), result.toString)
  }

  private def code(capacity: Int = 16): PayloadType.NumericBlockRecord =
    BlockDeltaZigZagContracts.codeBlock(ScalarFormat.UInt(16), capacity)

  private def packed(capacity: Int = 16): PayloadType.NumericBlockRecord =
    ExactBlockBitPackingContracts.packedCodeBlock(
      ScalarFormat.UInt(16), 17, capacity, false,
      ExactBlockBitPackingContracts.blockDeltaZigZagMeaning,
      ExactBlockBitPackingContracts.blockAnchorBaseMeaning)

  behavior of "registered physical record layouts"

  it should "check sample blocks and scheduler annotations across representations and capacities" in {
    for (format <- Vector(ScalarFormat.UInt(8), ScalarFormat.SInt(16),
        ScalarFormat.binary32, ScalarFormat.BFloat16, ScalarFormat.Fixed(16, 8, true));
        capacity <- Vector(1, 3, 16, 64)) {
      verified(new SampleBlock(capacity, format.storageBits), PayloadType.Block(format, capacity))
      verified(new BlockSample(format.storageBits), PayloadType.BlockSample(format, capacity))
    }
  }

  it should "check raw-or-sparse bitmap lanes and tags across supported stored widths" in {
    for (format <- Vector(ScalarFormat.UInt(8), ScalarFormat.SInt(16), ScalarFormat.binary32);
        capacity <- Vector(1, 3, 64))
      verified(new SparseMapBlock(capacity, format.storageBits),
        ZeroBitmapContracts.sparseMapBlock(format, capacity))
  }

  it should "check exact raw responses including non-power-of-two addresses and FP32 numeric views" in {
    for (capacity <- Vector(1, 3, 128, 256, 4096)) {
      verified(new RawBlockArtifactReadResponse(32, capacity),
        RawBlockArtifactStoreContracts.readResponse(ScalarFormat.binary32, capacity))
      verified(new RawBlockArtifactReadResponse(32, capacity),
        RawBlockBinary32NumericViewContracts.numericResponse(capacity))
    }
    verified(new RawBlockArtifactReadResponse(16, 3),
      RawBlockArtifactStoreContracts.readResponse(ScalarFormat.SInt(16), 3))
    // These legal raw-bit formats intentionally have no common catalog ID.
    // Layout checking must not reject them or imply numeric arithmetic support.
    for (format <- Vector(ScalarFormat.UInt(9), ScalarFormat.SInt(9),
        ScalarFormat.binary16, ScalarFormat.binary64, ScalarFormat.binary128,
        ScalarFormat.IeeeBinary(6, 9), ScalarFormat.BFloat16,
        ScalarFormat.Fixed(16, 8, true)))
      verified(new RawBlockArtifactReadResponse(format.storageBits, 3),
        RawBlockArtifactStoreContracts.readResponse(format, 3))
  }

  it should "check dense addresses and response markers at narrow and production capacities" in {
    for (capacity <- Vector(2, 3, 256, 4096)) {
      verified(UInt(math.max(1, log2Ceil(capacity)).W),
        DenseSideFrameStorageContracts.denseReadRequest(capacity))
      verified(new DenseSideDenseBeat(16),
        DenseSideFrameStorageContracts.denseReadResponse(16, capacity))
    }
  }

  it should "check widened delta codes and packed byte counts for singleton and partial-byte blocks" in {
    for (capacity <- Vector(1, 3, 16, 64)) {
      verified(new OffsetBlock(capacity, 17), code(capacity))
      verified(new PackedBlock(capacity, 17), packed(capacity))
    }
  }

  it should "reject a nested tag with swapped widths even when total width is unchanged" in {
    rejected(new WrongTagSamples, PayloadType.Block(ScalarFormat.UInt(16), 16), "payload.tag")
  }

  it should "reject reversed declaration order at the same flattened width" in {
    rejected(new ReorderedSparseMap,
      ZeroBitmapContracts.sparseMapBlock(ScalarFormat.UInt(16), 64), "ordered fields")
  }

  it should "reject incorrect vector length, element width and signed leaf kind" in {
    rejected(new SampleBlock(15, 16), PayloadType.Block(ScalarFormat.UInt(16), 16), "vector length")
    rejected(new SampleBlock(16, 15), PayloadType.Block(ScalarFormat.UInt(16), 16), "UInt width")
    rejected(new SignedStoredSamples,
      PayloadType.Block(ScalarFormat.SInt(16), 16), "leaf/aggregate kind")
  }

  it should "reject missing and extra fields instead of using flattened width as a proxy" in {
    rejected(new MissingDenseMarker,
      DenseSideFrameStorageContracts.denseReadResponse(16, 256), "ordered fields")
    rejected(new ExtraDenseMarker,
      DenseSideFrameStorageContracts.denseReadResponse(16, 256), "ordered fields")
  }

  it should "reject a UInt marker where a Bool is required despite equal width" in {
    rejected(new WrongMarkerKind,
      DenseSideFrameStorageContracts.denseReadResponse(16, 256), "Bool/UInt")
  }

  it should "reject a one-field address record masquerading as a scalar address" in {
    rejected(new AddressRecord,
      DenseSideFrameStorageContracts.denseReadRequest(256), "leaf/aggregate kind")
  }

  it should "reject raw metadata that misstates address width and numeric field order" in {
    // The pre-existing raw Record grammar rejects opaque names (colon/dot).
    // Do not turn that unsupported profile into a positive layout claim.
    val opaqueError = intercept[IllegalArgumentException] {
      RawBlockArtifactStoreContracts.readResponse(
        ScalarFormat.Opaque(8, "modularhwcomp.opaque-byte"), 3)
    }
    assert(opaqueError.getMessage.contains("record parameter value"))
    val raw = RawBlockArtifactStoreContracts.readResponse(ScalarFormat.binary32, 128)
    val wrongAddress = raw.copy(parameters = raw.parameters.map {
      case RecordParameterBinding("address-bits", _) => RecordParameterBinding("address-bits", "8")
      case value => value
    })
    rejected(new RawBlockArtifactReadResponse(32, 128), wrongAddress, "record parameters")
    val numeric = RawBlockBinary32NumericViewContracts.numericResponse(128)
    rejected(new RawBlockArtifactReadResponse(32, 128),
      numeric.copy(fields = numeric.fields.reverse), "numeric fields")
  }

  it should "reject misdeclared code widths, payload capacity and bit-order metadata" in {
    rejected(new OffsetBlock(16, 16), code(), "UInt width")
    rejected(new PackedBlock(15, 17), packed(), "UInt width")
    val wrongOrder = packed().copy(parameters = packed().parameters.map {
      case RecordParameterBinding("bit-order", _) => RecordParameterBinding("bit-order", "msb-first")
      case value => value
    })
    rejected(new PackedBlock(16, 17), wrongOrder, "lsb-first")
  }

  it should "reject internally flipped record fields" in {
    rejected(new MixedDenseDirections,
      DenseSideFrameStorageContracts.denseReadResponse(16, 256), "mixed physical payload directions")
  }

  it should "preserve an explicit unavailable result for an unregistered contributor schema" in {
    val result = check(UInt(8.W), PayloadType.Record("modularhwcomp.record.unregistered-example"))
    assert(result.exists(_.id == "schema-unavailable"))
    assert(result.exists(!_.verified))
  }

  it should "enforce specialized field order at the actual child-port binding boundary" in {
    class ReorderedSparseRelay extends Module with ContractBoundModule {
      override val nativeModuleContract = ZeroBitmapContracts.splitter(ScalarFormat.UInt(16), 64)
      val io = IO(new Bundle {
        val out = Decoupled(new ReorderedSparseMap)
      })
      io.out.valid := false.B
      io.out.bits := 0.U.asTypeOf(io.out.bits)
    }
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new Module {
        val io = IO(new Bundle {})
        val relay = Module(new ReorderedSparseRelay)
        relay.io.out.ready := false.B
        val contract = relay.nativeModuleContract
        val instance = ModuleInstanceEntry(
          ModuleInstanceIdentity.requireForContract("bad-sparse", contract), contract)
        val ledger = new ContractCheckedConnectionLedger(
          ModuleIdentity.requireValid("modularhwcomp.test.bad-specialized-record"), Vector(instance))
        ledger.bindOutput(relay, relay.io.out, instance, "out")
      }, Array("--target-dir", "test_run_dir/physical_record_shapes"))
    }
    assert(error.getMessage.contains("physical payload shape mismatch"))
    assert(error.getMessage.contains("ordered fields"))
  }
}
