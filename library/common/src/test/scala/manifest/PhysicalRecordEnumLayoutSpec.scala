/*
 * ReMoZ | manifest | PhysicalRecordEnumLayoutSpec
 *
 * - Verify the exact StreamStatus factory width names and literal encodings.
 * - Reject a different enum factory even with identical member encodings and width.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.experimental.EnumMetadataIntrospection
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Enum schema checks read only Chisel metadata; no cast or RTL state is added. */
class PhysicalRecordEnumLayoutSpec extends AnyFlatSpec {
  import PhysicalRecordLayout._
  private object OtherStatus extends ChiselEnum {
    val Success, UnsupportedConfig, ProtocolViolation, ArithmeticOverflow,
      CapacityExceeded, MalformedStream, LengthMismatch, InvalidOffset,
      ChecksumMismatch, ErrorBoundViolation, InternalError = Value
  }
  private val names = Vector("Success", "UnsupportedConfig", "ProtocolViolation",
    "ArithmeticOverflow", "CapacityExceeded", "MalformedStream", "LengthMismatch",
    "InvalidOffset", "ChecksumMismatch", "ErrorBoundViolation", "InternalError")
  private val encodings = names.zipWithIndex.map { case (name, index) => name -> BigInt(index) }
  private val identity = "modularhwcomp.protocol.StreamStatus"
  private val layout = EnumLeaf(4, identity, encodings)

  behavior of "immutable enum physical layouts"
  it should "verify the exact StreamStatus factory width names and literal encodings" in {
    val snapshot = EnumMetadataIntrospection.snapshot(StreamStatus.Success)
    assert(snapshot.bits == 4 && snapshot.identity == identity && snapshot.encodings == encodings)
    assert(EnumMetadataIntrospection.snapshot(StreamStatus.InternalError) == snapshot)
    intercept[IllegalArgumentException] { EnumMetadataIntrospection.snapshot(null) }
    assert(layout.compare(StreamStatus.Success, "payload.status") == Right(()))
  }
  it should "reject a different enum factory even with identical member encodings and width" in {
    assert(OtherStatus.Success.getWidth == 4)
    val snapshot = EnumMetadataIntrospection.snapshot(OtherStatus.Success)
    assert(snapshot.bits == 4 && snapshot.encodings == encodings && snapshot.identity != identity)
    assert(layout.compare(OtherStatus.Success, "payload.status").isLeft)
  }
  it should "reject a plain UInt with equal flattened width" in {
    assert(layout.compare(0.U(4.W), "payload.status").isLeft)
  }
  it should "reject Bool and SInt rather than weaken existing leaf kind checks" in {
    assert(layout.compare(false.B, "payload.status").isLeft)
    assert(layout.compare(0.S(4.W), "payload.status").isLeft)
    assert(UIntLeaf(4).compare(StreamStatus.Success, "payload.status").isLeft)
  }
  it should "reject a wrong declared enum width" in {
    assert(EnumLeaf(5, identity, encodings).compare(StreamStatus.Success, "payload.status").isLeft)
  }
  it should "reject renamed reordered or wrongly encoded members" in {
    assert(EnumLeaf(4, identity, encodings.reverse).compare(StreamStatus.Success, "payload.status").isLeft)
    assert(EnumLeaf(4, identity, encodings.updated(0, "NotSuccess" -> BigInt(0)))
      .compare(StreamStatus.Success, "payload.status").isLeft)
    val altered = encodings.updated(0, "Success" -> BigInt(11))
    assert(EnumLeaf(4, identity, altered).compare(StreamStatus.Success, "payload.status").isLeft)
  }
  it should "reject invalid immutable descriptors at construction" in {
    intercept[IllegalArgumentException] { EnumLeaf(0, identity, encodings) }
    intercept[IllegalArgumentException] { EnumLeaf(4, "", encodings) }
    intercept[IllegalArgumentException] { EnumLeaf(4, null, encodings) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, Vector.empty) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, null) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, Vector(null)) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, Vector[(String, BigInt)]((null, BigInt(0)))) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, Vector("Success" -> null)) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings :+ encodings.head) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings :+ ("Extra" -> BigInt(0))) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings :+ ("Success" -> BigInt(11))) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings.updated(0, "bad-name" -> BigInt(0))) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings.updated(0, "Success" -> BigInt(-1))) }
    intercept[IllegalArgumentException] { EnumLeaf(4, identity, encodings.updated(0, "Success" -> BigInt(16))) }
  }
  it should "compose recursively within exact ordered nested records" in {
    class StatusRecord extends Bundle {
      val status = StreamStatus()
      val sequence = UInt(8.W)
    }
    val description = bundle(Vector("status" -> layout, "sequence" -> UIntLeaf(8)))
    assert(description.compare(new StatusRecord, "payload") == Right(()))
    val wrong = bundle(Vector("status" -> UIntLeaf(4), "sequence" -> UIntLeaf(8)))
    assert(wrong.compare(new StatusRecord, "payload").isLeft)
  }
}
