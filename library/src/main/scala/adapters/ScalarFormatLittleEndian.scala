/*
 * ReMoZ | adapters | ScalarFormatLittleEndianParser, ScalarFormatLittleEndianSerializer
 *
 * Shared elaboration rules for exact scalar-to-byte transport.
 * - Methods: requireSupported, byteFormatIdentity.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Shared elaboration rules for exact scalar-to-byte transport.
  *
  * The transport operates on stored bits only. In particular, an IEEE value is
  * never decoded, rounded, canonicalized, or otherwise treated as a number.
  * Signed zero and every NaN payload therefore remain distinguishable.
  */
object ScalarFormatLittleEndian {
  private val supportedStorageWidths = Set(8, 16, 32, 64)

  def requireSupported(format: ScalarFormat): Int = {
    require(format != null, "scalar format cannot be null")
    require(
      supportedStorageWidths.contains(format.storageBits),
      s"little-endian scalar transport supports 8, 16, 32, or 64 stored bits, " +
        s"not ${format.storageBits} for ${format.canonicalName}"
    )
    format.storageBits
  }

  /** Exact byte-grammar identity used by native module contracts. */
  def byteFormatIdentity(format: ScalarFormat): String = {
    requireSupported(format)
    format match {
      case opaque: ScalarFormat.Opaque =>
        s"modularhwcomp.format.scalar-little-endian.opaque.${opaque.formatId}.bits-${opaque.bits}"
      case _ =>
        s"modularhwcomp.format.scalar-little-endian.${format.canonicalName}"
    }
  }
}

/**
  * Scalar-format-aware boundary around [[ScalarSampleLittleEndianSerializer]].
  *
  * `SampleBeat` deliberately carries raw `UInt` storage bits. `scalarFormat` is
  * elaboration-time semantics for composition checking; it does not add an RTL
  * field or alter the established little-endian byte stream. This makes the
  * wrapper suitable for exact IEEE binary16/binary32 interchange, but it is not
  * a floating-point arithmetic or compression module.
  */
class ScalarFormatLittleEndianSerializer(
    val scalarFormat: ScalarFormat
) extends Module {
  private val sampleBits = ScalarFormatLittleEndian.requireSupported(scalarFormat)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val serializer = Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  serializer.io.in <> io.in
  io.out <> serializer.io.out
  io.error.valid := serializer.io.error.valid
  io.error.bits := serializer.io.error.bits
}

/**
  * Exact inverse of [[ScalarFormatLittleEndianSerializer]].
  *
  * The parser reconstructs the original stored bit pattern, including IEEE
  * special encodings and NaN payloads. Numeric interpretation belongs to a
  * later explicit module and is intentionally absent here.
  */
class ScalarFormatLittleEndianParser(
    val scalarFormat: ScalarFormat
) extends Module {
  private val sampleBits = ScalarFormatLittleEndian.requireSupported(scalarFormat)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val parser = Module(new ScalarSampleLittleEndianParser(sampleBits))
  parser.io.in <> io.in
  io.out <> parser.io.out
  io.error.valid := parser.io.error.valid
  io.error.bits := parser.io.error.bits
}
