/*
 * ReMoZ | szp | SzpMagnitudeUnpacker
 *
 * - Input: in (SzpPackedBlock).
 * - Outputs: out (SzpSignedBlock), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Validating inverse of the SZp two-region magnitude layout. */
class SzpMagnitudeUnpacker(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  private val payloadBits = maxBlockSize * 32

  private val payloadIndexBits = math.max(1, log2Ceil(payloadBits))
  private val payloadByteCountBits = log2Ceil(maxBlockSize * 4 + 1)
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new SzpPackedBlock(maxBlockSize)))
    val out   = Decoupled(new SzpSignedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val fullBytes = io.in.bits.bitWidth >> 3
  val remainder = io.in.bits.bitWidth(2, 0)
  val upperByteCountProduct = io.in.bits.tag.itemCount * fullBytes
  val upperByteCount = upperByteCountProduct(payloadByteCountBits - 1, 0)
  val expectedBits = io.in.bits.tag.itemCount * io.in.bits.bitWidth
  val expectedBytes = (expectedBits + 7.U) >> 3
  val countInvalid = io.in.bits.tag.itemCount === 0.U ||
    io.in.bits.tag.itemCount > maxBlockSize.U || io.in.bits.bitWidth > 32.U ||
    io.in.bits.magnitudeBytes =/= expectedBytes
  val highPayloadInvalid = (io.in.bits.magnitudePayload >>
    (io.in.bits.magnitudeBytes << 3)).orR
  val invalid = countInvalid || highPayloadInvalid

  io.out.valid             := io.in.valid && !invalid
  io.in.ready              := Mux(invalid, true.B, io.out.ready)
  io.out.bits.tag          := io.in.bits.tag
  io.out.bits.bitWidth     := io.in.bits.bitWidth
  io.out.bits.signBytes    := io.in.bits.signBytes
  io.out.bits.signPayload  := io.in.bits.signPayload

  for (index <- 0 until maxBlockSize) {
    val upperParts = (0 until 4).map { byteIndex =>
      val active = index.U < io.in.bits.tag.itemCount && byteIndex.U < fullBytes
      val sourceByte = (io.in.bits.magnitudePayload >>
        ((index.U * fullBytes + byteIndex.U) << 3))(7, 0)
      val shifted = sourceByte.pad(32) << (remainder + (byteIndex * 8).U)
      Mux(active, shifted(31, 0), 0.U(32.W))
    }
    val upperValue = upperParts.reduce(_ | _)

    val remainderParts = (0 until 7).map { bitIndex =>
      val active = index.U < io.in.bits.tag.itemCount && bitIndex.U < remainder
      val sequenceIndex = index.U * remainder + bitIndex.U
      val sourceBitInSuffix = Wire(UInt(payloadIndexBits.W))
      sourceBitInSuffix := ((sequenceIndex >> 3) << 3) +
        (7.U - sequenceIndex(2, 0))
      val sourceBit = (io.in.bits.magnitudePayload >>
        ((upperByteCount << 3) + sourceBitInSuffix))(0)
      val destinationBit = remainder - 1.U - bitIndex.U
      Mux(active && sourceBit, UIntToOH(destinationBit, 32), 0.U(32.W))
    }
    val remainderValue = remainderParts.reduce(_ | _)
    val valid = index.U < io.in.bits.tag.itemCount
    io.out.bits.magnitudes(index) := Mux(valid, upperValue | remainderValue, 0.U)
  }

  io.error.valid := io.in.fire && invalid
  io.error.bits  := StreamStatus.MalformedStream
}

object EmitSzpMagnitudeUnpacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpMagnitudeUnpacker(64),
    Array("--target-dir", "build/szp_magnitude_unpacker")
  )
}
