/*
 * ReMoZ | szp | SzpSignUnpacker
 *
 * - Input: in (SzpSignedBlock).
 * - Outputs: out (SzpAnalyzedBlock), error (StreamStatus).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Validating inverse of the C-compatible MSB-first SZp sign packer. */
class SzpSignUnpacker(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  private val maxSignBytes = (maxBlockSize + 7) / 8

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new SzpSignedBlock(maxBlockSize)))
    val out   = Decoupled(new SzpAnalyzedBlock(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val expectedSignBytes = Mux(io.in.bits.bitWidth === 0.U, 0.U,
    (io.in.bits.tag.itemCount +& 7.U) >> 3)
  val countInvalid = io.in.bits.tag.itemCount === 0.U ||
    io.in.bits.tag.itemCount > maxBlockSize.U || io.in.bits.bitWidth > 32.U ||
    io.in.bits.signBytes =/= expectedSignBytes
  val highPayloadInvalid = (io.in.bits.signPayload >> (io.in.bits.signBytes << 3)).orR
  val paddingInvalid = (0 until maxBlockSize).map { index =>
    val bitPosition = (index / 8) * 8 + (7 - index % 8)
    index.U >= io.in.bits.tag.itemCount && io.in.bits.signPayload(bitPosition)
  }.reduce(_ || _)
  val negativeZero = (0 until maxBlockSize).map { index =>
    val bitPosition = (index / 8) * 8 + (7 - index % 8)
    index.U < io.in.bits.tag.itemCount && io.in.bits.signPayload(bitPosition) &&
      io.in.bits.magnitudes(index) === 0.U
  }.reduce(_ || _)
  val invalid = countInvalid || highPayloadInvalid || paddingInvalid || negativeZero

  io.out.valid         := io.in.valid && !invalid
  io.in.ready          := Mux(invalid, true.B, io.out.ready)
  io.out.bits.tag      := io.in.bits.tag
  io.out.bits.bitWidth := io.in.bits.bitWidth
  for (index <- 0 until maxBlockSize) {
    val bitPosition = (index / 8) * 8 + (7 - index % 8)
    val valid = index.U < io.in.bits.tag.itemCount
    io.out.bits.signs(index) := valid && io.in.bits.signPayload(bitPosition)
    io.out.bits.magnitudes(index) := Mux(valid, io.in.bits.magnitudes(index), 0.U)
  }
  io.error.valid := io.in.fire && invalid
  io.error.bits  := StreamStatus.MalformedStream
}

object EmitSzpSignUnpacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignUnpacker(64),
    Array("--target-dir", "build/szp_sign_unpacker")
  )
}
