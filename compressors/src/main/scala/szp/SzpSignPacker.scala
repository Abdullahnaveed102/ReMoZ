/*
 * ReMoZ | szp | SzpSignPacker
 *
 * - Input: in (SzpAnalyzedBlock).
 * - Output: out (SzpSignedBlock).
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Packs one sign per delta, with the first sign in byte bit 7 like the C core. */
class SzpSignPacker(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1)

  private val maxSignBytes = (maxBlockSize + 7) / 8
  private val payloadBits = maxSignBytes * 8

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SzpAnalyzedBlock(maxBlockSize)))
    val out = Decoupled(new SzpSignedBlock(maxBlockSize))
  })

  val contributions = (0 until maxBlockSize).map { index =>
    val bitPosition = (index / 8) * 8 + (7 - index % 8)
    Mux(index.U < io.in.bits.tag.itemCount && io.in.bits.signs(index),
      (BigInt(1) << bitPosition).U(payloadBits.W), 0.U(payloadBits.W))
  }
  val packedSigns = contributions.reduce(_ | _)
  val expectedSignBytes = Mux(io.in.bits.bitWidth === 0.U, 0.U,
    (io.in.bits.tag.itemCount +& 7.U) >> 3)

  io.out.valid             := io.in.valid
  io.in.ready              := io.out.ready
  io.out.bits.tag          := io.in.bits.tag
  io.out.bits.bitWidth     := io.in.bits.bitWidth
  io.out.bits.signBytes    := expectedSignBytes
  io.out.bits.signPayload  := Mux(io.in.bits.bitWidth === 0.U, 0.U, packedSigns)
  io.out.bits.magnitudes   := io.in.bits.magnitudes

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "SzpSignPacker: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= 32.U,
      "SzpSignPacker: magnitude width exceeds uint32")
    when(io.in.bits.bitWidth === 0.U) {
      for (index <- 0 until maxBlockSize) {
        when(index.U < io.in.bits.tag.itemCount) {
          assert(io.in.bits.magnitudes(index) === 0.U && !io.in.bits.signs(index),
            "SzpSignPacker: width-zero blocks must contain canonical zero deltas")
        }
      }
    }
  }
}

object EmitSzpSignPacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSignPacker(64),
    Array("--target-dir", "build/szp_sign_packer")
  )
}
