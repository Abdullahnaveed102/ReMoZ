/*
 * ReMoZ | szp | SzpBlockSerializer
 *
 * - Input: in (SzpPackedBlock).
 * - Output: out (ByteBeat).
 */

package modularhwcomp.formats.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Emits bit width, optional sign bytes, then C-layout magnitude bytes. */
class SzpBlockSerializer(val maxBlockSize: Int = 64) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  private val maxSignBytes = (maxBlockSize + 7) / 8
  private val maxMagnitudeBytes = maxBlockSize * 4
  private val signIndexBits = math.max(1, log2Ceil(maxSignBytes))
  private val magnitudeIndexBits = math.max(1, log2Ceil(maxMagnitudeBytes))
  private val sIdle :: sWidth :: sSigns :: sMagnitudes :: Nil = Enum(4)

  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new SzpPackedBlock(maxBlockSize)))
    val out = Decoupled(new ByteBeat(1))
  })

  val stateReg = RegInit(sIdle)
  val blockReg = Reg(new SzpPackedBlock(maxBlockSize))
  val signIndexReg = RegInit(0.U(signIndexBits.W))
  val magnitudeIndexReg = RegInit(0.U(magnitudeIndexBits.W))

  val finalSign = signIndexReg === (blockReg.signBytes - 1.U)
  val finalMagnitude = magnitudeIndexReg === (blockReg.magnitudeBytes - 1.U)
  val finalRecordByte = (stateReg === sWidth && blockReg.bitWidth === 0.U) ||
    (stateReg === sMagnitudes && finalMagnitude)
  val outputByte = MuxLookup(stateReg, 0.U, Seq(
    sWidth -> blockReg.bitWidth,
    sSigns -> (blockReg.signPayload >> (signIndexReg << 3))(7, 0),
    sMagnitudes -> (blockReg.magnitudePayload >> (magnitudeIndexReg << 3))(7, 0)
  ))

  io.in.ready            := stateReg === sIdle
  io.out.valid           := stateReg =/= sIdle
  io.out.bits.data       := outputByte
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd   := finalRecordByte && blockReg.tag.lastBlock

  when(io.in.fire) {
    val expectedSignBytes = Mux(io.in.bits.bitWidth === 0.U, 0.U,
      (io.in.bits.tag.itemCount +& 7.U) >> 3)
    val expectedMagnitudeBytes =
      (io.in.bits.tag.itemCount * io.in.bits.bitWidth +& 7.U) >> 3
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U)
    assert(io.in.bits.bitWidth <= 32.U)
    assert(io.in.bits.signBytes === expectedSignBytes)
    assert(io.in.bits.magnitudeBytes === expectedMagnitudeBytes)
    assert((io.in.bits.signPayload >> (io.in.bits.signBytes << 3)) === 0.U)
    assert((io.in.bits.magnitudePayload >> (io.in.bits.magnitudeBytes << 3)) === 0.U)
    blockReg := io.in.bits
    signIndexReg := 0.U
    magnitudeIndexReg := 0.U
    stateReg := sWidth
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(sWidth) {
        when(blockReg.bitWidth === 0.U) { stateReg := sIdle }
          .otherwise { stateReg := sSigns }
      }
      is(sSigns) {
        when(finalSign) {
          signIndexReg := 0.U
          stateReg := sMagnitudes
        }.otherwise { signIndexReg := signIndexReg + 1.U }
      }
      is(sMagnitudes) {
        when(finalMagnitude) {
          magnitudeIndexReg := 0.U
          stateReg := sIdle
        }.otherwise { magnitudeIndexReg := magnitudeIndexReg + 1.U }
      }
    }
  }
}

object EmitSzpBlockSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpBlockSerializer(64),
    Array("--target-dir", "build/szp_block_serializer")
  )
}
