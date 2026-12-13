/*
 * ReMoZ | shared / lz | LzLiteralRunPacker
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (LzToken), error (StreamStatus).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Lossless no-match fallback that groups scalar bytes into bounded literal tokens.
  *
  * The last token carries its byte count, so a short literal run needs no
  * padding. If the consumer stalls, keep both the bytes and their count
  * stable until it accepts the token.
  */
class LzLiteralRunPacker(val maxLiteralBytes: Int = 8) extends Module {
  require(maxLiteralBytes >= 1)

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new LzToken(maxLiteralBytes))
    val error = Valid(StreamStatus())
  })

  val payloadReg = RegInit(0.U((maxLiteralBytes * 8).W))
  val countReg = RegInit(0.U(log2Ceil(maxLiteralBytes + 1).W))
  val tokenIndexReg = RegInit(0.U(64.W))
  val frameActiveReg = RegInit(false.B)
  val outReg = Reg(new LzToken(maxLiteralBytes))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val protocolInvalid = io.in.bits.nBytes =/= 1.U ||
      (io.in.bits.frameStart =/= !frameActiveReg)
    val nextPayload = payloadReg |
      (io.in.bits.data(7, 0).asUInt << (countReg << 3))
    val nextCount = countReg + 1.U
    val closesToken = nextCount === maxLiteralBytes.U || io.in.bits.frameEnd

    when(protocolInvalid) {
      payloadReg := 0.U
      countReg := 0.U
      tokenIndexReg := 0.U
      frameActiveReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
    }.otherwise {
      frameActiveReg := true.B
      payloadReg := nextPayload
      countReg := nextCount
      when(closesToken) {
        outReg.kind := LzTokenKind.Literal
        outReg.literalData := nextPayload
        outReg.literalLength := nextCount
        outReg.offset := 0.U
        outReg.matchLength := 0.U
        outReg.frameStart := tokenIndexReg === 0.U
        outReg.frameEnd := io.in.bits.frameEnd
        outValidReg := true.B
        payloadReg := 0.U
        countReg := 0.U
        tokenIndexReg := tokenIndexReg + 1.U
        when(io.in.bits.frameEnd) {
          tokenIndexReg := 0.U
          frameActiveReg := false.B
        }
      }
    }
  }
}

object EmitLzLiteralRunPacker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzLiteralRunPacker(8),
    Array("--target-dir", "build/lz_literal_run_packer")
  )
}
