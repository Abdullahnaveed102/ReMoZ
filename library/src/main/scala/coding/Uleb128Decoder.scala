/*
 * ReMoZ | coding | Uleb128Decoder
 *
 * - Input: in (ByteBeat).
 * - Outputs: out (CodeBeat), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, CodeBeat, StreamStatus}

/**
  * Reassembles unsigned LEB128 bytes into fixed-width unsigned codes.
  *
  * The decoder rejects continuation beyond the configured width, nonzero high
  * payload bits in the final group, a new frame marker inside a code, and a
  * frame ending before the current code terminates. Errors are reported as a
  * one-cycle Valid event for a surrounding frame controller to capture.
  */
class Uleb128Decoder(val codeBits: Int = 33) extends Module {
  require(codeBits >= 7, "Uleb128Decoder codeBits must be at least seven")

  private val maxBytes        = (codeBits + 6) / 7
  private val lastShift       = (maxBytes - 1) * 7
  private val lastPayloadBits = codeBits - lastShift
  private val shiftWidth      = math.max(1, log2Ceil(codeBits + 1))

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new CodeBeat(1, codeBits))
    val error = Output(Valid(StreamStatus()))
  })

  val accumulatorReg = RegInit(0.U(codeBits.W))
  val shiftReg       = RegInit(0.U(shiftWidth.W))
  val startReg       = RegInit(false.B)

  val outValidReg = RegInit(false.B)
  val outReg      = Reg(new CodeBeat(1, codeBits))

  val payload      = io.in.bits.data(6, 0)
  val continuation = io.in.bits.data(7)
  val shifted      = (payload << shiftReg)(codeBits - 1, 0)
  val candidate    = accumulatorReg | shifted
  val atLastGroup  = shiftReg === lastShift.U
  val highPayloadSet = if (lastPayloadBits < 7) {
    payload(6, lastPayloadBits).orR
  } else {
    false.B
  }

  val malformed = io.in.bits.nBytes =/= 1.U ||
    (shiftReg =/= 0.U && io.in.bits.frameStart) ||
    (continuation && io.in.bits.frameEnd) ||
    (atLastGroup && (continuation || highPayloadSet))

  io.in.ready  := !outValidReg
  io.out.valid := outValidReg
  io.out.bits  := outReg

  io.error.valid := io.in.fire && malformed
  io.error.bits  := StreamStatus.MalformedStream

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(malformed) {
      accumulatorReg := 0.U
      shiftReg       := 0.U
      startReg       := false.B
    }.elsewhen(continuation) {
      accumulatorReg := candidate
      shiftReg       := shiftReg + 7.U
      when(shiftReg === 0.U) {
        startReg := io.in.bits.frameStart
      }
    }.otherwise {
      outReg.codes(0)   := candidate
      outReg.nCodes     := 1.U
      outReg.frameStart := Mux(shiftReg === 0.U, io.in.bits.frameStart, startReg)
      outReg.frameEnd   := io.in.bits.frameEnd
      outValidReg       := true.B

      accumulatorReg := 0.U
      shiftReg       := 0.U
      startReg       := false.B
    }
  }
}
