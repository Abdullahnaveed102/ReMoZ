/*
 * ReMoZ | shared / lz | LzGreedyMatchExtender
 *
 * - Input: in (LzCompareBeat).
 * - Outputs: out (LzMatchDecision), error (StreamStatus).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Stallable greedy match-length accumulator for externally scheduled byte pairs.
  *
  * Equal comparisons extend the match. The first mismatch terminates without
  * consuming that mismatching byte into the length; a source boundary terminates
  * after including its final equal byte. The caller schedules the reads,
  * so the counter does not depend on the latency of the byte store.
  */
class LzGreedyMatchExtender(val minMatchLength: Int = 4) extends Module {
  require(minMatchLength >= 1)

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new LzCompareBeat))
    val out   = Decoupled(new LzMatchDecision)
    val error = Valid(StreamStatus())
  })

  val activeReg = RegInit(false.B)
  val basePositionReg = RegInit(0.U(32.W))
  val offsetReg = RegInit(0.U(32.W))
  val lengthReg = RegInit(0.U(32.W))
  val outReg = Reg(new LzMatchDecision)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    val equal = io.in.bits.currentByte === io.in.bits.candidateByte
    val currentLength = Mux(activeReg, lengthReg, 0.U)
    val currentBase = Mux(activeReg, basePositionReg, io.in.bits.position)
    val currentOffset = Mux(activeReg, offsetReg, io.in.bits.offset)
    val nextLength = currentLength + Mux(equal, 1.U, 0.U)
    val expectedPosition = currentBase + currentLength
    val protocolInvalid = io.in.bits.first =/= !activeReg ||
      io.in.bits.offset === 0.U ||
      (activeReg && (io.in.bits.offset =/= offsetReg ||
        io.in.bits.position =/= expectedPosition))
    val finishes = !equal || io.in.bits.lastComparison

    when(protocolInvalid) {
      activeReg := false.B
      lengthReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := Mux(io.in.bits.offset === 0.U,
        StreamStatus.InvalidOffset, StreamStatus.ProtocolViolation)
    }.elsewhen(finishes) {
      outReg.position := currentBase
      outReg.offset := currentOffset
      outReg.length := nextLength
      outReg.matched := nextLength >= minMatchLength.U
      outValidReg := true.B
      activeReg := false.B
      lengthReg := 0.U
    }.otherwise {
      activeReg := true.B
      basePositionReg := currentBase
      offsetReg := currentOffset
      lengthReg := nextLength
    }
  }
}

object EmitLzGreedyMatchExtender extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzGreedyMatchExtender(4),
    Array("--target-dir", "build/lz_greedy_match_extender")
  )
}
