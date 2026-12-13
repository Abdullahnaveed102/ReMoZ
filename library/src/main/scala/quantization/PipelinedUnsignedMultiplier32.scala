/*
 * ReMoZ | quantization | PipelinedUnsignedMultiplier32
 *
 * - Input: in (UnsignedMultiplyRequest32).
 * - Output: out (UInt).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._

/** One exact unsigned 32-by-32 multiplication request. */
class UnsignedMultiplyRequest32 extends Bundle {
  val operandA = UInt(32.W)
  val operandB = UInt(32.W)
}

/**
  * Exact route-friendly unsigned 32-by-32 multiplier.
  *
  * Four 16-by-16 partial products are registered first. A second cycle forms
  * the middle 34-bit sum, and a third cycle resolves only the upper carry.
  * The output is held under backpressure, and only one request is in flight;
  * this favors predictable timing for low-throughput runtime scaling stages.
  */
class PipelinedUnsignedMultiplier32 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new UnsignedMultiplyRequest32))
    val out = Decoupled(UInt(64.W))
  })

  val sIdle :: sMiddle :: sHigh :: sOutput :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)

  val partial00Reg = RegInit(0.U(32.W))
  val partial01Reg = RegInit(0.U(32.W))
  val partial10Reg = RegInit(0.U(32.W))
  val partial11Reg = RegInit(0.U(32.W))
  val low16Reg = RegInit(0.U(16.W))
  val middleReg = RegInit(0.U(34.W))
  val highPartialReg = RegInit(0.U(32.W))
  val resultReg = RegInit(0.U(64.W))

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg === sOutput
  io.out.bits := resultReg

  when(io.in.fire) {
    val aLow = io.in.bits.operandA(15, 0)
    val aHigh = io.in.bits.operandA(31, 16)
    val bLow = io.in.bits.operandB(15, 0)
    val bHigh = io.in.bits.operandB(31, 16)

    partial00Reg := aLow * bLow
    partial01Reg := aLow * bHigh
    partial10Reg := aHigh * bLow
    partial11Reg := aHigh * bHigh
    stateReg := sMiddle
  }

  when(stateReg === sMiddle) {
    val cross = partial01Reg +& partial10Reg
    val middle =
      Cat(0.U(18.W), partial00Reg(31, 16)) +
        Cat(0.U(1.W), cross)

    low16Reg := partial00Reg(15, 0)
    middleReg := middle
    highPartialReg := partial11Reg
    stateReg := sHigh
  }

  when(stateReg === sHigh) {
    val high =
      highPartialReg +& middleReg(33, 16)

    // A 32x32 product cannot overflow 64 bits, so the mathematical top carry
    // is always zero after the partial products have been recombined.
    resultReg :=
      Cat(high(31, 0), middleReg(15, 0), low16Reg)
    stateReg := sOutput
  }

  when(io.out.fire) {
    stateReg := sIdle
  }
}

object EmitPipelinedUnsignedMultiplier32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PipelinedUnsignedMultiplier32,
    Array("--target-dir", "build/pipelined_unsigned_multiplier_32")
  )
}
