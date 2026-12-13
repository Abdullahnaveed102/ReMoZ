/*
 * ReMoZ | quantization | Binary64SymmetricLiftingUpdate
 *
 * - Input: in (Binary64SymmetricLiftingUpdateRequest).
 * - Output: out (Binary64SymmetricLiftingUpdateResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._

/** Ordered three-point binary64 lifting-update request. */
final class Binary64SymmetricLiftingUpdateRequest extends Bundle {
  val centerBits = UInt(64.W)
  val leftBits = UInt(64.W)
  val rightBits = UInt(64.W)
  val coefficientBits = UInt(64.W)
  val subtractProduct = Bool()
}

/** Updated binary64 sample plus accumulated IEEE exception flags. */
final class Binary64SymmetricLiftingUpdateResult extends Bundle {
  val storedBits = UInt(64.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable ordered symmetric lifting update over IEEE binary64 values.
  *
  * The service evaluates three separately rounded operations in the precise
  * order `(left + right)`, `coefficient * sum`, then `center +/- product`.
  * That order matches each interior CDF 9/7 lifting update in pinned SPERR and
  * deliberately does not fuse operations.  A boundary scheduler can duplicate
  * a neighbor to obtain the endpoint equations without changing this module.
  *
  * One iterative adder and one registered multiplier are reused.  Their five
  * IEEE exception fields are OR-reduced because the final stored value alone
  * cannot expose an exceptional intermediate.  One request is owned at a time
  * and the result is stable under backpressure.
  */
class Binary64SymmetricLiftingUpdate extends Module {
  private object State extends ChiselEnum {
    val Idle, SubmitNeighborSum, WaitNeighborSum, SubmitProduct,
        WaitProduct, SubmitCenterUpdate, WaitCenterUpdate, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64SymmetricLiftingUpdateRequest))
    val out = Decoupled(new Binary64SymmetricLiftingUpdateResult)
  })

  private val addSubtract = Module(new Binary64AddSubRneIterative)
  private val multiply = Module(new Binary64MulRne)

  private val stateReg = RegInit(Idle)
  private val centerReg = Reg(UInt(64.W))
  private val leftReg = Reg(UInt(64.W))
  private val rightReg = Reg(UInt(64.W))
  private val coefficientReg = Reg(UInt(64.W))
  private val subtractReg = Reg(Bool())
  private val sumReg = Reg(UInt(64.W))
  private val productReg = Reg(UInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new Binary64SymmetricLiftingUpdateResult)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  addSubtract.io.in.valid := false.B
  addSubtract.io.in.bits.lhsBits := 0.U
  addSubtract.io.in.bits.rhsBits := 0.U
  addSubtract.io.in.bits.subtract := false.B
  addSubtract.io.out.ready := false.B
  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B

  when(io.in.fire) {
    centerReg := io.in.bits.centerBits
    leftReg := io.in.bits.leftBits
    rightReg := io.in.bits.rightBits
    coefficientReg := io.in.bits.coefficientBits
    subtractReg := io.in.bits.subtractProduct
    flagsReg := 0.U
    stateReg := SubmitNeighborSum
  }

  when(stateReg === SubmitNeighborSum) {
    addSubtract.io.in.valid := true.B
    addSubtract.io.in.bits.lhsBits := leftReg
    addSubtract.io.in.bits.rhsBits := rightReg
    addSubtract.io.in.bits.subtract := false.B
    when(addSubtract.io.in.ready) {
      stateReg := WaitNeighborSum
    }
  }

  when(stateReg === WaitNeighborSum) {
    addSubtract.io.out.ready := true.B
    when(addSubtract.io.out.valid) {
      sumReg := addSubtract.io.out.bits.storedBits
      flagsReg := addSubtract.io.out.bits.exceptionFlags
      stateReg := SubmitProduct
    }
  }

  when(stateReg === SubmitProduct) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := coefficientReg
    multiply.io.in.bits.rhsBits := sumReg
    when(multiply.io.in.ready) {
      stateReg := WaitProduct
    }
  }

  when(stateReg === WaitProduct) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.valid) {
      productReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := SubmitCenterUpdate
    }
  }

  when(stateReg === SubmitCenterUpdate) {
    addSubtract.io.in.valid := true.B
    addSubtract.io.in.bits.lhsBits := centerReg
    addSubtract.io.in.bits.rhsBits := productReg
    addSubtract.io.in.bits.subtract := subtractReg
    when(addSubtract.io.in.ready) {
      stateReg := WaitCenterUpdate
    }
  }

  when(stateReg === WaitCenterUpdate) {
    addSubtract.io.out.ready := true.B
    when(addSubtract.io.out.valid) {
      resultReg.storedBits := addSubtract.io.out.bits.storedBits
      resultReg.exceptionFlags :=
        flagsReg | addSubtract.io.out.bits.exceptionFlags
      stateReg := Result
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary64SymmetricLiftingUpdate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64SymmetricLiftingUpdate,
    Array("--target-dir", "build/binary64_symmetric_lifting_update")
  )
}
