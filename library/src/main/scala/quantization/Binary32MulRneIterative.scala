/*
 * ReMoZ | quantization | Binary32MulRneIterative
 *
 * Multiply binary32 operands with round-to-nearest, ties-to-even.
 * - Input: in (Binary32MulRneRequest).
 * - Output: out (Binary32MulRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._

/**
  * Portable multi-cycle implementation of the generic IEEE-binary32 multiply
  * contract.
  *
  * Classification, a 24-step exact significand product, normalization,
  * subnormal alignment, and nearest-ties-even rounding occur in separate
  * registered phases. The result uses gradual subnormals, tininess after
  * rounding, infinity propagation, canonical quiet NaN, and the standard
  * invalid/infinite/overflow/underflow/inexact flag order.
  *
  * One request is owned at a time and the complete result remains stable under
  * backpressure. The implementation deliberately trades initiation interval
  * for a short portable datapath; it changes no arithmetic semantics relative
  * to [[Binary32MulRne]].
  */
class Binary32MulRneIterative(val expediteExactNormalScale: Boolean = false) extends Module {
  def this() = this(false) // JVM entry point of the original zero-argument implementation
  private object State extends ChiselEnum {
    val Idle, Classify, Multiply, CountNormalization, ShiftNormalization,
        AlignSubnormal, RoundPack, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32MulRneRequest))
    val out = Decoupled(new Binary32MulRneResult)
  })

  private val stateReg = RegInit(Idle)
  private val lhsReg = Reg(UInt(32.W))
  private val rhsReg = Reg(UInt(32.W))
  private val resultSignReg = Reg(Bool())

  private val multiplicandReg = Reg(UInt(48.W))
  private val multiplierReg = Reg(UInt(24.W))
  private val accumulatorReg = Reg(UInt(48.W))
  private val multiplyIndexReg = RegInit(0.U(5.W))
  private val productReg = Reg(UInt(48.W))

  private val exponentBaseReg = Reg(SInt(11.W))
  private val normalizationShiftReg = Reg(UInt(6.W))
  private val normalizedReg = Reg(UInt(27.W))
  private val normalizedExponentReg = Reg(SInt(11.W))
  private val roundInputReg = Reg(UInt(27.W))
  private val roundExponentReg = Reg(UInt(10.W))
  private val resultReg = Reg(new Binary32MulRneResult)

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def publish(storedBits: UInt, exceptionFlags: UInt): Unit = {
    resultReg.storedBits := storedBits
    resultReg.exceptionFlags := exceptionFlags
    stateReg := Result
  }

  when(io.in.fire) {
    lhsReg := io.in.bits.lhsBits
    rhsReg := io.in.bits.rhsBits
    stateReg := Classify
  }

  when(stateReg === Classify) {
    val sign = lhsReg(31) ^ rhsReg(31)
    val expA = lhsReg(30, 23)
    val expB = rhsReg(30, 23)
    val fracA = lhsReg(22, 0)
    val fracB = rhsReg(22, 0)
    val nanA = expA.andR && fracA.orR
    val nanB = expB.andR && fracB.orR
    val signalingNaNA = nanA && !fracA(22)
    val signalingNaNB = nanB && !fracB(22)
    val infinityA = expA.andR && !fracA.orR
    val infinityB = expB.andR && !fracB.orR
    val zeroA = !expA.orR && !fracA.orR
    val zeroB = !expB.orR && !fracB.orR
    val invalidZeroInfinity =
      (infinityA && zeroB) || (infinityB && zeroA)
    val invalid = signalingNaNA || signalingNaNB || invalidZeroInfinity

    when(nanA || nanB || invalidZeroInfinity) {
      publish("h7fc00000".U, Cat(invalid, 0.U(4.W)))
    }.elsewhen(infinityA || infinityB) {
      publish(Cat(sign, Fill(8, 1.U(1.W)), 0.U(23.W)), 0.U)
    }.elsewhen(zeroA || zeroB) {
      publish(Cat(sign, 0.U(31.W)), 0.U)
    }.otherwise {
      val effectiveExpA = Mux(expA === 0.U, 1.U(8.W), expA)
      val effectiveExpB = Mux(expB === 0.U, 1.U(8.W), expB)
      val exponentSum = effectiveExpA +& effectiveExpB
      val sigA = Cat(expA =/= 0.U, fracA)
      val sigB = Cat(expB =/= 0.U, fracB)

      resultSignReg := sign
      exponentBaseReg := exponentSum.zext - 127.S
      multiplicandReg := Cat(0.U(24.W), sigA)
      multiplierReg := sigB
      accumulatorReg := 0.U
      multiplyIndexReg := 0.U
      stateReg := Multiply
      if (expediteExactNormalScale) {
        // If one significand is exactly 1.0 and both inputs and the result
        // are normal, multiplication only rebiases the exponent. There are
        // no discarded bits and hence no exception flags. Do not shortcut
        // overflow, gradual underflow, subnormal operands, or general rounding.
        val biasedSum = expA +& expB
        val scaleOnly = (fracA === 0.U || fracB === 0.U) && expA =/= 0.U && expB =/= 0.U
        when(scaleOnly && biasedSum >= 128.U && biasedSum <= 381.U) {
          val rebased = biasedSum - 127.U
          publish(Cat(sign, rebased(7, 0), fracA | fracB), 0.U)
        }
      }
    }
  }

  when(stateReg === Multiply) {
    val addend = Mux(
      multiplierReg(0), multiplicandReg, 0.U(48.W))
    val sum = accumulatorReg +& addend
    val boundedSum = sum(47, 0)
    when(multiplyIndexReg === 23.U) {
      productReg := boundedSum
      stateReg := CountNormalization
    }.otherwise {
      accumulatorReg := boundedSum
      multiplicandReg := (multiplicandReg << 1)(47, 0)
      multiplierReg := multiplierReg >> 1
      multiplyIndexReg := multiplyIndexReg + 1.U
    }
  }

  when(stateReg === CountNormalization) {
    when(productReg(47)) {
      normalizedReg := Cat(
        productReg(47, 22),
        productReg(21, 0).orR
      )
      normalizedExponentReg := exponentBaseReg + 1.S
      stateReg := AlignSubnormal
    }.otherwise {
      val leadingZeros = PriorityEncoder(Reverse(productReg))
      normalizationShiftReg := leadingZeros - 1.U
      normalizedExponentReg :=
        exponentBaseReg - (leadingZeros - 1.U).zext
      stateReg := ShiftNormalization
    }
  }

  when(stateReg === ShiftNormalization) {
    val shifted = productReg << normalizationShiftReg
    normalizedReg := Cat(
      shifted(46, 21),
      shifted(20, 0).orR
    )
    stateReg := AlignSubnormal
  }

  when(stateReg === AlignSubnormal) {
    when(normalizedExponentReg >= 1.S) {
      roundInputReg := normalizedReg
      roundExponentReg := normalizedExponentReg.asUInt
    }.otherwise {
      val shiftDistance = (1.S - normalizedExponentReg).asUInt
      val shifted = normalizedReg >> shiftDistance(4, 0)
      val discarded = VecInit((0 until 27).map { bit =>
        normalizedReg(bit) && shiftDistance > bit.U
      }).asUInt.orR
      val shiftedWithSticky = Cat(
        shifted(26, 1),
        shifted(0) || discarded
      )
      roundInputReg := Mux(
        shiftDistance >= 27.U,
        Mux(normalizedReg.orR, 1.U(27.W), 0.U(27.W)),
        shiftedWithSticky
      )
      roundExponentReg := 1.U
    }
    stateReg := RoundPack
  }

  when(stateReg === RoundPack) {
    val retained = roundInputReg(26, 3)
    val discarded = roundInputReg(2, 0)
    val roundUp = roundInputReg(2) &&
      (roundInputReg(1) || roundInputReg(0) || retained(0))
    val roundedWide = Cat(0.U(1.W), retained) + roundUp
    val roundedCarry = roundedWide(24)
    val rounded = Mux(
      roundedCarry,
      roundedWide(24, 1),
      roundedWide(23, 0)
    )
    val exponentAfterRounding = roundExponentReg + roundedCarry
    val overflow = exponentAfterRounding >= 255.U
    val subnormal = exponentAfterRounding === 1.U && !rounded(23)
    val exponentField = Mux(
      subnormal,
      0.U(8.W),
      exponentAfterRounding(7, 0)
    )
    val inexact = discarded.orR
    // Test tininess after 24-bit RNE with an unbounded exponent, before
    // clamping to the subnormal quantum. Two distinct exact products can
    // both become the smallest normal word, with different underflow flags.
    // At biased exponent 0 a carry into 1 requires all significand bits
    // set and a set guard bit (the retained LSB is then odd).
    val roundsToNormalAtPrecision =
      normalizedReg(26, 3).andR && normalizedReg(2)
    val tinyAfterPrecisionRound = normalizedExponentReg < 0.S ||
      (normalizedExponentReg === 0.S && !roundsToNormalAtPrecision)
    val underflow = tinyAfterPrecisionRound && inexact
    val finiteBits = Cat(resultSignReg, exponentField, rounded(22, 0))
    val storedBits = Mux(
      overflow,
      Cat(resultSignReg, Fill(8, 1.U(1.W)), 0.U(23.W)),
      finiteBits
    )
    publish(
      storedBits,
      Cat(false.B, false.B, overflow, underflow, inexact || overflow)
    )
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

/** Emits the portable multi-cycle binary32 multiplier implementation. */
object EmitBinary32MulRneIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32MulRneIterative,
    Array("--target-dir", "build/binary32_mul_rne_iterative")
  )
}
