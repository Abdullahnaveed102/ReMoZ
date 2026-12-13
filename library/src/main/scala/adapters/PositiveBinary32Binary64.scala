/*
 * ReMoZ | adapters | PositiveBinary32Binary64
 *
 * Converts only positive finite binary64 values exactly representable as a nonzero
 * binary32 value.
 * - Definitions: PositiveBinary32ToBinary64Exact, PositiveBinary64ToBinary32Exact,
 *   EmitPositiveBinary32ToBinary64Exact.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.Cat

/**
  * Converts a positive finite nonzero IEEE binary32 stored word to the exact
  * IEEE binary64 encoding of the same real value.
  *
  * This is a representation adapter, not floating-point arithmetic.  Normal
  * and subnormal binary32 inputs are widened without rounding; signed zeros,
  * negative values, infinities, and NaNs are rejected.  Rejected inputs expose
  * canonical zero on `out`, and `valid` must still gate every consumer.
  */
class PositiveBinary32ToBinary64Exact extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val out = Output(UInt(64.W))
    val valid = Output(Bool())
  })

  private val sign = io.in(31)
  private val exponent = io.in(30, 23)
  private val fraction = io.in(22, 0)
  private val normal = exponent =/= 0.U && exponent =/= 255.U
  private val subnormal = exponent === 0.U && fraction.orR
  private val accepted = !sign && (normal || subnormal)

  private val highestSetBit = WireDefault(0.U(5.W))
  for (bit <- 0 until 23) {
    when(fraction(bit)) { highestSetBit := bit.U }
  }

  // A normal binary32 exponent widens by the bias difference 1023-127=896.
  private val normalExponent = exponent.pad(11) + 896.U(11.W)
  private val normalFraction = Cat(fraction, 0.U(29.W))

  // A subnormal value is fraction * 2^-149.  Normalize around its highest set
  // bit k, producing exponent k-149 and therefore binary64 exponent k+874.
  private val subnormalExponent = highestSetBit.pad(11) + 874.U(11.W)
  private val normalizationShift = 52.U(6.W) - highestSetBit
  private val normalizedSubnormal =
    (fraction.pad(53) << normalizationShift)(52, 0)

  private val candidate = Mux(
    normal,
    Cat(0.U(1.W), normalExponent(10, 0), normalFraction),
    Cat(0.U(1.W), subnormalExponent(10, 0), normalizedSubnormal(51, 0))
  )
  io.valid := accepted
  io.out := Mux(accepted, candidate, 0.U)
}

/**
  * Converts only positive finite binary64 values exactly representable as a
  * nonzero binary32 value.
  *
  * A candidate normal or subnormal binary32 word is constructed from the
  * binary64 exponent/significand and widened again through the reciprocal
  * adapter.  The bit-for-bit equality check rejects every value that would
  * require rounding, underflow, overflow, sign or nonfinite handling.  Invalid
  * inputs produce canonical zero and `valid=false` in the same cycle.
  */
class PositiveBinary64ToBinary32Exact extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(64.W))
    val out = Output(UInt(32.W))
    val valid = Output(Bool())
  })

  private val exponent = io.in(62, 52)
  private val fraction = io.in(51, 0)
  private val binary32NormalRange = exponent >= 897.U && exponent <= 1150.U
  private val binary32SubnormalRange = exponent >= 874.U && exponent <= 896.U

  private val normalExponent = (exponent - 896.U)(7, 0)
  private val normalCandidate = Cat(
    0.U(1.W), normalExponent, fraction(51, 29))

  private val significand = Cat(1.U(1.W), fraction)
  private val subnormalShift = (926.U(11.W) - exponent)(5, 0)
  private val subnormalFraction =
    (significand >> subnormalShift)(22, 0)
  private val subnormalCandidate = Cat(0.U(9.W), subnormalFraction)

  private val candidate = Mux(
    binary32NormalRange,
    normalCandidate,
    Mux(binary32SubnormalRange, subnormalCandidate, 0.U)
  )
  private val encoder = Module(new PositiveBinary32ToBinary64Exact)
  encoder.io.in := candidate

  private val accepted =
    !io.in(63) &&
      (binary32NormalRange || binary32SubnormalRange) &&
      encoder.io.valid && encoder.io.out === io.in
  io.valid := accepted
  io.out := Mux(accepted, candidate, 0.U)
}

object EmitPositiveBinary32ToBinary64Exact extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositiveBinary32ToBinary64Exact,
    Array("--target-dir", "build/positive_binary32_to_binary64_exact")
  )
}

object EmitPositiveBinary64ToBinary32Exact extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositiveBinary64ToBinary32Exact,
    Array("--target-dir", "build/positive_binary64_to_binary32_exact")
  )
}
