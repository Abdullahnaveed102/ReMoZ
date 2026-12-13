/*
 * ReMoZ | quantization | Binary64MulRne
 *
 * - Input: in (Binary64MulRneRequest).
 * - Output: out (Binary64MulRneResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.{Cat, Decoupled}
import hardfloat.{
  RawFloat, RoundRawFNToRecFN, fNFromRecFN, isSigNaNRawFloat,
  rawFloatFromRecFN, recFNFromFN
}
import hardfloat.consts.{round_near_even, tininess_afterRounding}

/** One binary64 multiplication request using raw IEEE stored words. */
final class Binary64MulRneRequest extends Bundle {
  val lhsBits = UInt(64.W)
  val rhsBits = UInt(64.W)
}

/** Correctly rounded binary64 product and standard IEEE exception flags. */
final class Binary64MulRneResult extends Bundle {
  val storedBits = UInt(64.W)
  val exceptionFlags = UInt(5.W)
}

/**
  * Reusable route-friendly IEEE-binary64 multiplier.
  *
  * Four registered 27x27-or-smaller partial products replace one long 53x53
  * cascade. Two registered 107-bit accumulation stages recover the identical
  * full significand product before the ordinary HardFloat nearest-even round.
  * A final register separates rounding from recoded-to-stored IEEE conversion.
  * The service owns one request at a time and retains its result under
  * arbitrary output backpressure; the extra latency changes no IEEE bits.
  */
class Binary64MulRne extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary64MulRneRequest))
    val out = Decoupled(new Binary64MulRneResult)
  })

  private object State extends ChiselEnum {
    val Idle, Decode, Partial, Cross, AddLow, AddHigh, Pack, Round, Encode, Result = Value
  }
  import State._

  private val round = Module(new RoundRawFNToRecFN(
    expWidth = 11, sigWidth = 53, options = 0))
  private val stateReg = RegInit(Idle)
  private val lhsReg = Reg(UInt(64.W))
  private val rhsReg = Reg(UInt(64.W))
  private val rawLhsReg = Reg(new RawFloat(11, 53))
  private val rawRhsReg = Reg(new RawFloat(11, 53))
  private val lowLowReg = Reg(UInt(54.W))
  private val lowHighReg = Reg(UInt(53.W))
  private val highLowReg = Reg(UInt(53.W))
  private val highHighReg = Reg(UInt(52.W))
  private val crossReg = Reg(UInt(54.W))
  private val sumLowReg = Reg(UInt(107.W))
  private val productReg = Reg(UInt(106.W))
  private val roundInputReg = Reg(chiselTypeOf(round.io.in))
  private val invalidReg = Reg(Bool())
  private val roundedReg = Reg(chiselTypeOf(round.io.out))
  private val roundedFlagsReg = Reg(UInt(5.W))
  private val resultReg = Reg(new Binary64MulRneResult)

  private val decodedLhs = rawFloatFromRecFN(
    11, 53, recFNFromFN(11, 53, lhsReg))
  private val decodedRhs = rawFloatFromRecFN(
    11, 53, recFNFromFN(11, 53, rhsReg))
  private val lhsLow = rawLhsReg.sig(26, 0)
  private val lhsHigh = rawLhsReg.sig(52, 27)
  private val rhsLow = rawRhsReg.sig(26, 0)
  private val rhsHigh = rawRhsReg.sig(52, 27)

  round.io.invalidExc := invalidReg
  round.io.infiniteExc := false.B
  round.io.in := roundInputReg
  round.io.roundingMode := round_near_even
  round.io.detectTininess := tininess_afterRounding

  io.in.ready := stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  when(io.in.fire) {
    lhsReg := io.in.bits.lhsBits
    rhsReg := io.in.bits.rhsBits
    stateReg := Decode
  }
  when(stateReg === Decode) {
    rawLhsReg := decodedLhs
    rawRhsReg := decodedRhs
    stateReg := Partial
  }
  when(stateReg === Partial) {
    lowLowReg := lhsLow * rhsLow
    lowHighReg := lhsLow * rhsHigh
    highLowReg := lhsHigh * rhsLow
    highHighReg := lhsHigh * rhsHigh
    stateReg := Cross
  }
  when(stateReg === Cross) {
    crossReg := lowHighReg +& highLowReg
    stateReg := AddLow
  }
  when(stateReg === AddLow) {
    sumLowReg := lowLowReg.pad(107) + (crossReg << 27).pad(107)
    stateReg := AddHigh
  }
  when(stateReg === AddHigh) {
    productReg := (sumLowReg + (highHighReg << 54).pad(107))(105, 0)
    stateReg := Pack
  }
  when(stateReg === Pack) {
    val invalid = isSigNaNRawFloat(rawLhsReg) ||
      isSigNaNRawFloat(rawRhsReg) ||
      (rawLhsReg.isInf && rawRhsReg.isZero) ||
      (rawLhsReg.isZero && rawRhsReg.isInf)
    roundInputReg.isNaN := rawLhsReg.isNaN || rawRhsReg.isNaN
    roundInputReg.isInf := rawLhsReg.isInf || rawRhsReg.isInf
    roundInputReg.isZero := rawLhsReg.isZero || rawRhsReg.isZero
    roundInputReg.sign := rawLhsReg.sign ^ rawRhsReg.sign
    roundInputReg.sExp := rawLhsReg.sExp + rawRhsReg.sExp -
      (BigInt(1) << 11).S
    roundInputReg.sig := Cat(
      productReg >> (53 - 2), productReg(53 - 3, 0).orR)
    invalidReg := invalid
    stateReg := Round
  }
  when(stateReg === Round) {
    roundedReg := round.io.out
    roundedFlagsReg := round.io.exceptionFlags
    stateReg := Encode
  }
  when(stateReg === Encode) {
    resultReg.storedBits := fNFromRecFN(11, 53, roundedReg)
    resultReg.exceptionFlags := roundedFlagsReg
    stateReg := Result
  }
  when(io.out.fire) {
    stateReg := Idle
  }
}

object EmitBinary64MulRne extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary64MulRne,
    Array("--target-dir", "build/binary64_mul_rne")
  )
}
