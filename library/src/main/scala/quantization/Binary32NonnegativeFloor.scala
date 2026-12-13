/*
 * ReMoZ | quantization | Binary32NonnegativeFloor
 *
 * - Input: in (Binary32NonnegativeFloorRequest).
 * - Output: out (Binary32NonnegativeFloorResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util.Decoupled
import hardfloat.{RecFNToIN, recFNFromFN}
import hardfloat.consts.round_minMag

/** One raw IEEE-binary32 operand for checked nonnegative floor. */
final class Binary32NonnegativeFloorRequest extends Bundle {
  val valueBits = UInt(32.W)
}

/** Checked floor result for one nonnegative IEEE-binary32 stored word. */
final class Binary32NonnegativeFloorResult(outputBits: Int) extends Bundle {
  val value = UInt(outputBits.W)
  val isValid = Bool()
  val inexact = Bool()
}

/**
  * Converts one finite, numerically nonnegative binary32 value to an unsigned
  * integer by rounding toward zero, which is floor on the accepted domain.
  * Both +0 and -0 are accepted as numeric zero, and positive subnormals are
  * accepted and floor to zero. Negative nonzero values, NaNs, infinities, and
  * results outside the selected unsigned width are rejected deterministically:
  * `isValid` is false and both payload fields are canonical zero.
  *
  * A one-entry elastic register preserves result stability under backpressure.
  * This primitive only performs a checked numeric conversion; it does not add
  * an SZ radius, classify predictable samples, or establish a codec bound.
  */
class Binary32NonnegativeFloor(val outputBits: Int = 17) extends Module {
  require(outputBits >= 3 && outputBits <= 64,
    "outputBits must be between 3 and 64 for HardFloat RecFNToIN")

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32NonnegativeFloorRequest))
    val out = Decoupled(new Binary32NonnegativeFloorResult(outputBits))
  })

  private val convert = Module(new RecFNToIN(
    expWidth = 8,
    sigWidth = 24,
    intWidth = outputBits
  ))
  convert.io.in := recFNFromFN(8, 24, io.in.bits.valueBits)
  convert.io.roundingMode := round_minMag
  convert.io.signedOut := false.B

  private val sign = io.in.bits.valueBits(31)
  private val exponent = io.in.bits.valueBits(30, 23)
  private val magnitudeIsZero = io.in.bits.valueBits(30, 0) === 0.U
  private val finite = exponent =/= "hff".U
  private val nonnegative = !sign || magnitudeIsZero
  private val conversionInvalid = convert.io.intExceptionFlags(2)
  private val conversionOverflow = convert.io.intExceptionFlags(1)
  private val accepted = finite && nonnegative &&
    !conversionInvalid && !conversionOverflow

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new Binary32NonnegativeFloorResult(outputBits))
  private val advance = !resultValidReg || io.out.ready

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.value := Mux(accepted, convert.io.out, 0.U)
      resultReg.isValid := accepted
      resultReg.inexact := accepted && convert.io.intExceptionFlags(0)
    }
  }
}

/** Emits the 17-bit SZ-index conversion point used by the binary32 profile. */
object EmitBinary32NonnegativeFloor17 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32NonnegativeFloor(outputBits = 17),
    Array("--target-dir", "build/binary32_nonnegative_floor17")
  )
}
