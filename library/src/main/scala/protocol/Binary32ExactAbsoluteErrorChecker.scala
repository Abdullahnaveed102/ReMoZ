/*
 * ReMoZ | protocol | Binary32ExactAbsoluteErrorChecker
 *
 * - Input: in (Binary32AbsoluteErrorCheckRequest).
 * - Output: out (Binary32AbsoluteErrorCheckResult).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.StreamStatus

/** One exact binary32 absolute-error predicate request. */
final class Binary32AbsoluteErrorCheckRequest extends Bundle {
  val originalBits = UInt(32.W)
  val reconstructedBits = UInt(32.W)
  val errorBoundBits = UInt(32.W)
}

/**
  * One backpressured proof result.
  *
  * `Success` means the exact predicate passed. `ErrorBoundViolation` means the
  * exact predicate was evaluated and failed. Invalid E is `UnsupportedConfig`;
  * non-finite numeric operands are `MalformedStream`.
  */
final class Binary32AbsoluteErrorCheckResult extends Bundle {
  /** True only when all inputs were in-domain and the predicate was evaluated. */
  val proofValid = Bool()
  val pass = Bool()
  val status = StreamStatus()
}

/**
  * Exact absolute-error checker for binary32 finite numeric operands.
  *
  * Every finite binary32 magnitude is an integer multiple of 2^-149:
  * `(2^23 + fraction) << (biasedExponent - 1)`. A positive subnormal error
  * bound is simply its fraction in the same units. The largest opposite-sign
  * sum needs 278 bits, so this implementation evaluates five little-endian
  * 64-bit limbs sequentially. It never uses host floating point, rounded
  * arithmetic, a wide variable-shift subtraction, or an approximate compare.
  *
  * Same-sign operands subtract smaller magnitude from larger with a propagated
  * borrow. Opposite-sign operands add magnitudes with a propagated carry. The
  * comparison relation is updated from low to high limbs; each later non-equal
  * limb correctly overrides all lower limbs. One accepted request produces one
  * stable Decoupled result after five exact limb evaluations, and no second
  * request is accepted while a result is pending. Limb generation is
  * registered separately from carry/borrow arithmetic and comparison so the
  * variable alignment network is not part of the arithmetic critical path.
  */
class Binary32ExactAbsoluteErrorChecker extends Module {
  private val LimbCount = 5
  private val Equal = 0.U(2.W)
  private val Less = 1.U(2.W)
  private val Greater = 2.U(2.W)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new Binary32AbsoluteErrorCheckRequest))
    val out = Decoupled(new Binary32AbsoluteErrorCheckResult)
  })

  private val busyReg = RegInit(false.B)
  private val resultValidReg = RegInit(false.B)
  private val proofValidReg = RegInit(false.B)
  private val passReg = RegInit(false.B)
  private val statusReg = RegInit(StreamStatus.Success)

  private val leftWordReg = RegInit(0.U(32.W))
  private val rightWordReg = RegInit(0.U(32.W))
  private val boundWordReg = RegInit(0.U(32.W))
  private val addMagnitudesReg = RegInit(false.B)
  private val carryOrBorrowReg = RegInit(false.B)
  private val relationReg = RegInit(Equal)
  private val limbIndexReg = RegInit(0.U(3.W))
  private val limbReadyReg = RegInit(false.B)
  private val leftLimbReg = RegInit(0.U(64.W))
  private val rightLimbReg = RegInit(0.U(64.W))
  private val boundLimbReg = RegInit(0.U(64.W))

  private def exponent(word: UInt): UInt = word(30, 23)
  private def fraction(word: UInt): UInt = word(22, 0)

  private def finite(word: UInt): Bool = exponent(word) =/= 255.U

  private def positiveFiniteNonzero(word: UInt): Bool =
    !word(31) && exponent(word) =/= 255.U && word(30, 0).orR

  /** One 64-bit limb of a binary32 magnitude measured in units of 2^-149. */
  private def magnitudeLimb(word: UInt, limbIndex: UInt): UInt = {
    val exp = exponent(word)
    val subnormal = exp === 0.U
    val significand = Mux(
      subnormal,
      Cat(0.U(1.W), fraction(word)),
      Cat(1.U(1.W), fraction(word))
    )
    val shift = Mux(subnormal, 0.U(8.W), exp - 1.U)
    val baseIndex = shift(7, 6)
    val offset = shift(5, 0)

    val lowWide = significand.pad(64) << offset
    val lowLimb = lowWide(63, 0)
    val highShift = 64.U(7.W) - offset.pad(7)
    val highLimb = Mux(
      offset === 0.U,
      0.U(64.W),
      (significand >> highShift).pad(64)
    )

    Mux(
      limbIndex === baseIndex,
      lowLimb,
      Mux(limbIndex === baseIndex +& 1.U, highLimb, 0.U)
    )
  }

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits.proofValid := proofValidReg
  io.out.bits.pass := passReg
  io.out.bits.status := statusReg

  when(io.in.fire) {
    val boundValid = positiveFiniteNonzero(io.in.bits.errorBoundBits)
    val operandsValid = finite(io.in.bits.originalBits) &&
      finite(io.in.bits.reconstructedBits)

    when(!boundValid) {
      proofValidReg := false.B
      passReg := false.B
      statusReg := StreamStatus.UnsupportedConfig
      resultValidReg := true.B
    }.elsewhen(!operandsValid) {
      proofValidReg := false.B
      passReg := false.B
      statusReg := StreamStatus.MalformedStream
      resultValidReg := true.B
    }.otherwise {
      val originalMagnitude = io.in.bits.originalBits(30, 0)
      val reconstructedMagnitude = io.in.bits.reconstructedBits(30, 0)
      val originalIsLarger = originalMagnitude >= reconstructedMagnitude
      val signsDiffer = io.in.bits.originalBits(31) =/=
        io.in.bits.reconstructedBits(31)

      leftWordReg := Mux(
        signsDiffer || originalIsLarger,
        io.in.bits.originalBits,
        io.in.bits.reconstructedBits
      )
      rightWordReg := Mux(
        signsDiffer || originalIsLarger,
        io.in.bits.reconstructedBits,
        io.in.bits.originalBits
      )
      boundWordReg := io.in.bits.errorBoundBits
      addMagnitudesReg := signsDiffer
      carryOrBorrowReg := false.B
      relationReg := Equal
      limbIndexReg := 0.U
      limbReadyReg := false.B
      proofValidReg := false.B
      passReg := false.B
      busyReg := true.B
    }
  }

  private val generatedLeftLimb = magnitudeLimb(leftWordReg, limbIndexReg)
  private val generatedRightLimb = magnitudeLimb(rightWordReg, limbIndexReg)
  private val generatedBoundLimb = magnitudeLimb(boundWordReg, limbIndexReg)

  private val sumWide = (leftLimbReg +& rightLimbReg) + carryOrBorrowReg
  private val addResult = sumWide(63, 0)
  private val addCarry = sumWide(64)

  private val rightWithBorrow = rightLimbReg +& carryOrBorrowReg
  private val leftExtended = Cat(0.U(1.W), leftLimbReg)
  private val subtractResult =
    (leftExtended - rightWithBorrow)(63, 0)
  private val subtractBorrow = leftExtended < rightWithBorrow

  private val differenceLimb = Mux(
    addMagnitudesReg,
    addResult,
    subtractResult
  )
  private val nextCarryOrBorrow = Mux(
    addMagnitudesReg,
    addCarry,
    subtractBorrow
  )
  private val nextRelation = Mux(
    differenceLimb > boundLimbReg,
    Greater,
    Mux(differenceLimb < boundLimbReg, Less, relationReg)
  )

  when(busyReg) {
    when(!limbReadyReg) {
      leftLimbReg := generatedLeftLimb
      rightLimbReg := generatedRightLimb
      boundLimbReg := generatedBoundLimb
      limbReadyReg := true.B
    }.otherwise {
      carryOrBorrowReg := nextCarryOrBorrow
      relationReg := nextRelation
      limbReadyReg := false.B
      when(limbIndexReg === (LimbCount - 1).U) {
        busyReg := false.B
        resultValidReg := true.B
        when(nextCarryOrBorrow) {
          proofValidReg := false.B
          passReg := false.B
          statusReg := StreamStatus.InternalError
        }.otherwise {
          val passes = nextRelation =/= Greater
          proofValidReg := true.B
          passReg := passes
          statusReg := Mux(
            passes,
            StreamStatus.Success,
            StreamStatus.ErrorBoundViolation
          )
        }
      }.otherwise {
        limbIndexReg := limbIndexReg + 1.U
      }
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}

object EmitBinary32ExactAbsoluteErrorChecker extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32ExactAbsoluteErrorChecker,
    Array(
      "--target-dir",
      "build/binary32_exact_absolute_error_checker"
    )
  )
}
