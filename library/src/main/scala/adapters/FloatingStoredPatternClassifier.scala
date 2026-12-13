/*
 * ReMoZ | adapters | FloatingStoredPatternClassifier
 *
 * - Input: in (UInt).
 * - Output: out (FloatingClassificationRecord).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.FloatingClassificationRecord

/**
  * Shared exact layout and pure reference classification for selected floating
  * stored representations.
  *
  * This helper interprets representation fields only. It performs no numeric
  * arithmetic, comparison, rounding, exceptional-value policy, or
  * canonicalization. For all supported formats, the quiet/signaling convention
  * uses the most-significant stored fraction bit as the quiet bit: one denotes
  * quiet NaN and zero denotes signaling NaN when the remaining NaN predicate
  * (all-one exponent and nonzero fraction) holds.
  */
object FloatingStoredPatternClassifier {
  /** Immutable selected layout, including whole-word quiet-bit position. */
  final class Parameters private[adapters] (
      val sourceFormat: ScalarFormat,
      val width: Int,
      val exponentBits: Int,
      val fractionBits: Int,
      val quietBitIndex: Int
  ) {
    override def equals(other: Any): Boolean = other match {
      case that: Parameters =>
        sourceFormat == that.sourceFormat &&
          width == that.width &&
          exponentBits == that.exponentBits &&
          fractionBits == that.fractionBits &&
          quietBitIndex == that.quietBitIndex
      case _ => false
    }

    override def hashCode(): Int =
      (sourceFormat, width, exponentBits, fractionBits, quietBitIndex).hashCode()
  }

  /** Pure immutable classification result used by software oracles and tests. */
  final case class Classification private[adapters] (
      storedBits: BigInt,
      sign: Boolean,
      isZero: Boolean,
      isSubnormal: Boolean,
      isNormal: Boolean,
      isInfinity: Boolean,
      isQuietNaN: Boolean,
      isSignalingNaN: Boolean
  ) {
    val classFlagCount: Int = Vector(
      isZero,
      isSubnormal,
      isNormal,
      isInfinity,
      isQuietNaN,
      isSignalingNaN
    ).count(identity)
    require(
      classFlagCount == 1,
      "floating stored pattern must belong to exactly one representation class"
    )
  }

  private val binary16Parameters = new Parameters(
    ScalarFormat.binary16,
    width = 16,
    exponentBits = 5,
    fractionBits = 10,
    quietBitIndex = 9
  )
  private val bfloat16Parameters = new Parameters(
    ScalarFormat.BFloat16,
    width = 16,
    exponentBits = 8,
    fractionBits = 7,
    quietBitIndex = 6
  )
  private val binary32Parameters = new Parameters(
    ScalarFormat.binary32,
    width = 32,
    exponentBits = 8,
    fractionBits = 23,
    quietBitIndex = 22
  )

  /** Resolve exactly the three audited layouts; null and all others reject. */
  def parameters(format: ScalarFormat): Either[String, Parameters] =
    Option(format) match {
      case None =>
        Left("floating stored-pattern classifier format cannot be null")
      case Some(value) if value == ScalarFormat.binary16 =>
        Right(binary16Parameters)
      case Some(ScalarFormat.BFloat16) =>
        Right(bfloat16Parameters)
      case Some(value) if value == ScalarFormat.binary32 =>
        Right(binary32Parameters)
      case Some(other) =>
        Left(
          "floating stored-pattern classifier supports only ieee-binary16, " +
            "bfloat16, or ieee-binary32, not " + other.canonicalName
        )
    }

  /** Elaboration helper shared by the record and RTL implementation. */
  def requireParameters(format: ScalarFormat): Parameters =
    parameters(format) match {
      case Right(value) => value
      case Left(message) => throw new IllegalArgumentException(message)
    }

  private def checkedPattern(
      pattern: BigInt,
      selected: Parameters
  ): BigInt = {
    if (pattern == null)
      throw new IllegalArgumentException("floating stored pattern cannot be null")
    val limit = BigInt(1) << selected.width
    if (pattern < 0 || pattern >= limit)
      throw new IllegalArgumentException(
        "floating stored pattern must fit exactly in " +
          selected.width + " unsigned stored bits"
      )
    pattern
  }

  /**
    * Classify every stored pattern exactly while retaining its original bits.
    *
    * The six class flags are exhaustive and mutually exclusive. The sign flag
    * is orthogonal to them and is never used to canonicalize the pattern.
    */
  def classifyStoredBits(
      pattern: BigInt,
      format: ScalarFormat
  ): Classification = {
    val selected = requireParameters(format)
    val bits = checkedPattern(pattern, selected)
    val exponentMask = (BigInt(1) << selected.exponentBits) - 1
    val fractionMask = (BigInt(1) << selected.fractionBits) - 1
    val exponent = (bits >> selected.fractionBits) & exponentMask
    val fraction = bits & fractionMask
    val exponentIsZero = exponent == 0
    val exponentIsOnes = exponent == exponentMask
    val fractionIsZero = fraction == 0
    val nan = exponentIsOnes && !fractionIsZero
    val quiet = nan && ((fraction >> selected.quietBitIndex) & 1) == 1

    Classification(
      storedBits = bits,
      sign = ((bits >> (selected.width - 1)) & 1) == 1,
      isZero = exponentIsZero && fractionIsZero,
      isSubnormal = exponentIsZero && !fractionIsZero,
      isNormal = !exponentIsZero && !exponentIsOnes,
      isInfinity = exponentIsOnes && fractionIsZero,
      isQuietNaN = quiet,
      isSignalingNaN = nan && !quiet
    )
  }
}

/**
  * Stateless, one-for-one exact decoder of selected floating representation
  * fields. Backpressure propagates combinationally and every output field is a
  * pure function of the held input pattern.
  */
class FloatingStoredPatternClassifier(
    val scalarFormat: ScalarFormat
) extends Module {
  private val selected =
    FloatingStoredPatternClassifier.requireParameters(scalarFormat)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(selected.width.W)))
    val out = Decoupled(new FloatingClassificationRecord(scalarFormat))
  })

  private val exponent = io.in.bits(
    selected.fractionBits + selected.exponentBits - 1,
    selected.fractionBits
  )
  private val fraction = io.in.bits(selected.fractionBits - 1, 0)
  private val exponentIsZero = !exponent.orR
  private val exponentIsOnes = exponent.andR
  private val fractionIsZero = !fraction.orR
  private val nan = exponentIsOnes && !fractionIsZero
  private val quiet = nan && fraction(selected.quietBitIndex)

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.storedBits := io.in.bits
  io.out.bits.sign := io.in.bits(selected.width - 1)
  io.out.bits.isZero := exponentIsZero && fractionIsZero
  io.out.bits.isSubnormal := exponentIsZero && !fractionIsZero
  io.out.bits.isNormal := !exponentIsZero && !exponentIsOnes
  io.out.bits.isInfinity := exponentIsOnes && fractionIsZero
  io.out.bits.isQuietNaN := quiet
  io.out.bits.isSignalingNaN := nan && !quiet
}

object EmitFloatingStoredPatternClassifierBinary16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingStoredPatternClassifier(ScalarFormat.binary16),
    Array(
      "--target-dir",
      "build/floating_stored_pattern_classifier_binary16"
    )
  )
}

object EmitFloatingStoredPatternClassifierBFloat16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingStoredPatternClassifier(ScalarFormat.BFloat16),
    Array(
      "--target-dir",
      "build/floating_stored_pattern_classifier_bfloat16"
    )
  )
}

object EmitFloatingStoredPatternClassifierBinary32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingStoredPatternClassifier(ScalarFormat.binary32),
    Array(
      "--target-dir",
      "build/floating_stored_pattern_classifier_binary32"
    )
  )
}
