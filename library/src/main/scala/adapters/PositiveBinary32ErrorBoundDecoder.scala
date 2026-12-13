/*
 * ReMoZ | adapters | PositiveBinary32ErrorBoundDecoder
 *
 * - Input: in (UInt).
 * - Output: out (PositiveBinary32ErrorBoundResult).
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Cat, Decoupled, PriorityEncoder}
import modularhwcomp.protocol.Binary32DyadicConstants

/**
  * Exact result of decoding one candidate binary32 absolute-error bound.
  *
  * `isValid` is true only for a positive, finite, nonzero IEEE binary32 value.
  * In that case `coefficient` is positive and odd and the represented value is
  * exactly `coefficient * 2^binaryExponent`.  Invalid inputs produce canonical
  * zero in both numeric fields, so downstream logic cannot accidentally consume
  * a partial interpretation while checking `isValid`.
  */
final class PositiveBinary32ErrorBoundResult extends Bundle {
  val isValid = Bool()
  val coefficient = SInt(Binary32DyadicConstants.CoefficientBits.W)
  val binaryExponent = SInt(Binary32DyadicConstants.ExponentBits.W)
}

/**
  * Decodes a binary32 stored word into its exact canonical positive dyadic.
  *
  * Positive finite normals and positive subnormals are accepted.  Positive and
  * negative zero, every negative value, both infinities, and every NaN encoding
  * are rejected.  A nonzero significand is divided only by its largest power of
  * two, producing the unique odd coefficient; no host-style floating arithmetic,
  * rounding, flushing, canonicalization, saturation, or default error bound is
  * involved.
  *
  * The adapter is a stateless one-for-one Decoupled transform.  A rejected word
  * still produces one result transfer with `isValid=false`.  Consequently an
  * upstream producer must retain its word while stalled, as required by the
  * standard Decoupled contract, and this module propagates backpressure without
  * buffering or dropping that transaction.
  */
class PositiveBinary32ErrorBoundDecoder extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(UInt(Binary32DyadicConstants.StoredBits.W)))
    val out = Decoupled(new PositiveBinary32ErrorBoundResult)
  })

  private val storedBits = io.in.bits
  private val sign = storedBits(31)
  private val exponentField = storedBits(30, 23)
  private val fraction = storedBits(22, 0)

  private val isSubnormal = exponentField === 0.U && fraction.orR
  private val isNormal = exponentField =/= 0.U && exponentField =/= 255.U
  private val acceptedDomain = !sign && (isSubnormal || isNormal)

  // A subnormal has no hidden leading bit and an integer significand scaled by
  // 2^-149.  A normal has the hidden leading bit and is scaled by 2^(E-150),
  // where E is the stored biased exponent field.
  private val significand = Mux(
    isNormal,
    Cat(1.U(1.W), fraction),
    Cat(0.U(1.W), fraction)
  )
  private val normalizationShift = PriorityEncoder(significand)
  private val oddMagnitude = (significand >> normalizationShift)(23, 0)

  private val biasedExponent = Cat(0.U(2.W), exponentField).asSInt
  private val normalBaseExponent = biasedExponent - 150.S(10.W)
  private val baseExponent = Mux(
    isSubnormal,
    (-149).S(10.W),
    normalBaseExponent
  )
  private val shiftWide = Cat(0.U(5.W), normalizationShift).asSInt
  private val canonicalExponentWide = baseExponent + shiftWide

  io.in.ready := io.out.ready
  io.out.valid := io.in.valid
  io.out.bits.isValid := acceptedDomain
  io.out.bits.coefficient := Mux(
    acceptedDomain,
    Cat(0.U(1.W), oddMagnitude).asSInt,
    0.S(Binary32DyadicConstants.CoefficientBits.W)
  )
  io.out.bits.binaryExponent := Mux(
    acceptedDomain,
    canonicalExponentWide(8, 0).asSInt,
    0.S(Binary32DyadicConstants.ExponentBits.W)
  )
}

object EmitPositiveBinary32ErrorBoundDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositiveBinary32ErrorBoundDecoder,
    Array(
      "--target-dir",
      "build/positive_binary32_error_bound_decoder"
    )
  )
}
