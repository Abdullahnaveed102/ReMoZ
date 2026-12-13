/*
 * ReMoZ | quantization | Binary32ExactAbsoluteErrorCheckerSpec
 *
 * - Evaluate exact same-sign subtraction and opposite-sign addition.
 * - Reject invalid E before rejecting out-of-domain operands.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Checks the five-limb hardware predicate against an unbounded-integer model.
  * The model also measures every value in exact 2^-149 units; no JVM floating
  * point operation participates in the expected result.
  */
class Binary32ExactAbsoluteErrorCheckerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32ExactAbsoluteErrorChecker"

  private val Mask32 = 0xffffffffL

  private def bits(word: Long): BigInt = BigInt(word & Mask32)

  private def exponent(word: Long): Int =
    ((word & Mask32) >>> 23).toInt & 0xff

  private def fraction(word: Long): Long = word & 0x7fffffL

  private def isFinite(word: Long): Boolean = exponent(word) != 255

  private def validBound(word: Long): Boolean = {
    val raw = word & Mask32
    (raw & 0x80000000L) == 0 && exponent(raw) != 255 &&
      (raw & 0x7fffffffL) != 0
  }

  /** Exact unsigned magnitude in universal binary32 quantum units. */
  private def magnitude(word: Long): BigInt = {
    val exp = exponent(word)
    val frac = BigInt(fraction(word))
    if (exp == 0) frac
    else ((BigInt(1) << 23) | frac) << (exp - 1)
  }

  private def exactPass(
      original: Long,
      reconstructed: Long,
      errorBound: Long
  ): Boolean = {
    require(isFinite(original) && isFinite(reconstructed))
    require(validBound(errorBound))
    val originalSigned =
      if ((original & 0x80000000L) != 0) -magnitude(original)
      else magnitude(original)
    val reconstructedSigned =
      if ((reconstructed & 0x80000000L) != 0) -magnitude(reconstructed)
      else magnitude(reconstructed)
    (originalSigned - reconstructedSigned).abs <= magnitude(errorBound)
  }

  private def offer(
      dut: Binary32ExactAbsoluteErrorChecker,
      original: Long,
      reconstructed: Long,
      errorBound: Long
  ): Unit = {
    dut.io.in.bits.originalBits.poke(bits(original).U(32.W))
    dut.io.in.bits.reconstructedBits.poke(bits(reconstructed).U(32.W))
    dut.io.in.bits.errorBoundBits.poke(bits(errorBound).U(32.W))
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 32) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 32, "checker never accepted the request")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def expectResult(
      dut: Binary32ExactAbsoluteErrorChecker,
      proofValid: Boolean,
      pass: Boolean,
      status: StreamStatus.Type,
      stallCycles: Int = 0
  ): Unit = {
    dut.io.out.ready.poke(false.B)
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 32) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 32, "checker never produced a result")

    for (_ <- 0 until stallCycles) {
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.proofValid.expect(proofValid.B)
      dut.io.out.bits.pass.expect(pass.B)
      dut.io.out.bits.status.expect(status)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
    }

    dut.io.out.bits.proofValid.expect(proofValid.B)
    dut.io.out.bits.pass.expect(pass.B)
    dut.io.out.bits.status.expect(status)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    dut.io.out.valid.expect(false.B)
  }

  private def transact(
      dut: Binary32ExactAbsoluteErrorChecker,
      original: Long,
      reconstructed: Long,
      errorBound: Long,
      expectedPass: Boolean,
      stallCycles: Int = 0
  ): Unit = {
    offer(dut, original, reconstructed, errorBound)
    expectResult(
      dut,
      proofValid = true,
      expectedPass,
      if (expectedPass) StreamStatus.Success
      else StreamStatus.ErrorBoundViolation,
      stallCycles
    )
  }

  it should "evaluate exact same-sign subtraction and opposite-sign addition" in {
    test(new Binary32ExactAbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      // |1.5 - 1.0| == 0.5, including reversed and negative operands.
      transact(dut, 0x3fc00000L, 0x3f800000L, 0x3f000000L,
        expectedPass = true)
      transact(dut, 0x3f800000L, 0x3fc00000L, 0x3f000000L,
        expectedPass = true)
      transact(dut, 0xbfc00000L, 0xbf800000L, 0x3f000000L,
        expectedPass = true)

      // |1.0 - (-1.0)| == 2.0. The immediately preceding binary32 E is
      // strictly smaller, so these lock equality and just-over-E behavior.
      transact(dut, 0x3f800000L, 0xbf800000L, 0x40000000L,
        expectedPass = true)
      transact(dut, 0x3f800000L, 0xbf800000L, 0x3fffffffL,
        expectedPass = false)

      // Adjacent minimum normals differ by exactly the minimum subnormal.
      transact(dut, 0x00800000L, 0x00800001L, 0x00000001L,
        expectedPass = true)
      transact(dut, 0x00800000L, 0x00800002L, 0x00000001L,
        expectedPass = false)

      // Opposite minimum normals sum to 2^-125 exactly.
      transact(dut, 0x00800000L, 0x80800000L, 0x01000000L,
        expectedPass = true)

      // Both zero encodings are numerically equal. Subnormal operands are
      // measured in the same exact 2^-149 unit as a subnormal bound.
      transact(dut, 0x00000000L, 0x80000000L, 0x00000001L,
        expectedPass = true)
      transact(dut, 0x00000001L, 0x00000000L, 0x00000001L,
        expectedPass = true)
      transact(dut, 0x00000002L, 0x00000000L, 0x00000001L,
        expectedPass = false)

      // The widest possible opposite-sign sum exceeds maximum finite E;
      // equality of the same extreme values still passes with the smallest E.
      transact(dut, 0x7f7fffffL, 0xff7fffffL, 0x7f7fffffL,
        expectedPass = false)
      transact(dut, 0x7f7fffffL, 0x7f7fffffL, 0x00000001L,
        expectedPass = true)
    }
  }

  it should "reject invalid E before rejecting out-of-domain operands" in {
    test(new Binary32ExactAbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      val invalidBounds = Seq(
        0x00000000L, // +0 is not positive
        0x80000001L, // negative subnormal
        0x7f800000L, // +infinity
        0x7fc12345L  // NaN
      )
      invalidBounds.foreach { bound =>
        offer(dut, 0x3f800000L, 0x40000000L, bound)
        expectResult(dut, proofValid = false, pass = false,
          StreamStatus.UnsupportedConfig)
      }

      // Invalid E has precedence even when an operand is also invalid.
      offer(dut, 0x7fc00000L, 0x00000000L, 0x00000000L)
      expectResult(dut, proofValid = false, pass = false,
        StreamStatus.UnsupportedConfig)

      val invalidOperands = Seq(
        0x7f800000L, // infinity
        0x7fc00001L  // NaN
      )
      invalidOperands.foreach { operand =>
        offer(dut, operand, 0x3f800000L, 0x3f800000L)
        expectResult(dut, proofValid = false, pass = false,
          StreamStatus.MalformedStream)
        offer(dut, 0x3f800000L, operand, 0x3f800000L)
        expectResult(dut, proofValid = false, pass = false,
          StreamStatus.MalformedStream)
      }
    }
  }

  it should "hold one atomic result stable under output backpressure" in {
    test(new Binary32ExactAbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      offer(dut, 0x3f800000L, 0xbf800000L, 0x3fffffffL)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 32)

      // Present a second request while the first result is deliberately held.
      dut.io.in.bits.originalBits.poke(bits(0x40000000L).U(32.W))
      dut.io.in.bits.reconstructedBits.poke(bits(0x40000000L).U(32.W))
      dut.io.in.bits.errorBoundBits.poke(bits(0x00000001L).U(32.W))
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.proofValid.expect(true.B)
        dut.io.out.bits.pass.expect(false.B)
        dut.io.out.bits.status.expect(StreamStatus.ErrorBoundViolation)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      // Consuming the first result does not also consume the blocked request.
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step() // now accept the still-asserted second request
      dut.io.in.valid.poke(false.B)
      expectResult(dut, proofValid = true, pass = true, StreamStatus.Success,
        stallCycles = 3)
    }
  }

  it should "match a BigInt reference over randomized finite inputs" in {
    test(new Binary32ExactAbsoluteErrorChecker) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      val random = new Random(0x4558414354423332L)
      var passing = 0
      var failing = 0

      def randomFinite(): Long = {
        val sign = if (random.nextBoolean()) 0x80000000L else 0L
        val exp = random.nextInt(255)
        val frac = random.nextInt(0x800000).toLong
        sign | (exp.toLong << 23) | frac
      }

      def randomBound(): Long = {
        if (random.nextInt(4) == 0)
          1L + random.nextInt(0x7fffff).toLong
        else {
          val exp = 1 + random.nextInt(254)
          val frac = random.nextInt(0x800000).toLong
          (exp.toLong << 23) | frac
        }
      }

      for (index <- 0 until 2048) {
        val original = randomFinite()
        val reconstructed = randomFinite()
        val bound = randomBound()
        val expected = exactPass(original, reconstructed, bound)
        if (expected) passing += 1 else failing += 1
        transact(
          dut,
          original,
          reconstructed,
          bound,
          expected,
          stallCycles = if (index % 257 == 0) 2 else 0
        )
      }

      assert(passing > 0, "random differential set did not exercise pass")
      assert(failing > 0, "random differential set did not exercise failure")
    }
  }
}
