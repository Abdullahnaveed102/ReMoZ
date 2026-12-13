/*
 * ReMoZ | adapters | Signed64DyadicToBinary32RneSpec
 *
 * - Encode zero, exact normals, and -2^63 over the full signed input domain.
 * - Preserve signed underflow and the subnormal-normal boundary.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private object Signed64DyadicBinary32Oracle {
  final case class Result(storedBits: BigInt, classification: Int)

  private def roundRightRne(value: BigInt, discardBits: Int): BigInt = {
    if (discardBits <= 0) value << -discardBits
    else {
      val quotient = value >> discardBits
      val remainder = value - (quotient << discardBits)
      val halfway = BigInt(1) << (discardBits - 1)
      if (remainder > halfway ||
          (remainder == halfway && quotient.testBit(0))) quotient + 1
      else quotient
    }
  }

  def encode(coefficient: BigInt, scale: Int): Result = {
    require(coefficient >= -(BigInt(1) << 63))
    require(coefficient <= (BigInt(1) << 63) - 1)
    require(scale >= -256 && scale <= 255)
    if (coefficient == 0) return Result(0, 0)

    val signWord = if (coefficient < 0) BigInt(1) << 31 else BigInt(0)
    val magnitude = coefficient.abs
    var topExponent = magnitude.bitLength - 1 + scale
    if (topExponent < -126) {
      val units = roundRightRne(magnitude, -(scale + 149))
      if (units == 0) Result(signWord, 0)
      else if (units < (BigInt(1) << 23)) Result(signWord | units, 1)
      else {
        require(units == (BigInt(1) << 23))
        Result(signWord | (BigInt(1) << 23), 2)
      }
    } else {
      var significand = roundRightRne(magnitude, magnitude.bitLength - 24)
      if (significand == (BigInt(1) << 24)) {
        significand >>= 1
        topExponent += 1
      }
      if (topExponent > 127)
        Result(signWord | BigInt("7f800000", 16), 3)
      else {
        val exponent = BigInt(topExponent + 127) << 23
        Result(signWord | exponent | (significand - (BigInt(1) << 23)), 2)
      }
    }
  }
}

class Signed64DyadicToBinary32RneSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Signed64DyadicToBinary32Rne"

  private def transact(
      dut: Signed64DyadicToBinary32Rne,
      coefficient: BigInt,
      scale: Int
  ): Unit = {
    val expected = Signed64DyadicBinary32Oracle.encode(coefficient, scale)
    dut.io.out.ready.poke(true.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.coefficient.poke(coefficient.S(64.W))
    dut.io.in.bits.scale.poke(scale.S(9.W))
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    var wait = 0
    while (!dut.io.out.valid.peek().litToBoolean && wait < 16) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 16,
      s"RNE pipeline did not produce coefficient=$coefficient scale=$scale")
    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.storedBits.expect(expected.storedBits.U)
    assert(
      dut.io.out.bits.classification.peek().litValue == expected.classification,
      s"classification mismatch for coefficient=$coefficient scale=$scale"
    )
    dut.clock.step()
  }

  private def checkAll(
      dut: Signed64DyadicToBinary32Rne,
      cases: Seq[(BigInt, Int)]
  ): Unit = cases.foreach { case (coefficient, scale) =>
    transact(dut, coefficient, scale)
  }

  it should "encode zero, exact normals, and -2^63 over the full signed input domain" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      checkAll(dut, Seq(
        (BigInt(0), -256),
        (BigInt(0), 255),
        (BigInt(1), 0),
        (BigInt(-1), 0),
        (BigInt(3), -1),
        ((BigInt(1) << 63) - 1, -63),
        (-(BigInt(1) << 63), -63),
        (-(BigInt(1) << 63), 64),
        ((BigInt(1) << 63) - 1, 255)
      ))
    }
  }

  it should "preserve signed underflow and the subnormal-normal boundary" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      checkAll(dut, Seq(
        (BigInt(1), -150),
        (BigInt(-1), -150),
        (BigInt(3), -150),
        (BigInt(-3), -150),
        ((BigInt(1) << 24) - 3, -150),
        ((BigInt(1) << 24) - 1, -150),
        (-((BigInt(1) << 24) - 1), -150),
        (BigInt(1), -256),
        (-(BigInt(1) << 63), -256)
      ))
    }
  }

  it should "apply even and odd ties-to-even for both signs" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      checkAll(dut, Seq(
        ((BigInt(1) << 24) + 1, -24),
        ((BigInt(1) << 24) + 3, -24),
        (-((BigInt(1) << 24) + 1), -24),
        (-((BigInt(1) << 24) + 3), -24),
        ((BigInt(1) << 40) + (BigInt(1) << 16), -40),
        ((BigInt(1) << 40) + (BigInt(3) << 16), -40)
      ))
    }
  }

  it should "renormalize significand carry and distinguish max-finite from infinity" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      checkAll(dut, Seq(
        ((BigInt(1) << 25) - 1, -25),
        (-((BigInt(1) << 25) - 1), -25),
        ((BigInt(1) << 48) - 1, -48),
        (-((BigInt(1) << 48) - 1), -48),
        ((BigInt(1) << 24) - 1, 104),
        (-((BigInt(1) << 24) - 1), 104),
        ((BigInt(1) << 25) - 3, 103),
        ((BigInt(1) << 25) - 1, 103),
        (-((BigInt(1) << 25) - 1), 103),
        (BigInt(1), 128),
        (BigInt(-1), 128)
      ))
    }
  }

  it should "cover every signed9 scale and match a randomized BigInt oracle" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      val scaleSweep = (-256 to 255).flatMap { scale =>
        Seq(
          (BigInt(1), scale),
          (BigInt(-1), scale),
          ((BigInt(1) << 63) - 1, scale),
          (-(BigInt(1) << 63), scale)
        )
      }
      val random = new Random(0x52334e45L)
      val randomCases = Vector.fill(10000) {
        val coefficient = BigInt(random.nextLong())
        val scale = random.nextInt(512) - 256
        (coefficient, scale)
      }
      checkAll(dut, scaleSweep ++ randomCases)
    }
  }

  it should "hold a full pipeline stable and preserve order through same-cycle turnover" in {
    test(new Signed64DyadicToBinary32Rne) { dut =>
      val inputs = Vector(
        ((BigInt(1) << 24) + 3, -24),
        (-(BigInt(1) << 63), -63),
        (BigInt(1), -150),
        (BigInt(-3), -150),
        ((BigInt(1) << 24) - 1, 104),
        (BigInt(1), 128),
        ((BigInt(1) << 25) - 3, 103)
      )
      val expected = inputs.map { case (coefficient, scale) =>
        Signed64DyadicBinary32Oracle.encode(coefficient, scale)
      }

      // Six consecutive requests fill every registered stage while the output
      // is blocked. The first result then reserves the complete pipeline.
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)
      inputs.take(6).foreach { case (coefficient, scale) =>
        dut.io.in.ready.expect(true.B)
        dut.io.in.bits.coefficient.poke(coefficient.S(64.W))
        dut.io.in.bits.scale.poke(scale.S(9.W))
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(expected.head.storedBits.U)
      assert(
        dut.io.out.bits.classification.peek().litValue ==
          expected.head.classification
      )
      dut.io.in.ready.expect(false.B)

      // A changing blocked request cannot disturb any reserved pipeline stage.
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.coefficient.poke(7.S(64.W))
      dut.io.in.bits.scale.poke(17.S(9.W))
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(expected.head.storedBits.U)
      assert(
        dut.io.out.bits.classification.peek().litValue ==
          expected.head.classification
      )

      // Retire the first result and accept request seven in the same clock.
      dut.io.out.ready.poke(true.B)
      dut.io.in.bits.coefficient.poke(inputs.last._1.S(64.W))
      dut.io.in.bits.scale.poke(inputs.last._2.S(9.W))
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      // The five older requests and the same-cycle replacement emerge without
      // a bubble and in exact acceptance order.
      expected.tail.foreach { item =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect(item.storedBits.U)
        assert(
          dut.io.out.bits.classification.peek().litValue == item.classification
        )
        dut.clock.step()
      }
      dut.io.out.valid.expect(false.B)
    }
  }
}
