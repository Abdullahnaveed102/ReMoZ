/*
 * ReMoZ | adapters | PositiveBinary32ErrorBoundDecoderSpec
 *
 * - Decode directed normal and subnormal boundaries exactly.
 * - Reject zero negative infinity and NaN encodings canonically.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Independent integer-only reference for the focused decoder tests. */
private object PositiveBinary32ErrorBoundReference {
  final case class Result(isValid: Boolean, coefficient: BigInt, exponent: Int)

  private val WordLimit = BigInt(1) << 32

  def decode(word: BigInt): Result = {
    require(word >= 0 && word < WordLimit, "reference word must fit UInt32")
    val sign = word.testBit(31)
    val exponentField = ((word >> 23) & 0xff).toInt
    val fraction = word & 0x7fffff
    val subnormal = exponentField == 0 && fraction != 0
    val normal = exponentField >= 1 && exponentField <= 254
    val valid = !sign && (subnormal || normal)
    if (!valid) Result(isValid = false, coefficient = 0, exponent = 0)
    else {
      val significand =
        if (subnormal) fraction else (BigInt(1) << 23) | fraction
      val trailing = significand.lowestSetBit
      val coefficient = significand >> trailing
      val baseExponent = if (subnormal) -149 else exponentField - 150
      Result(isValid = true, coefficient, baseExponent + trailing)
    }
  }
}

/**
  * Locks domain rejection, exact normal/subnormal decoding, canonical odd form,
  * independent randomized agreement, and Decoupled stall behavior.
  */
class PositiveBinary32ErrorBoundDecoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PositiveBinary32ErrorBoundDecoder"

  import PositiveBinary32ErrorBoundReference.Result

  private def expectResult(
      dut: PositiveBinary32ErrorBoundDecoder,
      word: BigInt,
      expected: Result
  ): Unit = {
    dut.io.in.bits.poke(word.U(32.W))
    dut.io.out.bits.isValid.expect(expected.isValid.B)
    dut.io.out.bits.coefficient.expect(expected.coefficient.S(25.W))
    dut.io.out.bits.binaryExponent.expect(expected.exponent.S(9.W))
    if (expected.isValid) {
      assert(expected.coefficient > 0)
      assert(expected.coefficient.testBit(0))
      assert(expected.coefficient.bitLength <= 24)
      assert(expected.exponent >= -149 && expected.exponent <= 127)
    } else {
      assert(expected.coefficient == 0 && expected.exponent == 0)
    }
  }

  it should "decode directed normal and subnormal boundaries exactly" in {
    val directed = Vector(
      BigInt("00000001", 16) -> Result(true, 1, -149),
      BigInt("00000002", 16) -> Result(true, 1, -148),
      BigInt("00400000", 16) -> Result(true, 1, -127),
      BigInt("00600000", 16) -> Result(true, 3, -128),
      BigInt("007fffff", 16) -> Result(true, BigInt("7fffff", 16), -149),
      BigInt("00800000", 16) -> Result(true, 1, -126),
      BigInt("3f000000", 16) -> Result(true, 1, -1),
      BigInt("3f800000", 16) -> Result(true, 1, 0),
      BigInt("3fc00000", 16) -> Result(true, 3, -1),
      BigInt("40000000", 16) -> Result(true, 1, 1),
      BigInt("7f000000", 16) -> Result(true, 1, 127),
      BigInt("7f7fffff", 16) ->
        Result(true, BigInt("ffffff", 16), 104)
    )

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      directed.foreach { case (word, expected) =>
        assert(PositiveBinary32ErrorBoundReference.decode(word) == expected)
        expectResult(dut, word, expected)
        dut.clock.step()
      }
    }
  }

  it should "reject zero negative infinity and NaN encodings canonically" in {
    val rejected = Vector(
      BigInt("00000000", 16), // positive zero
      BigInt("80000000", 16), // negative zero
      BigInt("80000001", 16), // negative subnormal
      BigInt("bf800000", 16), // negative normal
      BigInt("ff7fffff", 16), // largest negative finite
      BigInt("7f800000", 16), // positive infinity
      BigInt("ff800000", 16), // negative infinity
      BigInt("7f800001", 16), // positive signaling NaN
      BigInt("7fc00000", 16), // positive quiet NaN
      BigInt("ff800001", 16), // negative signaling NaN
      BigInt("ffc12345", 16)  // negative quiet NaN with payload
    )

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      rejected.foreach { word =>
        val expected = PositiveBinary32ErrorBoundReference.decode(word)
        assert(!expected.isValid)
        expectResult(dut, word, expected)
        dut.clock.step()
      }
    }
  }

  it should "match an independent BigInt reference across exponent and trailing-zero classes" in {
    val normals = for {
      exponent <- 1 to 254
      trailing <- 0 to 23
    } yield {
      val significand =
        if (trailing == 23) BigInt(1) << 23
        else (BigInt(1) << 23) | (BigInt(1) << trailing)
      (BigInt(exponent) << 23) | (significand & 0x7fffff)
    }
    val subnormals = (0 to 22).map { trailing =>
      (BigInt(1) << trailing) |
        (if (trailing < 22) BigInt(1) << 22 else BigInt(0))
    }

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      (normals ++ subnormals).foreach { word =>
        val expected = PositiveBinary32ErrorBoundReference.decode(word)
        assert(expected.isValid)
        expectResult(dut, word, expected)
        dut.clock.step()
      }
    }
  }

  it should "match randomized positive and rejected stored words" in {
    val random = new Random(0x455252424f554e44L)
    val words = Vector.fill(12000) {
      BigInt(random.nextInt().toLong & 0xffffffffL)
    } ++ Vector.fill(4096) {
      // Force broad positive-subnormal coverage, including many reducible forms.
      BigInt(1 + random.nextInt(0x7fffff))
    }

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      words.foreach { word =>
        expectResult(
          dut,
          word,
          PositiveBinary32ErrorBoundReference.decode(word)
        )
        dut.clock.step()
      }
    }
  }

  it should "hold the decoded result stable while propagating backpressure" in {
    val word = BigInt("00600000", 16)
    val expected = PositiveBinary32ErrorBoundReference.decode(word)

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.poke(word.U)
      dut.io.out.ready.poke(false.B)

      for (_ <- 0 until 17) {
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        expectResult(dut, word, expected)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      expectResult(dut, word, expected)
      dut.clock.step()

      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "preserve one-for-one ordering under randomized valid and ready stalls" in {
    val random = new Random(0x5354414c4c4544L)
    val words = Vector.tabulate(513) { index =>
      index % 9 match {
        case 0 => BigInt("00000000", 16)
        case 1 => BigInt("80000001", 16)
        case 2 => BigInt("7f800000", 16)
        case 3 => BigInt("7fc12345", 16)
        case 4 => BigInt("00000001", 16) << random.nextInt(23)
        case _ => BigInt(random.nextInt(0x7f800000))
      }
    }

    test(new PositiveBinary32ErrorBoundDecoder) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var offered = 0
      var retired = 0
      var holding = false
      var cycles = 0

      while (retired < words.size && cycles < 20000) {
        if (!holding && offered < words.size && random.nextInt(3) != 0)
          holding = true

        dut.io.in.valid.poke(holding.B)
        if (holding) dut.io.in.bits.poke(words(offered).U)
        val sinkReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(sinkReady.B)

        assert(dut.io.in.ready.peek().litToBoolean == sinkReady)
        assert(dut.io.out.valid.peek().litToBoolean == holding)
        if (holding) {
          expectResult(
            dut,
            words(offered),
            PositiveBinary32ErrorBoundReference.decode(words(offered))
          )
        }

        val transfer = holding && sinkReady
        dut.clock.step()
        if (transfer) {
          offered += 1
          retired += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(offered == words.size && retired == words.size)
    }
  }
}
