/*
 * ReMoZ | sz3 | Sz3InterpolationPredictorSpec
 *
 * - Implement all four formulas with truncation toward zero under stalls.
 * - Match an independent widened model over signed random neighbors.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Verifies exact SZ3 truncation, widened arithmetic, stalls, and faults. */
class Sz3InterpolationPredictorSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3InterpolationPredictor"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def pokeOperands(
      dut: Sz3InterpolationPredictor,
      ordinal: Int,
      kind: Sz3InterpolationKind.Type,
      original: Int,
      first: Int,
      second: Int,
      frameStart: Boolean = false,
      frameEnd: Boolean = false,
      malformedCopy: Boolean = false
  ): Unit = {
    dut.io.in.bits.visit.frameId.poke(101.U)
    val boundedOrdinal = ordinal % dut.maxSamples
    dut.io.in.bits.visit.visitOrdinal.poke(boundedOrdinal.U)
    dut.io.in.bits.visit.currentIndex.poke(boundedOrdinal.U)
    dut.io.in.bits.visit.firstIndex.poke((if (ordinal == 0) 0 else 1).U)
    dut.io.in.bits.visit.secondIndex.poke(
      (if (ordinal == 0 || kind == Sz3InterpolationKind.CopyLeft) 0 else 2).U)
    dut.io.in.bits.visit.kind.poke(kind)
    dut.io.in.bits.visit.level.poke((if (ordinal == 0) 0 else 1).U)
    dut.io.in.bits.visit.stride.poke((if (ordinal == 0) 0 else 1).U)
    dut.io.in.bits.visit.frameStart.poke(frameStart.B)
    dut.io.in.bits.visit.frameEnd.poke(frameEnd.B)
    dut.io.in.bits.originalValue.poke(bits(original).U)
    dut.io.in.bits.firstValue.poke(bits(first).U)
    dut.io.in.bits.secondValue.poke(
      (if (malformedCopy) BigInt(1) else bits(second)).U)
  }

  it should "implement all four formulas with truncation toward zero under stalls" in {
    test(new Sz3InterpolationPredictor(maxSamples = 64)) { dut =>
      final case class Vector(
          kind: Sz3InterpolationKind.Type,
          original: Int,
          first: Int,
          second: Int,
          expected: Int
      )
      val vectors = Seq(
        Vector(Sz3InterpolationKind.Zero, 91, 0, 0, 0),
        Vector(Sz3InterpolationKind.Linear, 0, -4, -3, -3),
        Vector(Sz3InterpolationKind.Linear, 0, Int.MinValue, Int.MaxValue, 0),
        Vector(Sz3InterpolationKind.CopyLeft, 0, -17, 0, -17),
        // (-10 + 3*3) / 2 = -1/2, which truncates to zero.
        Vector(Sz3InterpolationKind.LinearExtrapolate, 0, 10, 3, 0),
        Vector(Sz3InterpolationKind.LinearExtrapolate, 0, -10, 20, 35)
      )
      val random = new Random(0x5337)

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      var send = 0
      var receive = 0
      var holding = false
      var cycles = 0

      while (receive < vectors.size && cycles < 1000) {
        if (!holding && send < vectors.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val vector = vectors(send)
          pokeOperands(
            dut,
            ordinal = send,
            kind = vector.kind,
            original = vector.original,
            first = vector.first,
            second = vector.second,
            frameStart = send == 0,
            frameEnd = send == vectors.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        assert(inFire == outFire)
        if (dut.io.out.valid.peek().litToBoolean) {
          val expected = vectors(receive)
          dut.io.out.bits.originalValue.expect(bits(expected.original).U)
          dut.io.out.bits.predictedValue.expect(bits(expected.expected).U)
          dut.io.out.bits.frameStart.expect((receive == 0).B)
          dut.io.out.bits.frameEnd.expect((receive == vectors.size - 1).B)
          dut.io.error.valid.expect(false.B)
        }

        dut.clock.step()
        if (inFire) {
          send += 1
          receive += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 1000)
      assert(send == vectors.size)
      assert(receive == vectors.size)
    }
  }

  it should "match an independent widened model over signed random neighbors" in {
    test(new Sz3InterpolationPredictor(maxSamples = 64)) { dut =>
      val random = new Random(0x5338)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)

      for (index <- 0 until 400) {
        val first = random.nextInt()
        val second = random.nextInt()
        val extrapolate = random.nextBoolean()
        val numerator =
          if (extrapolate) -BigInt(first) + 3 * BigInt(second)
          else BigInt(first) + BigInt(second)
        val expected = numerator / 2
        pokeOperands(
          dut,
          ordinal = index + 1,
          kind = if (extrapolate) {
            Sz3InterpolationKind.LinearExtrapolate
          } else {
            Sz3InterpolationKind.Linear
          },
          original = random.nextInt(),
          first = first,
          second = second
        )

        val fits = expected >= Int.MinValue && expected <= Int.MaxValue
        dut.io.in.ready.expect(true.B)
        dut.io.out.valid.expect(fits.B)
        dut.io.error.valid.expect((!fits).B)
        if (fits) {
          dut.io.out.bits.predictedValue.expect(bits(expected.toInt).U)
        } else {
          dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
        }
        dut.clock.step()
      }
    }
  }

  it should "reject overflow and noncanonical operands then recover immediately" in {
    test(new Sz3InterpolationPredictor(maxSamples = 64)) { dut =>
      dut.io.out.ready.poke(false.B)
      dut.io.in.valid.poke(true.B)

      pokeOperands(
        dut, 1, Sz3InterpolationKind.LinearExtrapolate,
        original = 0, first = Int.MinValue, second = Int.MaxValue)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
      dut.clock.step()

      pokeOperands(
        dut, 2, Sz3InterpolationKind.CopyLeft,
        original = 0, first = 9, second = 0, malformedCopy = true)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      dut.io.out.ready.poke(true.B)
      pokeOperands(
        dut, 3, Sz3InterpolationKind.Linear,
        original = 11, first = 4, second = 8, frameEnd = true)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.predictedValue.expect(6.U)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
  }
}
