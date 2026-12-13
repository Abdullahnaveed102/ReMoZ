/*
 * ReMoZ | quantization | Binary32OddLatticeRadiusDeriverSpec
 *
 * - Derive directed exact left right zero and maximum-width cases.
 * - Cover every reachable signed exponent-difference value.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

/** Independent unbounded-integer model for the checked lattice derivation. */
private object Binary32OddLatticeRadiusReference {
  final case class Result(
      metadataValid: Boolean,
      capacityAvailable: Boolean,
      radius: BigInt,
      step: BigInt
  )

  private val MinimumExponent = -149
  private val MaximumExponent = 127
  private val MaximumCoefficient = (BigInt(1) << 24) - 1
  private val MaximumRadius = (BigInt(1) << 63) - 1

  def derive(coefficient: BigInt, qE: Int, scale: Int): Result = {
    val coefficientValid = coefficient > 0 &&
      coefficient <= MaximumCoefficient && coefficient.testBit(0)
    val exponentsValid = qE >= MinimumExponent && qE <= MaximumExponent &&
      scale >= MinimumExponent && scale <= MaximumExponent
    val valueExponentValid = coefficientValid &&
      qE + coefficient.bitLength - 1 <= MaximumExponent
    val metadataValid = coefficientValid && exponentsValid &&
      valueExponentValid

    if (!metadataValid)
      Result(metadataValid = false, capacityAvailable = false, 0, 0)
    else {
      val d = qE - scale
      val radius =
        if (d >= 0) coefficient << d
        else if (-d >= 24) BigInt(0)
        else coefficient >> -d
      val capacity = d < 0 ||
        (d < 63 && coefficient <= (MaximumRadius >> d))
      if (!capacity)
        Result(metadataValid = true, capacityAvailable = false, 0, 0)
      else
        Result(
          metadataValid = true,
          capacityAvailable = true,
          radius,
          (radius << 1) + 1
        )
    }
  }
}

/**
  * Locks exact BigInt agreement, all reachable exponent differences, UInt63
  * capacity boundaries, malformed metadata, and elastic Decoupled behavior.
  */
class Binary32OddLatticeRadiusDeriverSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeRadiusDeriver"

  import Binary32OddLatticeRadiusReference.Result

  private def driveRequest(
      dut: Binary32OddLatticeRadiusDeriver,
      coefficient: BigInt,
      qE: Int,
      scale: Int
  ): Unit = {
    dut.io.in.bits.coefficient.poke(coefficient.S(25.W))
    dut.io.in.bits.binaryExponent.poke(qE.S(9.W))
    dut.io.in.bits.blockScale.poke(scale.S(9.W))
  }

  private def expectResult(
      dut: Binary32OddLatticeRadiusDeriver,
      expected: Result
  ): Unit = {
    dut.io.out.bits.metadataValid.expect(expected.metadataValid.B)
    dut.io.out.bits.capacityAvailable.expect(expected.capacityAvailable.B)
    dut.io.out.bits.radius.expect(expected.radius.U(63.W))
    dut.io.out.bits.step.expect(expected.step.U(64.W))
    if (expected.capacityAvailable) {
      assert(expected.metadataValid)
      assert(expected.radius >= 0 && expected.radius < (BigInt(1) << 63))
      assert(expected.step > 0 && expected.step < (BigInt(1) << 64))
      assert(expected.step.testBit(0))
      assert(expected.step == 2 * expected.radius + 1)
    } else {
      assert(expected.radius == 0 && expected.step == 0)
    }
  }

  private def transact(
      dut: Binary32OddLatticeRadiusDeriver,
      coefficient: BigInt,
      qE: Int,
      scale: Int,
      stallCycles: Int = 0
  ): Unit = {
    val expected = Binary32OddLatticeRadiusReference.derive(
      coefficient, qE, scale)
    dut.io.out.ready.poke(false.B)
    dut.io.in.valid.poke(true.B)
    driveRequest(dut, coefficient, qE, scale)
    var wait = 0
    while (!dut.io.in.ready.peek().litToBoolean && wait < 16) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 16, "deriver never accepted request")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    dut.io.out.valid.expect(true.B)
    for (_ <- 0 until stallCycles) {
      expectResult(dut, expected)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
    }
    expectResult(dut, expected)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    dut.io.out.valid.expect(false.B)
  }

  it should "derive directed exact left right zero and maximum-width cases" in {
    val cases = Vector(
      (BigInt(1), 0, 0),
      (BigInt(3), -1, 0),
      (BigInt("ffffff", 16), -149, -149),
      (BigInt("ffffff", 16), -149, -126), // right shift 23 -> 1
      (BigInt("ffffff", 16), -149, -125), // right shift 24 -> 0
      (BigInt(1), -149, 127),              // right shift 276 -> 0
      (BigInt(1), 0, -62),                 // largest shift of coefficient 1
      (BigInt(1), 0, -63),                 // d >= 63 cannot fit
      (BigInt("ffffff", 16), 0, -39),
      (BigInt("ffffff", 16), 0, -40),
      (BigInt("7fffff", 16), 0, -40),
      (BigInt("800001", 16), 0, -40),
      (BigInt("ffffff", 16), 104, 104)    // maximum finite binary32 E
    )

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      cases.zipWithIndex.foreach { case ((coefficient, qE, scale), index) =>
        transact(
          dut,
          coefficient,
          qE,
          scale,
          stallCycles = if (index == 2) 3 else 0
        )
      }
    }
  }

  it should "cover every reachable signed exponent-difference value" in {
    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      (-276 to 276).foreach { d =>
        val (qE, scale) =
          if (d >= 0) (127, 127 - d)
          else (-149, -149 - d)
        assert(qE - scale == d)
        assert(scale >= -149 && scale <= 127)
        transact(dut, coefficient = 1, qE, scale)
      }
    }
  }

  it should "exercise every UInt63 left-shift capacity boundary" in {
    val maxCoefficient = (BigInt(1) << 24) - 1
    val maxRadius = (BigInt(1) << 63) - 1

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      (0 to 62).foreach { d =>
        val largestFitting = (maxRadius >> d).min(maxCoefficient)
        assert(largestFitting > 0 && largestFitting.testBit(0))
        transact(dut, largestFitting, qE = 0, scale = -d)

        val firstFailingOdd = largestFitting + 2
        if (firstFailingOdd <= maxCoefficient)
          transact(dut, firstFailingOdd, qE = 0, scale = -d)
      }
      transact(dut, coefficient = 1, qE = 0, scale = -63)
    }
  }

  it should "reject malformed coefficient and exponent metadata canonically" in {
    val malformed = Vector(
      (BigInt(0), 0, 0),
      (BigInt(-1), 0, 0),
      (BigInt(-16777216), 0, 0),
      (BigInt(2), 0, 0),
      (BigInt("fffffe", 16), 0, 0),
      (BigInt(1), -150, 0),
      (BigInt(1), 128, 0),
      (BigInt(1), 0, -150),
      (BigInt(1), 0, 128),
      (BigInt("ffffff", 16), 105, 0) // represented exponent is 128
    )

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      malformed.foreach { case (coefficient, qE, scale) =>
        val expected = Binary32OddLatticeRadiusReference.derive(
          coefficient, qE, scale)
        assert(!expected.metadataValid && !expected.capacityAvailable)
        transact(dut, coefficient, qE, scale)
      }
    }
  }

  it should "match an independent BigInt model on randomized full-width metadata" in {
    val random = new Random(0x4f44444c41545449L)
    val requests = Vector.fill(8192) {
      val coefficient = BigInt(random.nextInt(1 << 25) - (1 << 24))
      val qE = random.nextInt(512) - 256
      val scale = random.nextInt(512) - 256
      (coefficient, qE, scale)
    }

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      requests.zipWithIndex.foreach { case ((coefficient, qE, scale), index) =>
        transact(
          dut,
          coefficient,
          qE,
          scale,
          stallCycles = if (index % 1021 == 0) 2 else 0
        )
      }
    }
  }

  it should "hold results under stalls and support atomic retire-and-replace" in {
    val first = (BigInt("ffffff", 16), -149, -126)
    val second = (BigInt(1), 0, -62)
    val firstExpected = Binary32OddLatticeRadiusReference.derive(
      first._1, first._2, first._3)
    val secondExpected = Binary32OddLatticeRadiusReference.derive(
      second._1, second._2, second._3)

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      driveRequest(dut, first._1, first._2, first._3)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      driveRequest(dut, second._1, second._2, second._3)
      for (_ <- 0 until 19) {
        dut.io.out.valid.expect(true.B)
        expectResult(dut, firstExpected)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      // Ready permits the held first result to retire while the still-stable
      // second request is accepted into the same one-entry result register.
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      expectResult(dut, firstExpected)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      expectResult(dut, secondExpected)

      dut.io.out.ready.poke(false.B)
      for (_ <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        expectResult(dut, secondExpected)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "preserve ordering under randomized source and sink stalls" in {
    val random = new Random(0x5354414c4c415454L)
    val requests = Vector.tabulate(513) { index =>
      index % 8 match {
        case 0 => (BigInt(0), 0, 0)
        case 1 => (BigInt(2), 0, 0)
        case 2 => (BigInt(1), 0, -63)
        case 3 => (BigInt("ffffff", 16), 105, 0)
        case _ =>
          val coefficient = BigInt(1 + 2 * random.nextInt(1 << 23))
          val qE = random.nextInt(277) - 149
          val scale = random.nextInt(277) - 149
          (coefficient, qE, scale)
      }
    }

    test(new Binary32OddLatticeRadiusDeriver) { dut =>
      val expected = mutable.Queue.empty[Result]
      var offered = 0
      var holding = false
      var retired = 0
      var cycles = 0
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (retired < requests.size && cycles < 20000) {
        if (!holding && offered < requests.size && random.nextInt(3) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        if (holding) {
          val request = requests(offered)
          driveRequest(dut, request._1, request._2, request._3)
        }
        val sinkReady = random.nextInt(4) != 0
        dut.io.out.ready.poke(sinkReady.B)

        val inFire = holding && dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val outFire = outValid && sinkReady
        assert(outValid == expected.nonEmpty)
        if (outValid) expectResult(dut, expected.front)

        val accepted = if (inFire) {
          val request = requests(offered)
          Some(Binary32OddLatticeRadiusReference.derive(
            request._1, request._2, request._3))
        } else None

        dut.clock.step()
        if (outFire) {
          expected.dequeue()
          retired += 1
        }
        accepted.foreach { item =>
          expected.enqueue(item)
          offered += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(offered == requests.size)
      assert(retired == requests.size)
      assert(expected.isEmpty)
    }
  }
}
