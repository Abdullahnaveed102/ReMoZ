/*
 * ReMoZ | coding | RiceRawBlockOptionCostAnalyzerSpec
 *
 * - Match the frozen UInt16 k=0..13 vectors and raw tie exactly.
 * - Exhaust repeated UInt8 values and match randomized bounded blocks.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact oracle, tie-policy, stall, recovery, and parameter tests. */
class RiceRawBlockOptionCostAnalyzerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RiceRawBlockOptionCostAnalyzer"

  private final case class Expected(
      sampleCount: Int,
      mappedCount: Int,
      rawBits: BigInt,
      bestSplitBits: BigInt,
      selectedBits: BigInt,
      selectedRaw: Boolean,
      selectedK: Int
  )

  private def oracle(
      residuals: Seq[BigInt],
      sampleBits: Int,
      maxSplitK: Int,
      optionIdBits: Int
  ): Expected = {
    val fixed = BigInt(optionIdBits + sampleBits)
    val split = (0 to maxSplitK).map { k =>
      val bits = fixed + residuals.map(value =>
        (value >> k) + 1 + k).sum
      bits -> k
    }
    val (bestSplitBits, bestK) = split.minBy { case (bits, k) => (bits, k) }
    val rawBits = fixed + BigInt(residuals.size * sampleBits)
    val raw = rawBits <= bestSplitBits
    Expected(
      sampleCount = residuals.size + 1,
      mappedCount = residuals.size,
      rawBits = rawBits,
      bestSplitBits = bestSplitBits,
      selectedBits = if (raw) rawBits else bestSplitBits,
      selectedRaw = raw,
      selectedK = if (raw) 0 else bestK
    )
  }

  private def driveCode(
      dut: RiceRawBlockOptionCostAnalyzer,
      code: BigInt,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.codes(0).poke(code.U)
    dut.io.in.bits.nCodes.poke(1.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
  }

  private def sendFrame(
      dut: RiceRawBlockOptionCostAnalyzer,
      reference: BigInt,
      residuals: Seq[BigInt],
      random: Option[Random] = None
  ): Unit = {
    val codes = reference +: residuals
    for ((code, index) <- codes.zipWithIndex) {
      random.foreach { rng =>
        while (rng.nextInt(4) == 0) {
          dut.io.in.valid.poke(false.B)
          dut.clock.step()
        }
      }
      driveCode(dut, code, index == 0, index == codes.size - 1)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
  }

  private def expectResult(
      dut: RiceRawBlockOptionCostAnalyzer,
      expected: Expected,
      random: Option[Random] = None
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 100) {
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100, "analyzer result timed out")

    val stalls = random.map(_.nextInt(8)).getOrElse(0)
    for (_ <- 0 until stalls) {
      dut.io.out.ready.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sampleCount.expect(expected.sampleCount.U)
      dut.io.out.bits.mappedCount.expect(expected.mappedCount.U)
      dut.io.out.bits.rawBits.expect(expected.rawBits.U)
      dut.io.out.bits.bestSplitBits.expect(expected.bestSplitBits.U)
      dut.io.out.bits.selectedBits.expect(expected.selectedBits.U)
      dut.io.out.bits.selectedRaw.expect(expected.selectedRaw.B)
      dut.io.out.bits.selectedK.expect(expected.selectedK.U)
      dut.clock.step()
    }

    dut.io.out.valid.expect(true.B)
    dut.io.out.bits.sampleCount.expect(expected.sampleCount.U)
    dut.io.out.bits.mappedCount.expect(expected.mappedCount.U)
    dut.io.out.bits.rawBits.expect(expected.rawBits.U)
    dut.io.out.bits.bestSplitBits.expect(expected.bestSplitBits.U)
    dut.io.out.bits.selectedBits.expect(expected.selectedBits.U)
    dut.io.out.bits.selectedRaw.expect(expected.selectedRaw.B)
    dut.io.out.bits.selectedK.expect(expected.selectedK.U)
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
  }

  it should "match the frozen UInt16 k=0..13 vectors and raw tie exactly" in {
    test(new RiceRawBlockOptionCostAnalyzer(16, 64, 13, 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val splitVectors = Vector(
        0, 3, 7, 15, 31, 63, 127, 255,
        511, 1023, 2047, 4095, 8191, 16383
      )
      splitVectors.zipWithIndex.foreach { case (value, expectedK) =>
        val residuals = Vector.fill(63)(BigInt(value))
        val expected = oracle(residuals, 16, 13, 4)
        assert(!expected.selectedRaw && expected.selectedK == expectedK)
        sendFrame(dut, reference = 12345, residuals)
        expectResult(dut, expected)
      }

      val tieResiduals = Vector.fill(63)(BigInt(16384))
      val tie = oracle(tieResiduals, 16, 13, 4)
      assert(tie.rawBits == 1028 && tie.rawBits == tie.bestSplitBits)
      assert(tie.selectedRaw && tie.selectedK == 0)
      sendFrame(dut, reference = 65535, tieResiduals)
      expectResult(dut, tie)
    }
  }

  it should "exhaust repeated UInt8 values and match randomized bounded blocks" in {
    val random = new Random(0x1210813L)
    test(new RiceRawBlockOptionCostAnalyzer(8, 8, 5, 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      for (value <- 0 until 256) {
        val residuals = Vector.fill(7)(BigInt(value))
        sendFrame(dut, reference = value ^ 0x55, residuals)
        expectResult(dut, oracle(residuals, 8, 5, 4))
      }

      for (_ <- 0 until 300) {
        val residuals = Vector.fill(random.nextInt(8))(
          BigInt(random.nextInt(256)))
        sendFrame(
          dut,
          reference = BigInt(random.nextInt(256)),
          residuals,
          Some(random)
        )
        expectResult(dut, oracle(residuals, 8, 5, 4), Some(random))
      }
    }
  }

  it should "report malformed and over-capacity blocks then recover cleanly" in {
    test(new RiceRawBlockOptionCostAnalyzer(8, 4, 5, 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      // Missing start on a self-contained malformed block.
      driveCode(dut, 7, start = false, end = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      // A fourth code without frameEnd exhausts capacity and enters drain.
      for (index <- 0 until 4) {
        driveCode(dut, index, start = index == 0, end = false)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()

      // Drain consumes through frameEnd without publishing a result.
      driveCode(dut, 99, start = false, end = true)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(false.B)

      val residuals = Vector[BigInt](0, 3, 7)
      sendFrame(dut, reference = 42, residuals)
      expectResult(dut, oracle(residuals, 8, 5, 4))

      // Zero active codes is also a recoverable protocol violation.
      driveCode(dut, 0, start = true, end = true)
      dut.io.in.bits.nCodes.poke(0.U)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
    }
  }

  it should "reject unsupported elaboration parameters" in {
    assertThrows[IllegalArgumentException](
      new RiceRawBlockOptionCostAnalyzer(1, 64, 0, 4))
    assertThrows[IllegalArgumentException](
      new RiceRawBlockOptionCostAnalyzer(16, 0, 13, 4))
    assertThrows[IllegalArgumentException](
      new RiceRawBlockOptionCostAnalyzer(16, 64, 16, 4))
    assertThrows[IllegalArgumentException](
      new RiceRawBlockOptionCostAnalyzer(16, 64, 13, 0))
  }
}
