/*
 * ReMoZ | sz3 | Sz3InterpolationSchedulerSpec
 *
 * - Match every reference visit around level and block boundaries.
 * - Reject zero and over-capacity counts then recover.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{StreamStatus, Sz3InterpolationKind}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Independent-model coverage for levels, 32-stride blocks, edges, and stalls. */
class Sz3InterpolationSchedulerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3InterpolationScheduler"

  final case class ExpectedVisit(
      current: Int,
      first: Int,
      second: Int,
      kind: Int,
      level: Int,
      stride: Int
  )

  private def ceilLog2(value: Int): Int =
    if (value <= 1) 0 else 32 - Integer.numberOfLeadingZeros(value - 1)

  /** Literal translation of the anchor-free interp_id=0 reference traversal. */
  private def referenceVisits(sampleCount: Int): Seq[ExpectedVisit] = {
    val visits = ArrayBuffer(
      ExpectedVisit(0, 0, 0, Sz3InterpolationKind.Zero.litValue.toInt, 0, 0)
    )
    val maximumLevel = ceilLog2(sampleCount)
    for (level <- maximumLevel to 1 by -1) {
      val stride = 1 << (level - 1)
      val blockSpan = 32 * stride
      val blockCount = (sampleCount - 1) / blockSpan + 1
      for (block <- 0 until blockCount) {
        val begin = block * blockSpan
        val end = math.min(begin + blockSpan, sampleCount - 1)
        val points = (end - begin) / stride + 1

        var point = 1
        while (point + 1 < points) {
          val current = begin + point * stride
          visits += ExpectedVisit(
            current,
            current - stride,
            current + stride,
            Sz3InterpolationKind.Linear.litValue.toInt,
            level,
            stride
          )
          point += 2
        }
        if (points % 2 == 0) {
          val current = begin + (points - 1) * stride
          if (points < 4) {
            visits += ExpectedVisit(
              current,
              current - stride,
              0,
              Sz3InterpolationKind.CopyLeft.litValue.toInt,
              level,
              stride
            )
          } else {
            visits += ExpectedVisit(
              current,
              current - 3 * stride,
              current - stride,
              Sz3InterpolationKind.LinearExtrapolate.litValue.toInt,
              level,
              stride
            )
          }
        }
      }
    }
    assert(visits.size == sampleCount,
      s"reference traversal visited ${visits.size} of $sampleCount samples")
    visits.toSeq
  }

  it should "match every reference visit around level and block boundaries" in {
    test(new Sz3InterpolationScheduler(maxSamples = 128)) { dut =>
      val counts = Seq(1, 2, 3, 4, 5, 31, 32, 33, 63, 64, 65, 66, 67,
        95, 96, 97, 127, 128)
      val random = new Random(0x5335)

      dut.io.cfg.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      counts.zipWithIndex.foreach { case (sampleCount, frameIndex) =>
        val expected = referenceVisits(sampleCount)
        dut.io.cfg.ready.expect(true.B)
        dut.io.cfg.bits.frameId.poke((60 + frameIndex).U)
        dut.io.cfg.bits.sampleCount.poke(sampleCount.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        var received = 0
        var cycles = 0
        while (received < expected.size && cycles < 10000) {
          dut.io.out.ready.poke(random.nextBoolean().B)
          if (dut.io.out.valid.peek().litToBoolean) {
            val visit = expected(received)
            dut.io.out.bits.frameId.expect((60 + frameIndex).U)
            dut.io.out.bits.visitOrdinal.expect(received.U)
            dut.io.out.bits.currentIndex.expect(visit.current.U)
            dut.io.out.bits.firstIndex.expect(visit.first.U)
            dut.io.out.bits.secondIndex.expect(visit.second.U)
            assert(dut.io.out.bits.kind.peek().litValue == visit.kind,
              s"unexpected interpolation kind at ordinal $received")
            dut.io.out.bits.level.expect(visit.level.U)
            dut.io.out.bits.stride.expect(visit.stride.U)
            dut.io.out.bits.frameStart.expect((received == 0).B)
            dut.io.out.bits.frameEnd.expect((received == expected.size - 1).B)
          }
          val fire =
            dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
          dut.clock.step()
          if (fire) received += 1
          cycles += 1
        }

        assert(cycles < 10000)
        assert(received == expected.size)
        dut.io.cfg.ready.expect(true.B)
        dut.io.error.valid.expect(false.B)
      }
    }
  }

  it should "reject zero and over-capacity counts then recover" in {
    test(new Sz3InterpolationScheduler(maxSamples = 128)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.frameId.poke(90.U)
      dut.io.cfg.bits.sampleCount.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      dut.io.cfg.bits.sampleCount.poke(129.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(91.U)
      dut.io.cfg.bits.sampleCount.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.currentIndex.expect(0.U)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.currentIndex.expect(1.U)
      dut.io.out.bits.kind.expect(Sz3InterpolationKind.CopyLeft)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "visit the complete 4096-sample anchor-free extent exactly once" in {
    test(new Sz3InterpolationScheduler(maxSamples = 4096)) { dut =>
      dut.clock.setTimeout(0)
      val expected = referenceVisits(4096)
      dut.io.cfg.bits.frameId.poke(92.U)
      dut.io.cfg.bits.sampleCount.poke(4096.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      expected.zipWithIndex.foreach { case (visit, ordinal) =>
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.visitOrdinal.expect(ordinal.U)
        dut.io.out.bits.currentIndex.expect(visit.current.U)
        dut.io.out.bits.firstIndex.expect(visit.first.U)
        dut.io.out.bits.secondIndex.expect(visit.second.U)
        assert(dut.io.out.bits.kind.peek().litValue == visit.kind)
        dut.io.out.bits.level.expect(visit.level.U)
        dut.io.out.bits.stride.expect(visit.stride.U)
        dut.io.out.bits.frameStart.expect((ordinal == 0).B)
        dut.io.out.bits.frameEnd.expect((ordinal == expected.size - 1).B)
        dut.clock.step()
      }
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
