/*
 * ReMoZ | coding | BoundedSparseSymbolHistogramPipelinedSpec
 *
 * - Produce the baseline canonical record at an exact II of two.
 * - Preserve immediate capacity and marker errors then recover.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Verifies the canonical record, exact II=2 reservation, stalls, errors, and
  * repeated-frame recovery of the two-phase sparse histogram candidate.
  */
class BoundedSparseSymbolHistogramPipelinedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseSymbolHistogramPipelined"

  private def initialize(
      dut: BoundedSparseSymbolHistogramPipelined
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def offerConfig(
      dut: BoundedSparseSymbolHistogramPipelined,
      frameId: Int,
      count: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(count.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendFrame(
      dut: BoundedSparseSymbolHistogramPipelined,
      values: Seq[Int]
  ): Seq[Int] = {
    val fireCycles = ArrayBuffer.empty[Int]
    var cycle = 0
    var index = 0
    while (index < values.size) {
      dut.io.in.bits.symbol.poke(values(index).U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(false.B)
      if (dut.io.in.ready.peek().litToBoolean) {
        fireCycles += cycle
        index += 1
      }
      dut.clock.step()
      cycle += 1
    }
    dut.io.in.valid.poke(false.B)
    fireCycles.toSeq
  }

  private def expectedEntries(
      values: Seq[Int]
  ): Seq[(Int, Int)] =
    values.groupBy(identity).toSeq
      .map { case (symbol, occurrences) =>
        (symbol, occurrences.size)
      }
      .sortBy(_._1)

  private def verifyRecord(
      dut: BoundedSparseSymbolHistogramPipelined,
      frameId: Int,
      values: Seq[Int]
  ): Unit = {
    val expected = expectedEntries(values)
    dut.io.out.bits.frameId.expect(frameId.U)
    dut.io.out.bits.symbolCount.expect(values.size.U)
    dut.io.out.bits.entryCount.expect(expected.size.U)
    for (index <- 0 until dut.maxEntries) {
      val (symbol, frequency) =
        if (index < expected.size) expected(index) else (0, 0)
      dut.io.out.bits.entries(index).symbol.expect(symbol.U)
      dut.io.out.bits.entries(index).frequency.expect(frequency.U)
    }
  }

  it should "produce the baseline canonical record at an exact II of two" in {
    test(new BoundedSparseSymbolHistogramPipelined(16, 16, 4)) { dut =>
      val values = Seq(32768, 0, 65535, 32768, 0, 32768)
      initialize(dut)
      offerConfig(dut, frameId = 4, count = values.size)

      val fireCycles = sendFrame(dut, values)
      assert(fireCycles.sliding(2).forall {
        case Seq(left, right) => right - left == 2
        case _ => true
      })

      var commitCycles = 0
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        commitCycles += 1
      }
      assert(commitCycles == 1)
      verifyRecord(dut, frameId = 4, values)

      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        verifyRecord(dut, frameId = 4, values)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "preserve immediate capacity and marker errors then recover" in {
    test(new BoundedSparseSymbolHistogramPipelined(16, 8, 3)) { dut =>
      initialize(dut)

      offerConfig(dut, frameId = 5, count = 4)
      val values = Seq(30, 10, 20, 40)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.in.bits.symbol.poke(value.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        if (index == values.size - 1) {
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
        } else {
          dut.io.error.valid.expect(false.B)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)

      offerConfig(dut, frameId = 6, count = 2)
      dut.io.in.bits.symbol.poke(9.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      val recovery = Seq(7, 7)
      offerConfig(dut, frameId = 7, count = recovery.size)
      sendFrame(dut, recovery)
      while (!dut.io.out.valid.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      verifyRecord(dut, frameId = 7, recovery)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "match a software oracle across randomized frames and stalls" in {
    test(new BoundedSparseSymbolHistogramPipelined(16, 32, 8)) { dut =>
      val random = new Random(0x48535432)
      dut.clock.setTimeout(20000)
      initialize(dut)

      for (frame <- 0 until 20) {
        val count = 1 + random.nextInt(32)
        val distinct = 1 + random.nextInt(math.min(8, count))
        val symbols = scala.collection.mutable.Set.empty[Int]
        while (symbols.size < distinct) {
          symbols += random.nextInt(65536)
        }
        val alphabet = symbols.toSeq
        val values = Seq.fill(count) {
          alphabet(random.nextInt(alphabet.size))
        }

        offerConfig(dut, frameId = 100 + frame, count = values.size)
        values.zipWithIndex.foreach { case (value, index) =>
          for (_ <- 0 until random.nextInt(3)) {
            dut.io.in.valid.poke(false.B)
            dut.clock.step()
          }
          dut.io.in.bits.symbol.poke(value.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
        }

        while (!dut.io.out.valid.peek().litToBoolean) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
        }
        for (_ <- 0 until random.nextInt(5)) {
          verifyRecord(dut, 100 + frame, values)
          dut.clock.step()
        }
        verifyRecord(dut, 100 + frame, values)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }
}
