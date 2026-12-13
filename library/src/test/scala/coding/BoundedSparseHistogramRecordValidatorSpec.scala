/*
 * ReMoZ | coding | BoundedSparseHistogramRecordValidatorSpec
 *
 * - Publish an unchanged record after the fixed check latency.
 * - Reject every noncanonical field and recover cleanly.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Locks the iterative sparse-record validation boundary to its canonical
  * record, fixed check-latency, backpressure, error, and recovery contracts.
  */
class BoundedSparseHistogramRecordValidatorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedSparseHistogramRecordValidator"

  private def pokeRecord(
      dut: BoundedSparseHistogramRecordValidator,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      lanes: Seq[(Int, Int)]
  ): Unit = {
    require(lanes.size == dut.maxCodeEntries)
    dut.io.in.bits.frameId.poke(frameId.U)
    dut.io.in.bits.symbolCount.poke(symbolCount.U)
    dut.io.in.bits.entryCount.poke(entryCount.U)
    lanes.zipWithIndex.foreach { case ((symbol, frequency), index) =>
      dut.io.in.bits.entries(index).symbol.poke(symbol.U)
      dut.io.in.bits.entries(index).frequency.poke(frequency.U)
    }
  }

  private def sendRecord(
      dut: BoundedSparseHistogramRecordValidator,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      lanes: Seq[(Int, Int)]
  ): Unit = {
    pokeRecord(dut, frameId, symbolCount, entryCount, lanes)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def verifyRecord(
      dut: BoundedSparseHistogramRecordValidator,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int,
      lanes: Seq[(Int, Int)]
  ): Unit = {
    dut.io.out.bits.frameId.expect(frameId.U)
    dut.io.out.bits.symbolCount.expect(symbolCount.U)
    dut.io.out.bits.entryCount.expect(entryCount.U)
    lanes.zipWithIndex.foreach { case ((symbol, frequency), index) =>
      dut.io.out.bits.entries(index).symbol.expect(symbol.U)
      dut.io.out.bits.entries(index).frequency.expect(frequency.U)
    }
  }

  private def waitForAcceptedRecord(
      dut: BoundedSparseHistogramRecordValidator
  ): Int = {
    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean &&
        !dut.io.error.valid.peek().litToBoolean) {
      dut.clock.step()
      cycles += 1
    }
    cycles
  }

  it should "publish an unchanged record after the fixed check latency" in {
    test(new BoundedSparseHistogramRecordValidator(16, 16, 4)) { dut =>
      val lanes = Seq((3, 2), (200, 1), (65535, 3), (0, 0))
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      sendRecord(
        dut,
        frameId = 7,
        symbolCount = 6,
        entryCount = 3,
        lanes = lanes
      )
      dut.io.in.ready.expect(false.B)
      val cycles = waitForAcceptedRecord(dut)
      assert(cycles == 4)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)

      for (_ <- 0 until 4) {
        verifyRecord(dut, 7, 6, 3, lanes)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "reject every noncanonical field and recover cleanly" in {
    test(new BoundedSparseHistogramRecordValidator(16, 16, 4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      val malformed = Seq(
        (0, 2, Seq((1, 1), (2, 1), (0, 0), (0, 0))),
        (2, 2, Seq((9, 1), (8, 1), (0, 0), (0, 0))),
        (1, 1, Seq((9, 0), (0, 0), (0, 0), (0, 0))),
        (1, 1, Seq((9, 1), (5, 0), (0, 0), (0, 0))),
        (3, 2, Seq((9, 1), (10, 1), (0, 0), (0, 0)))
      )

      malformed.zipWithIndex.foreach {
        case ((symbolCount, entryCount, lanes), index) =>
          sendRecord(
            dut,
            frameId = 20 + index,
            symbolCount = symbolCount,
            entryCount = entryCount,
            lanes = lanes
          )
          val cycles = waitForAcceptedRecord(dut)
          assert(cycles == 4)
          dut.io.out.valid.expect(false.B)
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          dut.clock.step()
          dut.io.error.valid.expect(false.B)
          dut.io.in.ready.expect(true.B)
      }

      val valid = Seq((0, 1), (32768, 1), (65535, 1), (0, 0))
      sendRecord(
        dut,
        frameId = 30,
        symbolCount = 3,
        entryCount = 3,
        lanes = valid
      )
      assert(waitForAcceptedRecord(dut) == 4)
      dut.io.error.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      verifyRecord(dut, 30, 3, 3, valid)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "preserve randomized canonical records across repeated stalls" in {
    test(new BoundedSparseHistogramRecordValidator(16, 64, 8)) { dut =>
      val random = new Random(0x56414c49)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      for (frame <- 0 until 20) {
        val entryCount = 1 + random.nextInt(8)
        val symbols = scala.collection.mutable.Set.empty[Int]
        while (symbols.size < entryCount) {
          symbols += random.nextInt(65536)
        }
        val active = symbols.toSeq.sorted.map { symbol =>
          (symbol, 1 + random.nextInt(4))
        }
        val lanes = active ++ Seq.fill(8 - entryCount)((0, 0))
        val symbolCount = active.map(_._2).sum

        sendRecord(
          dut,
          frameId = 100 + frame,
          symbolCount = symbolCount,
          entryCount = entryCount,
          lanes = lanes
        )
        assert(waitForAcceptedRecord(dut) == 8)
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(true.B)

        for (_ <- 0 until random.nextInt(5)) {
          verifyRecord(
            dut,
            100 + frame,
            symbolCount,
            entryCount,
            lanes
          )
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
    }
  }
}
