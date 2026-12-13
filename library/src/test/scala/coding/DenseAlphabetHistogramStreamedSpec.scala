/*
 * ReMoZ | coding | DenseAlphabetHistogramStreamedSpec
 *
 * - Count at one-symbol initiation interval and emit sorted nonzeros.
 * - Reject malformed frame markers and return to configuration.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the dense counter bank to the reusable streamed sparse contract. */
class DenseAlphabetHistogramStreamedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "DenseAlphabetHistogramStreamed"

  private def initialize(dut: DenseAlphabetHistogramStreamed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.summary.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.clock.step()
  }

  private def configure(
      dut: DenseAlphabetHistogramStreamed,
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

  private def send(
      dut: DenseAlphabetHistogramStreamed,
      symbol: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.symbol.poke(symbol.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) {
      dut.clock.step()
    }
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "count at one-symbol initiation interval and emit sorted nonzeros" in {
    test(new DenseAlphabetHistogramStreamed(
      symbolBits = 3,
      maxFrameSymbols = 32,
      alphabetSize = 8
    )) { dut =>
      initialize(dut)
      val symbols = Vector(7, 1, 7, 0, 3, 1, 7)
      configure(dut, frameId = 19, count = symbols.length)
      symbols.zipWithIndex.foreach { case (symbol, index) =>
        send(
          dut,
          symbol,
          start = index == 0,
          end = index == symbols.length - 1
        )
      }

      while (!dut.io.summary.valid.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.io.summary.bits.frameId.expect(19.U)
      dut.io.summary.bits.symbolCount.expect(symbols.length.U)
      dut.io.summary.bits.entryCount.expect(4.U)
      dut.io.summary.bits.symbolOffset.expect(0.U)
      dut.io.summary.bits.stateNum.expect(9.U)

      // The narrow summary must remain stable until explicitly accepted.
      dut.clock.step(3)
      dut.io.summary.bits.entryCount.expect(4.U)
      dut.io.summary.ready.poke(true.B)
      dut.clock.step()
      dut.io.summary.ready.poke(false.B)

      val expected = Vector(0 -> 1, 1 -> 2, 3 -> 1, 7 -> 3)
      val observed = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]
      var cycles = 0
      while (observed.length < expected.length && cycles < 64) {
        dut.io.out.ready.poke((cycles % 3 != 1).B)
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          val index = observed.length
          dut.io.out.bits.index.expect(index.U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect(
            (index == expected.length - 1).B
          )
          observed += ((
            dut.io.out.bits.entry.symbol.peek().litValue.toInt,
            dut.io.out.bits.entry.frequency.peek().litValue.toInt
          ))
        }
        dut.clock.step()
        cycles += 1
      }
      assert(observed.toVector == expected)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject malformed frame markers and return to configuration" in {
    test(new DenseAlphabetHistogramStreamed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      alphabetSize = 8
    )) { dut =>
      initialize(dut)
      configure(dut, frameId = 4, count = 2)
      send(dut, symbol = 2, start = false, end = false)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.ProtocolViolation
      )
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
  it should "cover the complete alphabet at capacity and clear between frames" in {
    test(new DenseAlphabetHistogramStreamed(
      symbolBits = 3,
      maxFrameSymbols = 32,
      alphabetSize = 8
    )) { dut =>
      initialize(dut)

      val frames = Seq(
        Vector.tabulate(32)(index => index % 8),
        Vector.fill(32)(5)
      )
      val expectedFrames = Seq(
        Vector.tabulate(8)(symbol => symbol -> 4),
        Vector(5 -> 32)
      )

      frames.zip(expectedFrames).zipWithIndex.foreach {
        case ((symbols, expected), frameIndex) =>
          configure(dut, frameId = 40 + frameIndex, count = symbols.length)
          symbols.zipWithIndex.foreach { case (symbol, index) =>
            send(
              dut,
              symbol,
              start = index == 0,
              end = index == symbols.length - 1
            )
          }

          while (!dut.io.summary.valid.peek().litToBoolean) {
            dut.clock.step()
          }
          dut.io.summary.bits.frameId.expect((40 + frameIndex).U)
          dut.io.summary.bits.entryCount.expect(expected.length.U)
          dut.io.summary.bits.symbolOffset.expect(expected.head._1.U)
          dut.io.summary.bits.stateNum.expect(
            (expected.last._1 - expected.head._1 + 2).U
          )
          dut.io.summary.ready.poke(true.B)
          dut.clock.step()
          dut.io.summary.ready.poke(false.B)

          val observed = scala.collection.mutable.ArrayBuffer.empty[(Int, Int)]
          var cycles = 0
          while (observed.length < expected.length && cycles < 128) {
            dut.io.out.ready.poke((cycles % 4 != 2).B)
            if (dut.io.out.valid.peek().litToBoolean &&
                dut.io.out.ready.peek().litToBoolean) {
              val index = observed.length
              dut.io.out.bits.index.expect(index.U)
              dut.io.out.bits.frameStart.expect((index == 0).B)
              dut.io.out.bits.frameEnd.expect((index == expected.length - 1).B)
              observed += ((
                dut.io.out.bits.entry.symbol.peek().litValue.toInt,
                dut.io.out.bits.entry.frequency.peek().litValue.toInt
              ))
            }
            dut.clock.step()
            cycles += 1
          }
          assert(observed.toVector == expected)
          dut.io.cfg.ready.expect(true.B)
          dut.io.error.valid.expect(false.B)
      }
    }
  }

  it should "reject zero and over-capacity configurations without becoming busy" in {
    test(new DenseAlphabetHistogramStreamed(
      symbolBits = 3,
      maxFrameSymbols = 16,
      alphabetSize = 8
    )) { dut =>
      initialize(dut)

      Seq(0, 17).zipWithIndex.foreach { case (count, index) =>
        dut.io.cfg.bits.frameId.poke((60 + index).U)
        dut.io.cfg.bits.symbolCount.poke(count.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(
          modularhwcomp.protocol.StreamStatus.UnsupportedConfig
        )
        dut.io.busy.expect(false.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }
    }
  }
}
