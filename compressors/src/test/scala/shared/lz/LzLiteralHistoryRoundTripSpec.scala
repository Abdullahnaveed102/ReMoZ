/*
 * ReMoZ | shared / lz | LzLiteralHistoryRoundTripSpec
 *
 * - Round-trip full and partial literal runs across repeated frames.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Small composition wrapper proving the literal-token and history contracts align. */
class LzLiteralHistoryHarness(maxLiteralBytes: Int, historyBytes: Int) extends Module {
  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val out    = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
    val error  = Valid(StreamStatus())
  })

  val literals = Module(new LzLiteralRunPacker(maxLiteralBytes))
  val history = Module(new LzHistoryReplay(maxLiteralBytes, historyBytes))
  literals.io.in <> io.in
  history.io.in <> literals.io.out
  history.io.cfg <> io.cfg
  io.out <> history.io.out
  io.result <> history.io.result
  io.error := literals.io.error
}

/** End-to-end repeated-frame and randomized-backpressure coverage. */
class LzLiteralHistoryRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the shared LZ literal/history slice"

  private def runFrame(
      dut: LzLiteralHistoryHarness,
      frameId: Int,
      bytes: Seq[Int],
      maxLiteralBytes: Int
  ): Seq[Int] = {
    val tokenCount = (bytes.size + maxLiteralBytes - 1) / maxLiteralBytes
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(tokenCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(bytes.size.U)
    dut.io.cfg.bits.elementBits.poke(8.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val random = new Random(0x4c5a5254L + frameId)
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var done = false
    var cycles = 0
    dut.io.result.ready.poke(true.B)
    while (!done && cycles < 1000) {
      if (sent < bytes.size) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(bytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == bytes.size - 1).B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        observed += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.status.expect(StreamStatus.Success)
        done = true
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(done && sent == bytes.size && cycles < 1000)
    observed.toSeq
  }

  it should "round-trip full and partial literal runs across repeated frames" in {
    val maxLiteralBytes = 8
    test(new LzLiteralHistoryHarness(maxLiteralBytes, historyBytes = 64)) { dut =>
      Seq(
        Seq(1),
        (0 until 9).map(index => (index * 17) & 0xff),
        (0 until 23).map(index => (index * index + 3) & 0xff)
      ).zipWithIndex.foreach { case (frame, index) =>
        assert(runFrame(dut, index + 10, frame, maxLiteralBytes) == frame)
      }
    }
  }
}
