/*
 * ReMoZ | sz3 | Sz3TwoPassEntropyControllerSpec
 *
 * - Build both artifacts before replaying shared storage.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies atomic collection, independent artifact stalls, and exact replay. */
class Sz3TwoPassEntropyControllerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3TwoPassEntropyController"

  it should "build both artifacts before replaying shared storage" in {
    Seq(false, true).foreach { useExplicitStorage =>
    test(new Sz3TwoPassEntropyController(
      32,
      8,
      8,
      useExplicitBlockRamSymbolReplayStorage = useExplicitStorage
    )).withAnnotations(
      if (useExplicitStorage)
        Seq(VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0")))
      else Seq.empty
    ) { dut =>
      val random = new Random(0x523250)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.codebook.ready.poke(false.B)
      dut.io.tree.ready.poke(false.B)
      dut.io.replay.ready.poke(false.B)

      def runFrame(frameId: Int, values: Seq[Int]): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(values.size.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.busy.expect(true.B)

        values.zipWithIndex.foreach { case (value, index) =>
          dut.io.in.bits.quantIndex.poke(value.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
          }
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)

        var acceptedCodebook = false
        var acceptedTree = false
        val observed = ArrayBuffer.empty[Int]
        var cycles = 0
        while ((observed.size < values.size ||
            !acceptedCodebook || !acceptedTree) && cycles < 2000) {
          val codebookReady =
            !acceptedCodebook && cycles > 3 && random.nextBoolean()
          val treeReady =
            !acceptedTree && cycles > 7 && random.nextBoolean()
          val replayReady = random.nextBoolean()
          dut.io.codebook.ready.poke(codebookReady.B)
          dut.io.tree.ready.poke(treeReady.B)
          dut.io.replay.ready.poke(replayReady.B)
          dut.io.error.valid.expect(false.B)

          if (dut.io.codebook.valid.peek().litToBoolean) {
            dut.io.codebook.bits.frameId.expect(frameId.U)
            dut.io.codebook.bits.symbolCount.expect(values.size.U)
          }
          if (dut.io.tree.valid.peek().litToBoolean) {
            dut.io.tree.bits.frameId.expect(frameId.U)
            dut.io.tree.bits.symbolCount.expect(values.size.U)
          }
          if (dut.io.codebook.valid.peek().litToBoolean &&
              codebookReady) {
            acceptedCodebook = true
          }
          if (dut.io.tree.valid.peek().litToBoolean && treeReady) {
            acceptedTree = true
          }
          if (dut.io.replay.valid.peek().litToBoolean && replayReady) {
            dut.io.replay.bits.frameStart.expect(observed.isEmpty.B)
            dut.io.replay.bits.frameEnd.expect(
              (observed.size == values.size - 1).B
            )
            observed +=
              dut.io.replay.bits.quantIndex.peek().litValue.toInt
          }
          // No replay byte may escape before both artifacts are consumed.
          if (!acceptedCodebook || !acceptedTree) {
            dut.io.replay.valid.expect(false.B)
          }
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 2000)
        assert(observed.toSeq == values)
        dut.io.busy.expect(false.B)
        dut.io.codebook.ready.poke(false.B)
        dut.io.tree.ready.poke(false.B)
        dut.io.replay.ready.poke(false.B)
      }

      dut.io.cfg.bits.frameId.poke(0.U)
      dut.io.cfg.bits.symbolCount.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(modularhwcomp.protocol.StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.busy.expect(false.B)

      // More distinct values than code-entry slots is a runtime capacity
      // failure. The controller must reset both histogram and shared storage.
      dut.io.cfg.bits.frameId.poke(7.U)
      dut.io.cfg.bits.symbolCount.poke(9.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      (0 until 9).foreach { index =>
        dut.io.in.bits.quantIndex.poke((index * 4096).U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == 8).B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        if (index == 8) {
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(
            modularhwcomp.protocol.StreamStatus.CapacityExceeded)
        } else {
          dut.io.error.valid.expect(false.B)
        }
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      dut.io.busy.expect(false.B)

      // Both clean frames below prove post-capacity-error recovery as well as
      // ordinary changing-frame reuse.
      runFrame(1, Seq(0, 32768, 0, 65535, 32768, 0, 42, 65535))
      runFrame(2, Seq.fill(12)(104))
      runFrame(3, Seq.tabulate(32)(index => Seq(0, 7, 104, 32768)(index % 4)))
    }
  }
  }
}
