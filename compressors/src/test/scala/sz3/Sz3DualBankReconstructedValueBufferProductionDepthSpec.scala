/*
 * ReMoZ | sz3 | Sz3DualBankReconstructedValueBufferProductionDepthSpec
 *
 * - Retain a complete frame while the other explicit bank computes.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{
  VerilatorBackendAnnotation,
  VerilatorFlags
}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Full-capacity qualification of the selected explicit ping-pong value store. */
class Sz3DualBankReconstructedValueBufferProductionDepthSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production-depth SZ3 dual-bank reconstructed-value store"

  private val Capacity = 4096

  private def initialize(
      dut: Sz3DualBankReconstructedValueBuffer
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.load.valid.poke(false.B)
    dut.io.visit.valid.poke(false.B)
    dut.io.operands.ready.poke(false.B)
    dut.io.write.valid.poke(false.B)
    dut.io.orderedOut.ready.poke(false.B)
    dut.abortCurrent.poke(false.B)
  }

  private def configure(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      count: Int
  ): Unit = {
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < Capacity + 32) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < Capacity + 32, "configuration timed out")
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(count.U)
    dut.io.cfg.bits.preloadSource.poke(false.B)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def reconstructFrame(
      dut: Sz3DualBankReconstructedValueBuffer,
      frameId: Int,
      values: Seq[Int]
  ): Unit = {
    values.indices.foreach { ordinal =>
      dut.io.visit.bits.frameId.poke(frameId.U)
      dut.io.visit.bits.visitOrdinal.poke(ordinal.U)
      dut.io.visit.bits.currentIndex.poke(ordinal.U)
      dut.io.visit.bits.firstIndex.poke(0.U)
      dut.io.visit.bits.secondIndex.poke(0.U)
      dut.io.visit.bits.kind.poke(
        (if (ordinal == 0) Sz3InterpolationKind.Zero
         else Sz3InterpolationKind.CopyLeft))
      dut.io.visit.bits.level.poke((if (ordinal == 0) 0 else 1).U)
      dut.io.visit.bits.stride.poke((if (ordinal == 0) 0 else 1).U)
      dut.io.visit.bits.frameStart.poke((ordinal == 0).B)
      dut.io.visit.bits.frameEnd.poke((ordinal == values.size - 1).B)
      dut.io.visit.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.visit.ready.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 32, s"visit $ordinal timed out")
      dut.clock.step()
      dut.io.visit.valid.poke(false.B)

      cycles = 0
      while (!dut.io.operands.valid.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 32, s"operand $ordinal timed out")
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)

      dut.io.write.bits.frameId.poke(frameId.U)
      dut.io.write.bits.sampleIndex.poke(ordinal.U)
      dut.io.write.bits.value.poke(values(ordinal).U)
      dut.io.write.bits.frameStart.poke((ordinal == 0).B)
      dut.io.write.bits.frameEnd.poke((ordinal == values.size - 1).B)
      dut.io.write.valid.poke(true.B)
      cycles = 0
      while (!dut.io.write.ready.peek().litToBoolean && cycles < 32) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 32, s"write $ordinal timed out")
      dut.clock.step()
      dut.io.write.valid.poke(false.B)
    }
  }

  it should "retain a complete frame while the other explicit bank computes" in {
    test(new Sz3DualBankReconstructedValueBuffer(
      maxSamples = Capacity,
      useEpochValidity = true,
      useExplicitBlockRamValues = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initialize(dut)

      var initializationCycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean &&
          initializationCycles < Capacity + 16) {
        dut.clock.step()
        initializationCycles += 1
      }
      assert(initializationCycles >= Capacity)
      assert(initializationCycles < Capacity + 16)

      val first = Seq.tabulate(Capacity)(index =>
        (index * 65537) ^ 0x5a5a1234)
      val second = Seq(0x10203040, 0x50607080, 0x7ffffffe)

      configure(dut, frameId = 340, count = first.size)
      reconstructFrame(dut, frameId = 340, first)

      var cycles = 0
      while (!(dut.io.cfg.ready.peek().litToBoolean &&
          dut.io.orderedOut.valid.peek().litToBoolean) && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.orderedOut.bits.samples(0).expect(first.head.U)

      // The full older frame remains stalled in one bank while the other bank
      // reconstructs and queues its successor.
      configure(dut, frameId = 341, count = second.size)
      reconstructFrame(dut, frameId = 341, second)
      dut.io.cfg.ready.expect(false.B)

      val expected = first ++ second
      dut.io.orderedOut.ready.poke(true.B)
      var received = 0
      cycles = 0
      while (received < expected.size && cycles < expected.size + 64) {
        if (dut.io.orderedOut.valid.peek().litToBoolean) {
          dut.io.orderedOut.bits.samples(0).expect(expected(received).U)
          dut.io.orderedOut.bits.frameStart.expect(
            (received == 0 || received == first.size).B)
          dut.io.orderedOut.bits.frameEnd.expect(
            (received == first.size - 1 ||
              received == expected.size - 1).B)
          received += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(received == expected.size)
      dut.io.error.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
