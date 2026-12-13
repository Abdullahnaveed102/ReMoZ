/*
 * ReMoZ | sz3 | Sz3TraversalBufferRoundTripSpec
 *
 * - Serialize visit reads and feedback writes under independent stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of the exact traversal source and serialized buffer. */
class Sz3TraversalBufferHarness(
    val maxSamples: Int = 128,
    val useSynchronousReconstructedBuffer: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val schedulerCfg = Flipped(Decoupled(new Sz3InterpolationConfig(maxSamples)))
    val bufferCfg =
      Flipped(Decoupled(new Sz3ReconstructedBufferConfig(maxSamples)))
    val load = Flipped(Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val operands = Decoupled(new Sz3InterpolationOperands(maxSamples))
    val write = Flipped(Decoupled(new Sz3ReconstructedWrite(maxSamples)))
    val schedulerError = Valid(StreamStatus())
    val bufferError = Valid(StreamStatus())
  })

  val scheduler = Module(new Sz3InterpolationScheduler(maxSamples))
  val buffer = Module(new Sz3ReconstructedValueBufferSelectable(
    maxSamples,
    useSynchronousMemory =
      useSynchronousReconstructedBuffer
  ))
  buffer.abortCurrent := false.B

  scheduler.io.cfg <> io.schedulerCfg
  buffer.io.cfg <> io.bufferCfg
  buffer.io.load <> io.load
  buffer.io.visit <> scheduler.io.out
  io.operands <> buffer.io.operands
  buffer.io.orderedOut.ready := false.B
  buffer.io.write <> io.write
  io.schedulerError := scheduler.io.error
  io.bufferError := buffer.io.error
}

/**
  * Verifies that every neighbour read sees the most recent reconstructed write
  * over repeated frames and across the 32-stride block boundary.
  */
class Sz3TraversalBufferRoundTripSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the SZ3 scheduler/reconstructed-buffer composition"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  it should "serialize visit reads and feedback writes under independent stalls" in {
    Seq(false, true).foreach { useSynchronousMemory =>
      test(new Sz3TraversalBufferHarness(
        maxSamples = 128,
        useSynchronousReconstructedBuffer =
          useSynchronousMemory
      )) { dut =>
      val random = new Random(0x5336)
      val counts = Seq(1, 9, 66)

      dut.io.schedulerCfg.valid.poke(false.B)
      dut.io.bufferCfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)

      counts.zipWithIndex.foreach { case (sampleCount, frameIndex) =>
        val frameId = 80 + frameIndex
        val source = Array.tabulate(sampleCount)(index => 1000 + frameIndex * 200 + index)
        val reconstructed = source.map(identity)

        var readyCycles = 0
        while (!dut.io.bufferCfg.ready.peek().litToBoolean &&
            readyCycles < 256) {
          dut.clock.step()
          readyCycles += 1
        }
        assert(readyCycles < 256)
        dut.io.schedulerCfg.ready.expect(true.B)
        dut.io.bufferCfg.ready.expect(true.B)
        dut.io.schedulerCfg.bits.frameId.poke(frameId.U)
        dut.io.schedulerCfg.bits.sampleCount.poke(sampleCount.U)
        dut.io.bufferCfg.bits.frameId.poke(frameId.U)
        dut.io.bufferCfg.bits.sampleCount.poke(sampleCount.U)
        dut.io.bufferCfg.bits.preloadSource.poke(true.B)
        dut.io.schedulerCfg.valid.poke(true.B)
        dut.io.bufferCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.schedulerCfg.valid.poke(false.B)
        dut.io.bufferCfg.valid.poke(false.B)

        var loadIndex = 0
        var loadHolding = false
        var loadCycles = 0
        while (loadIndex < sampleCount && loadCycles < 5000) {
          if (!loadHolding && random.nextBoolean()) loadHolding = true
          if (loadHolding) {
            dut.io.load.bits.samples(0).poke(bits(source(loadIndex)).U)
            dut.io.load.bits.nSamples.poke(1.U)
            dut.io.load.bits.frameStart.poke((loadIndex == 0).B)
            dut.io.load.bits.frameEnd.poke((loadIndex == sampleCount - 1).B)
            dut.io.load.valid.poke(true.B)
          } else {
            dut.io.load.valid.poke(false.B)
          }
          val fire =
            dut.io.load.valid.peek().litToBoolean && dut.io.load.ready.peek().litToBoolean
          dut.clock.step()
          if (fire) {
            loadIndex += 1
            loadHolding = false
          }
          loadCycles += 1
        }
        assert(loadIndex == sampleCount)
        dut.io.load.valid.poke(false.B)

        var completedWrites = 0
        var writeHolding = false
        var pendingIndex = 0
        var pendingValue = 0
        var pendingStart = false
        var pendingEnd = false
        var cycles = 0

        while (completedWrites < sampleCount && cycles < 20000) {
          dut.io.operands.ready.poke(random.nextBoolean().B)

          if (writeHolding) {
            dut.io.write.bits.frameId.poke(frameId.U)
            dut.io.write.bits.sampleIndex.poke(pendingIndex.U)
            dut.io.write.bits.value.poke(bits(pendingValue).U)
            dut.io.write.bits.frameStart.poke(pendingStart.B)
            dut.io.write.bits.frameEnd.poke(pendingEnd.B)
            dut.io.write.valid.poke(true.B)
          } else {
            dut.io.write.valid.poke(false.B)
          }

          val operandsFire =
            dut.io.operands.valid.peek().litToBoolean &&
              dut.io.operands.ready.peek().litToBoolean
          if (operandsFire) {
            val ordinal = dut.io.operands.bits.visit.visitOrdinal.peek().litValue.toInt
            val current = dut.io.operands.bits.visit.currentIndex.peek().litValue.toInt
            val first = dut.io.operands.bits.visit.firstIndex.peek().litValue.toInt
            val second = dut.io.operands.bits.visit.secondIndex.peek().litValue.toInt
            val kind = dut.io.operands.bits.visit.kind.peek().litValue

            assert(ordinal == completedWrites)
            dut.io.operands.bits.originalValue.expect(bits(source(current)).U)
            if (kind == Sz3InterpolationKind.Zero.litValue) {
              dut.io.operands.bits.firstValue.expect(0.U)
              dut.io.operands.bits.secondValue.expect(0.U)
            } else {
              dut.io.operands.bits.firstValue.expect(bits(reconstructed(first)).U)
              if (kind == Sz3InterpolationKind.Linear.litValue ||
                  kind == Sz3InterpolationKind.LinearExtrapolate.litValue) {
                dut.io.operands.bits.secondValue.expect(bits(reconstructed(second)).U)
              } else {
                dut.io.operands.bits.secondValue.expect(0.U)
              }
            }

            pendingIndex = current
            pendingValue = source(current) + ordinal + 1
            pendingStart = ordinal == 0
            pendingEnd = ordinal == sampleCount - 1
            writeHolding = true
          }

          val writeFire =
            dut.io.write.valid.peek().litToBoolean && dut.io.write.ready.peek().litToBoolean
          dut.clock.step()
          if (writeFire) {
            reconstructed(pendingIndex) = pendingValue
            completedWrites += 1
            writeHolding = false
          }
          cycles += 1
        }

        assert(cycles < 20000)
        assert(completedWrites == sampleCount)
        dut.io.write.valid.poke(false.B)
        dut.io.schedulerCfg.ready.expect(true.B)
        dut.io.bufferCfg.ready.expect(true.B)
        dut.io.schedulerError.valid.expect(false.B)
        dut.io.bufferError.valid.expect(false.B)
      }
    }
  }
  }
}
