/*
 * ReMoZ | sz3 | Sz3ReconstructedValueBufferSyncMemSpec
 *
 * - Serialize RAM reads and expose the latest reconstructed values.
 * - Reject invalid dependencies and recover for a decoder frame.
 */

package modularhwcomp.families.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Locks the synchronous-memory candidate to the baseline transaction,
  * backpressure, feedback-ordering, and recovery contract.
  */
class Sz3ReconstructedValueBufferSyncMemSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Sz3ReconstructedValueBufferSyncMem"

  private def configure(
      dut: Sz3ReconstructedValueBufferSyncMem,
      frameId: Int,
      count: Int,
      preload: Boolean
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.sampleCount.poke(count.U)
    dut.io.cfg.bits.preloadSource.poke(preload.B)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def load(
      dut: Sz3ReconstructedValueBufferSyncMem,
      values: Seq[Int]
  ): Unit = {
    values.zipWithIndex.foreach { case (value, index) =>
      dut.io.load.bits.samples(0).poke(value.U)
      dut.io.load.bits.nSamples.poke(1.U)
      dut.io.load.bits.frameStart.poke((index == 0).B)
      dut.io.load.bits.frameEnd.poke(
        (index == values.size - 1).B)
      dut.io.load.valid.poke(true.B)
      dut.io.load.ready.expect(true.B)
      dut.clock.step()
    }
    dut.io.load.valid.poke(false.B)
  }

  private def visit(
      dut: Sz3ReconstructedValueBufferSyncMem,
      frameId: Int,
      ordinal: Int,
      count: Int,
      current: Int,
      first: Int,
      second: Int,
      kind: Sz3InterpolationKind.Type
  ): Unit = {
    dut.io.visit.bits.frameId.poke(frameId.U)
    dut.io.visit.bits.visitOrdinal.poke(ordinal.U)
    dut.io.visit.bits.currentIndex.poke(current.U)
    dut.io.visit.bits.firstIndex.poke(first.U)
    dut.io.visit.bits.secondIndex.poke(second.U)
    dut.io.visit.bits.kind.poke(kind)
    dut.io.visit.bits.level.poke(
      (if (kind == Sz3InterpolationKind.Zero) 0 else 1).U)
    dut.io.visit.bits.stride.poke(
      (if (kind == Sz3InterpolationKind.Zero) 0 else 1).U)
    dut.io.visit.bits.frameStart.poke((ordinal == 0).B)
    dut.io.visit.bits.frameEnd.poke((ordinal == count - 1).B)
    dut.io.visit.valid.poke(true.B)
    dut.io.visit.ready.expect(true.B)
    dut.clock.step()
    dut.io.visit.valid.poke(false.B)
  }

  private def awaitOperands(
      dut: Sz3ReconstructedValueBufferSyncMem,
      limit: Int = 10
  ): Unit = {
    var cycles = 0
    while (!dut.io.operands.valid.peek().litToBoolean &&
        cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, "operand response timed out")
  }

  private def write(
      dut: Sz3ReconstructedValueBufferSyncMem,
      frameId: Int,
      ordinal: Int,
      count: Int,
      index: Int,
      value: Int
  ): Unit = {
    dut.io.write.bits.frameId.poke(frameId.U)
    dut.io.write.bits.sampleIndex.poke(index.U)
    dut.io.write.bits.value.poke(
      BigInt(value.toLong & 0xffffffffL).U
    )
    dut.io.write.bits.frameStart.poke((ordinal == 0).B)
    dut.io.write.bits.frameEnd.poke((ordinal == count - 1).B)
    dut.io.write.valid.poke(true.B)
    dut.io.write.ready.expect(true.B)
    dut.clock.step()
    dut.io.write.valid.poke(false.B)
  }

  it should "serialize RAM reads and expose the latest reconstructed values" in {
    test(new Sz3ReconstructedValueBufferSyncMem(maxSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      configure(dut, frameId = 80, count = 3, preload = true)
      load(dut, Seq(10, 20, 30))

      visit(
        dut, 80, 0, 3, current = 0, first = 0, second = 0,
        Sz3InterpolationKind.Zero)
      awaitOperands(dut)
      dut.io.operands.bits.originalValue.expect(10.U)
      dut.io.operands.bits.firstValue.expect(0.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.clock.step(2)
      dut.io.operands.valid.expect(true.B)
      dut.io.operands.bits.originalValue.expect(10.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 80, 0, 3, index = 0, value = 11)

      visit(
        dut, 80, 1, 3, current = 2, first = 0, second = 0,
        Sz3InterpolationKind.CopyLeft)
      awaitOperands(dut)
      dut.io.operands.bits.originalValue.expect(30.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 80, 1, 3, index = 2, value = 33)

      visit(
        dut, 80, 2, 3, current = 1, first = 0, second = 2,
        Sz3InterpolationKind.Linear)
      awaitOperands(dut)
      dut.io.operands.bits.originalValue.expect(20.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(33.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 80, 2, 3, index = 1, value = 22)

      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "reject invalid dependencies and recover for a decoder frame" in {
    test(new Sz3ReconstructedValueBufferSyncMem(maxSamples = 8)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(true.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      configure(dut, frameId = 81, count = 2, preload = false)
      visit(
        dut, 81, 0, 2, current = 1, first = 0, second = 1,
        Sz3InterpolationKind.Linear)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.operands.valid.expect(false.B)
      dut.clock.step()

      configure(dut, frameId = 82, count = 1, preload = false)
      visit(
        dut, 82, 0, 1, current = 0, first = 0, second = 0,
        Sz3InterpolationKind.Zero)
      dut.io.operands.valid.expect(true.B)
      dut.io.operands.bits.originalValue.expect(0.U)
      dut.io.operands.bits.firstValue.expect(0.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.clock.step()
      write(
        dut, 82, 0, 1, index = 0,
        value = 0x80000000L.toInt)

      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }


  it should "hold and drain a completed decoder frame from the feedback memory" in {
    test(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples = 8,
      enableOrderedDrain = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      configure(dut, frameId = 89, count = 1, preload = false)
      visit(
        dut, 89, 0, 1, current = 0, first = 0, second = 0,
        Sz3InterpolationKind.Zero)
      dut.io.operands.valid.expect(true.B)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 89, 0, 1, index = 0, value = 77)

      var cycles = 0
      while (!dut.io.orderedOut.valid.peek().litToBoolean &&
          cycles < 8) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 8)
      dut.io.orderedOut.valid.expect(true.B)
      dut.io.orderedOut.bits.samples(0).expect(77.U)
      dut.io.orderedOut.bits.nSamples.expect(1.U)
      dut.io.orderedOut.bits.frameStart.expect(true.B)
      dut.io.orderedOut.bits.frameEnd.expect(true.B)

      dut.clock.step(2)
      dut.io.orderedOut.valid.expect(true.B)
      dut.io.orderedOut.bits.samples(0).expect(77.U)

      dut.io.orderedOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "prefetch an ordered frame at one sample per cycle after a stall" in {
    test(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples = 8,
      enableOrderedDrain = true,
      enableOrderedDrainPrefetch = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      val values = Seq(10, 20, 30, 40)
      configure(dut, frameId = 92, count = values.size, preload = false)
      values.indices.foreach { index =>
        visit(
          dut,
          frameId = 92,
          ordinal = index,
          count = values.size,
          current = index,
          first = 0,
          second = 0,
          kind =
            if (index == 0) Sz3InterpolationKind.Zero
            else Sz3InterpolationKind.CopyLeft
        )
        awaitOperands(dut)
        dut.io.operands.ready.poke(true.B)
        dut.clock.step()
        dut.io.operands.ready.poke(false.B)
        write(
          dut,
          frameId = 92,
          ordinal = index,
          count = values.size,
          index = index,
          value = values(index)
        )
      }

      var waitCycles = 0
      while (!dut.io.orderedOut.valid.peek().litToBoolean &&
          waitCycles < 12) {
        dut.clock.step()
        waitCycles += 1
      }
      assert(waitCycles < 12)
      dut.io.orderedOut.bits.samples(0).expect(values.head.U)
      dut.io.orderedOut.bits.frameStart.expect(true.B)
      dut.io.orderedOut.bits.frameEnd.expect(false.B)

      // Let all three credits fill while the consumer is stalled. The head
      // must remain stable and no memory response may overflow the queue.
      dut.clock.step(4)
      dut.io.orderedOut.valid.expect(true.B)
      dut.io.orderedOut.bits.samples(0).expect(values.head.U)
      dut.io.orderedOut.bits.frameStart.expect(true.B)

      dut.io.orderedOut.ready.poke(true.B)
      values.zipWithIndex.foreach { case (value, index) =>
        dut.io.orderedOut.valid.expect(true.B)
        dut.io.orderedOut.bits.samples(0).expect(value.U)
        dut.io.orderedOut.bits.nSamples.expect(1.U)
        dut.io.orderedOut.bits.frameStart.expect((index == 0).B)
        dut.io.orderedOut.bits.frameEnd.expect(
          (index == values.size - 1).B)
        dut.clock.step()
      }

      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "read source and the first feedback neighbour through both BRAM ports" in {
    test(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples = 8,
      useEpochValidity = true,
      useExplicitBlockRamValues = true,
      enableDualPortFeedbackReads = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      var initializationCycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean &&
          initializationCycles < 16) {
        dut.clock.step()
        initializationCycles += 1
      }
      assert(initializationCycles < 16)

      configure(dut, frameId = 94, count = 3, preload = true)
      load(dut, Seq(10, 20, 30))

      visit(
        dut, 94, 0, 3, current = 0, first = 0, second = 0,
        Sz3InterpolationKind.Zero)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(10.U)
      dut.io.operands.bits.firstValue.expect(0.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 94, 0, 3, index = 0, value = 11)

      visit(
        dut, 94, 1, 3, current = 2, first = 0, second = 0,
        Sz3InterpolationKind.CopyLeft)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(30.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 94, 1, 3, index = 2, value = 33)

      visit(
        dut, 94, 2, 3, current = 1, first = 0, second = 2,
        Sz3InterpolationKind.Linear)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(20.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(33.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 94, 2, 3, index = 1, value = 22)

      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "read source and both feedback neighbours from explicit replicas together" in {
    test(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples = 8,
      useEpochValidity = true,
      useExplicitBlockRamValues = true,
      enableParallelFeedbackReads = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      var initializationCycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean &&
          initializationCycles < 16) {
        dut.clock.step()
        initializationCycles += 1
      }
      assert(initializationCycles < 16)

      configure(dut, frameId = 93, count = 3, preload = true)
      load(dut, Seq(10, 20, 30))

      visit(
        dut, 93, 0, 3, current = 0, first = 0, second = 0,
        Sz3InterpolationKind.Zero)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(10.U)
      dut.io.operands.bits.firstValue.expect(0.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 93, 0, 3, index = 0, value = 11)

      visit(
        dut, 93, 1, 3, current = 2, first = 0, second = 0,
        Sz3InterpolationKind.CopyLeft)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(30.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(0.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 93, 1, 3, index = 2, value = 33)

      visit(
        dut, 93, 2, 3, current = 1, first = 0, second = 2,
        Sz3InterpolationKind.Linear)
      awaitOperands(dut, limit = 3)
      dut.io.operands.bits.originalValue.expect(20.U)
      dut.io.operands.bits.firstValue.expect(11.U)
      dut.io.operands.bits.secondValue.expect(33.U)
      dut.io.operands.ready.poke(true.B)
      dut.clock.step()
      dut.io.operands.ready.poke(false.B)
      write(dut, 93, 2, 3, index = 1, value = 22)

      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "isolate stale entries and recover exactly across epoch wrap" in {
    test(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples = 8,
      useEpochValidity = true,
      validityEpochBits = 2,
      useExplicitBlockRamValues = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.load.valid.poke(false.B)
      dut.io.visit.valid.poke(false.B)
      dut.io.operands.ready.poke(false.B)
      dut.io.write.valid.poke(false.B)
      dut.io.orderedOut.ready.poke(false.B)

      def awaitConfigReady(limit: Int = 32): Int = {
        var cycles = 0
        while (!dut.io.cfg.ready.peek().litToBoolean && cycles < limit) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < limit, "epoch initialization timed out")
        cycles
      }

      def completeSingleton(frameId: Int, value: Int): Unit = {
        awaitConfigReady()
        configure(dut, frameId, count = 1, preload = false)
        visit(
          dut, frameId, 0, 1, current = 0, first = 0, second = 0,
          Sz3InterpolationKind.Zero)
        dut.io.operands.valid.expect(true.B)
        dut.io.operands.ready.poke(true.B)
        dut.clock.step()
        dut.io.operands.ready.poke(false.B)
        write(dut, frameId, 0, 1, index = 0, value = value)
      }

      val initialSweepCycles = awaitConfigReady()
      assert(initialSweepCycles >= 8)
      completeSingleton(frameId = 90, value = 11)

      // Reusing the frame identifier must not make the prior epoch visible.
      awaitConfigReady()
      configure(dut, frameId = 90, count = 2, preload = false)
      visit(
        dut, 90, 0, 2, current = 1, first = 0, second = 1,
        Sz3InterpolationKind.Linear)
      var errorCycles = 0
      while (!dut.io.error.valid.peek().litToBoolean && errorCycles < 12) {
        dut.clock.step()
        errorCycles += 1
      }
      assert(errorCycles < 12)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.operands.valid.expect(false.B)
      dut.clock.step()

      // Epoch three completes, then the two-bit epoch wraps through a sweep.
      completeSingleton(frameId = 91, value = 22)
      val wrapSweepCycles = awaitConfigReady()
      assert(wrapSweepCycles >= 8)
      completeSingleton(frameId = 92, value = 33)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
