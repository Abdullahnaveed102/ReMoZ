/*
 * ReMoZ | peh | PredictiveEscapeStoredEntropyAnalyzerSpec
 *
 * - Analyze a shared stored frame exactly and release it for reuse.
 * - Recover after a noncanonical mapped atom.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies the complete mapped-atom -> shared-BRAM -> analyzer boundary. */
class PredictiveEscapeStoredEntropyAnalyzerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeStoredEntropyAnalyzer"

  private val MaxItems = 8

  private def initialize(dut: PredictiveEscapeStoredEntropyAnalyzer): Unit = {
    dut.io.config.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def sendConfig(
      dut: PredictiveEscapeStoredEntropyAnalyzer,
      frameId: Int,
      count: Int,
      errorBound: Int = 1,
      restart: Int = 4
  ): Unit = {
    dut.io.config.bits.frameId.poke(frameId.U)
    dut.io.config.bits.sampleCount.poke(count.U)
    dut.io.config.bits.errorBound.poke(errorBound.U)
    dut.io.config.bits.restartInterval.poke(restart.U)
    dut.io.config.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.config.ready.peekBoolean() && cycles < 50) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 50)
    dut.clock.step()
    dut.io.config.valid.poke(false.B)
  }

  private def sendAtom(
      dut: PredictiveEscapeStoredEntropyAnalyzer,
      code: Int,
      side: Option[Int],
      index: Int,
      count: Int,
      forceSideData: Option[Int] = None
  ): Unit = {
    dut.io.in.bits.denseData.poke(code.U)
    dut.io.in.bits.needsSide.poke(side.nonEmpty.B)
    dut.io.in.bits.sideData.poke(forceSideData.getOrElse(side.getOrElse(0)).U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index == count - 1).B)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peekBoolean() && cycles < 80) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 80)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def waitForOutput(
      dut: PredictiveEscapeStoredEntropyAnalyzer,
      maxCycles: Int = 3000
  ): Unit = {
    var cycles = 0
    while (!dut.io.out.valid.peekBoolean() && cycles < maxCycles) {
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < maxCycles)
  }

  private def acceptAndWaitForReuse(
      dut: PredictiveEscapeStoredEntropyAnalyzer
  ): Unit = {
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.ready.poke(false.B)
    var cycles = 0
    while (!dut.io.config.ready.peekBoolean() && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.io.busy.expect(false.B)
  }

  it should "analyze a shared stored frame exactly and release it for reuse" in {
    test(new PredictiveEscapeStoredEntropyAnalyzer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = MaxItems,
      maxCodeEntries = MaxItems,
      maxCodeBits = 7,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      val codes = Seq(0, 64, 64, 64, 64, 64, 64, 64)
      sendConfig(dut, frameId = 11, count = codes.size)
      codes.zipWithIndex.foreach { case (code, index) =>
        sendAtom(
          dut,
          code,
          if (code == 0) Some(1234) else None,
          index,
          codes.size
        )
      }
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(11.U)
      dut.io.out.bits.sampleCount.expect(codes.size.U)
      dut.io.out.bits.sideCount.expect(1.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.bits.codebook.entryCount.expect(2.U)

      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      acceptAndWaitForReuse(dut)

      val second = Seq(0, 64, 64)
      sendConfig(dut, frameId = 12, count = second.size, restart = 2)
      second.zipWithIndex.foreach { case (code, index) =>
        sendAtom(
          dut,
          code,
          if (code == 0) Some(99) else None,
          index,
          second.size
        )
      }
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(12.U)
      dut.io.out.bits.entropyBitCount.expect(3.U)
    }
  }

  it should "recover after a noncanonical mapped atom" in {
    test(new PredictiveEscapeStoredEntropyAnalyzer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = MaxItems,
      maxCodeEntries = MaxItems,
      maxCodeBits = 7,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)

      sendConfig(dut, frameId = 21, count = 1, restart = 1)
      dut.io.in.bits.denseData.poke(64.U)
      dut.io.in.bits.needsSide.poke(false.B)
      dut.io.in.bits.sideData.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.config.ready.peekBoolean() && cycles < 30) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 30)

      dut.io.out.ready.poke(false.B)
      sendConfig(dut, frameId = 22, count = 1, restart = 1)
      sendAtom(dut, code = 0, side = Some(55), index = 0, count = 1)
      waitForOutput(dut)
      dut.io.out.bits.frameId.expect(22.U)
      dut.io.out.bits.sideCount.expect(1.U)
      // The shared builder assigns the sole symbol a canonical one-bit code.
      dut.io.out.bits.entropyBitCount.expect(1.U)
      dut.io.out.bits.tree.nodeCount.expect(1.U)
    }
  }
}
