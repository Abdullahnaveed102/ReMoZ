/*
 * ReMoZ | peh | PredictiveEscapeFrameReaderSpec
 *
 * - Release configuration first and replay canonical atoms in order.
 * - Reject PEH1 semantic corruption before output and recover.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies PEH1 record validation, metadata-first replay, stalls, and recovery. */
class PredictiveEscapeFrameReaderSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeFrameReader"

  private val codes = Seq(0, 64, 65, 63, 0)
  private val needsSide = Seq(true, false, false, false, true)
  private val sideValues = Seq(10, 20)

  private def initialize(dut: PredictiveEscapeFrameReader): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.config.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeRecord(
      dut: PredictiveEscapeFrameReader,
      codeSideMismatch: Boolean = false,
      invalidErrorBound: Boolean = false
  ): Unit = {
    dut.io.in.bits.frameId.poke(7.U)
    dut.io.in.bits.denseCount.poke(codes.size.U)
    dut.io.in.bits.sideCount.poke(sideValues.size.U)
    val errorBound = if (invalidErrorBound) 0 else 2
    dut.io.in.bits.metadata.poke(
      ((BigInt(4) << 32) | BigInt(errorBound)).U)
    for (index <- 0 until 8) {
      val used = index < codes.size
      val code = if (used) codes(index) else 0
      val sideFlag = if (used) needsSide(index) else false
      dut.io.in.bits.denseData(index).poke(
        (if (codeSideMismatch && index == 0) 64 else code).U)
      dut.io.in.bits.denseNeedsSide(index).poke(sideFlag.B)
      dut.io.in.bits.sideData(index).poke(
        (if (index < sideValues.size) sideValues(index) else 0).U)
    }
  }

  private def acceptCanonical(dut: PredictiveEscapeFrameReader): Unit = {
    pokeRecord(dut)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.io.error.valid.expect(false.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "release configuration first and replay canonical atoms in order" in {
    test(new PredictiveEscapeFrameReader(
      16, signedData = false, maxFrameSamples = 8
    )) { dut =>
      initialize(dut)
      acceptCanonical(dut)

      for (_ <- 0 until 3) {
        dut.io.config.valid.expect(true.B)
        dut.io.config.bits.frameId.expect(7.U)
        dut.io.config.bits.sampleCount.expect(codes.size.U)
        dut.io.config.bits.errorBound.expect(2.U)
        dut.io.config.bits.restartInterval.expect(4.U)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.config.ready.poke(true.B)
      dut.clock.step()
      dut.io.config.ready.poke(false.B)

      var received = 0
      var cycles = 0
      while (received < codes.size && cycles < 80) {
        dut.io.out.ready.poke((cycles % 3 != 1).B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.denseData.expect(codes(received).U)
          dut.io.out.bits.needsSide.expect(needsSide(received).B)
          val priorSides = needsSide.take(received).count(identity)
          dut.io.out.bits.sideData.expect(
            (if (needsSide(received)) sideValues(priorSides) else 0).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == codes.size - 1).B)
        }
        val fire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (fire) received += 1
        cycles += 1
      }
      assert(received == codes.size)
      assert(cycles < 80)
      dut.clock.step()
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "reject PEH1 semantic corruption before output and recover" in {
    test(new PredictiveEscapeFrameReader(
      16, signedData = false, maxFrameSamples = 8
    )) { dut =>
      initialize(dut)
      dut.io.config.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      pokeRecord(dut, codeSideMismatch = true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.MalformedStream)
      dut.io.config.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      pokeRecord(dut, invalidErrorBound = true)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      acceptCanonical(dut)
      dut.io.config.valid.expect(true.B)
      dut.io.config.bits.frameId.expect(7.U)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.denseData.expect(0.U)
      dut.io.out.bits.sideData.expect(10.U)
    }
  }
  it should "scan the selected addressed boundary before visibility and recover" in {
    test(new PredictiveEscapeFrameReader(
      16,
      signedData = false,
      maxFrameSamples = 8,
      useAddressedStorage = true,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.config.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      // A code/side mismatch is discovered during the sequential capture. No
      // metadata or atom may escape before the final validation cycle.
      pokeRecord(dut, codeSideMismatch = true)
      dut.io.in.valid.poke(true.B)
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 100) {
        dut.io.config.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          dut.io.in.ready.expect(true.B)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      // The same physical memories must accept and replay the next canonical
      // record without reset, including ordered escape-side values.
      pokeRecord(dut)
      dut.io.in.valid.poke(true.B)
      cycles = 0
      while (!dut.io.in.ready.peekBoolean() && cycles < 100) {
        dut.io.config.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      dut.io.config.valid.expect(true.B)
      dut.io.config.bits.frameId.expect(7.U)
      dut.io.config.bits.sampleCount.expect(codes.size.U)
      dut.io.config.bits.errorBound.expect(2.U)
      dut.io.config.bits.restartInterval.expect(4.U)
      dut.clock.step()

      var received = 0
      cycles = 0
      while (received < codes.size && cycles < 100) {
        if (dut.io.out.valid.peekBoolean()) {
          dut.io.out.bits.denseData.expect(codes(received).U)
          dut.io.out.bits.needsSide.expect(needsSide(received).B)
          val priorSides = needsSide.take(received).count(identity)
          dut.io.out.bits.sideData.expect(
            (if (needsSide(received)) sideValues(priorSides) else 0).U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == codes.size - 1).B)
          received += 1
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(received == codes.size)
      assert(cycles < 100)
    }
  }

}
