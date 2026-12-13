/*
 * ReMoZ | snappy | SnappyStoredBitRoundTripLifecycleSpec
 *
 * - Block data around an invalid command and recover cleanly.
 * - Reject every malformed scalar-frame boundary before the codec.
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

class SnappyStoredBitRoundTripLifecycleSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappyStoredBitRoundTrip public lifecycle"

  private val simulatorAnnotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0")))
  private def initialize(dut: SnappyStoredBitRoundTrip): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def pokeConfig(
      dut: SnappyStoredBitRoundTrip,
      frameId: Int,
      count: Int,
      signed: Boolean = false
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits,
      frameId = frameId,
      inputItems = count,
      sourceItems = count,
      elementBits = dut.scalarFormat.storageBits,
      signed = signed)
  }

  private def acceptConfig(
      dut: SnappyStoredBitRoundTrip,
      frameId: Int,
      count: Int,
      signed: Boolean = false
  ): Unit = {
    pokeConfig(dut, frameId, count, signed)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pokeBeat(
      dut: SnappyStoredBitRoundTrip,
      value: BigInt,
      nSamples: Int,
      start: Boolean,
      end: Boolean
  ): Unit = {
    dut.io.in.bits.samples(0).poke(value.U)
    dut.io.in.bits.nSamples.poke(nSamples.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
  }

  private def awaitResult(
      dut: SnappyStoredBitRoundTrip,
      expected: StreamStatus.Type,
      limit: Int = 20000
  ): Unit = {
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < limit) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < limit, s"timed out waiting for $expected")
    dut.io.result.bits.status.expect(expected)
  }

  private def acceptResult(dut: SnappyStoredBitRoundTrip): Unit = {
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
  }

  private def runOneSampleFrame(
      dut: SnappyStoredBitRoundTrip,
      frameId: Int,
      value: BigInt,
      signed: Boolean = false
  ): Unit = {
    acceptConfig(dut, frameId, count = 1, signed)
    dut.io.out.ready.poke(true.B)
    pokeBeat(dut, value, nSamples = 1, start = true, end = true)
    dut.io.in.valid.poke(true.B)

    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000, "valid recovery input was never enabled")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var observed = false
    cycles = 0
    while (!observed && cycles < 20000) {
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.samples(0).expect(value.U)
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        observed = true
      }
      dut.clock.step()
      cycles += 1
    }
    assert(observed, "valid recovery output timed out")
    awaitResult(dut, StreamStatus.Success)
    dut.io.result.bits.inputItems.expect(1.U)
    dut.io.result.bits.outputItems(0).expect(1.U)
    dut.io.result.bits.outputBytes(0).expect((dut.scalarFormat.storageBits / 8).U)
    acceptResult(dut)
    dut.io.out.ready.poke(false.B)
  }

  it should "block data around an invalid command and recover cleanly" in {
    test(new SnappyStoredBitRoundTrip(
      ScalarFormat.binary16, maxFrameBytes = 64, tableEntries = 16))
      .withAnnotations(simulatorAnnotations) { dut =>
        initialize(dut)
        pokeConfig(dut, frameId = 70, count = 1, signed = true)
        pokeBeat(dut, 0x1234, nSamples = 1, start = true, end = true)
        dut.io.cfg.valid.poke(true.B)
        dut.io.in.valid.poke(true.B)
        dut.io.out.ready.poke(true.B)

        dut.io.cfg.ready.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step(2)
        dut.io.result.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)

        dut.io.in.valid.poke(false.B)
        acceptResult(dut)
        runOneSampleFrame(dut, frameId = 71, value = 0xabcd)
      }
  }

  private def checkMalformed(
      count: Int,
      nSamples: Int,
      start: Boolean,
      end: Boolean,
      frameId: Int
  ): Unit = {
    test(new SnappyStoredBitRoundTrip(
      ScalarFormat.binary16, maxFrameBytes = 64, tableEntries = 16))
      .withAnnotations(simulatorAnnotations) { dut =>
        initialize(dut)
        acceptConfig(dut, frameId, count)
        dut.io.out.ready.poke(false.B)
        pokeBeat(dut, 0x55aa, nSamples, start, end)
        dut.io.in.valid.poke(true.B)

        var cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean && cycles < 50) {
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 50, "malformed public frame was not terminated")
        dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step(2)
        dut.io.result.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)

        dut.io.in.valid.poke(false.B)
        acceptResult(dut)
        runOneSampleFrame(dut, frameId + 100, value = 0xa5a5)
      }
  }

  it should "reject every malformed scalar-frame boundary before the codec" in {
    checkMalformed(1, 0, start = true, end = true, frameId = 80)
    checkMalformed(1, 1, start = false, end = true, frameId = 81)
    checkMalformed(2, 1, start = true, end = true, frameId = 82)
    checkMalformed(1, 1, start = true, end = false, frameId = 83)
  }

  it should "reject an excess sample and isolate both ports through abort" in {
    test(new SnappyStoredBitRoundTrip(
      ScalarFormat.binary16, maxFrameBytes = 64, tableEntries = 16))
      .withAnnotations(simulatorAnnotations) { dut =>
        initialize(dut)
        acceptConfig(dut, frameId = 90, count = 1)
        dut.io.out.ready.poke(true.B)
        pokeBeat(dut, 0x1111, nSamples = 1, start = true, end = true)
        dut.io.in.valid.poke(true.B)
        var cycles = 0
        while (!dut.io.in.ready.peek().litToBoolean && cycles < 50) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 50, "configured final input was not accepted")
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        pokeBeat(dut, 0x2222, nSamples = 1, start = true, end = true)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(false.B)
        cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean && cycles < 50) {
          dut.io.in.ready.expect(false.B)
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 50, "excess scalar did not abort the frame")
        dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step(2)
        dut.io.result.valid.expect(true.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(false.B)

        dut.io.in.valid.poke(false.B)
        acceptResult(dut)
        runOneSampleFrame(dut, frameId = 91, value = 0x3333)
      }
  }

  it should "round trip through the production-storage recipe" in {
    test(new SnappyStoredBitRoundTrip(
      ScalarFormat.binary16, maxFrameBytes = 64, tableEntries = 16,
      useProductionStorage = true)).withAnnotations(simulatorAnnotations) { dut =>
        initialize(dut)
        runOneSampleFrame(dut, frameId = 100, value = 0x7e01)
      }
  }

}
