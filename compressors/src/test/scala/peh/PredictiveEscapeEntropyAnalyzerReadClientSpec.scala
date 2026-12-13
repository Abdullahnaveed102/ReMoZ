/*
 * ReMoZ | peh | PredictiveEscapeEntropyAnalyzerReadClientSpec
 *
 * - Match exact artifacts through addressed request and response stalls.
 * - Reject invalid descriptors and corrupt responses, then recover.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks the descriptor/read contract against exact PEH1 entropy artifacts. */
class PredictiveEscapeEntropyAnalyzerReadClientSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PredictiveEscapeEntropyAnalyzerReadClient"

  private val MaxItems = 8
  private val referenceCodes = Seq(0, 64, 64, 64, 64, 64, 64, 64)

  private def initialize(
      dut: PredictiveEscapeEntropyAnalyzerReadClient
  ): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.denseRead.ready.poke(false.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def sendDescriptor(
      dut: PredictiveEscapeEntropyAnalyzerReadClient,
      frameId: Int,
      count: Int,
      sideCount: Int,
      errorBound: Int = 1,
      restart: Int = 4
  ): Unit = {
    dut.io.descriptor.bits.frameId.poke(frameId.U)
    dut.io.descriptor.bits.denseCount.poke(count.U)
    dut.io.descriptor.bits.sideCount.poke(sideCount.U)
    dut.io.descriptor.bits.metadata.poke(
      ((BigInt(restart) << 32) | BigInt(errorBound)).U)
    dut.io.descriptor.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.descriptor.ready.peekBoolean() && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  /**
    * Models the store's one-outstanding addressed read contract with variable
    * request and response stalls. Returns true if a protocol error was seen.
    */
  private def serveReads(
      dut: PredictiveEscapeEntropyAnalyzerReadClient,
      codes: Seq[Int],
      corruptAddress: Option[Int] = None,
      stopAtOutput: Boolean = true,
      maxCycles: Int = 3000
  ): Boolean = {
    var pending = Option.empty[Int]
    var cycles = 0
    var sawError = false
    var done = false

    while (!done && cycles < maxCycles) {
      val requestReady = pending.isEmpty && (cycles % 4 != 0)
      dut.io.denseRead.ready.poke(requestReady.B)

      val driveResponse = pending.nonEmpty && (cycles % 3 != 0)
      dut.io.denseIn.valid.poke(driveResponse.B)
      pending.foreach { address =>
        val corrupt = corruptAddress.contains(address)
        dut.io.denseIn.bits.data.poke(codes(address).U)
        dut.io.denseIn.bits.needsSide.poke((codes(address) == 0).B)
        dut.io.denseIn.bits.frameStart.poke(
          (if (corrupt) true else address == 0).B)
        dut.io.denseIn.bits.frameEnd.poke((address == codes.size - 1).B)
      }

      if (dut.io.denseRead.valid.peekBoolean() && requestReady) {
        val address = dut.io.denseRead.bits.peek().litValue.toInt
        assert(address >= 0 && address < codes.size)
        pending = Some(address)
      }
      val responseFire = driveResponse && dut.io.denseIn.ready.peekBoolean()
      if (dut.io.error.valid.peekBoolean()) {
        sawError = true
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      }
      done = if (stopAtOutput) dut.io.out.valid.peekBoolean() else sawError
      dut.clock.step()
      if (responseFire) {
        pending = None
      }
      cycles += 1
    }
    assert(cycles < maxCycles)
    dut.io.denseRead.ready.poke(false.B)
    dut.io.denseIn.valid.poke(false.B)
    sawError
  }

  it should "match exact artifacts through addressed request and response stalls" in {
    test(new PredictiveEscapeEntropyAnalyzerReadClient(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = MaxItems,
      maxCodeEntries = MaxItems,
      maxCodeBits = 7
    )) { dut =>
      initialize(dut)
      sendDescriptor(dut, frameId = 41, referenceCodes.size, sideCount = 1)
      assert(!serveReads(dut, referenceCodes))

      dut.io.out.bits.frameId.expect(41.U)
      dut.io.out.bits.sampleCount.expect(referenceCodes.size.U)
      dut.io.out.bits.sideCount.expect(1.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.bits.codebook.entryCount.expect(2.U)
      dut.io.out.bits.codebook.entries(0).symbol.expect(0.U)
      dut.io.out.bits.codebook.entries(1).symbol.expect(64.U)
      dut.io.out.bits.tree.nodeCount.expect(3.U)

      dut.clock.step(3)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.entropyBitCount.expect(8.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject invalid descriptors and corrupt responses, then recover" in {
    test(new PredictiveEscapeEntropyAnalyzerReadClient(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = MaxItems,
      maxCodeEntries = MaxItems,
      maxCodeBits = 7
    )) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)

      dut.io.descriptor.bits.frameId.poke(1.U)
      dut.io.descriptor.bits.denseCount.poke(3.U)
      dut.io.descriptor.bits.sideCount.poke(4.U)
      dut.io.descriptor.bits.metadata.poke(((BigInt(2) << 32) | 1).U)
      dut.io.descriptor.valid.poke(true.B)
      dut.io.descriptor.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)
      dut.io.busy.expect(false.B)

      val shortCodes = Seq(0, 64, 64)
      sendDescriptor(
        dut, frameId = 2, shortCodes.size, sideCount = 1, restart = 2)
      assert(serveReads(
        dut, shortCodes, corruptAddress = Some(1), stopAtOutput = false))
      dut.io.out.valid.expect(false.B)
      dut.clock.step(2)
      dut.io.busy.expect(false.B)

      dut.io.out.ready.poke(false.B)
      sendDescriptor(dut, frameId = 3, referenceCodes.size, sideCount = 1)
      assert(!serveReads(dut, referenceCodes))
      dut.io.out.bits.frameId.expect(3.U)
      dut.io.out.bits.entropyBitCount.expect(8.U)
    }
  }
}
