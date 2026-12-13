/*
 * ReMoZ | adapters | FloatingDomainBlockReplayAddressedSpec
 *
 * - Reject a bypass count larger than the declared block.
 * - Abort before requesting a side item beyond descriptor cardinality.
 */

package modularhwcomp.adapters

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Adversarial service-side checks for the addressed floating block replay.
  *
  * The paired store normally guarantees these cardinality invariants. Keeping
  * the checks at the consumer boundary prevents a malformed descriptor or map
  * from issuing an impossible side request, deadlocking, or leaking a sample
  * from a block whose compact representation is internally inconsistent.
  */
class FloatingDomainBlockReplayAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FloatingDomainBlockReplayAddressed"

  private val MaxBlock = 8
  private val MaxSide = 4

  private def initialize(dut: FloatingDomainBlockReplayAddressed): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.denseRead.ready.poke(false.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.sideRead.ready.poke(false.B)
    dut.io.sideIn.valid.poke(false.B)
    dut.io.rawRead.ready.poke(false.B)
    dut.io.rawIn.valid.poke(false.B)
    dut.io.release.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeDescriptor(
      dut: FloatingDomainBlockReplayAddressed,
      itemCount: Int,
      bypassCount: Int,
      compact: Boolean
  ): Unit = {
    dut.io.descriptor.bits.tag.frameId.poke(7.U)
    dut.io.descriptor.bits.tag.blockIndex.poke(3.U)
    dut.io.descriptor.bits.tag.itemCount.poke(itemCount.U)
    dut.io.descriptor.bits.tag.lastBlock.poke(true.B)
    dut.io.descriptor.bits.compactAvailable.poke(compact.B)
    dut.io.descriptor.bits.bypassCount.poke(bypassCount.U)
    dut.io.descriptor.bits.selectionStatus.poke(
      if (compact) StreamStatus.Success else StreamStatus.CapacityExceeded)
  }

  private def acceptDescriptor(
      dut: FloatingDomainBlockReplayAddressed,
      itemCount: Int,
      bypassCount: Int,
      compact: Boolean
  ): Unit = {
    pokeDescriptor(dut, itemCount, bypassCount, compact)
    dut.io.descriptor.valid.poke(true.B)
    dut.io.descriptor.ready.expect(true.B)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  private def finishRelease(dut: FloatingDomainBlockReplayAddressed): Unit = {
    dut.io.release.valid.expect(true.B)
    dut.io.release.bits.frameId.expect(7.U)
    dut.io.release.bits.blockIndex.expect(3.U)
    dut.io.release.ready.poke(true.B)
    dut.clock.step()
    dut.io.release.ready.poke(false.B)
    dut.io.busy.expect(false.B)
  }

  it should "reject a bypass count larger than the declared block" in {
    test(new FloatingDomainBlockReplayAddressed(
      ScalarFormat.binary32, MaxBlock, MaxSide)) { dut =>
      initialize(dut)
      acceptDescriptor(dut, itemCount = 2, bypassCount = 3, compact = true)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.denseRead.valid.expect(false.B)
      dut.io.sideRead.valid.expect(false.B)
      dut.io.rawRead.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      finishRelease(dut)
    }
  }

  it should "abort before requesting a side item beyond descriptor cardinality" in {
    test(new FloatingDomainBlockReplayAddressed(
      ScalarFormat.binary32, MaxBlock, MaxSide)) { dut =>
      initialize(dut)
      acceptDescriptor(dut, itemCount = 2, bypassCount = 0, compact = true)

      dut.io.denseRead.valid.expect(true.B)
      dut.io.denseRead.bits.expect(0.U)
      dut.io.denseRead.ready.poke(true.B)
      dut.clock.step()
      dut.io.denseRead.ready.poke(false.B)

      dut.io.denseIn.bits.data.poke(0.U)
      dut.io.denseIn.bits.needsSide.poke(true.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(false.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.denseIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)

      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.sideRead.valid.expect(false.B)
      dut.io.out.valid.expect(false.B)
      finishRelease(dut)
    }
  }

  it should "suppress the final sample when the dense map omits a declared side item" in {
    test(new FloatingDomainBlockReplayAddressed(
      ScalarFormat.binary32, MaxBlock, MaxSide)) { dut =>
      initialize(dut)
      acceptDescriptor(dut, itemCount = 1, bypassCount = 1, compact = true)

      dut.io.denseRead.valid.expect(true.B)
      dut.io.denseRead.ready.poke(true.B)
      dut.clock.step()
      dut.io.denseRead.ready.poke(false.B)

      dut.io.denseIn.bits.data.poke(BigInt("3f800000", 16).U)
      dut.io.denseIn.bits.needsSide.poke(false.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.denseIn.ready.expect(true.B)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      var sawError = false
      var cycles = 0
      while (!dut.io.release.valid.peek().litToBoolean && cycles < 20) {
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20)
      if (dut.io.error.valid.peek().litToBoolean) {
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        sawError = true
      }
      assert(sawError)
      dut.io.out.valid.expect(false.B)
      finishRelease(dut)
    }
  }
}
