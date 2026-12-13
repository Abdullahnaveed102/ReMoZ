/*
 * ReMoZ | storage | DenseSideFrameStoreAddressedSpec
 *
 * - Retain and repeatedly address an exact frame under output stalls.
 * - Reject malformed streams and addressed requests without leaking data.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Verifies streamed capture, addressed replay, explicit-memory latency,
  * descriptor ownership, release protection, and local malformed recovery.
  */
class DenseSideFrameStoreAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "DenseSideFrameStoreAddressed"

  private val MaxItems = 8

  private def initialize(dut: DenseSideFrameStoreAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.sideIn.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.denseRead.valid.poke(false.B)
    dut.io.denseOut.ready.poke(false.B)
    dut.io.sideRead.valid.poke(false.B)
    dut.io.sideOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def sendConfig(
      dut: DenseSideFrameStoreAddressed,
      frameId: Int,
      denseCount: Int,
      metadata: Int
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.denseCount.poke(denseCount.U)
    dut.io.cfg.bits.metadata.poke(metadata.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendDense(
      dut: DenseSideFrameStoreAddressed,
      data: Int,
      needsSide: Boolean,
      frameStart: Boolean,
      frameEnd: Boolean
  ): Unit = {
    dut.io.denseIn.bits.data.poke(data.U)
    dut.io.denseIn.bits.needsSide.poke(needsSide.B)
    dut.io.denseIn.bits.frameStart.poke(frameStart.B)
    dut.io.denseIn.bits.frameEnd.poke(frameEnd.B)
    dut.io.denseIn.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.denseIn.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.denseIn.valid.poke(false.B)
  }

  private def sendSide(
      dut: DenseSideFrameStoreAddressed,
      data: Int
  ): Unit = {
    dut.io.sideIn.bits.data.poke(data.U)
    dut.io.sideIn.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.sideIn.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.sideIn.valid.poke(false.B)
  }

  private def acceptDescriptor(
      dut: DenseSideFrameStoreAddressed,
      frameId: Int,
      denseCount: Int,
      sideCount: Int,
      metadata: Int
  ): Unit = {
    dut.io.descriptor.valid.expect(true.B)
    dut.io.descriptor.bits.frameId.expect(frameId.U)
    dut.io.descriptor.bits.denseCount.expect(denseCount.U)
    dut.io.descriptor.bits.sideCount.expect(sideCount.U)
    dut.io.descriptor.bits.metadata.expect(metadata.U)
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
  }

  private def readDense(
      dut: DenseSideFrameStoreAddressed,
      address: Int,
      expectedData: Int,
      expectedNeedsSide: Boolean,
      denseCount: Int
  ): Unit = {
    dut.io.denseRead.bits.poke(address.U)
    dut.io.denseRead.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.denseRead.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.denseRead.valid.poke(false.B)

    cycles = 0
    while (!dut.io.denseOut.valid.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)

    // The response must remain stable until accepted.
    for (_ <- 0 until 2) {
      dut.io.denseOut.valid.expect(true.B)
      dut.io.denseOut.bits.data.expect(expectedData.U)
      dut.io.denseOut.bits.needsSide.expect(expectedNeedsSide.B)
      dut.io.denseOut.bits.frameStart.expect((address == 0).B)
      dut.io.denseOut.bits.frameEnd.expect((address == denseCount - 1).B)
      dut.clock.step()
    }
    dut.io.denseOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.denseOut.ready.poke(false.B)
  }

  private def readSide(
      dut: DenseSideFrameStoreAddressed,
      address: Int,
      expectedData: Int
  ): Unit = {
    dut.io.sideRead.bits.poke(address.U)
    dut.io.sideRead.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.sideRead.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.sideRead.valid.poke(false.B)

    cycles = 0
    while (!dut.io.sideOut.valid.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.io.sideOut.valid.expect(true.B)
    dut.io.sideOut.bits.data.expect(expectedData.U)
    dut.clock.step(2)
    dut.io.sideOut.valid.expect(true.B)
    dut.io.sideOut.bits.data.expect(expectedData.U)
    dut.io.sideOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.sideOut.ready.poke(false.B)
  }

  private def release(
      dut: DenseSideFrameStoreAddressed,
      frameId: Int
  ): Unit = {
    dut.io.release.bits.poke(frameId.U)
    dut.io.release.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.release.ready.peek().litToBoolean && cycles < 30) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 30)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "retain and repeatedly address an exact frame under output stalls" in {
    test(new DenseSideFrameStoreAddressed(
      denseBits = 8,
      sideBits = 16,
      maxDenseItems = MaxItems,
      maxSideItems = MaxItems,
      frameIdBits = 8,
      metadataBits = 12,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val dense = Seq(9, 0, 4, 0, 7)
      val needsSide = Seq(false, true, false, true, false)
      val side = Seq(0x1234, 0xabcd)

      sendConfig(dut, frameId = 21, denseCount = dense.size, metadata = 0x5a3)

      // Side values may arrive before the dense beats that account for them.
      sendSide(dut, side.head)
      sendDense(dut, dense(0), needsSide(0), frameStart = true, frameEnd = false)
      sendDense(dut, dense(1), needsSide(1), frameStart = false, frameEnd = false)
      sendSide(dut, side(1))
      for (index <- 2 until dense.size) {
        sendDense(
          dut,
          dense(index),
          needsSide(index),
          frameStart = false,
          frameEnd = index == dense.size - 1
        )
      }

      // Address reads are hidden until the scalar descriptor is accepted.
      dut.io.descriptor.valid.expect(true.B)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.denseRead.bits.poke(0.U)
      dut.io.denseRead.ready.expect(false.B)
      dut.clock.step(3)
      dut.io.denseRead.valid.poke(false.B)
      acceptDescriptor(
        dut,
        frameId = 21,
        denseCount = dense.size,
        sideCount = side.size,
        metadata = 0x5a3
      )

      for (address <- Seq(4, 0, 1, 3, 2, 1)) {
        readDense(
          dut,
          address,
          dense(address),
          needsSide(address),
          dense.size
        )
      }
      readSide(dut, 1, side(1))
      readSide(dut, 0, side(0))
      readSide(dut, 1, side(1))

      // A stale owner cannot destroy the live frame.
      dut.io.release.bits.poke(20.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      readDense(dut, 0, dense.head, needsSide.head, dense.size)

      release(dut, frameId = 21)
      dut.io.cfg.ready.expect(true.B)

      // The same memories accept a shorter, side-free frame after release.
      sendConfig(dut, frameId = 22, denseCount = 2, metadata = 0x021)
      sendDense(dut, 5, needsSide = false, frameStart = true, frameEnd = false)
      sendDense(dut, 6, needsSide = false, frameStart = false, frameEnd = true)
      acceptDescriptor(dut, 22, denseCount = 2, sideCount = 0, metadata = 0x021)
      readDense(dut, 1, expectedData = 6, expectedNeedsSide = false, denseCount = 2)
      release(dut, frameId = 22)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "reject malformed streams and addressed requests without leaking data" in {
    test(new DenseSideFrameStoreAddressed(
      denseBits = 8,
      sideBits = 16,
      maxDenseItems = MaxItems,
      maxSideItems = 2,
      frameIdBits = 8,
      metadataBits = 8,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      // Zero-length configuration is consumed as UnsupportedConfig.
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.denseCount.poke(0.U)
      dut.io.cfg.bits.metadata.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // A bad terminal marker aborts immediately and exposes no descriptor.
      sendConfig(dut, frameId = 2, denseCount = 2, metadata = 0)
      dut.io.denseIn.bits.data.poke(9.U)
      dut.io.denseIn.bits.needsSide.poke(false.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.descriptor.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)

      // Three requested sides exceed the configured two-entry side capacity.
      sendConfig(dut, frameId = 3, denseCount = 3, metadata = 0)
      sendDense(dut, 0, needsSide = true, frameStart = true, frameEnd = false)
      sendDense(dut, 0, needsSide = true, frameStart = false, frameEnd = false)
      dut.io.denseIn.bits.data.poke(0.U)
      dut.io.denseIn.bits.needsSide.poke(true.B)
      dut.io.denseIn.bits.frameStart.poke(false.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.descriptor.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)

      // Build one clean frame, then verify read bounds are enforced locally.
      sendConfig(dut, frameId = 4, denseCount = 2, metadata = 0x44)
      sendDense(dut, 9, needsSide = false, frameStart = true, frameEnd = false)
      sendDense(dut, 0, needsSide = true, frameStart = false, frameEnd = true)
      sendSide(dut, 0xbeef)
      acceptDescriptor(dut, 4, denseCount = 2, sideCount = 1, metadata = 0x44)

      dut.io.denseRead.bits.poke(3.U)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.denseRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.denseRead.valid.poke(false.B)
      dut.io.denseOut.valid.expect(false.B)

      dut.io.sideRead.bits.poke(1.U)
      dut.io.sideRead.valid.poke(true.B)
      dut.io.sideRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.sideRead.valid.poke(false.B)
      dut.io.sideOut.valid.expect(false.B)

      // Valid reads still work after rejected requests.
      readDense(dut, 1, expectedData = 0, expectedNeedsSide = true, denseCount = 2)
      readSide(dut, 0, expectedData = 0xbeef)
      release(dut, frameId = 4)
      dut.io.cfg.ready.expect(true.B)
    }
  }
  it should "prioritize simultaneous reads, drain responses, then consume held releases" in {
    test(new DenseSideFrameStoreAddressed(
      denseBits = 8,
      sideBits = 16,
      maxDenseItems = MaxItems,
      maxSideItems = MaxItems,
      frameIdBits = 8,
      metadataBits = 12,
      sideSentinel = Some(0),
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      def buildFrame(frameId: Int): Unit = {
        sendConfig(
          dut,
          frameId = frameId,
          denseCount = 2,
          metadata = 0x100 + frameId
        )
        sendDense(
          dut,
          data = 0x31,
          needsSide = false,
          frameStart = true,
          frameEnd = false
        )
        sendDense(
          dut,
          data = 0,
          needsSide = true,
          frameStart = false,
          frameEnd = true
        )
        sendSide(dut, data = 0x4567)
        acceptDescriptor(
          dut,
          frameId = frameId,
          denseCount = 2,
          sideCount = 1,
          metadata = 0x100 + frameId
        )
      }

      buildFrame(frameId = 10)

      // Both current-frame reads win over a simultaneously asserted matching
      // release. The release remains held while the memory requests and their
      // independently backpressured responses drain.
      dut.io.denseRead.bits.poke(1.U)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.sideRead.bits.poke(0.U)
      dut.io.sideRead.valid.poke(true.B)
      dut.io.release.bits.poke(10.U)
      dut.io.release.valid.poke(true.B)
      dut.io.denseRead.ready.expect(true.B)
      dut.io.sideRead.ready.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.denseRead.valid.poke(false.B)
      dut.io.sideRead.valid.poke(false.B)

      dut.io.release.ready.expect(false.B)
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)
      dut.clock.step()

      for (_ <- 0 until 2) {
        dut.io.denseOut.valid.expect(true.B)
        dut.io.denseOut.bits.data.expect(0.U)
        dut.io.denseOut.bits.needsSide.expect(true.B)
        dut.io.denseOut.bits.frameStart.expect(false.B)
        dut.io.denseOut.bits.frameEnd.expect(true.B)
        dut.io.sideOut.valid.expect(true.B)
        dut.io.sideOut.bits.data.expect(0x4567.U)
        dut.io.release.ready.expect(false.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.denseOut.ready.poke(true.B)
      dut.io.sideOut.ready.poke(true.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step()
      dut.io.denseOut.ready.poke(false.B)
      dut.io.sideOut.ready.poke(false.B)
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      // The accepted requests cannot survive the release boundary and appear
      // as stale responses in the following frame.
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)
      buildFrame(frameId = 11)
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)

      // An invalid read also owns its arbitration edge and reports its error
      // before a matching release is consumed. It creates no response debt.
      dut.io.denseRead.bits.poke(7.U)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.release.bits.poke(11.U)
      dut.io.release.valid.poke(true.B)
      dut.io.denseRead.ready.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.denseRead.valid.poke(false.B)
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)

      buildFrame(frameId = 12)

      // A valid read similarly precedes a wrong release. The wrong owner is
      // checked only after the old-frame response has been accepted, and it
      // must leave the frame available for another clean read.
      dut.io.denseRead.bits.poke(0.U)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.release.bits.poke(99.U)
      dut.io.release.valid.poke(true.B)
      dut.io.denseRead.ready.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.denseRead.valid.poke(false.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step()

      dut.io.denseOut.valid.expect(true.B)
      dut.io.denseOut.bits.data.expect(0x31.U)
      dut.io.denseOut.bits.needsSide.expect(false.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.denseOut.valid.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.io.denseOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.denseOut.ready.poke(false.B)

      dut.io.denseOut.valid.expect(false.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.cfg.ready.expect(false.B)

      readDense(
        dut,
        address = 1,
        expectedData = 0,
        expectedNeedsSide = true,
        denseCount = 2
      )
      release(dut, frameId = 12)
      dut.io.cfg.ready.expect(true.B)
      dut.io.denseOut.valid.expect(false.B)
      dut.io.sideOut.valid.expect(false.B)
    }
  }
}
