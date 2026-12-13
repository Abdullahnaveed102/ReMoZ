/*
 * ReMoZ | storage | RawBlockArtifactStoreAddressedSpec
 *
 * - Support a one-position implementation and exact one-beat ownership.
 * - Cover every legal 1-to-64 extent and frame-marker context.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.AddressedStoreOwnershipMonitor
import org.scalatest.flatspec.AnyFlatSpec

/** Exhaustive bounded lifecycle tests for the generic full-tag raw owner. */
class RawBlockArtifactStoreAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "RawBlockArtifactStoreAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private final case class DescriptorSeen(
      tag: Tag,
      available: Boolean,
      status: BigInt
  )

  private def initialize(dut: RawBlockArtifactStoreAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.read.valid.poke(false.B)
    dut.io.readOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def pokeTag(tag: Tag)(
      frameId: UInt,
      blockIndex: UInt,
      itemCount: UInt,
      lastBlock: Bool
  ): Unit = {
    frameId.poke(tag.frameId.U)
    blockIndex.poke(tag.blockIndex.U)
    itemCount.poke(tag.itemCount.U)
    lastBlock.poke(tag.lastBlock.B)
  }

  private def pokeCfgTag(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag
  ): Unit = pokeTag(tag)(
    dut.io.cfg.bits.frameId,
    dut.io.cfg.bits.blockIndex,
    dut.io.cfg.bits.itemCount,
    dut.io.cfg.bits.lastBlock
  )

  private def pokeReadTag(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag
  ): Unit = pokeTag(tag)(
    dut.io.read.bits.tag.frameId,
    dut.io.read.bits.tag.blockIndex,
    dut.io.read.bits.tag.itemCount,
    dut.io.read.bits.tag.lastBlock
  )

  private def pokeReleaseTag(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag
  ): Unit = pokeTag(tag)(
    dut.io.release.bits.tag.frameId,
    dut.io.release.bits.tag.blockIndex,
    dut.io.release.bits.tag.itemCount,
    dut.io.release.bits.tag.lastBlock
  )

  private def sendCfg(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag
  ): Unit = {
    pokeCfgTag(dut, tag)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBeat(
      dut: RawBlockArtifactStoreAddressed,
      value: BigInt,
      frameStart: Boolean,
      frameEnd: Boolean,
      nSamples: Int = 1
  ): Unit = {
    dut.io.in.bits.samples(0).poke(value.U)
    dut.io.in.bits.nSamples.poke(nSamples.U)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def snapshotDescriptor(
      dut: RawBlockArtifactStoreAddressed
  ): DescriptorSeen = DescriptorSeen(
    Tag(
      dut.io.descriptor.bits.tag.frameId.peek().litValue.toInt,
      dut.io.descriptor.bits.tag.blockIndex.peek().litValue.toLong,
      dut.io.descriptor.bits.tag.itemCount.peek().litValue.toInt,
      dut.io.descriptor.bits.tag.lastBlock.peek().litToBoolean
    ),
    dut.io.descriptor.bits.artifactAvailable.peek().litToBoolean,
    dut.io.descriptor.bits.selectionStatus.peek().litValue
  )

  private def acceptDescriptor(
      dut: RawBlockArtifactStoreAddressed,
      stall: Int = 1
  ): DescriptorSeen = {
    var cycles = 0
    while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "raw owner did not publish its configured outcome")
    val seen = snapshotDescriptor(dut)
    for (_ <- 0 until stall) {
      dut.io.descriptor.valid.expect(true.B)
      assert(snapshotDescriptor(dut) == seen,
        "raw descriptor changed while backpressured")
      dut.clock.step()
    }
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
    seen
  }

  private def sendLegalBlock(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag,
      values: Vector[BigInt]
  ): Unit = {
    require(values.size == tag.itemCount)
    sendCfg(dut, tag)
    values.indices.foreach { position =>
      dut.io.descriptor.valid.expect(false.B)
      sendBeat(
        dut,
        values(position),
        frameStart = tag.blockIndex == 0 && position == 0,
        frameEnd = tag.lastBlock && position == values.size - 1
      )
    }
  }

  private def read(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag,
      position: Int,
      expected: BigInt,
      stall: Int = 1
  ): Unit = {
    pokeReadTag(dut, tag)
    dut.io.read.bits.position.poke(position.U)
    dut.io.read.valid.poke(true.B)
    dut.io.read.ready.expect(true.B)
    dut.clock.step()
    dut.io.read.valid.poke(false.B)

    var cycles = 0
    while (!dut.io.readOut.valid.peek().litToBoolean && cycles < 10) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 10, "raw addressed read did not return")
    dut.io.readOut.bits.tag.frameId.expect(tag.frameId.U)
    dut.io.readOut.bits.tag.blockIndex.expect(tag.blockIndex.U)
    dut.io.readOut.bits.tag.itemCount.expect(tag.itemCount.U)
    dut.io.readOut.bits.tag.lastBlock.expect(tag.lastBlock.B)
    dut.io.readOut.bits.position.expect(position.U)
    dut.io.readOut.bits.storedBits.expect(expected.U)
    for (_ <- 0 until stall) {
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.bits.storedBits.expect(expected.U)
      dut.clock.step()
    }
    dut.io.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.readOut.ready.poke(false.B)
  }

  private def release(
      dut: RawBlockArtifactStoreAddressed,
      tag: Tag
  ): Unit = {
    pokeReleaseTag(dut, tag)
    dut.io.release.valid.poke(true.B)
    dut.io.release.ready.expect(true.B)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "support a one-position implementation and exact one-beat ownership" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 1)) { dut =>
      initialize(dut)
      val tag = Tag(1, 0, 1, lastBlock = true)
      val value = BigInt("7fc12345", 16)
      sendLegalBlock(dut, tag, Vector(value))
      val descriptor = acceptDescriptor(dut, stall = 3)
      assert(descriptor == DescriptorSeen(
        tag, available = true, StreamStatus.Success.litValue))
      read(dut, tag, 0, value, stall = 3)
      release(dut, tag)
      dut.io.busy.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "cover every legal 1-to-64 extent and frame-marker context" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 64)) { dut =>
      initialize(dut)
      var transaction = 0
      for {
        count <- 1 to 64
        blockIndex <- Vector(0L, 7L)
        lastBlock <- Vector(false, true)
      } {
        val tag = Tag(
          frameId = transaction & 0xffff,
          blockIndex = blockIndex,
          itemCount = count,
          lastBlock = lastBlock
        )
        val values = Vector.tabulate(count) { position =>
          (BigInt(transaction) << 16 | BigInt(position)) & BigInt("ffffffff", 16)
        }
        sendLegalBlock(dut, tag, values)
        val descriptor = acceptDescriptor(dut, stall = transaction % 2)
        assert(descriptor == DescriptorSeen(
          tag, available = true, StreamStatus.Success.litValue))
        Vector(0, count / 2, count - 1).distinct.foreach { position =>
          read(dut, tag, position, values(position), stall = position % 2)
        }
        release(dut, tag)
        dut.io.busy.expect(false.B)
        transaction += 1
      }
    }
  }

  it should "publish stable non-owning UnsupportedConfig outcomes and recover" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 8)) { dut =>
      initialize(dut)
      Vector(0, 9).zipWithIndex.foreach { case (count, index) =>
        val tag = Tag(20 + index, 3, count, lastBlock = false)
        sendCfg(dut, tag)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        dut.io.in.ready.expect(false.B)
        val descriptor = acceptDescriptor(dut, stall = 3)
        assert(descriptor == DescriptorSeen(
          tag, available = false, StreamStatus.UnsupportedConfig.litValue))
        dut.io.busy.expect(false.B)
        dut.io.cfg.ready.expect(true.B)
      }

      val tag = Tag(22, 0, 2, lastBlock = true)
      val values = Vector(BigInt("80000000", 16), BigInt("ffffffff", 16))
      sendLegalBlock(dut, tag, values)
      assert(acceptDescriptor(dut).available)
      read(dut, tag, 1, values(1))
      release(dut, tag)
    }
  }

  it should "consume malformed commanded extents atomically and publish no owner" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 8)) { dut =>
      initialize(dut)

      val cases = Vector(
        ("missing first marker", 0, false, false, 1),
        ("interior first marker", 1, true, false, 1),
        ("early final marker", 1, false, true, 1),
        ("missing final marker", 2, false, false, 1),
        ("zero active samples", 1, false, false, 0)
      )
      cases.zipWithIndex.foreach { case ((_, badPosition, badStart, badEnd,
          badCount), index) =>
        val tag = Tag(30 + index, 0, 3, lastBlock = true)
        sendCfg(dut, tag)
        for (position <- 0 until tag.itemCount) {
          val legalStart = position == 0
          val legalEnd = position == tag.itemCount - 1
          val corrupt = position == badPosition
          sendBeat(
            dut,
            value = BigInt(index * 16 + position),
            frameStart = if (corrupt) badStart else legalStart,
            frameEnd = if (corrupt) badEnd else legalEnd,
            nSamples = if (corrupt) badCount else 1
          )
          if (position != tag.itemCount - 1)
            dut.io.error.valid.expect(false.B)
        }
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        val descriptor = acceptDescriptor(dut, stall = 2)
        assert(descriptor == DescriptorSeen(
          tag, available = false, StreamStatus.ProtocolViolation.litValue))
        dut.io.read.ready.expect(false.B)
        dut.io.busy.expect(false.B)
      }

      val clean = Tag(40, 7, 3, lastBlock = false)
      val values = Vector(BigInt(5), BigInt(6), BigInt(7))
      sendLegalBlock(dut, clean, values)
      assert(acceptDescriptor(dut).available)
      read(dut, clean, 2, values(2))
      release(dut, clean)
    }
  }

  it should "reject every wrong read identity and out-of-range address without losing ownership" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 8)) { dut =>
      initialize(dut)
      val tag = Tag(50, 4, 4, lastBlock = true)
      val values = Vector.tabulate(4)(index => BigInt("3f800000", 16) + index)
      sendLegalBlock(dut, tag, values)
      assert(acceptDescriptor(dut).available)

      val invalid = Vector(
        tag.copy(frameId = 51) -> 0,
        tag.copy(blockIndex = 5) -> 0,
        tag.copy(itemCount = 3) -> 0,
        tag.copy(lastBlock = false) -> 0,
        tag -> tag.itemCount
      )
      invalid.foreach { case (requestTag, position) =>
        pokeReadTag(dut, requestTag)
        dut.io.read.bits.position.poke(position.U)
        dut.io.read.valid.poke(true.B)
        dut.io.read.ready.expect(true.B)
        dut.clock.step()
        dut.io.read.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.readOut.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)
      }

      read(dut, tag, 3, values(3), stall = 2)
      release(dut, tag)
    }
  }

  it should "make reads fence release and preserve ownership across wrong releases" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 8)) { dut =>
      initialize(dut)
      val tag = Tag(60, 0, 3, lastBlock = true)
      val values = Vector(BigInt(10), BigInt(20), BigInt(30))
      sendLegalBlock(dut, tag, values)
      assert(acceptDescriptor(dut).available)

      val wrongTags = Vector(
        tag.copy(frameId = 61),
        tag.copy(blockIndex = 1),
        tag.copy(itemCount = 2),
        tag.copy(lastBlock = false)
      )
      wrongTags.foreach { wrong =>
        pokeReleaseTag(dut, wrong)
        dut.io.release.valid.poke(true.B)
        dut.io.release.ready.expect(true.B)
        dut.clock.step()
        dut.io.release.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.busy.expect(true.B)
      }

      pokeReadTag(dut, tag)
      dut.io.read.bits.position.poke(2.U)
      dut.io.read.valid.poke(true.B)
      pokeReleaseTag(dut, tag)
      dut.io.release.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step()
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.bits.storedBits.expect(values(2).U)
      dut.io.release.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.readOut.ready.poke(false.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.busy.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "obey the shared addressed-store ownership lifecycle" in {
    test(new RawBlockArtifactStoreAddressed(
      ScalarFormat.binary32, maxBlockSize = 4)) { dut =>
      initialize(dut)
      val lifecycle = new AddressedStoreOwnershipMonitor(
        "raw block artifact store")

      def packedTag(
          frameId: BigInt,
          blockIndex: BigInt,
          itemCount: BigInt,
          lastBlock: Boolean
      ): BigInt =
        (frameId << 65) | (blockIndex << 33) | (itemCount << 1) |
          (if (lastBlock) BigInt(1) else BigInt(0))

      def descriptorTag: BigInt = packedTag(
        dut.io.descriptor.bits.tag.frameId.peek().litValue,
        dut.io.descriptor.bits.tag.blockIndex.peek().litValue,
        dut.io.descriptor.bits.tag.itemCount.peek().litValue,
        dut.io.descriptor.bits.tag.lastBlock.peek().litToBoolean)
      def readTag: BigInt = packedTag(
        dut.io.read.bits.tag.frameId.peek().litValue,
        dut.io.read.bits.tag.blockIndex.peek().litValue,
        dut.io.read.bits.tag.itemCount.peek().litValue,
        dut.io.read.bits.tag.lastBlock.peek().litToBoolean)
      def responseTag: BigInt = packedTag(
        dut.io.readOut.bits.tag.frameId.peek().litValue,
        dut.io.readOut.bits.tag.blockIndex.peek().litValue,
        dut.io.readOut.bits.tag.itemCount.peek().litValue,
        dut.io.readOut.bits.tag.lastBlock.peek().litToBoolean)
      def releaseTag: BigInt = packedTag(
        dut.io.release.bits.tag.frameId.peek().litValue,
        dut.io.release.bits.tag.blockIndex.peek().litValue,
        dut.io.release.bits.tag.itemCount.peek().litValue,
        dut.io.release.bits.tag.lastBlock.peek().litToBoolean)

      def tick(reset: Boolean = false): Unit = {
        val available =
          dut.io.descriptor.bits.artifactAvailable.peek().litToBoolean
        val descriptorPayload = (descriptorTag << 9) |
          (if (available) BigInt(256) else BigInt(0)) |
          dut.io.descriptor.bits.selectionStatus.peek().litValue
        val responsePayload = (responseTag << 64) |
          (dut.io.readOut.bits.position.peek().litValue << 32) |
          dut.io.readOut.bits.storedBits.peek().litValue
        lifecycle.observe(
          descriptorValid = dut.io.descriptor.valid.peek().litToBoolean,
          descriptorReady = dut.io.descriptor.ready.peek().litToBoolean,
          descriptorTag = descriptorTag,
          descriptorAvailable = available,
          descriptorPayload = descriptorPayload,
          readValid = dut.io.read.valid.peek().litToBoolean,
          readReady = dut.io.read.ready.peek().litToBoolean,
          readTag = readTag,
          readPosition = dut.io.read.bits.position.peek().litValue,
          responseValid = dut.io.readOut.valid.peek().litToBoolean,
          responseReady = dut.io.readOut.ready.peek().litToBoolean,
          responseTag = responseTag,
          responsePosition = dut.io.readOut.bits.position.peek().litValue,
          responsePayload = responsePayload,
          releaseValid = dut.io.release.valid.peek().litToBoolean,
          releaseReady = dut.io.release.ready.peek().litToBoolean,
          releaseTag = releaseTag,
          busy = dut.io.busy.peek().litToBoolean,
          reset = reset)
        dut.clock.step()
      }

      def acquire(tag: Tag, values: Vector[BigInt]): Unit = {
        pokeCfgTag(dut, tag)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        tick()
        dut.io.cfg.valid.poke(false.B)
        values.indices.foreach { position =>
          dut.io.in.bits.samples(0).poke(values(position).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((position == 0).B)
          dut.io.in.bits.frameEnd.poke((position == values.size - 1).B)
          dut.io.in.valid.poke(true.B)
          dut.io.in.ready.expect(true.B)
          tick()
          dut.io.in.valid.poke(false.B)
        }
        while (!dut.io.descriptor.valid.peek().litToBoolean) tick()
        tick()
        tick()
        dut.io.descriptor.ready.poke(true.B)
        tick()
        dut.io.descriptor.ready.poke(false.B)
      }

      val tag = Tag(80, 0, 3, lastBlock = true)
      val values = Vector(
        BigInt("3f800000", 16),
        BigInt("80000000", 16),
        BigInt("7fc12345", 16))
      acquire(tag, values)
      assert(lifecycle.hasOwner)

      pokeReadTag(dut, tag)
      dut.io.read.bits.position.poke(2.U)
      dut.io.read.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      tick()
      dut.io.read.valid.poke(false.B)
      while (!dut.io.readOut.valid.peek().litToBoolean) tick()
      dut.io.readOut.bits.storedBits.expect(values(2).U)
      tick()
      tick()
      dut.io.readOut.ready.poke(true.B)
      tick()
      dut.io.readOut.ready.poke(false.B)

      pokeReleaseTag(dut, tag)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      tick()
      dut.io.release.valid.poke(false.B)
      tick()
      assert(!lifecycle.hasOwner)

      // Reset must also terminate a live owner without manufacturing release.
      val resetTag = Tag(81, 0, 1, lastBlock = true)
      acquire(resetTag, Vector(BigInt("ffffffff", 16)))
      assert(lifecycle.hasOwner)
      dut.reset.poke(true.B)
      tick(reset = true)
      dut.reset.poke(false.B)
      tick()

      lifecycle.requireDrained()
      assert(lifecycle.acquisitionCount == 2)
      assert(lifecycle.readCount == 1)
      assert(lifecycle.releaseCount == 1)
      dut.io.busy.expect(false.B)
    }
  }
}
