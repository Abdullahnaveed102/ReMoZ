/*
 * ReMoZ | storage | MappedBlockArtifactStoreAddressedSpec
 *
 * - Retain every legal 1-to-64 reference/residual extent exactly.
 * - Publish stable non-owning outcomes for unsupported extents.
 */

package modularhwcomp.storage

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Lifecycle, ownership, malformed-stream, and addressed-read tests. */
class MappedBlockArtifactStoreAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "MappedBlockArtifactStoreAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean)

  private def initialize(dut: MappedBlockArtifactStoreAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.read.valid.poke(false.B)
    dut.io.readOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def pokeTag(
      tag: Tag,
      frameId: UInt,
      blockIndex: UInt,
      itemCount: UInt,
      lastBlock: Bool): Unit = {
    frameId.poke(tag.frameId.U)
    blockIndex.poke(tag.blockIndex.U)
    itemCount.poke(tag.itemCount.U)
    lastBlock.poke(tag.lastBlock.B)
  }

  private def sendCfg(
      dut: MappedBlockArtifactStoreAddressed,
      tag: Tag): Unit = {
    pokeTag(tag, dut.io.cfg.bits.frameId, dut.io.cfg.bits.blockIndex,
      dut.io.cfg.bits.itemCount, dut.io.cfg.bits.lastBlock)
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def sendBeat(
      dut: MappedBlockArtifactStoreAddressed,
      value: BigInt,
      start: Boolean,
      end: Boolean,
      count: Int = 1): Unit = {
    dut.io.in.bits.codes(0).poke(value.U)
    dut.io.in.bits.nCodes.poke(count.U)
    dut.io.in.bits.frameStart.poke(start.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def acceptDescriptor(
      dut: MappedBlockArtifactStoreAddressed,
      stall: Int = 0): Unit = {
    var waited = 0
    while (!dut.io.descriptor.valid.peekBoolean() && waited < 20) {
      dut.clock.step()
      waited += 1
    }
    assert(waited < 20)
    def snapshot: Vector[BigInt] = Vector(
      dut.io.descriptor.bits.tag.frameId.peek().litValue,
      dut.io.descriptor.bits.tag.blockIndex.peek().litValue,
      dut.io.descriptor.bits.tag.itemCount.peek().litValue,
      dut.io.descriptor.bits.tag.lastBlock.peek().litValue,
      dut.io.descriptor.bits.reference.peek().litValue,
      dut.io.descriptor.bits.mappedCount.peek().litValue,
      dut.io.descriptor.bits.artifactAvailable.peek().litValue,
      dut.io.descriptor.bits.selectionStatus.peek().litValue)
    val expected = snapshot
    for (_ <- 0 until stall) {
      dut.io.descriptor.valid.expect(true.B)
      assert(snapshot == expected, "backpressured descriptor changed")
      dut.clock.step()
    }
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
  }

  private def load(
      dut: MappedBlockArtifactStoreAddressed,
      tag: Tag,
      values: Vector[BigInt],
      descriptorStall: Int = 0): Unit = {
    require(values.size == tag.itemCount)
    sendCfg(dut, tag)
    values.indices.foreach { index =>
      sendBeat(dut, values(index), index == 0, index + 1 == values.size)
    }
    dut.io.descriptor.bits.tag.frameId.expect(tag.frameId.U)
    dut.io.descriptor.bits.tag.blockIndex.expect(tag.blockIndex.U)
    dut.io.descriptor.bits.tag.itemCount.expect(tag.itemCount.U)
    dut.io.descriptor.bits.tag.lastBlock.expect(tag.lastBlock.B)
    dut.io.descriptor.bits.reference.expect(values.head.U)
    dut.io.descriptor.bits.mappedCount.expect((values.size - 1).U)
    dut.io.descriptor.bits.artifactAvailable.expect(true.B)
    dut.io.descriptor.bits.selectionStatus.expect(StreamStatus.Success)
    acceptDescriptor(dut, descriptorStall)
  }

  private def pokeRead(
      dut: MappedBlockArtifactStoreAddressed,
      tag: Tag,
      position: Int): Unit = {
    pokeTag(tag, dut.io.read.bits.tag.frameId,
      dut.io.read.bits.tag.blockIndex, dut.io.read.bits.tag.itemCount,
      dut.io.read.bits.tag.lastBlock)
    dut.io.read.bits.position.poke(position.U)
  }

  private def read(
      dut: MappedBlockArtifactStoreAddressed,
      tag: Tag,
      position: Int,
      expected: BigInt,
      stall: Int = 0): Unit = {
    pokeRead(dut, tag, position)
    dut.io.read.valid.poke(true.B)
    dut.io.read.ready.expect(true.B)
    dut.clock.step()
    dut.io.read.valid.poke(false.B)
    var waited = 0
    while (!dut.io.readOut.valid.peekBoolean() && waited < 10) {
      dut.clock.step()
      waited += 1
    }
    assert(waited < 10)
    for (_ <- 0 until stall) {
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.bits.mappedValue.expect(expected.U)
      dut.clock.step()
    }
    dut.io.readOut.bits.tag.frameId.expect(tag.frameId.U)
    dut.io.readOut.bits.tag.blockIndex.expect(tag.blockIndex.U)
    dut.io.readOut.bits.position.expect(position.U)
    dut.io.readOut.bits.mappedValue.expect(expected.U)
    dut.io.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.readOut.ready.poke(false.B)
  }

  private def release(
      dut: MappedBlockArtifactStoreAddressed,
      tag: Tag): Unit = {
    pokeTag(tag, dut.io.release.bits.tag.frameId,
      dut.io.release.bits.tag.blockIndex, dut.io.release.bits.tag.itemCount,
      dut.io.release.bits.tag.lastBlock)
    dut.io.release.valid.poke(true.B)
    dut.io.release.ready.expect(true.B)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "retain every legal 1-to-64 reference/residual extent exactly" in {
    test(new MappedBlockArtifactStoreAddressed(16, 63)) { dut =>
      initialize(dut)
      for (count <- 1 to 64) {
        val tag = Tag(count, count * 3L, count, lastBlock = count % 2 == 0)
        val values = Vector.tabulate(count)(index =>
          BigInt((count * 997 + index * 313) & 0xffff))
        load(dut, tag, values, descriptorStall = count % 3)
        if (count > 1) {
          Vector(0, (count - 1) / 2, count - 2).distinct.foreach { position =>
            read(dut, tag, position, values(position + 1), position % 2)
          }
        }
        release(dut, tag)
        dut.io.busy.expect(false.B)
      }
    }
  }

  it should "publish stable non-owning outcomes for unsupported extents" in {
    test(new MappedBlockArtifactStoreAddressed(8, 7)) { dut =>
      initialize(dut)
      Vector(0, 9).zipWithIndex.foreach { case (count, index) =>
        val tag = Tag(70 + index, 4, count, lastBlock = false)
        sendCfg(dut, tag)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        dut.io.descriptor.bits.reference.expect(0.U)
        dut.io.descriptor.bits.mappedCount.expect(0.U)
        dut.io.descriptor.bits.artifactAvailable.expect(false.B)
        dut.io.descriptor.bits.selectionStatus.expect(
          StreamStatus.UnsupportedConfig)
        acceptDescriptor(dut, stall = 3)
        dut.io.busy.expect(false.B)
      }
    }
  }

  it should "consume malformed commanded extents without exposing partial data" in {
    test(new MappedBlockArtifactStoreAddressed(8, 7)) { dut =>
      initialize(dut)
      val malformed = Vector(
        (false, false, 1),
        (true, false, 1),
        (false, true, 1),
        (false, false, 0))
      malformed.zipWithIndex.foreach { case ((badStart, badEnd, badCount), c) =>
        val tag = Tag(80 + c, c, 3, lastBlock = true)
        sendCfg(dut, tag)
        for (index <- 0 until 3) {
          val bad = index == (if (c == 0) 0 else 1)
          sendBeat(
            dut,
            10 + index,
            if (bad) badStart else index == 0,
            if (bad) badEnd else index == 2,
            if (bad) badCount else 1)
        }
        dut.io.descriptor.bits.artifactAvailable.expect(false.B)
        dut.io.descriptor.bits.selectionStatus.expect(
          StreamStatus.ProtocolViolation)
        acceptDescriptor(dut, stall = 2)
        dut.io.busy.expect(false.B)
      }

      val good = Tag(90, 0, 3, lastBlock = true)
      load(dut, good, Vector(4, 5, 6))
      read(dut, good, 1, 6)
      release(dut, good)
    }
  }

  it should "reject stale reads and releases while preserving the live owner" in {
    test(new MappedBlockArtifactStoreAddressed(16, 7)) { dut =>
      initialize(dut)
      val tag = Tag(101, 9, 4, lastBlock = false)
      val values = Vector[BigInt](55, 1, 2, 3)
      load(dut, tag, values)

      val stale = tag.copy(frameId = 102)
      pokeRead(dut, stale, 0)
      dut.io.read.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.readOut.valid.expect(false.B)

      pokeTag(stale, dut.io.release.bits.tag.frameId,
        dut.io.release.bits.tag.blockIndex, dut.io.release.bits.tag.itemCount,
        dut.io.release.bits.tag.lastBlock)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)

      read(dut, tag, 2, values(3), stall = 3)
      release(dut, tag)
    }
  }

  it should "fence release across an asserted read and a stalled response" in {
    test(new MappedBlockArtifactStoreAddressed(8, 7)) { dut =>
      initialize(dut)
      val tag = Tag(111, 0, 3, lastBlock = true)
      load(dut, tag, Vector(9, 17, 33))

      pokeRead(dut, tag, 0)
      pokeTag(tag, dut.io.release.bits.tag.frameId,
        dut.io.release.bits.tag.blockIndex, dut.io.release.bits.tag.itemCount,
        dut.io.release.bits.tag.lastBlock)
      dut.io.read.valid.poke(true.B)
      dut.io.release.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)

      for (_ <- 0 until 3) {
        dut.io.release.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.readOut.bits.mappedValue.expect(17.U)
      dut.io.readOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.readOut.ready.poke(false.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.busy.expect(false.B)
    }
  }
}
