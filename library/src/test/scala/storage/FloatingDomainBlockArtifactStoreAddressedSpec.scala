/*
 * ReMoZ | storage | FloatingDomainBlockArtifactStoreAddressedSpec
 *
 * - Publish exact compact and raw-only artifacts without partial fallback.
 * - Reject malformed blocks and addressed accesses without losing reuse.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.adapters.FloatingDomainBlockReplayAddressed
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact store/replay composition used only by focused RTL validation. */
private class FloatingDomainBlockRoundTripHarness(
    format: ScalarFormat,
    maxBlockSize: Int,
    maxSideItems: Int
) extends Module {
  private val width = format.storageBits
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, width)))
    val out = Decoupled(new BlockSample(width))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val store = Module(new FloatingDomainBlockArtifactStoreAddressed(
    format, maxBlockSize, maxSideItems))
  private val replay = Module(new FloatingDomainBlockReplayAddressed(
    format, maxBlockSize, maxSideItems))

  store.io.in <> io.in
  replay.io.descriptor <> store.io.descriptor
  store.io.denseRead <> replay.io.denseRead
  replay.io.denseIn <> store.io.denseOut
  store.io.sideRead <> replay.io.sideRead
  replay.io.sideIn <> store.io.sideOut
  store.io.rawRead <> replay.io.rawRead
  replay.io.rawIn <> store.io.rawOut
  store.io.release <> replay.io.release
  io.out <> replay.io.out

  io.error.valid := store.io.error.valid || replay.io.error.valid
  io.error.bits := Mux(
    store.io.error.valid, store.io.error.bits, replay.io.error.bits)
  io.busy := store.io.busy || replay.io.busy
}

/**
  * Covers exact compact storage, raw-only capacity fallback, explicit addresses,
  * ownership/reuse, malformed traffic, and both round-trip modes under stalls.
  */
class FloatingDomainBlockArtifactStoreAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "FloatingDomainBlockArtifactStoreAddressed"

  private val MaxBlock = 8
  private val MaxSide = 4

  private def initialize(
      dut: FloatingDomainBlockArtifactStoreAddressed
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.denseRead.valid.poke(false.B)
    dut.io.denseOut.ready.poke(false.B)
    dut.io.sideRead.valid.poke(false.B)
    dut.io.sideOut.ready.poke(false.B)
    dut.io.rawRead.valid.poke(false.B)
    dut.io.rawOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def pokeBlock(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      values: Seq[BigInt],
      frameId: Int,
      blockIndex: Int,
      lastBlock: Boolean,
      dirtyInactive: Option[(Int, BigInt)] = None,
      forcedCount: Option[Int] = None
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(forcedCount.getOrElse(values.size).U)
    dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
    for (index <- 0 until dut.maxBlockSize) {
      val value = dirtyInactive.collect {
        case (`index`, dirty) => dirty
      }.getOrElse(if (index < values.size) values(index) else BigInt(0))
      dut.io.in.bits.samples(index).poke(value.U)
    }
  }

  private def sendBlock(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      values: Seq[BigInt],
      frameId: Int,
      blockIndex: Int,
      lastBlock: Boolean
  ): Unit = {
    pokeBlock(dut, values, frameId, blockIndex, lastBlock)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def acceptDescriptor(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      expectedValues: Int,
      expectedBypass: Int,
      compact: Boolean,
      frameId: Int,
      blockIndex: Int,
      lastBlock: Boolean
  ): Unit = {
    var cycles = 0
    while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)
    for (_ <- 0 until 2) {
      dut.io.descriptor.bits.tag.frameId.expect(frameId.U)
      dut.io.descriptor.bits.tag.blockIndex.expect(blockIndex.U)
      dut.io.descriptor.bits.tag.itemCount.expect(expectedValues.U)
      dut.io.descriptor.bits.tag.lastBlock.expect(lastBlock.B)
      dut.io.descriptor.bits.compactAvailable.expect(compact.B)
      dut.io.descriptor.bits.bypassCount.expect(expectedBypass.U)
      dut.io.descriptor.bits.selectionStatus.expect(
        if (compact) StreamStatus.Success else StreamStatus.CapacityExceeded)
      dut.clock.step()
    }
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
  }

  private def readRaw(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      address: Int,
      expected: BigInt
  ): Unit = {
    dut.io.rawRead.bits.poke(address.U)
    dut.io.rawRead.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.rawRead.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.rawRead.valid.poke(false.B)
    cycles = 0
    while (!dut.io.rawOut.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    for (_ <- 0 until 2) {
      dut.io.rawOut.bits.position.expect(address.U)
      dut.io.rawOut.bits.storedBits.expect(expected.U)
      dut.clock.step()
    }
    dut.io.rawOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.rawOut.ready.poke(false.B)
  }

  private def readDense(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      address: Int,
      expectedData: BigInt,
      expectedSide: Boolean,
      itemCount: Int
  ): Unit = {
    dut.io.denseRead.bits.poke(address.U)
    dut.io.denseRead.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.denseRead.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.denseRead.valid.poke(false.B)
    cycles = 0
    while (!dut.io.denseOut.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.io.denseOut.bits.data.expect(expectedData.U)
    dut.io.denseOut.bits.needsSide.expect(expectedSide.B)
    dut.io.denseOut.bits.frameStart.expect((address == 0).B)
    dut.io.denseOut.bits.frameEnd.expect((address == itemCount - 1).B)
    dut.io.denseOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.denseOut.ready.poke(false.B)
  }

  private def readSide(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      address: Int,
      expected: BigInt
  ): Unit = {
    dut.io.sideRead.bits.poke(address.U)
    dut.io.sideRead.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.sideRead.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.sideRead.valid.poke(false.B)
    cycles = 0
    while (!dut.io.sideOut.valid.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.io.sideOut.bits.data.expect(expected.U)
    dut.io.sideOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.sideOut.ready.poke(false.B)
  }

  private def release(
      dut: FloatingDomainBlockArtifactStoreAddressed,
      frameId: Int,
      blockIndex: Int
  ): Unit = {
    dut.io.release.bits.frameId.poke(frameId.U)
    dut.io.release.bits.blockIndex.poke(blockIndex.U)
    dut.io.release.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.release.ready.peek().litToBoolean && cycles < 100) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 100)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "publish exact compact and raw-only artifacts without partial fallback" in {
    test(new FloatingDomainBlockArtifactStoreAddressed(
      ScalarFormat.binary32, MaxBlock, MaxSide)) { dut =>
      initialize(dut)

      val compactValues = Seq(
        BigInt("3f800000", 16), // finite normal
        BigInt("00000000", 16), // +0: exact zero-valued side payload
        BigInt("c0000000", 16), // finite normal
        BigInt("7fc12345", 16), // quiet NaN payload
        BigInt("00000001", 16), // subnormal
        BigInt("ff800000", 16), // -infinity
        BigInt("7f7fffff", 16)  // finite normal
      )
      val needsSide = Seq(false, true, false, true, true, true, false)
      val sideValues = Seq(
        compactValues(1), compactValues(3), compactValues(4), compactValues(5))

      sendBlock(dut, compactValues, frameId = 9, blockIndex = 2,
        lastBlock = false)
      dut.io.denseRead.ready.expect(false.B)
      dut.io.rawRead.ready.expect(false.B)
      acceptDescriptor(dut, compactValues.size, expectedBypass = 4,
        compact = true, frameId = 9, blockIndex = 2, lastBlock = false)

      readRaw(dut, 3, compactValues(3))
      readRaw(dut, 0, compactValues(0))
      compactValues.indices.foreach { index =>
        readDense(
          dut,
          index,
          if (needsSide(index)) BigInt(0) else compactValues(index),
          needsSide(index),
          compactValues.size
        )
      }
      sideValues.indices.foreach(index => readSide(dut, index, sideValues(index)))

      // Full block identity, not frame id alone, owns release.
      dut.io.release.bits.frameId.poke(9.U)
      dut.io.release.bits.blockIndex.poke(3.U)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      readRaw(dut, 1, compactValues(1))
      release(dut, frameId = 9, blockIndex = 2)
      dut.io.in.ready.expect(true.B)

      // Five exceptions exceed the four-entry side capacity. No compact child
      // descriptor or partial dense/side artifact is exposed.
      val rawOnlyValues = Seq(
        BigInt("00000000", 16), BigInt("80000000", 16),
        BigInt("00000001", 16), BigInt("7f800000", 16),
        BigInt("7f800001", 16), BigInt("3f000000", 16))
      sendBlock(dut, rawOnlyValues, frameId = 9, blockIndex = 3,
        lastBlock = true)
      acceptDescriptor(dut, rawOnlyValues.size, expectedBypass = 5,
        compact = false, frameId = 9, blockIndex = 3, lastBlock = true)

      dut.io.denseRead.bits.poke(0.U)
      dut.io.denseRead.valid.poke(true.B)
      dut.io.denseRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.denseRead.valid.poke(false.B)
      dut.io.denseOut.valid.expect(false.B)

      rawOnlyValues.indices.foreach(index =>
        readRaw(dut, index, rawOnlyValues(index)))
      release(dut, frameId = 9, blockIndex = 3)
      dut.io.in.ready.expect(true.B)
    }
  }

  it should "reject malformed blocks and addressed accesses without losing reuse" in {
    test(new FloatingDomainBlockArtifactStoreAddressed(
      ScalarFormat.binary32, MaxBlock, MaxSide)) { dut =>
      initialize(dut)

      pokeBlock(dut, Seq.empty, frameId = 1, blockIndex = 0,
        lastBlock = true, forcedCount = Some(0))
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.descriptor.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)

      pokeBlock(dut, Seq(BigInt("3f800000", 16)), frameId = 2,
        blockIndex = 0, lastBlock = true,
        dirtyInactive = Some(7 -> BigInt(1)))
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.in.ready.expect(true.B)

      val clean = Seq(BigInt("3f800000", 16), BigInt("40000000", 16))
      sendBlock(dut, clean, frameId = 3, blockIndex = 0, lastBlock = true)
      acceptDescriptor(dut, clean.size, expectedBypass = 0,
        compact = true, frameId = 3, blockIndex = 0, lastBlock = true)

      dut.io.rawRead.bits.poke(7.U)
      dut.io.rawRead.valid.poke(true.B)
      dut.io.rawRead.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.rawRead.valid.poke(false.B)
      dut.io.rawOut.valid.expect(false.B)
      readRaw(dut, 1, clean(1))
      release(dut, frameId = 3, blockIndex = 0)
      dut.io.in.ready.expect(true.B)
    }
  }

  private def pokeHarnessBlock(
      dut: FloatingDomainBlockRoundTripHarness,
      values: Seq[BigInt],
      frameId: Int,
      blockIndex: Int,
      lastBlock: Boolean,
      maxBlockSize: Int
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(lastBlock.B)
    for (index <- 0 until maxBlockSize)
      dut.io.in.bits.samples(index).poke(
        (if (index < values.size) values(index) else BigInt(0)).U)
  }

  private def roundTripBlock(
      dut: FloatingDomainBlockRoundTripHarness,
      values: Seq[BigInt],
      frameId: Int,
      blockIndex: Int,
      lastBlock: Boolean,
      maxBlockSize: Int,
      random: Random
  ): Unit = {
    pokeHarnessBlock(
      dut, values, frameId, blockIndex, lastBlock, maxBlockSize)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 3000) {
      dut.io.out.ready.poke((random.nextInt(3) != 0).B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 3000)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var received = 0
    while (received < values.size && cycles < 10000) {
      val ready = random.nextInt(4) != 0
      dut.io.out.ready.poke(ready.B)
      dut.io.error.valid.expect(false.B)
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.sample.expect(values(received).U)
        dut.io.out.bits.frameId.expect(frameId.U)
        dut.io.out.bits.blockIndex.expect(blockIndex.U)
        dut.io.out.bits.blockStart.expect((received == 0).B)
        dut.io.out.bits.blockEnd.expect((received == values.size - 1).B)
        dut.io.out.bits.frameStart.expect((blockIndex == 0 && received == 0).B)
        dut.io.out.bits.frameEnd.expect(
          (lastBlock && received == values.size - 1).B)
        if (ready) received += 1
      }
      dut.clock.step()
      cycles += 1
    }
    assert(received == values.size && cycles < 10000)
  }

  it should "round-trip compact and capacity-fallback blocks exactly under stalls" in {
    val maxBlockSize = 64
    val maxSideItems = 8
    test(new FloatingDomainBlockRoundTripHarness(
      ScalarFormat.binary32, maxBlockSize, maxSideItems)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      val random = new Random(0x46444241L)

      val compact = Vector.tabulate(64) { index =>
        if (index == 0) BigInt("00000000", 16)
        else if (index == 17) BigInt("7fc12345", 16)
        else if (index == 63) BigInt("ff800000", 16)
        else BigInt("3f000000", 16) + index
      }
      roundTripBlock(dut, compact, frameId = 44, blockIndex = 0,
        lastBlock = false, maxBlockSize = maxBlockSize, random = random)

      val rawOnly = Vector.tabulate(31) { index =>
        if (index < 9) BigInt(index) // +0 and eight subnormals
        else BigInt("40000000", 16) + index
      }
      roundTripBlock(dut, rawOnly, frameId = 44, blockIndex = 1,
        lastBlock = true, maxBlockSize = maxBlockSize, random = random)

      var cycles = 0
      while (dut.io.busy.peek().litToBoolean && cycles < 1000) {
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
    }
  }
}
