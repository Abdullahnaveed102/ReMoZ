/*
 * ReMoZ | bol1 | Binary32OddLatticeCandidateArtifactStoreAddressedSpec
 *
 * - Retain mixed candidates, derive exact metadata, and replay arbitrary addresses.
 * - Canonicalize all-bypass ownership and reject noncanonical source metadata atomically.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Locks durable candidate ownership, canonical metadata, and addressed reuse. */
class Binary32OddLatticeCandidateArtifactStoreAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeCandidateArtifactStoreAddressed"

  private final case class Entry(
      code: BigInt,
      bypassBits: BigInt = 0,
      bypass: Boolean = false
  )

  private final case class DescriptorSeen(
      available: Boolean,
      status: BigInt,
      scale: BigInt,
      base: BigInt,
      step: BigInt,
      width: BigInt,
      bypassCount: BigInt
  )

  private def initialize(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed
  ): Unit = {
    dut.io.decision.valid.poke(false.B)
    dut.io.candidateIn.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.read.valid.poke(false.B)
    dut.io.readOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def pokeDecisionTag(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  ): Unit = {
    dut.io.decision.bits.tag.frameId.poke(frameId.U)
    dut.io.decision.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.decision.bits.tag.itemCount.poke(itemCount.U)
    dut.io.decision.bits.tag.lastBlock.poke(lastBlock.B)
  }

  private def offerDecision(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean,
      available: Boolean,
      status: StreamStatus.Type,
      scale: Int,
      base: BigInt,
      step: BigInt
  ): Unit = {
    pokeDecisionTag(dut, frameId, blockIndex, itemCount, lastBlock)
    dut.io.decision.bits.candidateAvailable.poke(available.B)
    dut.io.decision.bits.selectionStatus.poke(status)
    dut.io.decision.bits.scale.poke(scale.S(9.W))
    dut.io.decision.bits.base.poke(base.S(64.W))
    dut.io.decision.bits.step.poke(step.U(64.W))
    dut.io.decision.valid.poke(true.B)
    dut.io.decision.ready.expect(true.B)
    dut.clock.step()
    dut.io.decision.valid.poke(false.B)
  }

  private def offerEntries(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      entries: Vector[Entry],
      blockIndex: Long = 0,
      lastBlock: Boolean = true,
      transform: (Int, Entry) => Entry = (_, entry) => entry,
      markerTransform: (Int, Boolean, Boolean) => (Boolean, Boolean) =
        (_, start, end) => (start, end)
  ): Unit = {
    entries.indices.foreach { index =>
      val entry = transform(index, entries(index))
      val expectedStart = index == 0 && blockIndex == 0
      val expectedEnd = index == entries.size - 1 && lastBlock
      val (start, end) = markerTransform(index, expectedStart, expectedEnd)
      dut.io.candidateIn.bits.code.poke(entry.code.U(64.W))
      dut.io.candidateIn.bits.bypassBits.poke(entry.bypassBits.U(32.W))
      dut.io.candidateIn.bits.bypass.poke(entry.bypass.B)
      dut.io.candidateIn.bits.nSamples.poke(1.U)
      dut.io.candidateIn.bits.frameStart.poke(start.B)
      dut.io.candidateIn.bits.frameEnd.poke(end.B)
      dut.io.candidateIn.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.candidateIn.ready.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20, "candidate store stopped accepting its commanded extent")
      dut.clock.step()
      dut.io.candidateIn.valid.poke(false.B)
    }
    // The final beat only commits aggregate registers. Descriptor derivation
    // occupies the following cycle and therefore cannot be visible yet.
    dut.io.candidateIn.ready.expect(false.B)
    dut.io.descriptor.valid.expect(false.B)
    dut.clock.step()
  }

  private def snapshotDescriptor(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed
  ): DescriptorSeen = DescriptorSeen(
    dut.io.descriptor.bits.candidateAvailable.peek().litToBoolean,
    dut.io.descriptor.bits.selectionStatus.peek().litValue,
    dut.io.descriptor.bits.scale.peek().litValue,
    dut.io.descriptor.bits.base.peek().litValue,
    dut.io.descriptor.bits.step.peek().litValue,
    dut.io.descriptor.bits.bitWidth.peek().litValue,
    dut.io.descriptor.bits.bypassCount.peek().litValue
  )

  private def acceptDescriptor(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      stall: Int = 2
  ): DescriptorSeen = {
    var cycles = 0
    while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "candidate store did not publish its atomic outcome")
    val seen = snapshotDescriptor(dut)
    for (_ <- 0 until stall) {
      dut.io.descriptor.valid.expect(true.B)
      assert(snapshotDescriptor(dut) == seen,
        "candidate descriptor changed while backpressured")
      dut.clock.step()
    }
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
    seen
  }

  private def pokeReadTag(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  ): Unit = {
    dut.io.read.bits.tag.frameId.poke(frameId.U)
    dut.io.read.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.read.bits.tag.itemCount.poke(itemCount.U)
    dut.io.read.bits.tag.lastBlock.poke(lastBlock.B)
  }

  private def readEntry(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      position: Int,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean,
      stall: Int = 1
  ): Entry = {
    pokeReadTag(dut, frameId, blockIndex, itemCount, lastBlock)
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
    assert(cycles < 10, "candidate addressed read did not return")
    val response = Entry(
      dut.io.readOut.bits.code.peek().litValue,
      dut.io.readOut.bits.bypassBits.peek().litValue,
      dut.io.readOut.bits.bypass.peek().litToBoolean
    )
    dut.io.readOut.bits.tag.frameId.expect(frameId.U)
    dut.io.readOut.bits.tag.blockIndex.expect(blockIndex.U)
    dut.io.readOut.bits.tag.itemCount.expect(itemCount.U)
    dut.io.readOut.bits.tag.lastBlock.expect(lastBlock.B)
    dut.io.readOut.bits.position.expect(position.U)
    for (_ <- 0 until stall) {
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.bits.code.expect(response.code.U)
      dut.io.readOut.bits.bypassBits.expect(response.bypassBits.U)
      dut.io.readOut.bits.bypass.expect(response.bypass.B)
      dut.clock.step()
    }
    dut.io.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.readOut.ready.poke(false.B)
    response
  }

  private def release(
      dut: Binary32OddLatticeCandidateArtifactStoreAddressed,
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  ): Unit = {
    dut.io.release.bits.tag.frameId.poke(frameId.U)
    dut.io.release.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.release.bits.tag.itemCount.poke(itemCount.U)
    dut.io.release.bits.tag.lastBlock.poke(lastBlock.B)
    dut.io.release.valid.poke(true.B)
    dut.io.release.ready.expect(true.B)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  it should "retain mixed candidates, derive exact metadata, and replay arbitrary addresses" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val entries = Vector(
          Entry(0),
          Entry(1),
          Entry(0, BigInt("80000000", 16), bypass = true),
          Entry((BigInt(1) << 63) - 1),
          Entry(BigInt("ffffffffffffffff", 16)),
          Entry(0, BigInt("7fc12345", 16), bypass = true)
        )
        offerDecision(
          dut, 7, 0, entries.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = -3, base = -17, step = 5
        )
        offerEntries(dut, entries)
        val descriptor = acceptDescriptor(dut, stall = 3)
        assert(descriptor == DescriptorSeen(
          available = true,
          status = StreamStatus.Success.litValue,
          scale = -3,
          base = -17,
          step = 5,
          width = 64,
          bypassCount = 2
        ))

        Seq(4, 0, 5, 2, 3, 1).foreach { position =>
          assert(readEntry(
            dut, position, 7, 0, entries.size, lastBlock = true,
            stall = 2
          ) == entries(position))
        }
        release(dut, 7, 0, entries.size, lastBlock = true)
        dut.io.busy.expect(false.B)
        dut.io.decision.ready.expect(true.B)
    }
  }

  it should "canonicalize all-bypass ownership and reject noncanonical source metadata atomically" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val bypass = Vector(
          Entry(0, 0, bypass = true),
          Entry(0, BigInt("80000001", 16), bypass = true),
          Entry(0, BigInt("7f800000", 16), bypass = true)
        )

        offerDecision(
          dut, 11, 0, bypass.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 0, base = 0, step = 1
        )
        offerEntries(dut, bypass)
        assert(acceptDescriptor(dut) == DescriptorSeen(
          available = true,
          status = StreamStatus.Success.litValue,
          scale = 0,
          base = 0,
          step = 1,
          width = 0,
          bypassCount = bypass.size
        ))
        release(dut, 11, 0, bypass.size, lastBlock = true)

        offerDecision(
          dut, 12, 0, bypass.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 1, base = 0, step = 1
        )
        offerEntries(dut, bypass)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.InternalError)
        val rejected = acceptDescriptor(dut, stall = 0)
        assert(!rejected.available)
        assert(rejected.status == StreamStatus.InternalError.litValue)
        assert(rejected.scale == 0 && rejected.base == 0 &&
          rejected.step == 0 && rejected.width == 0 &&
          rejected.bypassCount == 0)
        dut.io.decision.ready.expect(true.B)
    }
  }

  it should "forward unavailable proof outcomes without consuming candidate data" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        offerDecision(
          dut, 21, 3, 4, lastBlock = false,
          available = false, StreamStatus.CapacityExceeded,
          scale = 0, base = 0, step = 0
        )
        dut.io.candidateIn.bits.code.poke(3.U)
        dut.io.candidateIn.bits.bypassBits.poke(0.U)
        dut.io.candidateIn.bits.bypass.poke(false.B)
        dut.io.candidateIn.bits.nSamples.poke(1.U)
        dut.io.candidateIn.bits.frameStart.poke(false.B)
        dut.io.candidateIn.bits.frameEnd.poke(false.B)
        dut.io.candidateIn.valid.poke(true.B)
        dut.io.candidateIn.ready.expect(false.B)
        val rejected = acceptDescriptor(dut, stall = 3)
        dut.io.candidateIn.ready.expect(false.B)
        dut.io.candidateIn.valid.poke(false.B)
        assert(!rejected.available)
        assert(rejected.status == StreamStatus.CapacityExceeded.litValue)
        dut.io.busy.expect(false.B)
        dut.io.decision.ready.expect(true.B)
    }
  }

  it should "hide malformed late candidates, then recover without stale publication" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val entries = Vector(Entry(0), Entry(1), Entry(2), Entry(3))
        offerDecision(
          dut, 31, 0, entries.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 0, base = 1, step = 3
        )
        offerEntries(
          dut,
          entries,
          markerTransform = (index, start, end) =>
            if (index == entries.size - 1) (start, false) else (start, end)
        )
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        val rejected = acceptDescriptor(dut, stall = 1)
        assert(!rejected.available)
        assert(rejected.status == StreamStatus.ProtocolViolation.litValue)

        val clean = Vector(Entry(0), Entry(7))
        offerDecision(
          dut, 32, 0, clean.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 0, base = -2, step = 3
        )
        offerEntries(dut, clean)
        val accepted = acceptDescriptor(dut)
        assert(accepted.available && accepted.width == 3)
        assert(readEntry(dut, 1, 32, 0, clean.size, lastBlock = true) == clean(1))
        release(dut, 32, 0, clean.size, lastBlock = true)
    }
  }

  it should "preserve a live artifact across invalid reads, wrong releases, and release fences" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val entries = Vector(Entry(0), Entry(2), Entry(4))
        offerDecision(
          dut, 41, 0, entries.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 0, base = 1, step = 3
        )
        offerEntries(dut, entries)
        assert(acceptDescriptor(dut).available)

        // A wrong full tag is consumed as a protocol error with no response.
        pokeReadTag(dut, 42, 0, entries.size, lastBlock = true)
        dut.io.read.bits.position.poke(0.U)
        dut.io.read.valid.poke(true.B)
        dut.io.read.ready.expect(true.B)
        dut.clock.step()
        dut.io.read.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.clock.step(2)
        dut.io.readOut.valid.expect(false.B)

        // A wrong release also preserves ownership.
        dut.io.release.bits.tag.frameId.poke(41.U)
        dut.io.release.bits.tag.blockIndex.poke(0.U)
        dut.io.release.bits.tag.itemCount.poke((entries.size + 1).U)
        dut.io.release.bits.tag.lastBlock.poke(true.B)
        dut.io.release.valid.poke(true.B)
        dut.io.release.ready.expect(true.B)
        dut.clock.step()
        dut.io.release.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.busy.expect(true.B)

        // An asserted read owns the arbitration edge and fences release.
        pokeReadTag(dut, 41, 0, entries.size, lastBlock = true)
        dut.io.read.bits.position.poke(2.U)
        dut.io.read.valid.poke(true.B)
        dut.io.release.bits.tag.frameId.poke(41.U)
        dut.io.release.bits.tag.blockIndex.poke(0.U)
        dut.io.release.bits.tag.itemCount.poke(entries.size.U)
        dut.io.release.bits.tag.lastBlock.poke(true.B)
        dut.io.release.valid.poke(true.B)
        dut.io.release.ready.expect(false.B)
        dut.io.read.ready.expect(true.B)
        dut.clock.step()
        dut.io.read.valid.poke(false.B)
        dut.io.release.ready.expect(false.B)
        var cycles = 0
        while (!dut.io.readOut.valid.peek().litToBoolean && cycles < 10) {
          dut.io.release.ready.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 10)
        dut.io.release.ready.expect(false.B)
        dut.io.readOut.bits.code.expect(entries(2).code.U)
        dut.io.readOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.readOut.ready.poke(false.B)
        dut.io.release.ready.expect(true.B)
        dut.clock.step()
        dut.io.release.valid.poke(false.B)
        dut.io.busy.expect(false.B)
    }
  }

  it should "serialize addressed reads and reject out-of-range positions without losing ownership" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val entries = Vector(Entry(0), Entry(1), Entry(BigInt(1) << 62))
        offerDecision(
          dut, 51, 0, entries.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = 0, base = 1, step = 3
        )
        offerEntries(dut, entries)
        val descriptor = acceptDescriptor(dut)
        assert(descriptor.available && descriptor.width == 63)

        // Launch one read and hold a second correct request throughout both
        // the synchronous-memory latency and the backpressured response.
        pokeReadTag(dut, 51, 0, entries.size, lastBlock = true)
        dut.io.read.bits.position.poke(1.U)
        dut.io.read.valid.poke(true.B)
        dut.io.read.ready.expect(true.B)
        dut.clock.step()

        dut.io.read.bits.position.poke(2.U)
        dut.io.read.ready.expect(false.B)
        dut.clock.step()
        dut.io.readOut.valid.expect(true.B)
        dut.io.readOut.bits.position.expect(1.U)
        dut.io.readOut.bits.code.expect(entries(1).code.U)
        for (_ <- 0 until 2) {
          dut.io.read.ready.expect(false.B)
          dut.io.readOut.valid.expect(true.B)
          dut.io.readOut.bits.code.expect(entries(1).code.U)
          dut.clock.step()
        }
        dut.io.read.valid.poke(false.B)
        dut.io.readOut.ready.poke(true.B)
        dut.clock.step()
        dut.io.readOut.ready.poke(false.B)
        dut.io.read.ready.expect(true.B)

        // The first position outside the retained extent is consumed as one
        // error pulse, returns no data, and leaves the artifact readable.
        pokeReadTag(dut, 51, 0, entries.size, lastBlock = true)
        dut.io.read.bits.position.poke(entries.size.U)
        dut.io.read.valid.poke(true.B)
        dut.io.read.ready.expect(true.B)
        dut.clock.step()
        dut.io.read.valid.poke(false.B)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        dut.io.readOut.valid.expect(false.B)
        dut.clock.step()
        dut.io.error.valid.expect(false.B)

        assert(readEntry(
          dut, 2, 51, 0, entries.size, lastBlock = true
        ) == entries(2))
        release(dut, 51, 0, entries.size, lastBlock = true)
        dut.io.busy.expect(false.B)
    }
  }

  it should "reject every noncanonical candidate field atomically and recover" in {
    test(new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 8)) {
      dut =>
        initialize(dut)
        val malformedCases = Vector(
          Vector(Entry(0, bypassBits = 1)),
          Vector(Entry(1, bypassBits = 0, bypass = true)),
          Vector(Entry(0, bypassBits = BigInt("3f800000", 16), bypass = true))
        )

        malformedCases.zipWithIndex.foreach { case (entries, index) =>
          offerDecision(
            dut, 60 + index, 0, entries.size, lastBlock = true,
            available = true, StreamStatus.Success,
            scale = 0, base = 0, step = 1
          )
          offerEntries(dut, entries)
          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          val rejected = acceptDescriptor(dut, stall = 1)
          assert(!rejected.available)
          assert(rejected.status == StreamStatus.MalformedStream.litValue)
          assert(rejected.scale == 0 && rejected.base == 0 &&
            rejected.step == 0 && rejected.width == 0 &&
            rejected.bypassCount == 0)
        }

        val clean = Vector(Entry(0), Entry(1))
        offerDecision(
          dut, 63, 0, clean.size, lastBlock = true,
          available = true, StreamStatus.Success,
          scale = -2, base = -1, step = 5
        )
        offerEntries(dut, clean)
        val accepted = acceptDescriptor(dut)
        assert(accepted.available && accepted.width == 1)
        assert(readEntry(
          dut, 1, 63, 0, clean.size, lastBlock = true
        ) == clean(1))
        release(dut, 63, 0, clean.size, lastBlock = true)
    }
  }

}
