/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockStrictSelectorSpec
 *
 * - Apply strict-smaller selection and make raw win ties.
 * - Fallback to raw for unavailable, all-bypass, and malformed candidates.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

class Binary32OddLatticeBlockStrictSelectorSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockStrictSelector"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private final case class Cost(
      mode: Int,
      numericCount: Int,
      bitmapBytes: BigInt,
      codeBits: BigInt,
      codeBytes: BigInt,
      bypassBytes: BigInt,
      rawBytes: BigInt,
      candidateBytes: BigInt
  )

  private def oracle(n: Int, b: Int, w: Int): Cost = {
    require(n >= 1 && n <= 64)
    require(b >= 0 && b < n)
    require(w >= 0 && w <= 64)
    val numeric = n - b
    val bitmap = if (b == 0) BigInt(0) else BigInt((n + 7) / 8)
    val bits = BigInt(numeric) * w
    val codeBytes = (bits + 7) / 8
    val bypassBytes = BigInt(4) * b
    Cost(
      if (b == 0) Binary32OddLatticeBlockFormat.NumericMode
      else Binary32OddLatticeBlockFormat.MixedMode,
      numeric,
      bitmap,
      bits,
      codeBytes,
      bypassBytes,
      BigInt(2) + BigInt(4) * n,
      BigInt(13) + bitmap + codeBytes + bypassBytes
    )
  }

  private def pokeTag(target: BlockTag, value: Tag): Unit = {
    target.frameId.poke(value.frameId.U)
    target.blockIndex.poke(value.blockIndex.U)
    target.itemCount.poke(value.itemCount.U)
    target.lastBlock.poke(value.lastBlock.B)
  }

  private def initialize(
      dut: Binary32OddLatticeBlockStrictSelector): Unit = {
    dut.io.rawDescriptor.valid.poke(false.B)
    dut.io.cost.valid.poke(false.B)
    dut.io.decision.ready.poke(false.B)
  }

  private def pokeRaw(
      dut: Binary32OddLatticeBlockStrictSelector,
      tag: Tag,
      available: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success
  ): Unit = {
    pokeTag(dut.io.rawDescriptor.bits.tag, tag)
    dut.io.rawDescriptor.bits.artifactAvailable.poke(available.B)
    dut.io.rawDescriptor.bits.selectionStatus.poke(status)
  }

  private def pokeCandidateCost(
      dut: Binary32OddLatticeBlockStrictSelector,
      tag: Tag,
      bypassCount: Int,
      bitWidth: Int,
      ownerLive: Boolean = true,
      costAvailable: Boolean = true,
      status: StreamStatus.Type = StreamStatus.Success,
      rawCostAvailable: Boolean = true
  ): Unit = {
    pokeTag(dut.io.cost.bits.tag, tag)
    val rawBytes =
      if (tag.itemCount >= 1 && tag.itemCount <= 64)
        BigInt(2) + BigInt(4) * tag.itemCount
      else BigInt(0)
    val candidate =
      if (costAvailable) Some(oracle(tag.itemCount, bypassCount, bitWidth))
      else None

    dut.io.cost.bits.rawCostAvailable.poke(rawCostAvailable.B)
    dut.io.cost.bits.candidateOwnerLive.poke(ownerLive.B)
    dut.io.cost.bits.candidateCostAvailable.poke(costAvailable.B)
    dut.io.cost.bits.selectionStatus.poke(status)
    dut.io.cost.bits.scale.poke(
      (if (ownerLive) -12 else 0).S(9.W))
    dut.io.cost.bits.base.poke(
      (if (ownerLive) BigInt(-33) else BigInt(0)).S(64.W))
    dut.io.cost.bits.step.poke(
      (if (ownerLive) BigInt(5) else BigInt(0)).U)
    dut.io.cost.bits.bitWidth.poke(
      (if (ownerLive) bitWidth else 0).U)
    dut.io.cost.bits.bypassCount.poke(
      (if (ownerLive) bypassCount else 0).U)
    dut.io.cost.bits.candidateMode.poke(
      candidate.map(_.mode)
        .getOrElse(Binary32OddLatticeBlockFormat.RawMode).U)
    dut.io.cost.bits.numericCount.poke(
      candidate.map(_.numericCount).getOrElse(0).U)
    dut.io.cost.bits.bitmapByteCount.poke(
      candidate.map(_.bitmapBytes).getOrElse(BigInt(0)).U)
    dut.io.cost.bits.codeBitCount.poke(
      candidate.map(_.codeBits).getOrElse(BigInt(0)).U)
    dut.io.cost.bits.codeByteCount.poke(
      candidate.map(_.codeBytes).getOrElse(BigInt(0)).U)
    dut.io.cost.bits.bypassByteCount.poke(
      candidate.map(_.bypassBytes).getOrElse(BigInt(0)).U)
    dut.io.cost.bits.rawBlockByteCount.poke(rawBytes.U)
    dut.io.cost.bits.candidateBlockByteCount.poke(
      candidate.map(_.candidateBytes).getOrElse(BigInt(0)).U)
  }

  private def pokeAllBypassCost(
      dut: Binary32OddLatticeBlockStrictSelector,
      tag: Tag
  ): Unit = {
    pokeTag(dut.io.cost.bits.tag, tag)
    dut.io.cost.bits.rawCostAvailable.poke(true.B)
    dut.io.cost.bits.candidateOwnerLive.poke(true.B)
    dut.io.cost.bits.candidateCostAvailable.poke(false.B)
    dut.io.cost.bits.selectionStatus.poke(StreamStatus.Success)
    dut.io.cost.bits.scale.poke(0.S)
    dut.io.cost.bits.base.poke(0.S)
    dut.io.cost.bits.step.poke(1.U)
    dut.io.cost.bits.bitWidth.poke(0.U)
    dut.io.cost.bits.bypassCount.poke(tag.itemCount.U)
    dut.io.cost.bits.candidateMode.poke(
      Binary32OddLatticeBlockFormat.RawMode.U)
    dut.io.cost.bits.numericCount.poke(0.U)
    dut.io.cost.bits.bitmapByteCount.poke(0.U)
    dut.io.cost.bits.codeBitCount.poke(0.U)
    dut.io.cost.bits.codeByteCount.poke(0.U)
    dut.io.cost.bits.bypassByteCount.poke(0.U)
    dut.io.cost.bits.rawBlockByteCount.poke(
      (BigInt(2) + BigInt(4) * tag.itemCount).U)
    dut.io.cost.bits.candidateBlockByteCount.poke(0.U)
  }

  private def awaitDecision(
      dut: Binary32OddLatticeBlockStrictSelector,
      maxCycles: Int = 16
  ): Int = {
    var waited = 0
    while (!dut.io.decision.valid.peek().litToBoolean &&
        waited < maxCycles) {
      dut.io.busy.expect(true.B)
      dut.io.rawDescriptor.ready.expect(false.B)
      dut.io.cost.ready.expect(false.B)
      dut.clock.step()
      waited += 1
    }
    assert(dut.io.decision.valid.peek().litToBoolean,
      s"decision did not arrive within $maxCycles cycles")
    waited
  }

  private def capturePair(
      dut: Binary32OddLatticeBlockStrictSelector): Unit = {
    dut.io.rawDescriptor.valid.poke(true.B)
    dut.io.cost.valid.poke(true.B)
    dut.io.rawDescriptor.ready.expect(true.B)
    dut.io.cost.ready.expect(true.B)
    dut.clock.step()
    dut.io.rawDescriptor.valid.poke(false.B)
    dut.io.cost.valid.poke(false.B)
    awaitDecision(dut)
  }

  private def consume(
      dut: Binary32OddLatticeBlockStrictSelector): Unit = {
    dut.io.decision.ready.poke(true.B)
    dut.clock.step()
    dut.io.decision.ready.poke(false.B)
    dut.io.decision.valid.expect(false.B)
  }

  private def expectTags(
      dut: Binary32OddLatticeBlockStrictSelector,
      raw: Tag,
      candidate: Tag
  ): Unit = {
    dut.io.decision.bits.rawTag.frameId.expect(raw.frameId.U)
    dut.io.decision.bits.rawTag.blockIndex.expect(raw.blockIndex.U)
    dut.io.decision.bits.rawTag.itemCount.expect(raw.itemCount.U)
    dut.io.decision.bits.rawTag.lastBlock.expect(raw.lastBlock.B)
    dut.io.decision.bits.candidateTag.frameId.expect(candidate.frameId.U)
    dut.io.decision.bits.candidateTag.blockIndex.expect(candidate.blockIndex.U)
    dut.io.decision.bits.candidateTag.itemCount.expect(candidate.itemCount.U)
    dut.io.decision.bits.candidateTag.lastBlock.expect(candidate.lastBlock.B)
  }

  /** Snapshot every physical decision leaf for whole-token stall checks. */
  private def decisionSnapshot(
      dut: Binary32OddLatticeBlockStrictSelector
  ): Vector[BigInt] = {
    val result = dut.io.decision.bits
    Vector(
      result.rawTag.frameId.peek().litValue,
      result.rawTag.blockIndex.peek().litValue,
      result.rawTag.itemCount.peek().litValue,
      result.rawTag.lastBlock.peek().litValue,
      result.candidateTag.frameId.peek().litValue,
      result.candidateTag.blockIndex.peek().litValue,
      result.candidateTag.itemCount.peek().litValue,
      result.candidateTag.lastBlock.peek().litValue,
      result.rawOwnerLive.peek().litValue,
      result.candidateOwnerLive.peek().litValue,
      result.serializeAvailable.peek().litValue,
      result.selectionStatus.peek().litValue,
      result.candidateStatus.peek().litValue,
      result.selectedMode.peek().litValue,
      result.scale.peek().litValue,
      result.base.peek().litValue,
      result.step.peek().litValue,
      result.bitWidth.peek().litValue,
      result.bypassCount.peek().litValue,
      result.numericCount.peek().litValue,
      result.bitmapByteCount.peek().litValue,
      result.codeBitCount.peek().litValue,
      result.codeByteCount.peek().litValue,
      result.bypassByteCount.peek().litValue,
      result.rawBlockByteCount.peek().litValue,
      result.candidateBlockByteCount.peek().litValue,
      result.selectedBlockByteCount.peek().litValue
    )
  }

  it should "apply strict-smaller selection and make raw win ties" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val cases = Seq(
        (Tag(1, 0, 64, false), 0, 1,
          Binary32OddLatticeBlockFormat.NumericMode),
        (Tag(1, 1, 4, false), 0, 9,
          Binary32OddLatticeBlockFormat.RawMode),
        (Tag(1, 2, 4, true), 0, 11,
          Binary32OddLatticeBlockFormat.RawMode)
      )

      for ((tag, bypass, width, expectedMode) <- cases) {
        val expected = oracle(tag.itemCount, bypass, width)
        pokeRaw(dut, tag)
        pokeCandidateCost(dut, tag, bypass, width)
        capturePair(dut)

        dut.io.error.valid.expect(false.B)
        expectTags(dut, tag, tag)
        dut.io.decision.bits.rawOwnerLive.expect(true.B)
        dut.io.decision.bits.candidateOwnerLive.expect(true.B)
        dut.io.decision.bits.serializeAvailable.expect(true.B)
        dut.io.decision.bits.selectionStatus.expect(StreamStatus.Success)
        dut.io.decision.bits.candidateStatus.expect(StreamStatus.Success)
        dut.io.decision.bits.selectedMode.expect(expectedMode.U)
        dut.io.decision.bits.rawBlockByteCount.expect(expected.rawBytes.U)
        dut.io.decision.bits.candidateBlockByteCount.expect(
          expected.candidateBytes.U)
        val selected =
          if (expectedMode == Binary32OddLatticeBlockFormat.RawMode)
            expected.rawBytes else expected.candidateBytes
        dut.io.decision.bits.selectedBlockByteCount.expect(selected.U)
        consume(dut)
      }
    }
  }

  it should "fallback to raw for unavailable, all-bypass, and malformed candidates" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)

      val unavailable = Tag(2, 0, 13, false)
      pokeRaw(dut, unavailable)
      pokeCandidateCost(
        dut,
        unavailable,
        bypassCount = 0,
        bitWidth = 0,
        ownerLive = false,
        costAvailable = false,
        status = StreamStatus.ErrorBoundViolation)
      capturePair(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.decision.bits.serializeAvailable.expect(true.B)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.RawMode.U)
      dut.io.decision.bits.candidateOwnerLive.expect(false.B)
      dut.io.decision.bits.candidateStatus.expect(
        StreamStatus.ErrorBoundViolation)
      consume(dut)

      val allBypass = Tag(2, 1, 8, false)
      pokeRaw(dut, allBypass)
      pokeAllBypassCost(dut, allBypass)
      capturePair(dut)
      dut.io.error.valid.expect(false.B)
      dut.io.decision.bits.serializeAvailable.expect(true.B)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.RawMode.U)
      dut.io.decision.bits.candidateOwnerLive.expect(true.B)
      dut.io.decision.bits.step.expect(1.U)
      dut.io.decision.bits.bypassCount.expect(8.U)
      consume(dut)

      val malformed = Tag(2, 2, 64, true)
      pokeRaw(dut, malformed)
      pokeCandidateCost(dut, malformed, bypassCount = 1, bitWidth = 1)
      dut.io.cost.bits.codeByteCount.poke(99.U)
      capturePair(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.decision.bits.serializeAvailable.expect(true.B)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.RawMode.U)
      dut.io.decision.bits.candidateOwnerLive.expect(true.B)
      consume(dut)
    }
  }

  it should "select a canonical strictly-smaller mixed candidate" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val tag = Tag(6, 0, 64, true)
      val expected = oracle(tag.itemCount, b = 1, w = 1)
      assert(expected.mode == Binary32OddLatticeBlockFormat.MixedMode)
      assert(expected.candidateBytes < expected.rawBytes)

      pokeRaw(dut, tag)
      pokeCandidateCost(dut, tag, bypassCount = 1, bitWidth = 1)
      capturePair(dut)

      dut.io.error.valid.expect(false.B)
      dut.io.decision.bits.serializeAvailable.expect(true.B)
      dut.io.decision.bits.selectionStatus.expect(StreamStatus.Success)
      dut.io.decision.bits.candidateStatus.expect(StreamStatus.Success)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.MixedMode.U)
      dut.io.decision.bits.numericCount.expect(expected.numericCount.U)
      dut.io.decision.bits.bitmapByteCount.expect(expected.bitmapBytes.U)
      dut.io.decision.bits.codeBitCount.expect(expected.codeBits.U)
      dut.io.decision.bits.codeByteCount.expect(expected.codeBytes.U)
      dut.io.decision.bits.bypassByteCount.expect(expected.bypassBytes.U)
      dut.io.decision.bits.selectedBlockByteCount.expect(
        expected.candidateBytes.U)
      consume(dut)
    }
  }

  it should "reject malformed candidate metadata and section accounting through raw" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val corruptions = Seq[(String,
          Binary32OddLatticeBlockStrictSelector => Unit)](
        "scale outside the binary32 domain" -> { d =>
          d.io.cost.bits.scale.poke((-150).S(9.W))
        },
        "zero step" -> { d => d.io.cost.bits.step.poke(0.U) },
        "even step" -> { d => d.io.cost.bits.step.poke(4.U) },
        "wrong mode" -> { d =>
          d.io.cost.bits.candidateMode.poke(
            Binary32OddLatticeBlockFormat.NumericMode.U)
        },
        "wrong numeric count" -> { d =>
          d.io.cost.bits.numericCount.poke(62.U)
        },
        "wrong bitmap byte count" -> { d =>
          d.io.cost.bits.bitmapByteCount.poke(7.U)
        },
        "wrong code bit count" -> { d =>
          d.io.cost.bits.codeBitCount.poke(62.U)
        },
        "wrong code byte count" -> { d =>
          d.io.cost.bits.codeByteCount.poke(7.U)
        },
        "wrong bypass byte count" -> { d =>
          d.io.cost.bits.bypassByteCount.poke(8.U)
        },
        "wrong candidate byte count" -> { d =>
          d.io.cost.bits.candidateBlockByteCount.poke(32.U)
        }
      )

      for (((label, corrupt), index) <- corruptions.zipWithIndex) {
        withClue(s"$label: ") {
          val tag = Tag(7, index, 64, index == corruptions.size - 1)
          val expected = oracle(tag.itemCount, b = 1, w = 1)
          pokeRaw(dut, tag)
          pokeCandidateCost(dut, tag, bypassCount = 1, bitWidth = 1)
          corrupt(dut)
          capturePair(dut)

          dut.io.error.valid.expect(true.B)
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
          dut.io.decision.bits.serializeAvailable.expect(true.B)
          dut.io.decision.bits.selectionStatus.expect(StreamStatus.Success)
          dut.io.decision.bits.selectedMode.expect(
            Binary32OddLatticeBlockFormat.RawMode.U)
          dut.io.decision.bits.rawOwnerLive.expect(true.B)
          dut.io.decision.bits.candidateOwnerLive.expect(true.B)
          dut.io.decision.bits.selectedBlockByteCount.expect(
            expected.rawBytes.U)
          consume(dut)
        }
      }
    }
  }

  it should "make raw absence and every full-tag mismatch terminal" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)

      val base = Tag(3, 7, 16, false)
      pokeRaw(
        dut,
        base,
        available = false,
        status = StreamStatus.CapacityExceeded)
      pokeCandidateCost(dut, base, bypassCount = 0, bitWidth = 1)
      capturePair(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
      dut.io.decision.bits.serializeAvailable.expect(false.B)
      dut.io.decision.bits.selectionStatus.expect(
        StreamStatus.CapacityExceeded)
      dut.io.decision.bits.rawOwnerLive.expect(false.B)
      dut.io.decision.bits.candidateOwnerLive.expect(true.B)
      dut.io.decision.bits.selectedBlockByteCount.expect(0.U)
      consume(dut)

      val mismatches = Seq(
        base.copy(frameId = base.frameId + 1),
        base.copy(blockIndex = base.blockIndex + 1),
        base.copy(itemCount = base.itemCount + 1),
        base.copy(lastBlock = !base.lastBlock)
      )
      for ((candidate, index) <- mismatches.zipWithIndex) {
        val raw = base.copy(blockIndex = 20 + index)
        val adjusted = candidate.copy(blockIndex =
          if (index == 1) raw.blockIndex + 1 else raw.blockIndex)
        pokeRaw(dut, raw)
        pokeCandidateCost(dut, adjusted, bypassCount = 0, bitWidth = 1)
        capturePair(dut)
        dut.io.error.valid.expect(true.B)
        dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        expectTags(dut, raw, adjusted)
        dut.io.decision.bits.serializeAvailable.expect(false.B)
        dut.io.decision.bits.selectionStatus.expect(
          StreamStatus.ProtocolViolation)
        dut.io.decision.bits.rawOwnerLive.expect(true.B)
        dut.io.decision.bits.candidateOwnerLive.expect(true.B)
        dut.io.decision.bits.selectedBlockByteCount.expect(0.U)
        consume(dut)
      }
    }
  }

  it should "make malformed raw terminal but recover malformed cost through raw" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val tag = Tag(4, 0, 9, true)

      pokeRaw(
        dut,
        tag,
        available = true,
        status = StreamStatus.InternalError)
      pokeCandidateCost(dut, tag, 0, 1)
      capturePair(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.decision.bits.serializeAvailable.expect(false.B)
      dut.io.decision.bits.rawOwnerLive.expect(true.B)
      consume(dut)

      pokeRaw(dut, tag.copy(blockIndex = 1))
      pokeCandidateCost(
        dut,
        tag.copy(blockIndex = 1),
        bypassCount = 0,
        bitWidth = 1,
        rawCostAvailable = false)
      capturePair(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.decision.bits.serializeAvailable.expect(true.B)
      dut.io.decision.bits.selectionStatus.expect(StreamStatus.Success)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.RawMode.U)
      dut.io.decision.bits.rawBlockByteCount.expect(38.U)
      dut.io.decision.bits.selectedBlockByteCount.expect(38.U)
      dut.io.decision.bits.candidateOwnerLive.expect(true.B)
      consume(dut)
    }
  }

  it should "reserve either input order and hold a stable backpressured decision" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val tag = Tag(5, 9, 64, true)
      pokeRaw(dut, tag)
      pokeCandidateCost(dut, tag, 0, 1)

      dut.io.cost.valid.poke(true.B)
      dut.io.cost.ready.expect(true.B)
      dut.clock.step()
      dut.io.cost.valid.poke(false.B)
      dut.io.cost.ready.expect(false.B)
      dut.io.rawDescriptor.ready.expect(true.B)
      dut.io.busy.expect(true.B)

      dut.io.rawDescriptor.valid.poke(true.B)
      dut.clock.step()
      dut.io.rawDescriptor.valid.poke(false.B)
      assert(awaitDecision(dut) > 0)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.NumericMode.U)
      val heldDecision = decisionSnapshot(dut)

      for (_ <- 0 until 5) {
        dut.io.rawDescriptor.ready.expect(false.B)
        dut.io.cost.ready.expect(false.B)
        dut.io.decision.valid.expect(true.B)
        assert(decisionSnapshot(dut) == heldDecision,
          "the complete decision token changed under backpressure")
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }

      consume(dut)
      dut.io.rawDescriptor.ready.expect(true.B)
      dut.io.cost.ready.expect(true.B)

      val recovery = tag.copy(blockIndex = 10)
      pokeRaw(dut, recovery)
      pokeCandidateCost(dut, recovery, 0, 64)
      capturePair(dut)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.RawMode.U)
      consume(dut)
    }
  }

  it should "accept raw first and publish once to an always-ready consumer" in {
    test(new Binary32OddLatticeBlockStrictSelector(64)) { dut =>
      initialize(dut)
      val tag = Tag(8, 3, 32, true)
      pokeRaw(dut, tag)
      pokeCandidateCost(dut, tag, bypassCount = 2, bitWidth = 2)

      dut.io.decision.ready.poke(true.B)
      dut.io.rawDescriptor.valid.poke(true.B)
      dut.io.rawDescriptor.ready.expect(true.B)
      dut.clock.step()
      dut.io.rawDescriptor.valid.poke(false.B)
      dut.io.rawDescriptor.ready.expect(false.B)
      dut.io.cost.ready.expect(true.B)
      dut.io.busy.expect(true.B)

      dut.io.cost.valid.poke(true.B)
      dut.clock.step()
      dut.io.cost.valid.poke(false.B)
      assert(awaitDecision(dut) > 0)
      dut.io.decision.ready.expect(true.B)
      dut.io.decision.bits.selectedMode.expect(
        Binary32OddLatticeBlockFormat.MixedMode.U)
      expectTags(dut, tag, tag)

      // Ready was asserted before valid, yet the registered token is visible
      // for one complete transfer cycle and is consumed exactly once.
      dut.clock.step()
      dut.io.decision.valid.expect(false.B)
      dut.io.busy.expect(false.B)
      dut.io.rawDescriptor.ready.expect(true.B)
      dut.io.cost.ready.expect(true.B)
      dut.io.decision.ready.poke(false.B)
    }
  }
}
