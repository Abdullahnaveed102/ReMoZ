/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCommitReleaseSchedulerSpec
 *
 * - Retain both owners until an exact candidate commit and release them independently.
 * - Release a live all-bypass candidate only after raw commit.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

class Binary32OddLatticeBlockCommitReleaseSchedulerSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockCommitReleaseScheduler"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private def pokeTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.poke(tag.frameId.U)
    target.blockIndex.poke(tag.blockIndex.U)
    target.itemCount.poke(tag.itemCount.U)
    target.lastBlock.poke(tag.lastBlock.B)
  }

  private def initialize(
      dut: Binary32OddLatticeBlockCommitReleaseScheduler): Unit = {
    dut.io.decision.valid.poke(false.B)
    dut.io.errorBoundBits.poke("h3c23d70a".U)
    dut.io.serializerCommand.ready.poke(false.B)
    dut.io.serializerOutcome.valid.poke(false.B)
    dut.io.rawRelease.ready.poke(false.B)
    dut.io.candidateRelease.ready.poke(false.B)
    dut.io.completion.ready.poke(false.B)
  }

  private def pokeDecision(
      dut: Binary32OddLatticeBlockCommitReleaseScheduler,
      rawTag: Tag,
      candidateTag: Tag,
      mode: Int,
      rawLive: Boolean = true,
      candidateLive: Boolean = true,
      serializeAvailable: Boolean = true,
      selectionStatus: StreamStatus.Type = StreamStatus.Success,
      candidateStatus: StreamStatus.Type = StreamStatus.Success
  ): BigInt = {
    val rawBytes = BigInt(2 + 4 * rawTag.itemCount)
    val bypassCount = if (mode == Binary32OddLatticeBlockFormat.MixedMode) 1 else 0
    val numericCount = rawTag.itemCount - bypassCount
    val bitmapBytes = if (bypassCount == 0) 0 else (rawTag.itemCount + 7) / 8
    val codeBits = numericCount
    val codeBytes = (codeBits + 7) / 8
    val bypassBytes = 4 * bypassCount
    val candidateBytes = BigInt(13 + bitmapBytes + codeBytes + bypassBytes)
    val selectedBytes =
      if (!serializeAvailable) BigInt(0)
      else if (mode == Binary32OddLatticeBlockFormat.RawMode) rawBytes
      else candidateBytes

    pokeTag(dut.io.decision.bits.rawTag, rawTag)
    pokeTag(dut.io.decision.bits.candidateTag, candidateTag)
    dut.io.decision.bits.rawOwnerLive.poke(rawLive.B)
    dut.io.decision.bits.candidateOwnerLive.poke(candidateLive.B)
    dut.io.decision.bits.serializeAvailable.poke(serializeAvailable.B)
    dut.io.decision.bits.selectionStatus.poke(selectionStatus)
    dut.io.decision.bits.candidateStatus.poke(candidateStatus)
    dut.io.decision.bits.selectedMode.poke(mode.U)
    dut.io.decision.bits.scale.poke(0.S)
    dut.io.decision.bits.base.poke(1.S)
    dut.io.decision.bits.step.poke(3.U)
    dut.io.decision.bits.bitWidth.poke(1.U)
    dut.io.decision.bits.bypassCount.poke(bypassCount.U)
    dut.io.decision.bits.numericCount.poke(numericCount.U)
    dut.io.decision.bits.bitmapByteCount.poke(bitmapBytes.U)
    dut.io.decision.bits.codeBitCount.poke(codeBits.U)
    dut.io.decision.bits.codeByteCount.poke(codeBytes.U)
    dut.io.decision.bits.bypassByteCount.poke(bypassBytes.U)
    dut.io.decision.bits.rawBlockByteCount.poke(rawBytes.U)
    dut.io.decision.bits.candidateBlockByteCount.poke(candidateBytes.U)
    dut.io.decision.bits.selectedBlockByteCount.poke(selectedBytes.U)
    selectedBytes
  }

  private def offerDecision(
      dut: Binary32OddLatticeBlockCommitReleaseScheduler): Unit = {
    dut.io.decision.valid.poke(true.B)
    dut.io.decision.ready.expect(true.B)
    dut.clock.step()
    dut.io.decision.valid.poke(false.B)
  }

  private def offerOutcome(
      dut: Binary32OddLatticeBlockCommitReleaseScheduler,
      tag: Tag,
      status: StreamStatus.Type,
      committed: Boolean,
      bytes: BigInt
  ): Unit = {
    pokeTag(dut.io.serializerOutcome.bits.tag, tag)
    dut.io.serializerOutcome.bits.status.poke(status)
    dut.io.serializerOutcome.bits.committed.poke(committed.B)
    dut.io.serializerOutcome.bits.committedByteCount.poke(bytes.U)
    dut.io.serializerOutcome.valid.poke(true.B)
    dut.io.serializerOutcome.ready.expect(true.B)
    dut.clock.step()
    dut.io.serializerOutcome.valid.poke(false.B)
  }

  it should "retain both owners until an exact candidate commit and release them independently" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val tag = Tag(7, 2, 8, lastBlock = true)
      val selectedBytes = pokeDecision(
        dut, tag, tag, Binary32OddLatticeBlockFormat.NumericMode)
      offerDecision(dut)

      for (_ <- 0 until 3) {
        dut.io.serializerCommand.valid.expect(true.B)
        dut.io.serializerCommand.bits.errorBoundBits.expect("h3c23d70a".U)
        dut.io.serializerCommand.bits.selection.selectedBlockByteCount
          .expect(selectedBytes.U)
        dut.io.rawRelease.valid.expect(false.B)
        dut.io.candidateRelease.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)

      for (_ <- 0 until 4) {
        dut.io.rawRelease.valid.expect(false.B)
        dut.io.candidateRelease.valid.expect(false.B)
        dut.clock.step()
      }
      offerOutcome(dut, tag, StreamStatus.Success,
        committed = true, selectedBytes)

      dut.io.rawRelease.valid.expect(true.B)
      dut.io.candidateRelease.valid.expect(true.B)
      dut.io.rawRelease.bits.tag.frameId.expect(tag.frameId.U)
      dut.io.rawRelease.bits.tag.blockIndex.expect(tag.blockIndex.U)
      dut.io.rawRelease.bits.tag.itemCount.expect(tag.itemCount.U)
      dut.io.rawRelease.bits.tag.lastBlock.expect(tag.lastBlock.B)
      dut.io.candidateRelease.bits.tag.frameId.expect(tag.frameId.U)
      dut.io.candidateRelease.bits.tag.blockIndex.expect(tag.blockIndex.U)
      dut.io.candidateRelease.bits.tag.itemCount.expect(tag.itemCount.U)
      dut.io.candidateRelease.bits.tag.lastBlock.expect(tag.lastBlock.B)

      dut.io.rawRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.rawRelease.valid.expect(false.B)
      dut.io.candidateRelease.valid.expect(true.B)
      dut.io.completion.valid.expect(false.B)

      dut.clock.step(3)
      dut.io.candidateRelease.valid.expect(true.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.candidateRelease.ready.poke(false.B)

      dut.io.completion.valid.expect(true.B)
      dut.io.completion.bits.status.expect(StreamStatus.Success)
      dut.io.completion.bits.serialized.expect(true.B)
      dut.io.completion.bits.committedByteCount.expect(selectedBytes.U)
      dut.io.completion.bits.rawOwnerReleased.expect(true.B)
      dut.io.completion.bits.candidateOwnerReleased.expect(true.B)

      for (_ <- 0 until 3) {
        dut.io.completion.valid.expect(true.B)
        dut.io.completion.bits.status.expect(StreamStatus.Success)
        dut.io.completion.bits.serialized.expect(true.B)
        dut.io.completion.bits.committedByteCount.expect(selectedBytes.U)
        dut.io.completion.bits.rawTag.frameId.expect(tag.frameId.U)
        dut.io.completion.bits.candidateTag.frameId.expect(tag.frameId.U)
        dut.io.decision.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.completion.ready.poke(true.B)
      dut.clock.step()
      dut.io.completion.ready.poke(false.B)
      dut.io.busy.expect(false.B)
      dut.io.decision.ready.expect(true.B)
    }
  }

  it should "release a live all-bypass candidate only after raw commit" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val tag = Tag(9, 0, 8, lastBlock = true)
      val selectedBytes = pokeDecision(
        dut, tag, tag, Binary32OddLatticeBlockFormat.RawMode,
        candidateLive = true)
      offerDecision(dut)
      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)
      dut.io.rawRelease.valid.expect(false.B)
      dut.io.candidateRelease.valid.expect(false.B)

      offerOutcome(dut, tag, StreamStatus.Success,
        committed = true, selectedBytes)
      dut.io.rawRelease.valid.expect(true.B)
      dut.io.candidateRelease.valid.expect(true.B)
    }
  }

  it should "retain a stalled raw release after the candidate owner releases first" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val tag = Tag(8, 4, 8, lastBlock = true)
      val selectedBytes = pokeDecision(
        dut, tag, tag, Binary32OddLatticeBlockFormat.NumericMode)
      offerDecision(dut)

      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)
      offerOutcome(dut, tag, StreamStatus.Success,
        committed = true, selectedBytes)

      dut.io.rawRelease.valid.expect(true.B)
      dut.io.candidateRelease.valid.expect(true.B)
      dut.io.candidateRelease.bits.tag.frameId.expect(tag.frameId.U)
      dut.io.candidateRelease.bits.tag.blockIndex.expect(tag.blockIndex.U)
      dut.io.candidateRelease.bits.tag.itemCount.expect(tag.itemCount.U)
      dut.io.candidateRelease.bits.tag.lastBlock.expect(tag.lastBlock.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.candidateRelease.ready.poke(false.B)

      dut.io.candidateRelease.valid.expect(false.B)
      dut.io.rawRelease.valid.expect(true.B)
      dut.io.completion.valid.expect(false.B)
      for (_ <- 0 until 3) {
        dut.io.rawRelease.valid.expect(true.B)
        dut.io.rawRelease.bits.tag.frameId.expect(tag.frameId.U)
        dut.io.rawRelease.bits.tag.blockIndex.expect(tag.blockIndex.U)
        dut.io.rawRelease.bits.tag.itemCount.expect(tag.itemCount.U)
        dut.io.rawRelease.bits.tag.lastBlock.expect(tag.lastBlock.B)
        dut.io.completion.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.rawRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.completion.valid.expect(true.B)
      dut.io.completion.bits.status.expect(StreamStatus.Success)
      dut.io.completion.bits.serialized.expect(true.B)
      dut.io.completion.bits.committedByteCount.expect(selectedBytes.U)
      dut.io.completion.bits.rawOwnerReleased.expect(true.B)
      dut.io.completion.bits.candidateOwnerReleased.expect(true.B)
      dut.io.completion.ready.poke(true.B)
      dut.clock.step()
      dut.io.completion.ready.poke(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "bypass serialization for terminal mismatched tags and release each exact owner" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val rawTag = Tag(11, 3, 4, lastBlock = false)
      val candidateTag = rawTag.copy(frameId = 12, blockIndex = 9)
      pokeDecision(
        dut, rawTag, candidateTag, Binary32OddLatticeBlockFormat.RawMode,
        serializeAvailable = false,
        selectionStatus = StreamStatus.ProtocolViolation)
      offerDecision(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.serializerCommand.valid.expect(false.B)
      dut.io.serializerOutcome.ready.expect(false.B)

      dut.io.rawRelease.valid.expect(true.B)
      dut.io.candidateRelease.valid.expect(true.B)
      dut.io.rawRelease.bits.tag.frameId.expect(rawTag.frameId.U)
      dut.io.rawRelease.bits.tag.blockIndex.expect(rawTag.blockIndex.U)
      dut.io.candidateRelease.bits.tag.frameId.expect(candidateTag.frameId.U)
      dut.io.candidateRelease.bits.tag.blockIndex.expect(candidateTag.blockIndex.U)
      dut.io.rawRelease.ready.poke(true.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.candidateRelease.ready.poke(false.B)

      dut.io.completion.valid.expect(true.B)
      dut.io.completion.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.completion.bits.serialized.expect(false.B)
      dut.io.completion.bits.committedByteCount.expect(0.U)
      dut.io.completion.bits.rawOwnerReleased.expect(true.B)
      dut.io.completion.bits.candidateOwnerReleased.expect(true.B)
    }
  }

  it should "reject malformed commands and mismatched success outcomes through cleanup" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val malformedTag = Tag(20, 0, 4, lastBlock = false)
      pokeDecision(
        dut, malformedTag, malformedTag,
        Binary32OddLatticeBlockFormat.NumericMode)
      dut.io.errorBoundBits.poke(0.U)
      offerDecision(dut)
      dut.io.error.valid.expect(true.B)
      dut.io.serializerCommand.valid.expect(false.B)
      dut.io.rawRelease.ready.poke(true.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.candidateRelease.ready.poke(false.B)
      dut.io.completion.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.completion.ready.poke(true.B)
      dut.clock.step()
      dut.io.completion.ready.poke(false.B)

      dut.io.errorBoundBits.poke("h3c23d70a".U)
      val tag = Tag(21, 1, 8, lastBlock = true)
      val bytes = pokeDecision(
        dut, tag, tag, Binary32OddLatticeBlockFormat.MixedMode)
      offerDecision(dut)
      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)
      offerOutcome(
        dut,
        tag.copy(itemCount = 7),
        StreamStatus.Success,
        committed = true,
        bytes
      )
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.rawRelease.ready.poke(true.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.completion.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.completion.bits.serialized.expect(false.B)
    }
  }

  it should "release after a matching quiescent serializer failure and recover" in {
    test(new Binary32OddLatticeBlockCommitReleaseScheduler(8)) { dut =>
      initialize(dut)
      val failed = Tag(30, 0, 8, lastBlock = false)
      pokeDecision(
        dut, failed, failed, Binary32OddLatticeBlockFormat.NumericMode)
      offerDecision(dut)
      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)
      offerOutcome(dut, failed, StreamStatus.InternalError,
        committed = false, bytes = 3)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.InternalError)
      dut.io.rawRelease.ready.poke(true.B)
      dut.io.candidateRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.candidateRelease.ready.poke(false.B)
      dut.io.completion.bits.status.expect(StreamStatus.InternalError)
      dut.io.completion.bits.serialized.expect(false.B)
      dut.io.completion.bits.committedByteCount.expect(3.U)
      dut.io.completion.ready.poke(true.B)
      dut.clock.step()
      dut.io.completion.ready.poke(false.B)

      val recovered = Tag(30, 1, 4, lastBlock = true)
      val recoveredBytes = pokeDecision(
        dut, recovered, recovered, Binary32OddLatticeBlockFormat.RawMode,
        candidateLive = false,
        candidateStatus = StreamStatus.ErrorBoundViolation)
      offerDecision(dut)
      dut.io.serializerCommand.ready.poke(true.B)
      dut.clock.step()
      dut.io.serializerCommand.ready.poke(false.B)
      offerOutcome(dut, recovered, StreamStatus.Success,
        committed = true, recoveredBytes)
      dut.io.rawRelease.ready.poke(true.B)
      dut.clock.step()
      dut.io.rawRelease.ready.poke(false.B)
      dut.io.candidateRelease.valid.expect(false.B)
      dut.io.completion.bits.status.expect(StreamStatus.Success)
      dut.io.completion.bits.rawOwnerReleased.expect(true.B)
      dut.io.completion.bits.candidateOwnerReleased.expect(false.B)
    }
  }
}
