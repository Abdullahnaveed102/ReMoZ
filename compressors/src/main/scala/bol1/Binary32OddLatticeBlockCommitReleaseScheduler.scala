/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCommitReleaseScheduler
 *
 * - Inputs: decision, errorBoundBits, serializerOutcome.
 * - Outputs: serializerCommand, rawRelease, candidateRelease, completion, error, busy.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Commits one selected BOL1 block and releases both retained owners exactly.
  *
  * A serializable strict-selection result is forwarded once to the block
  * serializer. Both the selected and unselected artifacts remain live until a
  * quiescent serializer outcome arrives. Success additionally proves that the
  * complete selected byte count was accepted. A terminal selection bypasses
  * the serializer and proceeds directly to cleanup after its status is durably
  * captured.
  *
  * Raw and candidate ownership are deliberately independent. Their full tags
  * are retained separately, both release requests may make progress in
  * parallel, and completion is not published until every advertised live owner
  * has accepted its exact release. A serializer failure outcome is itself the
  * promise that all accepted read and output obligations have drained; this
  * scheduler does not reset or otherwise discard an external owner.
  */
class Binary32OddLatticeBlockCommitReleaseScheduler(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 commit/release scheduler capacity must be in [1, 64]"
  )

  val io = IO(new Bundle {
    val decision = Flipped(Decoupled(
      new Binary32OddLatticeBlockSelectionResult(maxBlockSize)))
    // Frame-owned representation metadata sampled atomically with decision.
    val errorBoundBits = Input(UInt(32.W))

    val serializerCommand = Decoupled(
      new Binary32OddLatticeBlockSerializeCommand(maxBlockSize))
    val serializerOutcome = Flipped(Decoupled(
      new Binary32OddLatticeBlockSerializeOutcome))

    val rawRelease = Decoupled(new RawBlockArtifactRelease)
    val candidateRelease = Decoupled(
      new Binary32OddLatticeCandidateRelease)

    val completion = Decoupled(
      new Binary32OddLatticeBlockCommitResult)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, launch, serialize, release, publish = Value
  }

  private val stateReg = RegInit(State.idle)
  private val selectionReg = Reg(
    new Binary32OddLatticeBlockSelectionResult(maxBlockSize))
  private val errorBoundBitsReg = RegInit(0.U(32.W))

  private val finalStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val serializedReg = RegInit(false.B)
  private val committedByteCountReg = RegInit(0.U(64.W))
  private val rawReleasePendingReg = RegInit(false.B)
  private val candidateReleasePendingReg = RegInit(false.B)
  private val rawOwnerReleasedReg = RegInit(false.B)
  private val candidateOwnerReleasedReg = RegInit(false.B)

  private val completionReg = Reg(
    new Binary32OddLatticeBlockCommitResult)
  private val completionValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  private val incoming = io.decision.bits
  private val incomingTagsMatch =
    tagsMatch(incoming.rawTag, incoming.candidateTag)
  private val incomingCountSupported =
    incoming.rawTag.itemCount >= 1.U &&
      incoming.rawTag.itemCount <= maxBlockSize.U
  private val incomingModeLegal =
    incoming.selectedMode === Binary32OddLatticeBlockFormat.RawMode.U ||
      incoming.selectedMode === Binary32OddLatticeBlockFormat.NumericMode.U ||
      incoming.selectedMode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val incomingCandidateSelected =
    incoming.selectedMode === Binary32OddLatticeBlockFormat.NumericMode.U ||
      incoming.selectedMode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val incomingErrorBoundValid =
    !io.errorBoundBits(31) &&
      io.errorBoundBits(30, 23) =/= "hff".U &&
      io.errorBoundBits(30, 0).orR
  private val incomingRawCostMatches =
    incoming.rawBlockByteCount ===
      (Binary32OddLatticeBlockFormat.RawPrefixBytes.U(64.W) +
        (incoming.rawTag.itemCount.pad(64) << 2))
  private val incomingSelectedCostMatches = Mux(
    incoming.selectedMode === Binary32OddLatticeBlockFormat.RawMode.U,
    incoming.selectedBlockByteCount === incoming.rawBlockByteCount,
    incoming.selectedBlockByteCount === incoming.candidateBlockByteCount
  )
  private val incomingSerializableCanonical =
    incoming.serializeAvailable &&
      incoming.selectionStatus === StreamStatus.Success &&
      incoming.rawOwnerLive &&
      incomingTagsMatch &&
      incomingCountSupported &&
      incomingModeLegal &&
      incomingRawCostMatches &&
      incomingSelectedCostMatches &&
      incoming.selectedBlockByteCount =/= 0.U &&
      incomingErrorBoundValid &&
      (!incomingCandidateSelected ||
        (incoming.candidateOwnerLive &&
          incoming.candidateStatus === StreamStatus.Success))
  private val incomingTerminalCanonical =
    !incoming.serializeAvailable &&
      incoming.selectionStatus =/= StreamStatus.Success &&
      incoming.selectedBlockByteCount === 0.U

  io.decision.ready := stateReg === State.idle && !completionValidReg

  io.serializerCommand.valid := stateReg === State.launch
  io.serializerCommand.bits.selection := selectionReg
  io.serializerCommand.bits.errorBoundBits := errorBoundBitsReg
  io.serializerOutcome.ready := stateReg === State.serialize

  io.rawRelease.valid :=
    stateReg === State.release && rawReleasePendingReg
  io.rawRelease.bits.tag := selectionReg.rawTag
  io.candidateRelease.valid :=
    stateReg === State.release && candidateReleasePendingReg
  io.candidateRelease.bits.tag := selectionReg.candidateTag

  io.completion.valid := completionValidReg
  io.completion.bits := completionReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle || completionValidReg

  errorValidReg := false.B

  when(io.decision.fire) {
    selectionReg := incoming
    errorBoundBitsReg := io.errorBoundBits
    serializedReg := false.B
    committedByteCountReg := 0.U
    rawOwnerReleasedReg := false.B
    candidateOwnerReleasedReg := false.B

    when(incomingSerializableCanonical) {
      finalStatusReg := StreamStatus.Success
      rawReleasePendingReg := false.B
      candidateReleasePendingReg := false.B
      stateReg := State.launch
    }.otherwise {
      val terminalStatus = Mux(
        incomingTerminalCanonical,
        incoming.selectionStatus,
        StreamStatus.ProtocolViolation
      )
      finalStatusReg := terminalStatus
      rawReleasePendingReg := incoming.rawOwnerLive
      candidateReleasePendingReg := incoming.candidateOwnerLive
      stateReg := State.release
      report(terminalStatus)
    }
  }

  when(io.serializerCommand.fire) {
    stateReg := State.serialize
  }

  when(io.serializerOutcome.fire) {
    val outcome = io.serializerOutcome.bits
    val outcomeTagMatches = tagsMatch(outcome.tag, selectionReg.rawTag)
    val successCanonical =
      outcomeTagMatches &&
        outcome.status === StreamStatus.Success &&
        outcome.committed &&
        outcome.committedByteCount === selectionReg.selectedBlockByteCount
    val failureCanonical =
      outcomeTagMatches &&
        outcome.status =/= StreamStatus.Success &&
        !outcome.committed
    val outcomeStatus = Mux(
      successCanonical,
      StreamStatus.Success,
      Mux(failureCanonical, outcome.status, StreamStatus.ProtocolViolation)
    )

    finalStatusReg := outcomeStatus
    serializedReg := successCanonical
    committedByteCountReg := outcome.committedByteCount
    rawReleasePendingReg := selectionReg.rawOwnerLive
    candidateReleasePendingReg := selectionReg.candidateOwnerLive
    stateReg := State.release
    when(!successCanonical) {
      report(outcomeStatus)
    }
  }

  private val rawReleaseDone =
    !rawReleasePendingReg || io.rawRelease.fire
  private val candidateReleaseDone =
    !candidateReleasePendingReg || io.candidateRelease.fire

  when(io.rawRelease.fire) {
    rawReleasePendingReg := false.B
    rawOwnerReleasedReg := true.B
  }
  when(io.candidateRelease.fire) {
    candidateReleasePendingReg := false.B
    candidateOwnerReleasedReg := true.B
  }

  when(stateReg === State.release &&
      rawReleaseDone && candidateReleaseDone) {
    completionReg.rawTag := selectionReg.rawTag
    completionReg.candidateTag := selectionReg.candidateTag
    completionReg.status := finalStatusReg
    completionReg.serialized := serializedReg
    completionReg.committedByteCount := committedByteCountReg
    completionReg.rawOwnerReleased :=
      rawOwnerReleasedReg || io.rawRelease.fire
    completionReg.candidateOwnerReleased :=
      candidateOwnerReleasedReg || io.candidateRelease.fire
    completionValidReg := true.B
    stateReg := State.publish
  }

  when(io.completion.fire) {
    completionValidReg := false.B
    rawReleasePendingReg := false.B
    candidateReleasePendingReg := false.B
    stateReg := State.idle
  }
}

/** Emits the selected block-64 BOL1 commit/release scheduler. */
object EmitBinary32OddLatticeBlockCommitReleaseScheduler64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockCommitReleaseScheduler(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_commit_release_scheduler64"
    )
  )
}
