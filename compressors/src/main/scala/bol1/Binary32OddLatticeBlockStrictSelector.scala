/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockStrictSelector
 *
 * - Inputs: rawDescriptor (RawBlockArtifactDescriptor), cost
 *   (Binary32OddLatticeBlockCostResult).
 * - Outputs: decision (Binary32OddLatticeBlockSelectionResult), error (StreamStatus),
 *   busy (Bool).
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Strict BOL1 raw/candidate selector for two independently retained owners.
  *
  * One-entry reservations accept the raw-owner descriptor and enriched cost
  * token in either order. Selection starts only after all BlockTag fields match
  * and the raw token proves an exact live fallback. Candidate-local rejection,
  * malformed metadata, all-bypass state, and byte-cost ties all select raw.
  * A candidate wins only when its complete grammar is canonical and its exact
  * byte count is strictly smaller.
  *
  * This module never reads or releases either owner. Separate tags and live
  * flags survive every result, including terminal joins, so the parent retains
  * both exact release identities.
  */
class Binary32OddLatticeBlockStrictSelector(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 strict-selector capacity must be in [1, 64]"
  )

  private val CountBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val rawDescriptor = Flipped(
      Decoupled(new RawBlockArtifactDescriptor(maxBlockSize)))
    val cost = Flipped(
      Decoupled(new Binary32OddLatticeBlockCostResult(maxBlockSize)))
    val decision = Decoupled(
      new Binary32OddLatticeBlockSelectionResult(maxBlockSize))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val rawReg = Reg(new RawBlockArtifactDescriptor(maxBlockSize))
  private val costReg =
    Reg(new Binary32OddLatticeBlockCostResult(maxBlockSize))
  private val rawHeldReg = RegInit(false.B)
  private val costHeldReg = RegInit(false.B)
  private val outReg =
    Reg(new Binary32OddLatticeBlockSelectionResult(maxBlockSize))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)


  // The strict cost proof used to sit on one path from bypassCount to the
  // selected byte count. Keep both reservations stable while registered
  // stages derive grammar costs, classify the candidate, and publish output.
  private val PhaseCollect = 0.U(2.W)
  private val PhaseFinishCosts = 1.U(2.W)
  private val PhaseClassify = 2.U(2.W)
  private val PhasePublish = 3.U(2.W)
  private val phaseReg = RegInit(PhaseCollect)

  private val countSupportedReg = RegInit(false.B)
  private val rawOwnerUsableReg = RegInit(false.B)
  private val terminalStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val rawCostCanonicalReg = RegInit(false.B)
  private val expectedRawBytesReg = RegInit(0.U(64.W))
  private val bypassInRangeReg = RegInit(false.B)
  private val numericCountReg = RegInit(0.U(CountBits.W))
  private val expectedBitmapBytesReg = RegInit(0.U(64.W))
  private val expectedCodeBitsReg = RegInit(0.U(64.W))
  private val expectedCodeBytesReg = RegInit(0.U(64.W))
  private val expectedBypassBytesReg = RegInit(0.U(64.W))
  private val expectedCandidateBytesReg = RegInit(0.U(64.W))
  private val expectedCandidateModeReg = RegInit(0.U(8.W))
  private val candidateMetadataCanonicalReg = RegInit(false.B)
  private val canonicalUnavailableReg = RegInit(false.B)
  private val canonicalAllBypassReg = RegInit(false.B)
  private val candidateLocalMalformedReg = RegInit(false.B)
  private val chooseCandidateReg = RegInit(false.B)
  io.rawDescriptor.ready :=
    phaseReg === PhaseCollect && !rawHeldReg && !outValidReg
  io.cost.ready :=
    phaseReg === PhaseCollect && !costHeldReg && !outValidReg
  io.decision.valid := outValidReg
  io.decision.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := rawHeldReg || costHeldReg ||
    phaseReg =/= PhaseCollect || outValidReg

  errorValidReg := false.B

  when(io.rawDescriptor.fire) {
    rawReg := io.rawDescriptor.bits
    rawHeldReg := true.B
  }
  when(io.cost.fire) {
    costReg := io.cost.bits
    costHeldReg := true.B
  }
  when(io.decision.fire) {
    outValidReg := false.B
  }

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private val pairReady = phaseReg === PhaseCollect &&
    rawHeldReg && costHeldReg && !outValidReg
  private val tagMatch = tagsMatch(rawReg.tag, costReg.tag)
  private val itemCount = rawReg.tag.itemCount
  private val countSupported =
    itemCount >= 1.U && itemCount <= maxBlockSize.U
  private val rawStatusSuccess =
    rawReg.selectionStatus === StreamStatus.Success
  private val rawAvailabilityCanonical =
    rawReg.artifactAvailable === rawStatusSuccess
  private val expectedRawBytes =
    Binary32OddLatticeBlockFormat.RawPrefixBytes.U(64.W) +
      (itemCount.pad(64) << 2)
  private val costRawCanonical =
    costReg.rawCostAvailable &&
      costReg.rawBlockByteCount === expectedRawBytes

  private val bypassCount = costReg.bypassCount
  private val bitWidth = costReg.bitWidth
  private val bypassInRange =
    bypassCount.pad(32) < itemCount
  private val numericCountNarrow = Mux(
    bypassInRange,
    itemCount(CountBits - 1, 0) - bypassCount,
    0.U(CountBits.W)
  )
  private val expectedBitmapBytes = Mux(
    bypassCount === 0.U,
    0.U(64.W),
    (itemCount.pad(64) + 7.U) >> 3
  )
  private val expectedCodeBits =
    (numericCountNarrow * bitWidth).pad(64)
  private val expectedCandidateMode = Mux(
    bypassCount === 0.U,
    Binary32OddLatticeBlockFormat.NumericMode.U,
    Binary32OddLatticeBlockFormat.MixedMode.U
  )

  private val candidateMetadataCanonical =
    costReg.scale >= (-149).S(9.W) &&
      costReg.scale <= 127.S(9.W) &&
      costReg.step =/= 0.U &&
      costReg.step(0) &&
      bitWidth <= 64.U
  private val candidateSectionsZero =
    costReg.candidateMode === Binary32OddLatticeBlockFormat.RawMode.U &&
      costReg.numericCount === 0.U &&
      costReg.bitmapByteCount === 0.U &&
      costReg.codeBitCount === 0.U &&
      costReg.codeByteCount === 0.U &&
      costReg.bypassByteCount === 0.U &&
      costReg.candidateBlockByteCount === 0.U
  private val candidateMetadataZero =
    costReg.scale === 0.S &&
      costReg.base === 0.S &&
      costReg.step === 0.U &&
      costReg.bitWidth === 0.U &&
      costReg.bypassCount === 0.U
  private val canonicalUnavailable =
    !costReg.candidateOwnerLive &&
      !costReg.candidateCostAvailable &&
      costReg.selectionStatus =/= StreamStatus.Success &&
      costReg.selectionStatus =/= StreamStatus.ProtocolViolation &&
      candidateMetadataZero &&
      candidateSectionsZero
  private val canonicalAllBypass =
    costReg.candidateOwnerLive &&
      !costReg.candidateCostAvailable &&
      costReg.selectionStatus === StreamStatus.Success &&
      countSupported &&
      costReg.scale === 0.S &&
      costReg.base === 0.S &&
      costReg.step === 1.U &&
      costReg.bitWidth === 0.U &&
      costReg.bypassCount.pad(32) === itemCount &&
      candidateSectionsZero

  private val rawOwnerUsable =
    tagMatch &&
      countSupported &&
      rawAvailabilityCanonical &&
      rawReg.artifactAvailable

  private val terminalStatus = Mux(
    !tagMatch,
    StreamStatus.ProtocolViolation,
    Mux(
      !rawAvailabilityCanonical,
      StreamStatus.ProtocolViolation,
      Mux(
        !rawReg.artifactAvailable,
        rawReg.selectionStatus,
        StreamStatus.ProtocolViolation
      )
    )
  )

  when(pairReady) {
    // Stage 1: derive bounded counts and exact raw/section costs. The
    // multiplier ends at a register rather than feeding final output muxes.
    countSupportedReg := countSupported
    rawOwnerUsableReg := rawOwnerUsable
    terminalStatusReg := terminalStatus
    rawCostCanonicalReg := costRawCanonical
    expectedRawBytesReg := Mux(countSupported, expectedRawBytes, 0.U)
    bypassInRangeReg := bypassInRange
    numericCountReg := numericCountNarrow
    expectedBitmapBytesReg := expectedBitmapBytes
    expectedCodeBitsReg := expectedCodeBits
    expectedBypassBytesReg := bypassCount.pad(64) << 2
    expectedCandidateModeReg := expectedCandidateMode
    candidateMetadataCanonicalReg := candidateMetadataCanonical
    canonicalUnavailableReg := canonicalUnavailable
    canonicalAllBypassReg := canonicalAllBypass
    phaseReg := PhaseFinishCosts
  }

  when(phaseReg === PhaseFinishCosts) {
    // Stage 2: finish byte rounding and the complete candidate grammar cost
    // using only registered operands.
    val codeBytes = (expectedCodeBitsReg + 7.U) >> 3
    expectedCodeBytesReg := codeBytes
    expectedCandidateBytesReg :=
      Binary32OddLatticeBlockFormat.CandidatePrefixBytes.U(64.W) +
        expectedBitmapBytesReg + codeBytes + expectedBypassBytesReg
    phaseReg := PhaseClassify
  }

  when(phaseReg === PhaseClassify) {
    // Stage 3: prove canonicality and register the strict-smaller choice.
    val candidateCostCanonical =
      costReg.candidateOwnerLive &&
        costReg.candidateCostAvailable &&
        costReg.selectionStatus === StreamStatus.Success &&
        countSupportedReg &&
        bypassInRangeReg &&
        candidateMetadataCanonicalReg &&
        costReg.candidateMode === expectedCandidateModeReg &&
        costReg.numericCount === numericCountReg &&
        costReg.bitmapByteCount === expectedBitmapBytesReg &&
        costReg.codeBitCount === expectedCodeBitsReg &&
        costReg.codeByteCount === expectedCodeBytesReg &&
        costReg.bypassByteCount === expectedBypassBytesReg &&
        costReg.candidateBlockByteCount === expectedCandidateBytesReg
    val candidateTokenCanonical =
      canonicalUnavailableReg || canonicalAllBypassReg ||
        candidateCostCanonical
    val candidateLocalMalformed =
      !candidateTokenCanonical || !rawCostCanonicalReg

    candidateLocalMalformedReg := candidateLocalMalformed
    chooseCandidateReg :=
      rawOwnerUsableReg &&
        !candidateLocalMalformed &&
        candidateCostCanonical &&
        costReg.candidateBlockByteCount < expectedRawBytesReg
    phaseReg := PhasePublish
  }

  when(phaseReg === PhasePublish) {
    // Stage 4: publish only from registered proof results. Output remains
    // stable under arbitrary downstream backpressure.
    outReg.rawTag := rawReg.tag
    outReg.candidateTag := costReg.tag
    outReg.rawOwnerLive := rawReg.artifactAvailable
    outReg.candidateOwnerLive := costReg.candidateOwnerLive
    outReg.serializeAvailable := rawOwnerUsableReg
    outReg.selectionStatus := Mux(
      rawOwnerUsableReg, StreamStatus.Success, terminalStatusReg)
    outReg.candidateStatus := costReg.selectionStatus
    outReg.selectedMode := Mux(
      chooseCandidateReg,
      costReg.candidateMode,
      Binary32OddLatticeBlockFormat.RawMode.U
    )

    outReg.scale := costReg.scale
    outReg.base := costReg.base
    outReg.step := costReg.step
    outReg.bitWidth := costReg.bitWidth
    outReg.bypassCount := costReg.bypassCount
    outReg.numericCount := costReg.numericCount
    outReg.bitmapByteCount := costReg.bitmapByteCount
    outReg.codeBitCount := costReg.codeBitCount
    outReg.codeByteCount := costReg.codeByteCount
    outReg.bypassByteCount := costReg.bypassByteCount
    outReg.rawBlockByteCount := expectedRawBytesReg
    outReg.candidateBlockByteCount := costReg.candidateBlockByteCount
    outReg.selectedBlockByteCount := Mux(
      !rawOwnerUsableReg,
      0.U,
      Mux(
        chooseCandidateReg,
        costReg.candidateBlockByteCount,
        expectedRawBytesReg
      )
    )

    rawHeldReg := false.B
    costHeldReg := false.B
    outValidReg := true.B
    phaseReg := PhaseCollect
    when(!rawOwnerUsableReg || candidateLocalMalformedReg) {
      errorValidReg := true.B
      errorStatusReg := Mux(
        !rawOwnerUsableReg,
        terminalStatusReg,
        StreamStatus.ProtocolViolation
      )
    }
  }
}

/** Emits the selected block-64 BOL1 strict selector. */
object EmitBinary32OddLatticeBlockStrictSelector64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockStrictSelector(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_strict_selector64"
    )
  )
}
