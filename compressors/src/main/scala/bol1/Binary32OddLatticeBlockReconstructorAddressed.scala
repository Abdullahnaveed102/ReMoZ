/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockReconstructorAddressed
 *
 * - Inputs: descriptor, readOut.
 * - Outputs: read, release, decision, reconstructed, error, busy.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.formats.binary32oddlattice.Binary32OddLatticeBlockFormat
import modularhwcomp.protocol._

/**
  * Block-atomic addressed inverse for one strictly parsed BOL1 block.
  *
  * Raw records are first reread and retained completely before any sample is
  * exposed. Numeric and mixed records are reread one position at a time and
  * translated into the existing checked odd-lattice candidate reconstructor;
  * that child already buffers the complete reconstructed block, performs
  * checked product/addition and binary32 RNE conversion, and copies bypass
  * stored patterns exactly. The parsed owner is released only after the final
  * reconstructed sample transfers or a terminal decision is consumed.
  *
  * This module deliberately owns no byte grammar and performs no original-data
  * error proof. It defensively rechecks descriptor arithmetic, full tags,
  * addressed positions, canonical inactive response fields, and reconstructed
  * frame markers before allowing a parsed artifact to escape its owner.
  */
class Binary32OddLatticeBlockReconstructorAddressed(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 addressed reconstruction capacity must be in [1, 64]"
  )

  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))
  private val CountBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new Binary32OddLatticeParsedBlockArtifactDescriptor(maxBlockSize)))
    val read = Decoupled(
      new Binary32OddLatticeParsedBlockReadRequest(maxBlockSize))
    val readOut = Flipped(Decoupled(
      new Binary32OddLatticeParsedBlockReadResponse(maxBlockSize)))
    val release = Decoupled(new Binary32OddLatticeParsedBlockRelease)

    val decision = Decoupled(
      new Binary32OddLatticeReconstructionDecision(maxBlockSize))
    val reconstructed = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle,
        descriptorMeasure,
        descriptorValidation,
        descriptorDispatch,
        candidateDescriptor,
        readIssue,
        readWait,
        candidateAggregateValidation,
        candidateOffer,
        childDecision,
        decision,
        rawOutputReadIssue,
        rawOutputReadWait,
        rawOutputHold,
        candidateOutput,
        release = Value
  }

  private val stateReg = RegInit(State.idle)
  private val descriptorReg = Reg(
    new Binary32OddLatticeParsedBlockArtifactDescriptor(maxBlockSize))
  private val positionReg = RegInit(0.U(AddressBits.W))
  private val outputPositionReg = RegInit(0.U(AddressBits.W))
  private val responseReg = Reg(
    new Binary32OddLatticeParsedBlockReadResponse(maxBlockSize))
  private val decisionReg = Reg(
    new Binary32OddLatticeReconstructionDecision(maxBlockSize))
  private val rawOutputWordReg = RegInit(0.U(32.W))
  private val replayBypassCountReg = RegInit(0.U(CountBits.W))
  // The canonical numeric-code width depends only on whether each bit position
  // occurs anywhere in the block. OR is therefore a sufficient witness:
  // highestSetBit(OR(codes)) == max(highestSetBit(code)) for unsigned codes.
  private val replayCodeOrReg = RegInit(0.U(64.W))
  private val releaseNeededReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val abortChildReg = RegInit(false.B)
  private val measuredAvailableReg = RegInit(false.B)
  private val measuredRawReg = RegInit(false.B)
  private val measuredCountValidReg = RegInit(false.B)
  private val measuredModeValidReg = RegInit(false.B)
  private val measuredCandidateCountsValidReg = RegInit(false.B)
  private val measuredRawMetadataReg = RegInit(false.B)
  private val measuredCandidateMetadataReg = RegInit(false.B)
  private val measuredUnavailableCanonicalReg = RegInit(false.B)
  private val measuredParsedBlockByteCountReg = RegInit(0.U(64.W))
  private val measuredRawBytesReg = RegInit(0.U(64.W))
  private val measuredCandidateBytesReg = RegInit(0.U(64.W))
  private val descriptorCanonicalReg = RegInit(false.B)

  private val rawMemory = SyncReadMem(maxBlockSize, UInt(32.W))
  private val rawReadData = rawMemory.read(
    outputPositionReg,
    stateReg === State.rawOutputReadIssue)

  private val child = withReset(reset.asBool || abortChildReg) {
    Module(new Binary32OddLatticeCandidateReconstructor(maxBlockSize))
  }

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private def finiteNormal(word: UInt): Bool = {
    val exponent = word(30, 23)
    exponent =/= 0.U && exponent =/= 255.U
  }

  private def canonicalBitWidth(value: UInt): UInt = {
    val leadingZeros = PriorityEncoder(Reverse(value))
    Mux(value === 0.U, 0.U(7.W), 64.U(7.W) - leadingZeros.pad(7))
  }

  // Descriptor acceptance is intentionally a register-only boundary. The
  // arithmetic validation cone below reads only the captured descriptor in
  // the following cycle, never the live ready/valid payload.
  private val incoming = descriptorReg
  private val incomingCountValid =
    incoming.tag.itemCount >= 1.U &&
      incoming.tag.itemCount <= maxBlockSize.U
  private val incomingRaw =
    incoming.mode === Binary32OddLatticeBlockFormat.RawMode.U
  private val incomingNumeric =
    incoming.mode === Binary32OddLatticeBlockFormat.NumericMode.U
  private val incomingMixed =
    incoming.mode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val incomingModeValid =
    incomingRaw || incomingNumeric || incomingMixed
  private val incomingRawBytes =
    Binary32OddLatticeBlockFormat.RawPrefixBytes.U(64.W) +
      (incoming.tag.itemCount.pad(64) << 2)
  private val incomingCandidateCountsValid = Mux(
    incomingNumeric,
    incoming.bypassCount === 0.U &&
      incoming.numericCount === incoming.tag.itemCount,
    incoming.bypassCount >= 1.U &&
      incoming.bypassCount < incoming.tag.itemCount &&
      incoming.numericCount.pad(32) + incoming.bypassCount.pad(32) ===
        incoming.tag.itemCount
  )
  private val incomingBitmapBytes = Mux(
    incomingMixed,
    (incoming.tag.itemCount.pad(64) + 7.U) >> 3,
    0.U(64.W)
  )
  private val incomingCodeBits =
    incoming.numericCount * incoming.bitWidth
  private val incomingCodeBytes =
    (incomingCodeBits.pad(64) + 7.U) >> 3
  private val incomingCandidateBytes =
    Binary32OddLatticeBlockFormat.CandidatePrefixBytes.U(64.W) +
      incomingBitmapBytes + incomingCodeBytes +
      (incoming.bypassCount.pad(64) << 2)
  private val incomingRawMetadataFieldsCanonical =
    incoming.scale === 0.S && incoming.base === 0.S &&
      incoming.step === 0.U && incoming.bitWidth === 0.U &&
      incoming.bypassCount === 0.U && incoming.numericCount === 0.U
  private val incomingCandidateMetadataFieldsCanonical =
    incoming.scale >= (-149).S(9.W) && incoming.scale <= 127.S(9.W) &&
      incoming.step =/= 0.U && incoming.step(0) &&
      incoming.bitWidth <= 64.U
  private val incomingUnavailableCanonical =
    !incoming.artifactAvailable &&
      incoming.parseStatus =/= StreamStatus.Success &&
      incoming.mode === 0.U && incomingRawMetadataFieldsCanonical &&
      incoming.parsedBlockByteCount === 0.U

  private val finalPosition =
    positionReg.pad(32) + 1.U === descriptorReg.tag.itemCount
  private val finalOutputPosition =
    outputPositionReg.pad(32) + 1.U === descriptorReg.tag.itemCount
  private val descriptorRaw =
    descriptorReg.mode === Binary32OddLatticeBlockFormat.RawMode.U

  private def publishDecision(
      available: Bool,
      status: StreamStatus.Type
  ): Unit = {
    decisionReg.tag := descriptorReg.tag
    decisionReg.reconstructedAvailable := available
    decisionReg.reconstructionStatus := status
    stateReg := State.decision
  }

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  private def failOwned(status: StreamStatus.Type): Unit = {
    report(status)
    abortChildReg := true.B
    publishDecision(false.B, status)
  }

  io.descriptor.ready := stateReg === State.idle

  io.read.valid := stateReg === State.readIssue
  io.read.bits.tag := descriptorReg.tag
  io.read.bits.position := positionReg
  io.readOut.ready := stateReg === State.readWait

  io.release.valid := stateReg === State.release
  io.release.bits.tag := descriptorReg.tag

  io.decision.valid := stateReg === State.decision
  io.decision.bits := decisionReg

  io.reconstructed.valid := Mux(
    stateReg === State.rawOutputHold,
    true.B,
    stateReg === State.candidateOutput && child.io.reconstructed.valid &&
      child.io.reconstructed.bits.nSamples === 1.U &&
      child.io.reconstructed.bits.frameStart ===
        (descriptorReg.tag.blockIndex === 0.U && outputPositionReg === 0.U) &&
      child.io.reconstructed.bits.frameEnd ===
        (descriptorReg.tag.lastBlock && finalOutputPosition))
  io.reconstructed.bits.samples(0) := Mux(
    stateReg === State.rawOutputHold,
    rawOutputWordReg,
    child.io.reconstructed.bits.samples(0))
  io.reconstructed.bits.nSamples := 1.U
  io.reconstructed.bits.frameStart :=
    descriptorReg.tag.blockIndex === 0.U && outputPositionReg === 0.U
  io.reconstructed.bits.frameEnd :=
    descriptorReg.tag.lastBlock && finalOutputPosition

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle

  errorValidReg := false.B
  abortChildReg := false.B

  child.io.descriptor.valid := stateReg === State.candidateDescriptor
  child.io.descriptor.bits.tag := descriptorReg.tag
  child.io.descriptor.bits.candidateAvailable := true.B
  child.io.descriptor.bits.selectionStatus := StreamStatus.Success
  child.io.descriptor.bits.scale := descriptorReg.scale
  child.io.descriptor.bits.base := descriptorReg.base
  child.io.descriptor.bits.step := descriptorReg.step

  child.io.candidate.valid := stateReg === State.candidateOffer
  child.io.candidate.bits.code := responseReg.code
  child.io.candidate.bits.bypassBits := responseReg.bypassBits
  child.io.candidate.bits.bypass := responseReg.bypass
  child.io.candidate.bits.nSamples := 1.U
  child.io.candidate.bits.frameStart :=
    descriptorReg.tag.blockIndex === 0.U && positionReg === 0.U
  child.io.candidate.bits.frameEnd :=
    descriptorReg.tag.lastBlock && finalPosition

  child.io.decision.ready := stateReg === State.childDecision

  private val childOutputMarkersValid =
    child.io.reconstructed.bits.nSamples === 1.U &&
      child.io.reconstructed.bits.frameStart ===
        (descriptorReg.tag.blockIndex === 0.U && outputPositionReg === 0.U) &&
      child.io.reconstructed.bits.frameEnd ===
        (descriptorReg.tag.lastBlock && finalOutputPosition)
  child.io.reconstructed.ready :=
    stateReg === State.candidateOutput && Mux(
      child.io.reconstructed.valid && !childOutputMarkersValid,
      true.B,
      io.reconstructed.ready)

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    positionReg := 0.U
    outputPositionReg := 0.U
    replayBypassCountReg := 0.U
    replayCodeOrReg := 0.U
    releaseNeededReg := false.B
    stateReg := State.descriptorMeasure
  }

  when(stateReg === State.descriptorMeasure) {
    // An available descriptor transfers ownership even when its registered
    // metadata is malformed; an unavailable descriptor never owns storage.
    releaseNeededReg := incoming.artifactAvailable
    measuredAvailableReg := incoming.artifactAvailable
    measuredRawReg := incomingRaw
    measuredCountValidReg := incomingCountValid
    measuredModeValidReg := incomingModeValid
    measuredCandidateCountsValidReg := incomingCandidateCountsValid
    measuredRawMetadataReg := incomingRawMetadataFieldsCanonical
    measuredCandidateMetadataReg := incomingCandidateMetadataFieldsCanonical
    measuredUnavailableCanonicalReg := incomingUnavailableCanonical
    measuredParsedBlockByteCountReg := incoming.parsedBlockByteCount
    measuredRawBytesReg := incomingRawBytes
    measuredCandidateBytesReg := incomingCandidateBytes
    stateReg := State.descriptorValidation
  }

  when(stateReg === State.descriptorValidation) {
    val rawCanonical = measuredRawMetadataReg &&
      measuredParsedBlockByteCountReg === measuredRawBytesReg
    val candidateCanonical =
      measuredCandidateMetadataReg &&
        measuredCandidateCountsValidReg &&
        measuredParsedBlockByteCountReg === measuredCandidateBytesReg &&
        measuredCandidateBytesReg < measuredRawBytesReg
    descriptorCanonicalReg :=
      measuredUnavailableCanonicalReg ||
        (measuredAvailableReg &&
          descriptorReg.parseStatus === StreamStatus.Success &&
          measuredCountValidReg && measuredModeValidReg &&
          Mux(measuredRawReg, rawCanonical, candidateCanonical))
    stateReg := State.descriptorDispatch
  }

  when(stateReg === State.descriptorDispatch) {
    when(!descriptorCanonicalReg) {
      decisionReg.tag := descriptorReg.tag
      decisionReg.reconstructedAvailable := false.B
      decisionReg.reconstructionStatus := StreamStatus.ProtocolViolation
      report(StreamStatus.ProtocolViolation)
      stateReg := State.decision
    }.elsewhen(!measuredAvailableReg) {
      decisionReg.tag := descriptorReg.tag
      decisionReg.reconstructedAvailable := false.B
      decisionReg.reconstructionStatus := descriptorReg.parseStatus
      stateReg := State.decision
    }.elsewhen(measuredRawReg) {
      stateReg := State.readIssue
    }.otherwise {
      stateReg := State.candidateDescriptor
    }
  }

  when(child.io.descriptor.fire) {
    stateReg := State.readIssue
  }

  when(io.read.fire) {
    stateReg := State.readWait
  }

  when(stateReg === State.readWait && io.readOut.fire) {
    val identityValid =
      tagsMatch(io.readOut.bits.tag, descriptorReg.tag) &&
        io.readOut.bits.position === positionReg
    val codeWidthValid = Mux(
      descriptorReg.bitWidth === 64.U,
      true.B,
      (io.readOut.bits.code >> descriptorReg.bitWidth) === 0.U)
    val rawFieldsValid =
      io.readOut.bits.code === 0.U &&
        io.readOut.bits.bypassBits === 0.U &&
        !io.readOut.bits.bypass
    val candidateFieldsValid =
      io.readOut.bits.rawBits === 0.U && codeWidthValid && Mux(
        io.readOut.bits.bypass,
        io.readOut.bits.code === 0.U &&
          !finiteNormal(io.readOut.bits.bypassBits),
        io.readOut.bits.bypassBits === 0.U)
    val fieldsValid = Mux(
      descriptorRaw,
      rawFieldsValid,
      candidateFieldsValid)
    val nextBypassCount =
      replayBypassCountReg + io.readOut.bits.bypass.asUInt
    val nextCodeOr = replayCodeOrReg | Mux(
      io.readOut.bits.bypass,
      0.U(64.W),
      io.readOut.bits.code)

    when(!identityValid || !fieldsValid) {
      failOwned(StreamStatus.ProtocolViolation)
    }.elsewhen(descriptorRaw) {
      rawMemory.write(positionReg, io.readOut.bits.rawBits)
      when(finalPosition) {
        publishDecision(true.B, StreamStatus.Success)
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := State.readIssue
      }
    }.otherwise {
      replayBypassCountReg := nextBypassCount
      replayCodeOrReg := nextCodeOr
      responseReg := io.readOut.bits
      stateReg := Mux(
        finalPosition,
        State.candidateAggregateValidation,
        State.candidateOffer)
    }
  }

  // Capture the terminal response and aggregate before validation so its code
  // is offered only after the complete block passes canonical aggregate checks.
  when(stateReg === State.candidateAggregateValidation) {
    when(replayBypassCountReg =/= descriptorReg.bypassCount ||
        canonicalBitWidth(replayCodeOrReg) =/= descriptorReg.bitWidth) {
      failOwned(StreamStatus.ProtocolViolation)
    }.otherwise {
      stateReg := State.candidateOffer
    }
  }

  when(child.io.candidate.fire) {
    when(finalPosition) {
      stateReg := State.childDecision
    }.otherwise {
      positionReg := positionReg + 1.U
      stateReg := State.readIssue
    }
  }

  when(stateReg === State.childDecision && child.io.decision.fire) {
    val childCanonical =
      tagsMatch(child.io.decision.bits.tag, descriptorReg.tag) &&
        (child.io.decision.bits.reconstructedAvailable ===
          (child.io.decision.bits.reconstructionStatus === StreamStatus.Success))
    when(!childCanonical) {
      decisionReg.tag := descriptorReg.tag
      decisionReg.reconstructedAvailable := false.B
      decisionReg.reconstructionStatus := StreamStatus.InternalError
      report(StreamStatus.InternalError)
      abortChildReg := true.B
    }.otherwise {
      decisionReg := child.io.decision.bits
      when(!child.io.decision.bits.reconstructedAvailable) {
        report(child.io.decision.bits.reconstructionStatus)
      }
    }
    stateReg := State.decision
  }

  when(io.decision.fire) {
    when(decisionReg.reconstructedAvailable) {
      outputPositionReg := 0.U
      stateReg := Mux(
        descriptorRaw,
        State.rawOutputReadIssue,
        State.candidateOutput)
    }.elsewhen(releaseNeededReg) {
      stateReg := State.release
    }.otherwise {
      stateReg := State.idle
    }
  }

  when(stateReg === State.rawOutputReadIssue) {
    stateReg := State.rawOutputReadWait
  }
  when(stateReg === State.rawOutputReadWait) {
    rawOutputWordReg := rawReadData
    stateReg := State.rawOutputHold
  }

  when(stateReg === State.rawOutputHold && io.reconstructed.fire) {
    when(finalOutputPosition) {
      stateReg := State.release
    }.otherwise {
      outputPositionReg := outputPositionReg + 1.U
      stateReg := State.rawOutputReadIssue
    }
  }

  when(stateReg === State.candidateOutput &&
      child.io.reconstructed.valid && !childOutputMarkersValid) {
    when(child.io.reconstructed.ready) {
      report(StreamStatus.InternalError)
      abortChildReg := true.B
      stateReg := State.release
    }
  }.elsewhen(stateReg === State.candidateOutput && io.reconstructed.fire) {
    when(finalOutputPosition) {
      stateReg := State.release
    }.otherwise {
      outputPositionReg := outputPositionReg + 1.U
    }
  }

  when(io.release.fire) {
    stateReg := State.idle
    positionReg := 0.U
    outputPositionReg := 0.U
    releaseNeededReg := false.B
  }
}

/** Emits the selected block-64 BOL1 addressed reconstruction boundary. */
object EmitBinary32OddLatticeBlockReconstructorAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockReconstructorAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_reconstructor_addressed64"
    )
  )
}
