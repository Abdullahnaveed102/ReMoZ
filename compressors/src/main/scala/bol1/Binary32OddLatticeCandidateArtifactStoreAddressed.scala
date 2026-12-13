/*
 * ReMoZ | bol1 | Binary32OddLatticeCandidateArtifactStoreAddressed
 *
 * - Inputs: decision, candidateIn, read, release.
 * - Outputs: descriptor, readOut, error, busy.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Durable addressed owner for one proved binary32 odd-lattice candidate.
  *
  * A successful proof decision reserves the store and is followed by exactly
  * `tag.itemCount` candidate beats. The store validates the complete stream,
  * derives the canonical maximum-code bit width and bypass count, and publishes
  * no readable artifact until the final position is accepted. Rejected proof
  * decisions publish one non-owning outcome without consuming candidate data.
  *
  * A successful descriptor must transfer before addressed reads become live.
  * The retained candidate then survives any number of reads until an exact
  * full-tag release is accepted. Asserted reads fence release, and pending or
  * backpressured responses must drain before release can proceed. Invalid reads
  * and wrong-tag releases are consumed with an error pulse but preserve the
  * live artifact.
  *
  * This module retains a format-neutral proof artifact. It deliberately does
  * not estimate serialized bytes, select raw versus compressed mode, or define
  * the eventual BOL1 block grammar.
  */
class Binary32OddLatticeCandidateArtifactStoreAddressed(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice candidate capacity must be in [1, 4096]"
  )

  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))
  private val CountBits = log2Ceil(maxBlockSize + 1)
  private val EntryBits = 64 + 32 + 1

  val io = IO(new Bundle {
    val decision = Flipped(
      Decoupled(new Binary32OddLatticeProofDecision(maxBlockSize)))
    val candidateIn = Flipped(
      Decoupled(new Binary32OddLatticeCandidateBeat))

    val descriptor = Decoupled(
      new Binary32OddLatticeCandidateArtifactDescriptor(maxBlockSize))
    val read = Flipped(
      Decoupled(new Binary32OddLatticeCandidateReadRequest(maxBlockSize)))
    val readOut = Decoupled(
      new Binary32OddLatticeCandidateReadResponse(maxBlockSize))
    val release = Flipped(
      Decoupled(new Binary32OddLatticeCandidateRelease))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, capture, finalizeCapture, publish, live = Value
  }

  private val stateReg = RegInit(State.idle)
  private val sourceDecisionReg =
    Reg(new Binary32OddLatticeProofDecision(maxBlockSize))
  private val descriptorReg =
    Reg(new Binary32OddLatticeCandidateArtifactDescriptor(maxBlockSize))

  private val captureIndexReg = RegInit(0.U(AddressBits.W))
  private val bypassCountReg = RegInit(0.U(CountBits.W))
  private val maximumCodeReg = RegInit(0.U(64.W))
  private val hasNumericReg = RegInit(false.B)
  private val protocolInvalidReg = RegInit(false.B)
  private val malformedReg = RegInit(false.B)

  private val candidateMemory = SyncReadMem(maxBlockSize, UInt(EntryBits.W))
  private val readPendingReg = RegInit(false.B)
  private val readPositionReg = RegInit(0.U(AddressBits.W))
  private val readResponseReg =
    Reg(new Binary32OddLatticeCandidateReadResponse(maxBlockSize))
  private val readResponseValidReg = RegInit(false.B)

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B

  private def finiteNormal(word: UInt): Bool = {
    val exponent = word(30, 23)
    exponent =/= 0.U && exponent =/= 255.U
  }

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private def canonicalBitWidth(value: UInt): UInt = {
    val leadingZeros = PriorityEncoder(Reverse(value))
    Mux(
      value === 0.U,
      0.U(log2Ceil(65).W),
      64.U(log2Ceil(65).W) - leadingZeros.pad(log2Ceil(65))
    )
  }

  private def publishUnavailable(
      decision: Binary32OddLatticeProofDecision,
      status: StreamStatus.Type
  ): Unit = {
    descriptorReg.tag := decision.tag
    descriptorReg.candidateAvailable := false.B
    descriptorReg.selectionStatus := status
    descriptorReg.scale := 0.S
    descriptorReg.base := 0.S
    descriptorReg.step := 0.U
    descriptorReg.bitWidth := 0.U
    descriptorReg.bypassCount := 0.U
    stateReg := State.publish
  }

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.decision.ready := stateReg === State.idle
  io.candidateIn.ready := stateReg === State.capture

  io.descriptor.valid := stateReg === State.publish
  io.descriptor.bits := descriptorReg

  private val readPortFree =
    !readPendingReg && !readResponseValidReg
  io.read.ready := stateReg === State.live && readPortFree
  private val readIdentityValid =
    tagsMatch(io.read.bits.tag, descriptorReg.tag)
  private val readPositionValid =
    io.read.bits.position.pad(32) < descriptorReg.tag.itemCount
  private val acceptedRead =
    io.read.fire && readIdentityValid && readPositionValid
  private val invalidRead =
    io.read.fire && !(readIdentityValid && readPositionValid)
  private val readData = candidateMemory.read(
    io.read.bits.position,
    acceptedRead
  )

  io.readOut.valid := readResponseValidReg
  io.readOut.bits := readResponseReg

  private val releaseIdentityValid =
    tagsMatch(io.release.bits.tag, descriptorReg.tag)
  private val releaseSafe = stateReg === State.live &&
    !io.read.valid && !readPendingReg && !readResponseValidReg
  io.release.ready := releaseSafe
  private val wrongRelease = io.release.fire && !releaseIdentityValid

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle ||
    readPendingReg || readResponseValidReg

  when(io.decision.fire) {
    sourceDecisionReg := io.decision.bits
    captureIndexReg := 0.U
    bypassCountReg := 0.U
    maximumCodeReg := 0.U
    hasNumericReg := false.B
    protocolInvalidReg := false.B
    malformedReg := false.B
    readPendingReg := false.B
    readResponseValidReg := false.B

    val countSupported =
      io.decision.bits.tag.itemCount >= 1.U &&
        io.decision.bits.tag.itemCount <= maxBlockSize.U
    val sourceSuccess =
      io.decision.bits.selectionStatus === StreamStatus.Success
    val sourceConsistent =
      io.decision.bits.candidateAvailable === sourceSuccess
    val availableMetadataSupported =
      io.decision.bits.scale >= (-149).S(9.W) &&
        io.decision.bits.scale <= 127.S(9.W) &&
        io.decision.bits.step =/= 0.U &&
        io.decision.bits.step(0)

    when(!countSupported) {
      publishUnavailable(io.decision.bits, StreamStatus.UnsupportedConfig)
      report(StreamStatus.UnsupportedConfig)
    }.elsewhen(!sourceConsistent) {
      publishUnavailable(io.decision.bits, StreamStatus.InternalError)
      report(StreamStatus.InternalError)
    }.elsewhen(!io.decision.bits.candidateAvailable) {
      publishUnavailable(
        io.decision.bits,
        io.decision.bits.selectionStatus
      )
    }.elsewhen(!availableMetadataSupported) {
      publishUnavailable(io.decision.bits, StreamStatus.InternalError)
      report(StreamStatus.InternalError)
    }.otherwise {
      stateReg := State.capture
    }
  }

  when(io.candidateIn.fire) {
    val expectedStart =
      captureIndexReg === 0.U &&
        sourceDecisionReg.tag.blockIndex === 0.U
    val last =
      captureIndexReg.pad(32) + 1.U >=
        sourceDecisionReg.tag.itemCount
    val expectedEnd = last && sourceDecisionReg.tag.lastBlock
    val protocolValid =
      io.candidateIn.bits.nSamples === 1.U &&
        io.candidateIn.bits.frameStart === expectedStart &&
        io.candidateIn.bits.frameEnd === expectedEnd
    val fieldsValid = Mux(
      io.candidateIn.bits.bypass,
      io.candidateIn.bits.code === 0.U &&
        !finiteNormal(io.candidateIn.bits.bypassBits),
      io.candidateIn.bits.bypassBits === 0.U
    )

    val entry = Cat(
      io.candidateIn.bits.bypass,
      io.candidateIn.bits.bypassBits,
      io.candidateIn.bits.code
    )
    candidateMemory.write(captureIndexReg, entry)

    val numeric = !io.candidateIn.bits.bypass
    val nextHasNumeric = hasNumericReg || numeric
    val nextBypassCount =
      bypassCountReg + io.candidateIn.bits.bypass.asUInt
    val nextMaximumCode = Mux(
      numeric && io.candidateIn.bits.code > maximumCodeReg,
      io.candidateIn.bits.code,
      maximumCodeReg
    )
    val nextProtocolInvalid =
      protocolInvalidReg || !protocolValid
    val nextMalformed = malformedReg || !fieldsValid

    bypassCountReg := nextBypassCount
    maximumCodeReg := nextMaximumCode
    hasNumericReg := nextHasNumeric
    protocolInvalidReg := nextProtocolInvalid
    malformedReg := nextMalformed

    when(last) {
      // Final-sample aggregates land before metadata derivation. This keeps
      // max-code reduction and canonical-width logic off the capture boundary.
      stateReg := State.finalizeCapture
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(stateReg === State.finalizeCapture) {
    val canonicalAllBypass =
      sourceDecisionReg.scale === 0.S &&
        sourceDecisionReg.base === 0.S &&
        sourceDecisionReg.step === 1.U &&
        maximumCodeReg === 0.U
    val metadataCanonical =
      hasNumericReg || canonicalAllBypass
    val accepted =
      !protocolInvalidReg && !malformedReg && metadataCanonical
    val rejectedStatus = Mux(
      protocolInvalidReg,
      StreamStatus.ProtocolViolation,
      Mux(
        malformedReg,
        StreamStatus.MalformedStream,
        StreamStatus.InternalError
      )
    )

    descriptorReg.tag := sourceDecisionReg.tag
    descriptorReg.candidateAvailable := accepted
    descriptorReg.selectionStatus := Mux(
      accepted,
      StreamStatus.Success,
      rejectedStatus
    )
    descriptorReg.scale := Mux(
      accepted,
      Mux(hasNumericReg, sourceDecisionReg.scale, 0.S),
      0.S
    )
    descriptorReg.base := Mux(
      accepted,
      Mux(hasNumericReg, sourceDecisionReg.base, 0.S),
      0.S
    )
    descriptorReg.step := Mux(
      accepted,
      Mux(hasNumericReg, sourceDecisionReg.step, 1.U),
      0.U
    )
    descriptorReg.bitWidth := Mux(
      accepted,
      canonicalBitWidth(maximumCodeReg),
      0.U
    )
    descriptorReg.bypassCount := Mux(
      accepted,
      bypassCountReg,
      0.U
    )

    when(!accepted) {
      report(rejectedStatus)
    }
    stateReg := State.publish
  }

  when(io.descriptor.fire) {
    when(descriptorReg.candidateAvailable) {
      stateReg := State.live
    }.otherwise {
      stateReg := State.idle
    }
  }

  when(acceptedRead) {
    readPendingReg := true.B
    readPositionReg := io.read.bits.position
  }
  when(readPendingReg) {
    readPendingReg := false.B
    readResponseReg.tag := descriptorReg.tag
    readResponseReg.position := readPositionReg
    readResponseReg.code := readData(63, 0)
    readResponseReg.bypassBits := readData(95, 64)
    readResponseReg.bypass := readData(96)
    readResponseValidReg := true.B
  }
  when(io.readOut.fire) {
    readResponseValidReg := false.B
  }

  when(invalidRead) {
    report(StreamStatus.ProtocolViolation)
  }
  when(wrongRelease) {
    report(StreamStatus.ProtocolViolation)
  }
  when(io.release.fire && releaseIdentityValid) {
    stateReg := State.idle
    captureIndexReg := 0.U
    bypassCountReg := 0.U
    maximumCodeReg := 0.U
    hasNumericReg := false.B
  }
}

/** Emits the selected 64-position BOL1 candidate owner. */
object EmitBinary32OddLatticeCandidateArtifactStoreAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_candidate_artifact_store_addressed64"
    )
  )
}
