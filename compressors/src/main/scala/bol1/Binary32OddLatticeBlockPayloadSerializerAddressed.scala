/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadSerializerAddressed
 *
 * - Inputs: command, rawReadOut, candidateReadOut.
 * - Outputs: rawRead, candidateRead, out, outcome, error, busy.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.PositiveBinary32ErrorBoundDecoder
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.protocol._
import modularhwcomp.quantization.Binary32OddLatticeRadiusDeriver

/**
  * Exact addressed serializer for one selected BOL1 block record.
  *
  * The command carries the complete strict-selection token and the original
  * binary32 error-bound pattern.  Before exposing a candidate byte, this
  * boundary decodes that bound, re-derives the odd lattice step, and audits the
  * retained candidate through fully tagged addressed reads.  The audit proves
  * the advertised bypass count, numeric count, and canonical maximum-code bit
  * width and constructs only the bounded (at most eight-byte) bitmap.  Raw
  * samples are never recaptured and candidate codes remain in the durable
  * owner; later passes read them on demand.
  *
  * Raw words and mixed bypass words are emitted as exact u32 little-endian
  * stored patterns. Numeric codes use the reusable LSB-first reservoir writer
  * and are rounded once to a byte with canonical-zero high padding.  Mixed
  * mode performs an audit/bitmap pass, a numeric-code pass, and a bypass-side
  * pass.  Width zero is legal and emits no code byte.
  *
  * This module does not release either artifact. A successful, backpressured
  * outcome is published only after the final selected byte transfers and all
  * addressed reads are quiescent. Any command or response violation resets
  * child state and publishes a non-committed quiescent outcome, allowing the
  * parent scheduler to release both independently retained owners safely.
  */
class Binary32OddLatticeBlockPayloadSerializerAddressed(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 payload serializer capacity must be in [1, 64]"
  )

  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))
  private val CountBits = log2Ceil(maxBlockSize + 1)

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(
      new Binary32OddLatticeBlockSerializeCommand(maxBlockSize)))

    val rawRead = Decoupled(new RawBlockArtifactReadRequest(maxBlockSize))
    val rawReadOut = Flipped(Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize)))
    val candidateRead = Decoupled(
      new Binary32OddLatticeCandidateReadRequest(maxBlockSize))
    val candidateReadOut = Flipped(Decoupled(
      new Binary32OddLatticeCandidateReadResponse(maxBlockSize)))

    val out = Decoupled(new ByteBeat(1))
    val outcome = Decoupled(new Binary32OddLatticeBlockSerializeOutcome)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle,
        commandDerive,
        commandValidate,
        commandDispatch,
        decodeIssue,
        decodeWait,
        deriveIssue,
        deriveWait,
        auditIssue,
        auditWait,
        auditFinalize,
        prefix,
        bitmap,
        codeIssue,
        codeWait,
        codeValidate,
        codeDrain,
        rawIssue,
        rawWait,
        rawBytes,
        bypassIssue,
        bypassWait,
        bypassBytes = Value
  }

  private val stateReg = RegInit(State.idle)
  private val commandReg = Reg(
    new Binary32OddLatticeBlockSerializeCommand(maxBlockSize))
  private val positionReg = RegInit(0.U(AddressBits.W))
  private val prefixIndexReg = RegInit(0.U(4.W))
  private val byteIndexReg = RegInit(0.U(2.W))
  private val wordReg = RegInit(0.U(32.W))
  private val bitmapReg = RegInit(0.U(maxBlockSize.W))
  private val bitmapByteIndexReg = RegInit(0.U(3.W))
  private val auditedBypassCountReg = RegInit(0.U(CountBits.W))
  private val auditedNumericCountReg = RegInit(0.U(CountBits.W))
  private val maximumCodeReg = RegInit(0.U(64.W))
  private val emittedByteCountReg = RegInit(0.U(64.W))
  private val codeNumericCountReg = RegInit(0.U(CountBits.W))
  private val bypassEmitCountReg = RegInit(0.U(CountBits.W))
  private val packerCompleteReg = RegInit(false.B)
  private val codeResponseCodeReg = RegInit(0.U(64.W))
  private val codeResponseBypassReg = RegInit(false.B)
  private val codeResponseValidReg = RegInit(false.B)
  private val codeResponseWidthValidReg = RegInit(false.B)
  private val commandRawBytesReg = RegInit(0.U(64.W))
  private val commandNumericCountReg = RegInit(0.U(CountBits.W))
  private val commandBitmapBytesReg = RegInit(0.U(64.W))
  private val commandCodeBitsReg = RegInit(0.U(64.W))
  private val commandFirstHalfValidReg = RegInit(false.B)
  private val commandAcceptedReg = RegInit(false.B)

  private val decodedCoefficientReg = Reg(SInt(25.W))
  private val decodedExponentReg = Reg(SInt(9.W))

  private val outcomeReg = Reg(new Binary32OddLatticeBlockSerializeOutcome)
  private val outcomeValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg

  private val boundDecoder = withReset(childReset) {
    Module(new PositiveBinary32ErrorBoundDecoder)
  }
  private val radiusDeriver = withReset(childReset) {
    Module(new Binary32OddLatticeRadiusDeriver)
  }
  private val codePacker = withReset(childReset) {
    Module(new LsbBitReservoirWriter(maxFieldBits = 64, wordBits = 8))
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
    Mux(
      value === 0.U,
      0.U(7.W),
      64.U(7.W) - leadingZeros.pad(7)
    )
  }

  private val selected = commandReg.selection
  private val itemCount = selected.rawTag.itemCount
  private val selectedCandidate =
    selected.selectedMode === Binary32OddLatticeBlockFormat.NumericMode.U ||
      selected.selectedMode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val selectedMixed =
    selected.selectedMode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val finalPosition =
    positionReg.pad(32) + 1.U === itemCount

  // Command admission is intentionally derived only from the captured command.
  // The two registered halves keep live Decoupled input and wide size arithmetic
  // off the child-launch and outcome-control paths.
  private val commandItemCount = itemCount
  private val commandCountValid =
    commandItemCount >= 1.U && commandItemCount <= maxBlockSize.U
  private val commandTagsMatch =
    tagsMatch(selected.rawTag, selected.candidateTag)
  private val commandRawBytes =
    Binary32OddLatticeBlockFormat.RawPrefixBytes.U(64.W) +
      (commandItemCount.pad(64) << 2)
  private val commandModeRaw =
    selected.selectedMode === Binary32OddLatticeBlockFormat.RawMode.U
  private val commandModeNumeric =
    selected.selectedMode === Binary32OddLatticeBlockFormat.NumericMode.U
  private val commandModeMixed =
    selected.selectedMode === Binary32OddLatticeBlockFormat.MixedMode.U
  private val commandModeSupported =
    commandModeRaw || commandModeNumeric || commandModeMixed
  private val commandBypassInRange =
    selected.bypassCount.pad(32) < commandItemCount
  private val commandNumericCount = Mux(
    commandBypassInRange,
    commandItemCount(CountBits - 1, 0) - selected.bypassCount,
    0.U(CountBits.W)
  )
  private val commandBitmapBytes = Mux(
    commandModeMixed,
    (commandItemCount.pad(64) + 7.U) >> 3,
    0.U(64.W)
  )
  private val commandCodeBitsNarrow =
    commandNumericCount * selected.bitWidth
  private val commandCodeBits = commandCodeBitsNarrow.pad(64)
  private val commandCommonValid =
    selected.serializeAvailable &&
      selected.selectionStatus === StreamStatus.Success &&
      selected.rawOwnerLive &&
      commandCountValid &&
      commandTagsMatch &&
      commandModeSupported &&
      selected.rawBlockByteCount === commandRawBytes
  private val commandCandidateFirstHalfValid =
    selected.candidateOwnerLive &&
      selected.candidateStatus === StreamStatus.Success &&
      selected.scale >= (-149).S(9.W) &&
      selected.scale <= 127.S(9.W) &&
      selected.step =/= 0.U &&
      selected.step(0) &&
      selected.bitWidth <= 64.U &&
      commandBypassInRange &&
      Mux(
        commandModeNumeric,
        selected.bypassCount === 0.U,
        selected.bypassCount =/= 0.U
      )
  private val commandFirstHalfValid =
    commandCommonValid &&
      Mux(
        commandModeRaw,
        selected.selectedBlockByteCount === commandRawBytes,
        commandCandidateFirstHalfValid
      )

  private val commandCodeBytesFromRegs =
    (commandCodeBitsReg + 7.U) >> 3
  private val commandBypassBytesFromRegs =
    selected.bypassCount.pad(64) << 2
  private val commandCandidateBytesFromRegs =
    Binary32OddLatticeBlockFormat.CandidatePrefixBytes.U(64.W) +
      commandBitmapBytesReg + commandCodeBytesFromRegs +
      commandBypassBytesFromRegs
  private val commandSecondHalfCandidateValid =
    selected.numericCount === commandNumericCountReg &&
      selected.bitmapByteCount === commandBitmapBytesReg &&
      selected.codeBitCount === commandCodeBitsReg &&
      selected.codeByteCount === commandCodeBytesFromRegs &&
      selected.bypassByteCount === commandBypassBytesFromRegs &&
      selected.candidateBlockByteCount === commandCandidateBytesFromRegs &&
      commandCandidateBytesFromRegs < commandRawBytesReg &&
      selected.selectedBlockByteCount === commandCandidateBytesFromRegs

  private def publishFailure(status: StreamStatus.Type): Unit = {
    outcomeReg.tag := selected.rawTag
    outcomeReg.status := status
    outcomeReg.committed := false.B
    outcomeReg.committedByteCount := 0.U
    outcomeValidReg := true.B
    errorValidReg := true.B
    errorStatusReg := status
    abortChildrenReg := true.B
    stateReg := State.idle
    positionReg := 0.U
    prefixIndexReg := 0.U
    byteIndexReg := 0.U
    bitmapByteIndexReg := 0.U
  }

  private def publishSuccess(): Unit = {
    outcomeReg.tag := selected.rawTag
    outcomeReg.status := StreamStatus.Success
    outcomeReg.committed := true.B
    outcomeReg.committedByteCount := selected.selectedBlockByteCount
    outcomeValidReg := true.B
    stateReg := State.idle
    positionReg := 0.U
    prefixIndexReg := 0.U
    byteIndexReg := 0.U
    bitmapByteIndexReg := 0.U
  }

  io.command.ready := stateReg === State.idle && !outcomeValidReg
  io.outcome.valid := outcomeValidReg
  io.outcome.bits := outcomeReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle || outcomeValidReg

  errorValidReg := false.B
  abortChildrenReg := false.B
  when(io.outcome.fire) {
    outcomeValidReg := false.B
  }

  boundDecoder.io.in.valid := stateReg === State.decodeIssue
  boundDecoder.io.in.bits := commandReg.errorBoundBits
  // The decoder is a combinational one-for-one Decoupled transform: its input
  // ready is driven by output ready. Accept and consume that result atomically
  // in decodeIssue; decodeWait remains defensive for interface evolution.
  boundDecoder.io.out.ready :=
    stateReg === State.decodeIssue || stateReg === State.decodeWait

  radiusDeriver.io.in.valid := stateReg === State.deriveIssue
  radiusDeriver.io.in.bits.coefficient := decodedCoefficientReg
  radiusDeriver.io.in.bits.binaryExponent := decodedExponentReg
  radiusDeriver.io.in.bits.blockScale := selected.scale
  radiusDeriver.io.out.ready := stateReg === State.deriveWait

  io.rawRead.valid := stateReg === State.rawIssue
  io.rawRead.bits.tag := selected.rawTag
  io.rawRead.bits.position := positionReg
  io.rawReadOut.ready := stateReg === State.rawWait

  private val candidateRequestState =
    stateReg === State.auditIssue ||
      stateReg === State.codeIssue ||
      stateReg === State.bypassIssue
  io.candidateRead.valid := candidateRequestState
  io.candidateRead.bits.tag := selected.candidateTag
  io.candidateRead.bits.position := positionReg

  private val candidateResponseTagValid =
    tagsMatch(io.candidateReadOut.bits.tag, selected.candidateTag) &&
      io.candidateReadOut.bits.position === positionReg
  private val candidateResponseFieldsValid = Mux(
    io.candidateReadOut.bits.bypass,
    io.candidateReadOut.bits.code === 0.U &&
      !finiteNormal(io.candidateReadOut.bits.bypassBits),
    io.candidateReadOut.bits.bypassBits === 0.U
  )
  private val candidateResponseValid =
    candidateResponseTagValid && candidateResponseFieldsValid

  private val numericCodeHighBitsZero = Mux(
    selected.bitWidth === 64.U,
    true.B,
    (io.candidateReadOut.bits.code >> selected.bitWidth) === 0.U
  )
  private val heldCodeResponseFault =
    stateReg === State.codeValidate &&
      (!codeResponseValidReg || !codeResponseWidthValidReg)
  private val heldCodeNumeric = !codeResponseBypassReg
  private val heldCodeProspectiveNumericCount =
    codeNumericCountReg + heldCodeNumeric.asUInt
  private val heldCodeCountFault =
    stateReg === State.codeValidate && !heldCodeResponseFault &&
      ((heldCodeNumeric && codeNumericCountReg >= selected.numericCount) ||
        (finalPosition &&
          heldCodeProspectiveNumericCount =/= selected.numericCount))

  codePacker.io.in.valid :=
    stateReg === State.codeValidate && codeResponseValidReg &&
      !codeResponseBypassReg && codeResponseWidthValidReg &&
      !heldCodeCountFault
  codePacker.io.in.bits.data := codeResponseCodeReg
  codePacker.io.in.bits.bitCount := selected.bitWidth
  codePacker.io.in.bits.frameStart := codeNumericCountReg === 0.U
  codePacker.io.in.bits.frameEnd :=
    codeNumericCountReg + 1.U === selected.numericCount

  private val codePhase =
    stateReg === State.codeIssue ||
      stateReg === State.codeWait ||
      stateReg === State.codeValidate ||
      stateReg === State.codeDrain
  codePacker.io.out.ready := codePhase && io.out.ready

  // codeWait always retires the external response into hold registers. A held
  // replay fault or bypass record must not advance internal validation while
  // the packer is presenting a byte that downstream has not accepted;
  // otherwise leaving the code states would retract that pending Decoupled
  // beat. Internal retirement resumes once no byte is pending or that byte
  // transfers in this cycle.
  private val codeOutputCanRetire =
    !codePacker.io.out.valid || io.out.ready

  io.candidateReadOut.ready := MuxLookup(
    stateReg.asUInt,
    false.B,
    Seq(
      State.auditWait.asUInt -> true.B,
      State.codeWait.asUInt -> true.B,
      State.bypassWait.asUInt -> true.B
    )
  )

  private val scale16 = selected.scale.pad(16).asUInt
  private val base64 = selected.base.asUInt
  private val prefixByte = WireDefault(0.U(8.W))
  switch(prefixIndexReg) {
    is(0.U) { prefixByte := selected.selectedMode }
    is(1.U) { prefixByte := itemCount(7, 0) }
    is(2.U) { prefixByte := selected.bitWidth }
    is(3.U) { prefixByte := scale16(7, 0) }
    is(4.U) { prefixByte := scale16(15, 8) }
    is(5.U) { prefixByte := base64(7, 0) }
    is(6.U) { prefixByte := base64(15, 8) }
    is(7.U) { prefixByte := base64(23, 16) }
    is(8.U) { prefixByte := base64(31, 24) }
    is(9.U) { prefixByte := base64(39, 32) }
    is(10.U) { prefixByte := base64(47, 40) }
    is(11.U) { prefixByte := base64(55, 48) }
    is(12.U) { prefixByte := base64(63, 56) }
  }

  private val prefixFinal = Mux(
    selected.selectedMode === Binary32OddLatticeBlockFormat.RawMode.U,
    prefixIndexReg === 1.U,
    prefixIndexReg === 12.U
  )
  private val zeroWidthNumericPrefixFinal =
    selected.selectedMode === Binary32OddLatticeBlockFormat.NumericMode.U &&
      selected.bitWidth === 0.U && prefixIndexReg === 12.U
  private val rawWordFinalByte =
    stateReg === State.rawBytes && byteIndexReg === 3.U && finalPosition
  private val bypassWordFinalByte =
    stateReg === State.bypassBytes && byteIndexReg === 3.U &&
      bypassEmitCountReg + 1.U === selected.bypassCount
  private val codeWordFinalByte =
    codePhase && codePacker.io.out.valid && codePacker.io.out.bits.frameEnd

  io.out.valid := MuxLookup(
    stateReg.asUInt,
    false.B,
    Seq(
      State.prefix.asUInt -> true.B,
      State.bitmap.asUInt -> true.B,
      State.rawBytes.asUInt -> true.B,
      State.bypassBytes.asUInt -> true.B,
      State.codeIssue.asUInt -> codePacker.io.out.valid,
      State.codeWait.asUInt -> codePacker.io.out.valid,
      State.codeValidate.asUInt -> codePacker.io.out.valid,
      State.codeDrain.asUInt -> codePacker.io.out.valid
    )
  )
  io.out.bits.data := MuxLookup(
    stateReg.asUInt,
    0.U,
    Seq(
      State.prefix.asUInt -> prefixByte,
      State.bitmap.asUInt ->
        (bitmapReg.pad(64) >> (bitmapByteIndexReg << 3))(7, 0),
      State.rawBytes.asUInt ->
        (wordReg >> (byteIndexReg << 3))(7, 0),
      State.bypassBytes.asUInt ->
        (wordReg >> (byteIndexReg << 3))(7, 0),
      State.codeIssue.asUInt -> codePacker.io.out.bits.data,
      State.codeWait.asUInt -> codePacker.io.out.bits.data,
      State.codeValidate.asUInt -> codePacker.io.out.bits.data,
      State.codeDrain.asUInt -> codePacker.io.out.bits.data
    )
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := selected.rawTag.lastBlock && (
    zeroWidthNumericPrefixFinal || rawWordFinalByte || bypassWordFinalByte ||
      (codeWordFinalByte && !selectedMixed)
  )

  when(io.command.fire) {
    commandReg := io.command.bits
    emittedByteCountReg := 0.U
    bitmapReg := 0.U
    auditedBypassCountReg := 0.U
    auditedNumericCountReg := 0.U
    maximumCodeReg := 0.U
    codeNumericCountReg := 0.U
    bypassEmitCountReg := 0.U
    packerCompleteReg := false.B
    codeResponseCodeReg := 0.U
    codeResponseBypassReg := false.B
    codeResponseValidReg := false.B
    codeResponseWidthValidReg := false.B
    commandRawBytesReg := 0.U
    commandNumericCountReg := 0.U
    commandBitmapBytesReg := 0.U
    commandCodeBitsReg := 0.U
    commandFirstHalfValidReg := false.B
    commandAcceptedReg := false.B
    stateReg := State.commandDerive
  }

  when(stateReg === State.commandDerive) {
    commandRawBytesReg := commandRawBytes
    commandNumericCountReg := commandNumericCount
    commandBitmapBytesReg := commandBitmapBytes
    commandCodeBitsReg := commandCodeBits
    commandFirstHalfValidReg := commandFirstHalfValid
    stateReg := State.commandValidate
  }

  when(stateReg === State.commandValidate) {
    commandAcceptedReg := commandFirstHalfValidReg && Mux(
      commandModeRaw,
      true.B,
      commandSecondHalfCandidateValid
    )
    stateReg := State.commandDispatch
  }

  when(stateReg === State.commandDispatch) {
    when(commandAcceptedReg) {
      stateReg := State.decodeIssue
    }.otherwise {
      publishFailure(StreamStatus.ProtocolViolation)
    }
  }

  when(boundDecoder.io.in.fire) {
    stateReg := State.decodeWait
  }
  when(boundDecoder.io.out.fire) {
    when(!boundDecoder.io.out.bits.isValid) {
      publishFailure(StreamStatus.UnsupportedConfig)
    }.elsewhen(selected.selectedMode ===
        Binary32OddLatticeBlockFormat.RawMode.U) {
      prefixIndexReg := 0.U
      stateReg := State.prefix
    }.otherwise {
      decodedCoefficientReg := boundDecoder.io.out.bits.coefficient
      decodedExponentReg := boundDecoder.io.out.bits.binaryExponent
      stateReg := State.deriveIssue
    }
  }
  when(radiusDeriver.io.in.fire) {
    stateReg := State.deriveWait
  }
  when(radiusDeriver.io.out.fire) {
    when(!radiusDeriver.io.out.bits.metadataValid) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.elsewhen(!radiusDeriver.io.out.bits.capacityAvailable) {
      publishFailure(StreamStatus.ArithmeticOverflow)
    }.elsewhen(radiusDeriver.io.out.bits.step =/= selected.step) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.otherwise {
      positionReg := 0.U
      bitmapReg := 0.U
      auditedBypassCountReg := 0.U
      auditedNumericCountReg := 0.U
      maximumCodeReg := 0.U
      stateReg := State.auditIssue
    }
  }

  when(io.candidateRead.fire) {
    when(stateReg === State.auditIssue) {
      stateReg := State.auditWait
    }.elsewhen(stateReg === State.codeIssue) {
      stateReg := State.codeWait
    }.elsewhen(stateReg === State.bypassIssue) {
      stateReg := State.bypassWait
    }
  }

  when(stateReg === State.auditWait && io.candidateReadOut.fire) {
    when(!candidateResponseValid) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.otherwise {
      val nextBitmap = bitmapReg | Mux(
        io.candidateReadOut.bits.bypass,
        UIntToOH(positionReg, maxBlockSize),
        0.U(maxBlockSize.W)
      )
      val nextBypassCount = auditedBypassCountReg +
        io.candidateReadOut.bits.bypass.asUInt
      val nextNumericCount = auditedNumericCountReg +
        (!io.candidateReadOut.bits.bypass).asUInt
      val nextMaximumCode = Mux(
        !io.candidateReadOut.bits.bypass &&
          io.candidateReadOut.bits.code > maximumCodeReg,
        io.candidateReadOut.bits.code,
        maximumCodeReg
      )
      bitmapReg := nextBitmap
      auditedBypassCountReg := nextBypassCount
      auditedNumericCountReg := nextNumericCount
      maximumCodeReg := nextMaximumCode

      when(finalPosition) {
        // Commit the last-inclusive values before canonical-width validation.
        // The addressed response now terminates only at aggregate registers.
        stateReg := State.auditFinalize
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := State.auditIssue
      }
    }
  }

  when(stateReg === State.auditFinalize) {
    val auditMatches =
      auditedBypassCountReg === selected.bypassCount &&
        auditedNumericCountReg === selected.numericCount &&
        canonicalBitWidth(maximumCodeReg) === selected.bitWidth &&
        Mux(
          selected.selectedMode ===
            Binary32OddLatticeBlockFormat.NumericMode.U,
          auditedBypassCountReg === 0.U,
          auditedBypassCountReg =/= 0.U &&
            auditedBypassCountReg =/= itemCount(CountBits - 1, 0)
        )
    when(auditMatches) {
      prefixIndexReg := 0.U
      stateReg := State.prefix
    }.otherwise {
      publishFailure(StreamStatus.ProtocolViolation)
    }
  }

  when(io.rawRead.fire) {
    stateReg := State.rawWait
  }
  when(stateReg === State.rawWait && io.rawReadOut.fire) {
    val responseValid =
      tagsMatch(io.rawReadOut.bits.tag, selected.rawTag) &&
        io.rawReadOut.bits.position === positionReg
    when(!responseValid) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.otherwise {
      wordReg := io.rawReadOut.bits.storedBits
      byteIndexReg := 0.U
      stateReg := State.rawBytes
    }
  }

  when(stateReg === State.codeWait && io.candidateReadOut.fire) {
    // The dynamic-width check terminates at a register. The following state
    // performs all retirement, fault, and packer-control decisions from held
    // values, so a storage response cannot fan out through those controls.
    codeResponseCodeReg := io.candidateReadOut.bits.code
    codeResponseBypassReg := io.candidateReadOut.bits.bypass
    codeResponseValidReg := candidateResponseValid
    codeResponseWidthValidReg := Mux(
      io.candidateReadOut.bits.bypass,
      true.B,
      numericCodeHighBitsZero
    )
    stateReg := State.codeValidate
  }

  when(stateReg === State.codeValidate) {
    val responseFault =
      heldCodeResponseFault || heldCodeCountFault
    val numeric = heldCodeNumeric
    val responseCanRetire = Mux(
      numeric,
      codePacker.io.in.fire,
      codeOutputCanRetire
    )

    when(responseFault) {
      when(codeOutputCanRetire) {
        publishFailure(StreamStatus.ProtocolViolation)
      }
    }.elsewhen(responseCanRetire) {
      val nextNumericCount = heldCodeProspectiveNumericCount
      when(numeric) {
        codeNumericCountReg := nextNumericCount
      }
      when(finalPosition) {
        when(nextNumericCount =/= selected.numericCount) {
          publishFailure(StreamStatus.ProtocolViolation)
        }.elsewhen(packerCompleteReg ||
            (codePacker.io.out.fire && codePacker.io.out.bits.frameEnd)) {
          when(selectedMixed) {
            positionReg := 0.U
            bypassEmitCountReg := 0.U
            stateReg := State.bypassIssue
          }.otherwise {
            // Numeric success is published by the final packed-byte transfer.
            stateReg := State.codeDrain
          }
        }.otherwise {
          stateReg := State.codeDrain
        }
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := State.codeIssue
      }
    }
  }

  when(stateReg === State.bypassWait && io.candidateReadOut.fire) {
    when(!candidateResponseValid) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.elsewhen(io.candidateReadOut.bits.bypass) {
      wordReg := io.candidateReadOut.bits.bypassBits
      byteIndexReg := 0.U
      stateReg := State.bypassBytes
    }.elsewhen(finalPosition) {
      when(bypassEmitCountReg =/= selected.bypassCount) {
        publishFailure(StreamStatus.ProtocolViolation)
      }.otherwise {
        publishFailure(StreamStatus.InternalError)
      }
    }.otherwise {
      positionReg := positionReg + 1.U
      stateReg := State.bypassIssue
    }
  }

  when(codePhase && codePacker.io.out.fire &&
      codePacker.io.out.bits.frameEnd && !heldCodeResponseFault &&
      !heldCodeCountFault) {
    packerCompleteReg := true.B
    when(!selectedMixed) {
      val nextEmitted = emittedByteCountReg + 1.U
      when(nextEmitted === selected.selectedBlockByteCount) {
        publishSuccess()
      }.otherwise {
        publishFailure(StreamStatus.InternalError)
      }
    }.elsewhen(stateReg === State.codeDrain) {
      positionReg := 0.U
      bypassEmitCountReg := 0.U
      stateReg := State.bypassIssue
    }
  }

  when(io.out.fire) {
    emittedByteCountReg := emittedByteCountReg + 1.U

    when(stateReg === State.prefix) {
      when(prefixFinal) {
        when(selected.selectedMode ===
            Binary32OddLatticeBlockFormat.RawMode.U) {
          positionReg := 0.U
          stateReg := State.rawIssue
        }.elsewhen(selected.selectedMode ===
            Binary32OddLatticeBlockFormat.NumericMode.U) {
          when(selected.bitWidth === 0.U) {
            val nextEmitted = emittedByteCountReg + 1.U
            when(nextEmitted === selected.selectedBlockByteCount) {
              publishSuccess()
            }.otherwise {
              publishFailure(StreamStatus.InternalError)
            }
          }.otherwise {
            positionReg := 0.U
            codeNumericCountReg := 0.U
            packerCompleteReg := false.B
            stateReg := State.codeIssue
          }
        }.otherwise {
          bitmapByteIndexReg := 0.U
          stateReg := State.bitmap
        }
      }.otherwise {
        prefixIndexReg := prefixIndexReg + 1.U
      }
    }.elsewhen(stateReg === State.bitmap) {
      // bitmapByteIndexReg intentionally addresses bytes 0..7. Use the
      // widening add for the terminal comparison so index seven can represent
      // the logical count eight instead of wrapping to zero.
      when(bitmapByteIndexReg +& 1.U === selected.bitmapByteCount) {
        when(selected.bitWidth === 0.U) {
          positionReg := 0.U
          bypassEmitCountReg := 0.U
          stateReg := State.bypassIssue
        }.otherwise {
          positionReg := 0.U
          codeNumericCountReg := 0.U
          packerCompleteReg := false.B
          stateReg := State.codeIssue
        }
      }.otherwise {
        bitmapByteIndexReg := bitmapByteIndexReg + 1.U
      }
    }.elsewhen(stateReg === State.rawBytes) {
      when(byteIndexReg === 3.U) {
        when(finalPosition) {
          val nextEmitted = emittedByteCountReg + 1.U
          when(nextEmitted === selected.selectedBlockByteCount) {
            publishSuccess()
          }.otherwise {
            publishFailure(StreamStatus.InternalError)
          }
        }.otherwise {
          positionReg := positionReg + 1.U
          byteIndexReg := 0.U
          stateReg := State.rawIssue
        }
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }.elsewhen(stateReg === State.bypassBytes) {
      when(byteIndexReg === 3.U) {
        val nextBypassCount = bypassEmitCountReg + 1.U
        bypassEmitCountReg := nextBypassCount
        when(nextBypassCount === selected.bypassCount) {
          val nextEmitted = emittedByteCountReg + 1.U
          when(nextEmitted === selected.selectedBlockByteCount) {
            publishSuccess()
          }.otherwise {
            publishFailure(StreamStatus.InternalError)
          }
        }.elsewhen(finalPosition) {
          publishFailure(StreamStatus.ProtocolViolation)
        }.otherwise {
          positionReg := positionReg + 1.U
          byteIndexReg := 0.U
          stateReg := State.bypassIssue
        }
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }
}

/** Emits the selected block-64 BOL1 addressed payload serializer. */
object EmitBinary32OddLatticeBlockPayloadSerializerAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockPayloadSerializerAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_payload_serializer_addressed64"
    )
  )
}
