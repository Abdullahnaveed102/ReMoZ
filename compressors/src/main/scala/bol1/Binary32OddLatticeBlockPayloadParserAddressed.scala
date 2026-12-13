/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadParserAddressed
 *
 * - Inputs: command, in, read, release.
 * - Outputs: descriptor, readOut, error, busy.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.PositiveBinary32ErrorBoundDecoder
import modularhwcomp.coding.{LsbBitReservoirReader, PositionFlagBitmapParser}
import modularhwcomp.protocol._
import modularhwcomp.quantization.Binary32OddLatticeRadiusDeriver

/**
  * Strict block-atomic inverse of the addressed BOL1 payload serializer.
  *
  * The parser accepts one authoritative full-tag command and then consumes
  * exactly one scalar BOL1 block record. Raw words or validated candidate
  * positions are retained in private synchronous memory. A readable
  * descriptor is published only after the complete record, outer markers,
  * candidate cardinalities, canonical code width and terminal padding have
  * all been validated. Consequently malformed input can never expose a
  * partially parsed block through the addressed interface.
  *
  * Mixed bitmaps and LSB-first code bytes are interpreted by the reusable
  * bitmap parser and reservoir reader. The frame error bound is decoded and
  * the omitted odd lattice step is re-derived by the same checked numeric
  * modules used on the forward path. Local child markers are synthesized from
  * known section extents; they are deliberately independent of the outer BOL1
  * frame marker carried by the final block byte.
  *
  * A failed parse produces one canonical non-owning descriptor and one error
  * pulse. There is no byte-level resynchronization marker in the grammar, so
  * the parent must abort the surrounding frame. Once that failure descriptor
  * transfers, the next command starts from clean private and child state.
  */
class Binary32OddLatticeBlockPayloadParserAddressed(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 payload parser capacity must be in [1, 64]"
  )

  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))
  private val CountBits = log2Ceil(maxBlockSize + 1)
  // A block record is bounded by the 64-sample grammar. Even the largest
  // syntactically measurable candidate is below 1024 bytes, so carrying the
  // internal byte accounting at descriptor width needlessly lengthens the
  // parser control paths.
  private val ByteCountBits = 10
  private val MemoryBits = 1 + 32 + 64 + 32

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(
      new Binary32OddLatticeBlockParseCommand(maxBlockSize)))
    val in = Flipped(Decoupled(new ByteBeat(1)))

    val descriptor = Decoupled(
      new Binary32OddLatticeParsedBlockArtifactDescriptor(maxBlockSize))
    val read = Flipped(Decoupled(
      new Binary32OddLatticeParsedBlockReadRequest(maxBlockSize)))
    val readOut = Decoupled(
      new Binary32OddLatticeParsedBlockReadResponse(maxBlockSize))
    val release = Flipped(Decoupled(
      new Binary32OddLatticeParsedBlockRelease))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle,
        commandValidate,
        decodeBound,
        modeByte,
        countByte,
        candidatePrefix,
        candidatePrefixValidate,
        deriveIssue,
        deriveWait,
        bitmapConfigure,
        bitmapTransfer,
        candidateMeasure,
        candidateValidate,
        zeroCodeWrite,
        codeFind,
        codeRequest,
        codeResponse,
        codeValidate,
        codeCommit,
        codeFinishRequest,
        codeFinishResponse,
        codeFinishValidate,
        rawBytes,
        bypassFind,
        bypassBytes,
        finalWitnessCapture,
        finalValidate,
        publish,
        live = Value
  }

  private val stateReg = RegInit(State.idle)
  private val commandReg = Reg(
    new Binary32OddLatticeBlockParseCommand(maxBlockSize))
  private val descriptorReg = Reg(
    new Binary32OddLatticeParsedBlockArtifactDescriptor(maxBlockSize))

  private val modeReg = RegInit(0.U(8.W))
  private val bitWidthReg = RegInit(0.U(7.W))
  private val scaleReg = RegInit(0.S(9.W))
  private val baseReg = RegInit(0.S(64.W))
  private val stepReg = RegInit(0.U(64.W))
  private val bypassCountReg = RegInit(0.U(CountBits.W))
  private val numericCountReg = RegInit(0.U(CountBits.W))
  private val parsedByteCountReg = RegInit(0.U(ByteCountBits.W))
  private val expectedBlockByteCountReg = RegInit(0.U(ByteCountBits.W))

  private val prefixIndexReg = RegInit(0.U(4.W))
  private val prefixBytesReg = Reg(Vec(11, UInt(8.W)))
  private val bitmapReg = RegInit(0.U(maxBlockSize.W))
  private val bitmapByteCountReg = RegInit(0.U(ByteCountBits.W))
  private val bitmapBytesAcceptedReg = RegInit(0.U(ByteCountBits.W))
  private val bitmapPositionsReceivedReg = RegInit(0.U(CountBits.W))

  private val measuredRawByteCountReg = RegInit(0.U(ByteCountBits.W))
  private val measuredCardinalityValidReg = RegInit(false.B)
  private val measuredBitmapCompleteReg = RegInit(false.B)

  private val positionReg = RegInit(0.U(AddressBits.W))
  private val wordByteIndexReg = RegInit(0.U(2.W))
  private val wordAssemblyReg = RegInit(0.U(32.W))
  private val codeByteCountReg = RegInit(0.U(ByteCountBits.W))
  private val codeBytesAcceptedReg = RegInit(0.U(ByteCountBits.W))
  private val codeFieldsReceivedReg = RegInit(0.U(CountBits.W))
  private val maximumCodeReg = RegInit(0.U(64.W))
  private val bypassWordsReceivedReg = RegInit(0.U(CountBits.W))

  // A reservoir response is first captured atomically, then validated from
  // held values, and only a validated normal response reaches the dedicated
  // commit state. In particular, neither child response data nor its dynamic
  // width check can directly select the parsed-memory write address or enable.
  private val codeResponseDataReg = RegInit(0.U(64.W))
  private val codeResponseBitCountReg = RegInit(0.U(7.W))
  private val codeResponseFrameEndReg = RegInit(false.B)
  private val codeResponsePositionReg = RegInit(0.U(AddressBits.W))

  // Final byte accounting, candidate cardinality, and canonical maximum-code
  // width terminate at one-bit witnesses before they can publish ownership.
  // This preserves block atomicity while keeping the wide reductions out of
  // the descriptor/state retirement cone.
  private val finalByteCountValidReg = RegInit(false.B)
  private val finalCountsValidReg = RegInit(false.B)
  private val finalWidthValidReg = RegInit(false.B)

  private val decodedCoefficientReg = Reg(SInt(25.W))
  private val decodedExponentReg = Reg(SInt(9.W))

  private val parsedMemory = SyncReadMem(maxBlockSize, UInt(MemoryBits.W))
  private val memoryWriteEnable = WireDefault(false.B)
  private val memoryWriteAddress = WireDefault(0.U(AddressBits.W))
  private val memoryWriteData = WireDefault(0.U(MemoryBits.W))
  when(memoryWriteEnable) {
    parsedMemory.write(memoryWriteAddress, memoryWriteData)
  }

  private val readPendingReg = RegInit(false.B)
  private val readPositionReg = RegInit(0.U(AddressBits.W))
  private val readResponseReg = Reg(
    new Binary32OddLatticeParsedBlockReadResponse(maxBlockSize))
  private val readResponseValidReg = RegInit(false.B)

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
  private val bitmapParser = withReset(childReset) {
    Module(new PositionFlagBitmapParser(maxBlockSize))
  }
  private val codeReader = withReset(childReset) {
    Module(new LsbBitReservoirReader(maxReadBits = 64, wordBits = 8))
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

  private def rawEntry(rawBits: UInt): UInt =
    Cat(false.B, 0.U(32.W), 0.U(64.W), rawBits)

  private def codeEntry(code: UInt): UInt =
    Cat(false.B, 0.U(32.W), code, 0.U(32.W))

  private def bypassEntry(bypassBits: UInt): UInt =
    Cat(true.B, bypassBits, 0.U(64.W), 0.U(32.W))

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  private def publishFailure(status: StreamStatus.Type): Unit = {
    // Command acceptance already installed the canonical non-owning
    // descriptor, including the exact accepted tag. Failure therefore only
    // changes its status instead of driving every wide metadata field again.
    descriptorReg.parseStatus := status
    report(status)
    abortChildrenReg := true.B
    readPendingReg := false.B
    readResponseValidReg := false.B
    stateReg := State.publish
  }

  private def publishSuccess(): Unit = {
    val raw = modeReg === Binary32OddLatticeBlockFormat.RawMode.U
    descriptorReg.tag := commandReg.tag
    descriptorReg.artifactAvailable := true.B
    descriptorReg.parseStatus := StreamStatus.Success
    descriptorReg.mode := modeReg
    descriptorReg.scale := Mux(raw, 0.S, scaleReg)
    descriptorReg.base := Mux(raw, 0.S, baseReg)
    descriptorReg.step := Mux(raw, 0.U, stepReg)
    descriptorReg.bitWidth := Mux(raw, 0.U, bitWidthReg)
    descriptorReg.bypassCount := Mux(raw, 0.U, bypassCountReg)
    descriptorReg.numericCount := Mux(raw, 0.U, numericCountReg)
    descriptorReg.parsedBlockByteCount := parsedByteCountReg.pad(64)
    stateReg := State.publish
  }

  private val itemCount = commandReg.tag.itemCount
  private val itemCountNarrow = itemCount(CountBits - 1, 0)
  private val finalPosition =
    positionReg.pad(32) + 1.U === itemCount
  private val modeRaw =
    modeReg === Binary32OddLatticeBlockFormat.RawMode.U
  private val modeNumeric =
    modeReg === Binary32OddLatticeBlockFormat.NumericMode.U
  private val modeMixed =
    modeReg === Binary32OddLatticeBlockFormat.MixedMode.U

  io.command.ready := stateReg === State.idle
  io.descriptor.valid := stateReg === State.publish
  io.descriptor.bits := descriptorReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle ||
    readPendingReg || readResponseValidReg

  errorValidReg := false.B
  abortChildrenReg := false.B

  boundDecoder.io.in.valid := stateReg === State.decodeBound
  boundDecoder.io.in.bits := commandReg.errorBoundBits
  boundDecoder.io.out.ready := stateReg === State.decodeBound

  radiusDeriver.io.in.valid := stateReg === State.deriveIssue
  radiusDeriver.io.in.bits.coefficient := decodedCoefficientReg
  radiusDeriver.io.in.bits.binaryExponent := decodedExponentReg
  radiusDeriver.io.in.bits.blockScale := scaleReg
  radiusDeriver.io.out.ready := stateReg === State.deriveWait

  bitmapParser.io.cfg.valid := stateReg === State.bitmapConfigure
  bitmapParser.io.cfg.bits.positionCount := itemCountNarrow
  bitmapParser.io.out.ready := stateReg === State.bitmapTransfer

  codeReader.io.request.valid :=
    stateReg === State.codeRequest ||
      stateReg === State.codeFinishRequest
  codeReader.io.request.bits.bitCount := Mux(
    stateReg === State.codeFinishRequest,
    0.U,
    bitWidthReg
  )
  codeReader.io.request.bits.finishFrame :=
    stateReg === State.codeFinishRequest
  codeReader.io.out.ready :=
    stateReg === State.codeResponse ||
      stateReg === State.codeFinishResponse

  private val directInputState =
    stateReg === State.modeByte ||
      stateReg === State.countByte ||
      stateReg === State.candidatePrefix ||
      stateReg === State.rawBytes ||
      stateReg === State.bypassBytes
  private val bitmapNeedsByte =
    stateReg === State.bitmapTransfer &&
      bitmapBytesAcceptedReg < bitmapByteCountReg
  private val codeInputState =
    stateReg === State.codeFind ||
      stateReg === State.codeRequest ||
      stateReg === State.codeResponse ||
      stateReg === State.codeFinishRequest ||
      stateReg === State.codeFinishResponse
  private val codeNeedsByte =
    codeInputState && codeBytesAcceptedReg < codeByteCountReg

  private val rawTerminalByte =
    stateReg === State.rawBytes && wordByteIndexReg === 3.U && finalPosition
  private val zeroWidthNumericTerminalByte =
    stateReg === State.candidatePrefix && prefixIndexReg === 10.U &&
      modeNumeric && prefixBytesReg(0) === 0.U
  private val codeTerminalByte =
    codeNeedsByte &&
      codeBytesAcceptedReg + 1.U === codeByteCountReg && modeNumeric
  private val bypassTerminalByte =
    stateReg === State.bypassBytes && wordByteIndexReg === 3.U &&
      bypassWordsReceivedReg + 1.U === bypassCountReg
  private val outerTerminalByte =
    rawTerminalByte || zeroWidthNumericTerminalByte ||
      codeTerminalByte || bypassTerminalByte
  private val outerMarkerMalformed =
    io.in.bits.nBytes =/= 1.U || io.in.bits.frameStart ||
      io.in.bits.frameEnd =/=
        (outerTerminalByte && commandReg.tag.lastBlock)

  bitmapParser.io.in.valid :=
    bitmapNeedsByte && io.in.valid && !outerMarkerMalformed
  bitmapParser.io.in.bits.data := io.in.bits.data
  bitmapParser.io.in.bits.nBytes := 1.U
  bitmapParser.io.in.bits.frameStart := bitmapBytesAcceptedReg === 0.U
  bitmapParser.io.in.bits.frameEnd :=
    bitmapBytesAcceptedReg + 1.U === bitmapByteCountReg

  codeReader.io.in.valid :=
    codeNeedsByte && io.in.valid && !outerMarkerMalformed
  codeReader.io.in.bits.data := io.in.bits.data
  codeReader.io.in.bits.validBits := 8.U
  codeReader.io.in.bits.frameStart := codeBytesAcceptedReg === 0.U
  codeReader.io.in.bits.frameEnd :=
    codeBytesAcceptedReg + 1.U === codeByteCountReg

  io.in.ready := Mux(
    directInputState,
    true.B,
    Mux(
      bitmapNeedsByte,
      Mux(outerMarkerMalformed, true.B, bitmapParser.io.in.ready),
      Mux(
        codeNeedsByte,
        Mux(outerMarkerMalformed, true.B, codeReader.io.in.ready),
        false.B
      )
    )
  )

  private val readPortFree = !readPendingReg && !readResponseValidReg
  io.read.ready := stateReg === State.live && readPortFree
  private val readIdentityValid =
    tagsMatch(io.read.bits.tag, descriptorReg.tag)
  private val readPositionValid =
    io.read.bits.position.pad(32) < descriptorReg.tag.itemCount
  private val acceptedRead =
    io.read.fire && readIdentityValid && readPositionValid
  private val invalidRead =
    io.read.fire && !(readIdentityValid && readPositionValid)
  private val readData = parsedMemory.read(io.read.bits.position, acceptedRead)

  io.readOut.valid := readResponseValidReg
  io.readOut.bits := readResponseReg

  private val releaseIdentityValid =
    tagsMatch(io.release.bits.tag, descriptorReg.tag)
  private val releaseSafe = stateReg === State.live &&
    !io.read.valid && !readPendingReg && !readResponseValidReg
  io.release.ready := releaseSafe
  private val wrongRelease = io.release.fire && !releaseIdentityValid

  when(io.command.fire) {
    commandReg := io.command.bits
    // Initialize a canonical, non-owning result once, at the point where the
    // command identity becomes authoritative. All failure exits preserve this
    // tag and zero metadata and update only parseStatus.
    descriptorReg.tag := io.command.bits.tag
    descriptorReg.artifactAvailable := false.B
    descriptorReg.parseStatus := StreamStatus.Success
    descriptorReg.mode := 0.U
    descriptorReg.scale := 0.S
    descriptorReg.base := 0.S
    descriptorReg.step := 0.U
    descriptorReg.bitWidth := 0.U
    descriptorReg.bypassCount := 0.U
    descriptorReg.numericCount := 0.U
    descriptorReg.parsedBlockByteCount := 0.U
    modeReg := 0.U
    bitWidthReg := 0.U
    scaleReg := 0.S
    baseReg := 0.S
    stepReg := 0.U
    bypassCountReg := 0.U
    numericCountReg := 0.U
    parsedByteCountReg := 0.U
    expectedBlockByteCountReg := 0.U
    prefixIndexReg := 0.U
    bitmapReg := 0.U
    bitmapByteCountReg := 0.U
    bitmapBytesAcceptedReg := 0.U
    bitmapPositionsReceivedReg := 0.U
    measuredRawByteCountReg := 0.U
    measuredCardinalityValidReg := false.B
    measuredBitmapCompleteReg := false.B
    positionReg := 0.U
    wordByteIndexReg := 0.U
    wordAssemblyReg := 0.U
    codeByteCountReg := 0.U
    codeBytesAcceptedReg := 0.U
    codeFieldsReceivedReg := 0.U
    maximumCodeReg := 0.U
    bypassWordsReceivedReg := 0.U
    codeResponseDataReg := 0.U
    codeResponseBitCountReg := 0.U
    codeResponseFrameEndReg := false.B
    codeResponsePositionReg := 0.U
    finalByteCountValidReg := false.B
    finalCountsValidReg := false.B
    finalWidthValidReg := false.B
    readPendingReg := false.B
    readResponseValidReg := false.B
    stateReg := State.commandValidate
  }

  when(stateReg === State.commandValidate) {
    when(itemCount >= 1.U && itemCount <= maxBlockSize.U) {
      stateReg := State.decodeBound
    }.otherwise {
      publishFailure(StreamStatus.UnsupportedConfig)
    }
  }

  when(boundDecoder.io.out.fire) {
    when(boundDecoder.io.out.bits.isValid) {
      decodedCoefficientReg := boundDecoder.io.out.bits.coefficient
      decodedExponentReg := boundDecoder.io.out.bits.binaryExponent
      stateReg := State.modeByte
    }.otherwise {
      publishFailure(StreamStatus.UnsupportedConfig)
    }
  }

  when(radiusDeriver.io.in.fire) {
    stateReg := State.deriveWait
  }
  when(radiusDeriver.io.out.fire) {
    when(!radiusDeriver.io.out.bits.metadataValid) {
      publishFailure(StreamStatus.MalformedStream)
    }.elsewhen(!radiusDeriver.io.out.bits.capacityAvailable) {
      publishFailure(StreamStatus.ArithmeticOverflow)
    }.otherwise {
      stepReg := radiusDeriver.io.out.bits.step
      when(modeMixed) {
        bitmapByteCountReg :=
          (itemCountNarrow.pad(ByteCountBits) + 7.U) >> 3
        bitmapBytesAcceptedReg := 0.U
        bitmapPositionsReceivedReg := 0.U
        bitmapReg := 0.U
        bypassCountReg := 0.U
        numericCountReg := 0.U
        stateReg := State.bitmapConfigure
      }.otherwise {
        bypassCountReg := 0.U
        numericCountReg := itemCountNarrow
        bitmapReg := 0.U
        bitmapByteCountReg := 0.U
        stateReg := State.candidateMeasure
      }
    }
  }

  when(bitmapParser.io.cfg.fire) {
    stateReg := State.bitmapTransfer
  }

  when(bitmapParser.io.out.fire) {
    val flag = bitmapParser.io.out.bits.flag
    bitmapReg := bitmapReg | Mux(
      flag,
      UIntToOH(bitmapPositionsReceivedReg, maxBlockSize),
      0.U(maxBlockSize.W)
    )
    bypassCountReg := bypassCountReg + flag.asUInt
    numericCountReg := numericCountReg + (!flag).asUInt
    bitmapPositionsReceivedReg := bitmapPositionsReceivedReg + 1.U
    when(bitmapParser.io.out.bits.frameEnd) {
      stateReg := State.candidateMeasure
    }
  }

  // Candidate sizing is measured into narrow registers in one cycle. The
  // following validation state consumes only registered values, breaking the
  // former count/multiply/add/compare/control chain without changing grammar.
  when(stateReg === State.candidateMeasure) {
    val rawBytes =
      Binary32OddLatticeBlockFormat.RawPrefixBytes.U(ByteCountBits.W) +
        (itemCountNarrow.pad(ByteCountBits) << 2)
    val bitmapBytes = Mux(
      modeMixed,
      (itemCountNarrow.pad(ByteCountBits) + 7.U) >> 3,
      0.U(ByteCountBits.W)
    )
    val codeBitsNarrow = numericCountReg * bitWidthReg
    val codeBytesWide = (codeBitsNarrow + 7.U) >> 3
    val codeBytes = codeBytesWide.pad(ByteCountBits)(ByteCountBits - 1, 0)
    val bypassBytes = bypassCountReg.pad(ByteCountBits) << 2
    val candidateBytes =
      Binary32OddLatticeBlockFormat.CandidatePrefixBytes.U(ByteCountBits.W) +
        bitmapBytes + codeBytes + bypassBytes
    val cardinalityValid = Mux(
      modeNumeric,
      bypassCountReg === 0.U && numericCountReg === itemCountNarrow,
      bypassCountReg >= 1.U && bypassCountReg < itemCountNarrow &&
        numericCountReg + bypassCountReg === itemCountNarrow
    )
    val bitmapComplete = Mux(
      modeMixed,
      bitmapBytesAcceptedReg === bitmapBytes &&
        bitmapPositionsReceivedReg === itemCountNarrow,
      true.B
    )

    measuredRawByteCountReg := rawBytes
    expectedBlockByteCountReg := candidateBytes
    codeByteCountReg := codeBytes
    measuredCardinalityValidReg := cardinalityValid
    measuredBitmapCompleteReg := bitmapComplete
    stateReg := State.candidateValidate
  }

  when(stateReg === State.candidateValidate) {
    when(measuredCardinalityValidReg && measuredBitmapCompleteReg &&
        expectedBlockByteCountReg < measuredRawByteCountReg) {
      codeBytesAcceptedReg := 0.U
      codeFieldsReceivedReg := 0.U
      maximumCodeReg := 0.U
      positionReg := 0.U
      when(bitWidthReg === 0.U) {
        // Width-zero candidates carry no code bytes. Their numeric positions
        // are nevertheless fully recovered as canonical zero codes.
        codeFieldsReceivedReg := numericCountReg
        stateReg := State.zeroCodeWrite
      }.otherwise {
        stateReg := State.codeFind
      }
    }.otherwise {
      publishFailure(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === State.zeroCodeWrite) {
    when(!bitmapReg(positionReg)) {
      memoryWriteEnable := true.B
      memoryWriteAddress := positionReg
      memoryWriteData := codeEntry(0.U)
    }
    when(finalPosition) {
      positionReg := 0.U
      bypassWordsReceivedReg := 0.U
      when(modeMixed) {
        stateReg := State.bypassFind
      }.otherwise {
        stateReg := State.finalWitnessCapture
      }
    }.otherwise {
      positionReg := positionReg + 1.U
    }
  }

  when(stateReg === State.codeFind) {
    when(bitmapReg(positionReg)) {
      when(finalPosition) {
        publishFailure(StreamStatus.InternalError)
      }.otherwise {
        positionReg := positionReg + 1.U
      }
    }.otherwise {
      stateReg := State.codeRequest
    }
  }

  when(codeReader.io.request.fire) {
    when(stateReg === State.codeRequest) {
      stateReg := State.codeResponse
    }.otherwise {
      stateReg := State.codeFinishResponse
    }
  }

  when(stateReg === State.codeResponse && codeReader.io.out.fire) {
    // Capture every accepted child field before inspecting it. The source
    // response is free to change immediately after this edge.
    codeResponseDataReg := codeReader.io.out.bits.data
    codeResponseBitCountReg := codeReader.io.out.bits.bitCount
    codeResponseFrameEndReg := codeReader.io.out.bits.frameEnd
    codeResponsePositionReg := positionReg
    stateReg := State.codeValidate
  }

  when(stateReg === State.codeValidate) {
    val responseValid =
      !codeResponseFrameEndReg &&
        codeResponseBitCountReg === bitWidthReg &&
        (codeResponseDataReg >> bitWidthReg) === 0.U
    when(responseValid) {
      stateReg := State.codeCommit
    }.otherwise {
      publishFailure(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === State.codeCommit) {
    // Entry into this state is itself the registered validity witness, so the
    // code write and aggregate retirement are unconditional and occur once.
    memoryWriteEnable := true.B
    memoryWriteAddress := codeResponsePositionReg
    memoryWriteData := codeEntry(codeResponseDataReg)
    maximumCodeReg := Mux(
      codeResponseDataReg > maximumCodeReg,
      codeResponseDataReg,
      maximumCodeReg
    )
    val nextReceived = codeFieldsReceivedReg + 1.U
    val responseFinalPosition =
      codeResponsePositionReg.pad(32) + 1.U === itemCount
    codeFieldsReceivedReg := nextReceived
    when(nextReceived === numericCountReg) {
      stateReg := State.codeFinishRequest
    }.elsewhen(responseFinalPosition) {
      publishFailure(StreamStatus.InternalError)
    }.otherwise {
      positionReg := codeResponsePositionReg + 1.U
      stateReg := State.codeFind
    }
  }

  when(stateReg === State.codeFinishResponse && codeReader.io.out.fire) {
    // Finish acknowledgements cross the same explicit capture boundary. No
    // live child field can directly complete a parsed artifact.
    codeResponseDataReg := codeReader.io.out.bits.data
    codeResponseBitCountReg := codeReader.io.out.bits.bitCount
    codeResponseFrameEndReg := codeReader.io.out.bits.frameEnd
    stateReg := State.codeFinishValidate
  }

  when(stateReg === State.codeFinishValidate) {
    val finishValid =
      codeResponseFrameEndReg &&
        codeResponseBitCountReg === 0.U &&
        codeResponseDataReg === 0.U
    when(finishValid && codeFieldsReceivedReg === numericCountReg &&
        codeBytesAcceptedReg === codeByteCountReg) {
      positionReg := 0.U
      bypassWordsReceivedReg := 0.U
      when(modeMixed) {
        stateReg := State.bypassFind
      }.otherwise {
        stateReg := State.finalWitnessCapture
      }
    }.otherwise {
      publishFailure(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === State.bypassFind) {
    when(bitmapReg(positionReg)) {
      wordByteIndexReg := 0.U
      wordAssemblyReg := 0.U
      stateReg := State.bypassBytes
    }.elsewhen(finalPosition) {
      publishFailure(StreamStatus.InternalError)
    }.otherwise {
      positionReg := positionReg + 1.U
    }
  }

  when(stateReg === State.finalWitnessCapture) {
    val raw = modeRaw
    finalByteCountValidReg :=
      parsedByteCountReg === expectedBlockByteCountReg
    finalCountsValidReg := Mux(
      raw,
      true.B,
      codeFieldsReceivedReg === numericCountReg &&
        bypassWordsReceivedReg === bypassCountReg
    )
    finalWidthValidReg := Mux(
      raw,
      true.B,
      canonicalBitWidth(maximumCodeReg) === bitWidthReg
    )
    stateReg := State.finalValidate
  }

  when(stateReg === State.finalValidate) {
    when(finalByteCountValidReg && finalCountsValidReg && finalWidthValidReg) {
      publishSuccess()
    }.otherwise {
      publishFailure(StreamStatus.MalformedStream)
    }
  }

  when(io.in.fire) {
    parsedByteCountReg := parsedByteCountReg + 1.U
    when(outerMarkerMalformed) {
      publishFailure(StreamStatus.ProtocolViolation)
    }.otherwise {
      switch(stateReg) {
        is(State.modeByte) {
          modeReg := io.in.bits.data
          when(io.in.bits.data === Binary32OddLatticeBlockFormat.RawMode.U ||
              io.in.bits.data ===
                Binary32OddLatticeBlockFormat.NumericMode.U ||
              io.in.bits.data ===
                Binary32OddLatticeBlockFormat.MixedMode.U) {
            stateReg := State.countByte
          }.otherwise {
            publishFailure(StreamStatus.MalformedStream)
          }
        }
        is(State.countByte) {
          when(io.in.bits.data === itemCount) {
            when(modeRaw) {
              expectedBlockByteCountReg :=
                Binary32OddLatticeBlockFormat.RawPrefixBytes.U(
                  ByteCountBits.W) +
                  (itemCountNarrow.pad(ByteCountBits) << 2)
              positionReg := 0.U
              wordByteIndexReg := 0.U
              wordAssemblyReg := 0.U
              stateReg := State.rawBytes
            }.otherwise {
              prefixIndexReg := 0.U
              stateReg := State.candidatePrefix
            }
          }.otherwise {
            publishFailure(StreamStatus.LengthMismatch)
          }
        }
        is(State.candidatePrefix) {
          prefixBytesReg(prefixIndexReg) := io.in.bits.data
          when(prefixIndexReg === 10.U) {
            stateReg := State.candidatePrefixValidate
          }.otherwise {
            prefixIndexReg := prefixIndexReg + 1.U
          }
        }
        is(State.rawBytes) {
          val inserted =
            (io.in.bits.data.pad(32) << (wordByteIndexReg << 3))(31, 0)
          val completeWord = wordAssemblyReg | inserted
          when(wordByteIndexReg === 0.U) {
            wordAssemblyReg := io.in.bits.data
          }.otherwise {
            wordAssemblyReg := completeWord
          }
          when(wordByteIndexReg === 3.U) {
            memoryWriteEnable := true.B
            memoryWriteAddress := positionReg
            memoryWriteData := rawEntry(completeWord)
            wordByteIndexReg := 0.U
            wordAssemblyReg := 0.U
            when(finalPosition) {
              stateReg := State.finalWitnessCapture
            }.otherwise {
              positionReg := positionReg + 1.U
            }
          }.otherwise {
            wordByteIndexReg := wordByteIndexReg + 1.U
          }
        }
        is(State.bitmapTransfer) {
          bitmapBytesAcceptedReg := bitmapBytesAcceptedReg + 1.U
        }
        is(State.codeFind) {
          codeBytesAcceptedReg := codeBytesAcceptedReg + 1.U
        }
        is(State.codeRequest) {
          codeBytesAcceptedReg := codeBytesAcceptedReg + 1.U
        }
        is(State.codeResponse) {
          codeBytesAcceptedReg := codeBytesAcceptedReg + 1.U
        }
        is(State.codeFinishRequest) {
          codeBytesAcceptedReg := codeBytesAcceptedReg + 1.U
        }
        is(State.codeFinishResponse) {
          codeBytesAcceptedReg := codeBytesAcceptedReg + 1.U
        }
        is(State.bypassBytes) {
          val inserted =
            (io.in.bits.data.pad(32) << (wordByteIndexReg << 3))(31, 0)
          val completeWord = wordAssemblyReg | inserted
          when(wordByteIndexReg === 0.U) {
            wordAssemblyReg := io.in.bits.data
          }.otherwise {
            wordAssemblyReg := completeWord
          }
          when(wordByteIndexReg === 3.U) {
            when(finiteNormal(completeWord)) {
              publishFailure(StreamStatus.MalformedStream)
            }.otherwise {
              memoryWriteEnable := true.B
              memoryWriteAddress := positionReg
              memoryWriteData := bypassEntry(completeWord)
              val nextBypassCount = bypassWordsReceivedReg + 1.U
              bypassWordsReceivedReg := nextBypassCount
              wordByteIndexReg := 0.U
              wordAssemblyReg := 0.U
              when(nextBypassCount === bypassCountReg) {
                stateReg := State.finalWitnessCapture
              }.elsewhen(finalPosition) {
                publishFailure(StreamStatus.InternalError)
              }.otherwise {
                positionReg := positionReg + 1.U
                stateReg := State.bypassFind
              }
            }
          }.otherwise {
            wordByteIndexReg := wordByteIndexReg + 1.U
          }
        }
      }
    }
  }

  when(stateReg === State.candidatePrefixValidate) {
    val scale16 = Cat(prefixBytesReg(2), prefixBytesReg(1)).asSInt
    val base64 = Cat(
      prefixBytesReg(10), prefixBytesReg(9), prefixBytesReg(8),
      prefixBytesReg(7), prefixBytesReg(6), prefixBytesReg(5),
      prefixBytesReg(4), prefixBytesReg(3)
    ).asSInt
    val widthValid = prefixBytesReg(0) <= 64.U
    val scaleValid =
      scale16 >= (-149).S(16.W) && scale16 <= 127.S(16.W)
    when(widthValid && scaleValid) {
      bitWidthReg := prefixBytesReg(0)(6, 0)
      scaleReg := scale16(8, 0).asSInt
      baseReg := base64
      stateReg := State.deriveIssue
    }.otherwise {
      publishFailure(StreamStatus.MalformedStream)
    }
  }

  when(bitmapParser.io.error.valid || codeReader.io.error.valid) {
    publishFailure(StreamStatus.MalformedStream)
  }

  when(io.descriptor.fire) {
    when(descriptorReg.artifactAvailable) {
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
    readResponseReg.rawBits := readData(31, 0)
    readResponseReg.code := readData(95, 32)
    readResponseReg.bypassBits := readData(127, 96)
    readResponseReg.bypass := readData(128)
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
    readPendingReg := false.B
    readResponseValidReg := false.B
  }
}

/** Emits the selected strict block-64 BOL1 addressed payload parser. */
object EmitBinary32OddLatticeBlockPayloadParserAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockPayloadParserAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_payload_parser_addressed64"
    )
  )
}
