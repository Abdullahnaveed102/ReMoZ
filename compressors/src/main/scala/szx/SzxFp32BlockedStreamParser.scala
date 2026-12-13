/*
 * ReMoZ | szx | SzxFp32BlockedStreamParser
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: block, residual, result, error, busy.
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Durable parsed record for one nonconstant SZx sample. */
private class SzxFp32ParsedResidual extends Bundle {
  val leadingBytes = UInt(2.W)
  val transmittedBytes = UInt(3.W)
  val residualBytes = UInt(32.W)
}

/**
  * Exact parser for the selected upstream SZx 1.1 blocked FP32 stream.
  *
  * The upstream serial format places all constant medians before all
  * nonconstant block records, while the modular inverse consumes descriptors
  * and residuals in block order. This parser therefore validates and buffers
  * one bounded byte frame atomically, parses it into compact block artifacts,
  * and only then replays native precision summaries and residual fragments.
  * Malformed, truncated, padded, or trailing input never becomes visible on
  * either output.
  *
  * The original sample count is deliberately supplied by FrameCommand because
  * the upstream non-random-access byte stream does not encode that extent.
  */
class SzxFp32BlockedStreamParser(
    val maxFrameSamples: Int = 4096
) extends Module {
  require(maxFrameSamples >= 128 && maxFrameSamples <= 4096,
    "SZx parser frame capacity must be in [128, 4096]")
  require(maxFrameSamples % 128 == 0,
    "SZx parser capacity must be a multiple of 128")

  private val BlockSize = 128
  private val MaxBlocks = maxFrameSamples / BlockSize
  private val MaxStateBytes = (MaxBlocks + 7) / 8
  // Safe profile bound: fixed header/state, every block median, and every
  // block taking the maximum nonconstant header/map/residual representation.
  private val MaxStreamBytes =
    13 + MaxStateBytes + MaxBlocks * 4 +
      MaxBlocks * (5 + 32 + BlockSize * 4)
  private val SampleCountBits = log2Ceil(maxFrameSamples + 1)
  private val BlockCountBits = math.max(1, log2Ceil(MaxBlocks + 1))
  private val StreamCountBits = log2Ceil(MaxStreamBytes + 1)
  private val StreamAddressBits = log2Ceil(MaxStreamBytes)
  private val PositionBits = log2Ceil(BlockSize)
  private val AddressBits = log2Ceil(maxFrameSamples)

  private object State extends ChiselEnum {
    val Idle,
        Ingest,
        HeaderRead,
        HeaderCapture,
        HeaderUse,
        StateRead,
        StateCapture,
        StateUse,
        ConstantScan,
        ConstantRead,
        ConstantCapture,
        ConstantUse,
        NonconstantScan,
        NonconstantHeaderRead,
        NonconstantHeaderCapture,
        NonconstantHeaderUse,
        LeadingRead,
        LeadingCapture,
        LeadingUse,
        LeadingStore,
        ResidualLeadingRead,
        ResidualLeadingCapture,
        ResidualLeadingUse,
        ResidualRead,
        ResidualCapture,
        ResidualUse,
        ReplayBlock,
        ReplayResidualRead,
        ReplayResidualCapture,
        ReplayResidualUse,
        Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val block = Decoupled(new SzxFp32PrecisionSummary)
    val residual = Decoupled(new SzxFp32ResidualFragment(BlockSize))
    val result = Decoupled(new FrameResult(2))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val stateReg = RegInit(Idle)
  private val frameIdReg = RegInit(0.U(16.W))
  private val sampleCountReg = RegInit(0.U(SampleCountBits.W))
  private val blockCountReg = RegInit(0.U(BlockCountBits.W))
  private val expectedInputKnownReg = RegInit(false.B)
  private val expectedInputBytesReg = RegInit(0.U(StreamCountBits.W))
  private val receivedBytesReg = RegInit(0.U(StreamCountBits.W))
  private val inputBytesReg = RegInit(0.U(StreamCountBits.W))
  private val streamMem = SyncReadMem(MaxStreamBytes, UInt(8.W))

  private val stateBitsReg = RegInit(VecInit(Seq.fill(MaxBlocks)(false.B)))
  private val medianRegs = Reg(Vec(MaxBlocks, UInt(32.W)))
  private val requiredBitsRegs = Reg(Vec(MaxBlocks, UInt(6.W)))
  private val leadingMem = SyncReadMem(maxFrameSamples, UInt(2.W))
  private val residualMem =
    SyncReadMem(maxFrameSamples, new SzxFp32ParsedResidual)

  private val parseAddressReg = RegInit(0.U(StreamCountBits.W))
  private val readByteReg = RegInit(0.U(8.W))
  private val headerIndexReg = RegInit(0.U(4.W))
  private val constantAccumulatorReg = RegInit(0.U(64.W))
  private val declaredConstantCountReg = RegInit(0.U(BlockCountBits.W))
  private val observedConstantCountReg = RegInit(0.U(BlockCountBits.W))
  private val stateByteIndexReg = RegInit(0.U(BlockCountBits.W))
  private val scanBlockReg = RegInit(0.U(BlockCountBits.W))
  private val medianByteIndexReg = RegInit(0.U(3.W))
  private val medianAccumulatorReg = RegInit(0.U(32.W))
  private val nonconstantHeaderIndexReg = RegInit(0.U(3.W))
  private val leadingByteIndexReg = RegInit(0.U(6.W))
  private val leadingSlotReg = RegInit(0.U(2.W))
  private val leadingByteReg = RegInit(0.U(8.W))
  private val parsePositionReg = RegInit(0.U(PositionBits.W))
  private val parsedLeadingReg = RegInit(0.U(2.W))
  private val parsedTransmittedReg = RegInit(0.U(3.W))
  private val residualByteIndexReg = RegInit(0.U(3.W))
  private val residualAccumulatorReg = RegInit(0.U(32.W))
  private val residualRecordCountReg = RegInit(0.U(SampleCountBits.W))

  private val replayBlockReg = RegInit(0.U(BlockCountBits.W))
  private val replayPositionReg = RegInit(0.U(PositionBits.W))
  private val replayResidualReg = Reg(new SzxFp32ParsedResidual)
  private val resultStatusReg = RegInit(StreamStatus.Success)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private def blockItemCount(blockIndex: UInt): UInt = Mux(
    blockIndex +& 1.U === blockCountReg,
    sampleCountReg - (blockIndex << 7),
    BlockSize.U
  )

  private def memoryAddress(
      blockIndex: UInt,
      position: UInt
  ): UInt =
    ((blockIndex << 7) + position)(AddressBits - 1, 0)

  private def fail(status: StreamStatus.Type): Unit = {
    resultStatusReg := status
    errorValidReg := true.B
    errorStatusReg := status
    stateReg := Result
  }

  private def beginParsing(byteCount: UInt): Unit = {
    inputBytesReg := byteCount
    parseAddressReg := 0.U
    headerIndexReg := 0.U
    constantAccumulatorReg := 0.U
    observedConstantCountReg := 0.U
    stateByteIndexReg := 0.U
    scanBlockReg := 0.U
    residualRecordCountReg := 0.U
    stateReg := HeaderRead
  }

  private def beginReplay(): Unit = {
    replayBlockReg := 0.U
    replayPositionReg := 0.U
    resultStatusReg := StreamStatus.Success
    stateReg := ReplayBlock
  }

  private def requestStreamRead(capture: State.Type): Unit = {
    when(parseAddressReg >= inputBytesReg) {
      fail(StreamStatus.MalformedStream)
    }.otherwise {
      parseAddressReg := parseAddressReg + 1.U
      stateReg := capture
    }
  }

  private def writeParsedResidual(
      leading: UInt,
      transmitted: UInt,
      bytes: UInt
  ): Unit = {
    val stored = Wire(new SzxFp32ParsedResidual)
    stored.leadingBytes := leading
    stored.transmittedBytes := transmitted
    stored.residualBytes := bytes
    residualMem.write(
      memoryAddress(scanBlockReg, parsePositionReg), stored)
    residualRecordCountReg := residualRecordCountReg + 1.U
  }

  private def advanceParsedPosition(): Unit = {
    when(parsePositionReg +& 1.U === blockItemCount(scanBlockReg)) {
      scanBlockReg := scanBlockReg + 1.U
      parsePositionReg := 0.U
      stateReg := NonconstantScan
    }.otherwise {
      parsePositionReg := parsePositionReg + 1.U
      stateReg := ResidualLeadingRead
    }
  }

  io.cfg.ready := stateReg === Idle
  io.in.ready := stateReg === Ingest
  io.block.valid := false.B
  io.block.bits := 0.U.asTypeOf(new SzxFp32PrecisionSummary)
  io.residual.valid := false.B
  io.residual.bits := 0.U.asTypeOf(
    new SzxFp32ResidualFragment(BlockSize))
  io.result.valid := stateReg === Result
  io.result.bits := 0.U.asTypeOf(new FrameResult(2))
  io.result.bits.frameId := frameIdReg
  io.result.bits.status := resultStatusReg
  io.result.bits.sourceId := "h5359".U
  io.result.bits.inputItems := inputBytesReg
  io.result.bits.outputItems(0) := blockCountReg
  io.result.bits.outputItems(1) := residualRecordCountReg
  io.result.bits.outputBytes(0) := 0.U
  io.result.bits.outputBytes(1) := 0.U
  io.result.bits.blockCount := blockCountReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= Idle

  errorValidReg := false.B

  when(io.cfg.fire) {
    val sourceCount = io.cfg.bits.sourceItemCount
    val inputCountTooLarge =
      io.cfg.bits.inputCountKnown &&
        io.cfg.bits.inputItemCount > MaxStreamBytes.U
    val malformed =
      io.cfg.bits.contractVersion =/= ProtocolVersion.current.U ||
        !io.cfg.bits.sourceCountKnown ||
        sourceCount < 1.U ||
        sourceCount > maxFrameSamples.U ||
        io.cfg.bits.elementBits =/= 32.U ||
        io.cfg.bits.flags =/= 0.U ||
        (io.cfg.bits.inputCountKnown &&
          io.cfg.bits.inputItemCount === 0.U) ||
        inputCountTooLarge

    frameIdReg := io.cfg.bits.frameId
    sampleCountReg := sourceCount(SampleCountBits - 1, 0)
    blockCountReg :=
      ((sourceCount + (BlockSize - 1).U) >> 7)(BlockCountBits - 1, 0)
    expectedInputKnownReg := io.cfg.bits.inputCountKnown
    expectedInputBytesReg :=
      io.cfg.bits.inputItemCount(StreamCountBits - 1, 0)
    receivedBytesReg := 0.U
    inputBytesReg := 0.U
    resultStatusReg := StreamStatus.Success
    for (index <- 0 until MaxBlocks) {
      stateBitsReg(index) := false.B
    }

    when(malformed) {
      fail(StreamStatus.UnsupportedConfig)
    }.otherwise {
      stateReg := Ingest
    }
  }

  when(io.in.fire) {
    val nextCount = receivedBytesReg + 1.U
    val markerError =
      io.in.bits.nBytes =/= 1.U ||
        io.in.bits.frameStart =/= (receivedBytesReg === 0.U)
    val countError =
      expectedInputKnownReg &&
        ((io.in.bits.frameEnd && nextCount =/= expectedInputBytesReg) ||
          (!io.in.bits.frameEnd && nextCount >= expectedInputBytesReg))

    when(markerError) {
      fail(StreamStatus.ProtocolViolation)
    }.elsewhen(countError) {
      fail(StreamStatus.LengthMismatch)
    }.elsewhen(receivedBytesReg >= MaxStreamBytes.U) {
      fail(StreamStatus.CapacityExceeded)
    }.otherwise {
      streamMem.write(receivedBytesReg(StreamAddressBits - 1, 0),
        io.in.bits.data)
      receivedBytesReg := nextCount
      when(io.in.bits.frameEnd) {
        beginParsing(nextCount)
      }
    }
  }

  private val streamReadEnable =
    stateReg === HeaderRead ||
      stateReg === StateRead ||
      stateReg === ConstantRead ||
      stateReg === NonconstantHeaderRead ||
      stateReg === LeadingRead ||
      stateReg === ResidualRead
  private val streamReadData = streamMem.read(
    parseAddressReg(StreamAddressBits - 1, 0), streamReadEnable)

  when(stateReg === HeaderRead) {
    requestStreamRead(HeaderCapture)
  }
  when(stateReg === HeaderCapture) {
    readByteReg := streamReadData
    stateReg := HeaderUse
  }
  when(stateReg === HeaderUse) {
    val fixedExpected = MuxLookup(headerIndexReg, 0.U, Seq(
      0.U -> 1.U,
      1.U -> 1.U,
      2.U -> 1.U,
      3.U -> 0.U,
      4.U -> BlockSize.U
    ))
    val nextConstant =
      (constantAccumulatorReg << 8) | readByteReg
    when(headerIndexReg < 5.U && readByteReg =/= fixedExpected) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(headerIndexReg === 12.U) {
      when(nextConstant > blockCountReg) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        declaredConstantCountReg :=
          nextConstant(BlockCountBits - 1, 0)
        stateByteIndexReg := 0.U
        stateReg := StateRead
      }
    }.otherwise {
      when(headerIndexReg >= 5.U) {
        constantAccumulatorReg := nextConstant
      }
      headerIndexReg := headerIndexReg + 1.U
      stateReg := HeaderRead
    }
  }

  when(stateReg === StateRead) {
    requestStreamRead(StateCapture)
  }
  when(stateReg === StateCapture) {
    readByteReg := streamReadData
    stateReg := StateUse
  }
  when(stateReg === StateUse) {
    val zeroFlags = Wire(Vec(8, Bool()))
    val paddingFlags = Wire(Vec(8, Bool()))
    for (slot <- 0 until 8) {
      val blockIndex = (stateByteIndexReg << 3) + slot.U
      val bit = readByteReg(7 - slot)
      zeroFlags(slot) := blockIndex < blockCountReg && !bit
      paddingFlags(slot) := blockIndex >= blockCountReg && bit
      when(blockIndex < blockCountReg) {
        stateBitsReg(blockIndex) := bit
      }
    }
    val nextObserved = observedConstantCountReg + PopCount(zeroFlags)
    val finalStateByte =
      ((stateByteIndexReg + 1.U) << 3) >= blockCountReg
    when(finalStateByte) {
      when(paddingFlags.asUInt.orR ||
          nextObserved =/= declaredConstantCountReg) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        observedConstantCountReg := nextObserved
        scanBlockReg := 0.U
        stateReg := ConstantScan
      }
    }.otherwise {
      observedConstantCountReg := nextObserved
      stateByteIndexReg := stateByteIndexReg + 1.U
      stateReg := StateRead
    }
  }

  when(stateReg === ConstantScan) {
    when(scanBlockReg >= blockCountReg) {
      scanBlockReg := 0.U
      stateReg := NonconstantScan
    }.elsewhen(!stateBitsReg(scanBlockReg)) {
      medianByteIndexReg := 0.U
      medianAccumulatorReg := 0.U
      stateReg := ConstantRead
    }.otherwise {
      scanBlockReg := scanBlockReg + 1.U
    }
  }
  when(stateReg === ConstantRead) {
    requestStreamRead(ConstantCapture)
  }
  when(stateReg === ConstantCapture) {
    readByteReg := streamReadData
    stateReg := ConstantUse
  }
  when(stateReg === ConstantUse) {
    val updated = (medianAccumulatorReg << 8) | readByteReg
    when(medianByteIndexReg === 3.U) {
      medianRegs(scanBlockReg) := updated
      requiredBitsRegs(scanBlockReg) := 0.U
      scanBlockReg := scanBlockReg + 1.U
      stateReg := ConstantScan
    }.otherwise {
      medianAccumulatorReg := updated
      medianByteIndexReg := medianByteIndexReg + 1.U
      stateReg := ConstantRead
    }
  }

  when(stateReg === NonconstantScan) {
    when(scanBlockReg >= blockCountReg) {
      when(parseAddressReg =/= inputBytesReg) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        beginReplay()
      }
    }.elsewhen(stateBitsReg(scanBlockReg)) {
      nonconstantHeaderIndexReg := 0.U
      medianAccumulatorReg := 0.U
      stateReg := NonconstantHeaderRead
    }.otherwise {
      scanBlockReg := scanBlockReg + 1.U
    }
  }
  when(stateReg === NonconstantHeaderRead) {
    requestStreamRead(NonconstantHeaderCapture)
  }
  when(stateReg === NonconstantHeaderCapture) {
    readByteReg := streamReadData
    stateReg := NonconstantHeaderUse
  }
  when(stateReg === NonconstantHeaderUse) {
    val updatedMedian = (medianAccumulatorReg << 8) | readByteReg
    when(nonconstantHeaderIndexReg === 0.U) {
      when(readByteReg < 9.U || readByteReg > 32.U) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        requiredBitsRegs(scanBlockReg) := readByteReg
        nonconstantHeaderIndexReg := 1.U
        stateReg := NonconstantHeaderRead
      }
    }.elsewhen(nonconstantHeaderIndexReg === 4.U) {
      medianRegs(scanBlockReg) := updatedMedian
      leadingByteIndexReg := 0.U
      leadingSlotReg := 0.U
      stateReg := LeadingRead
    }.otherwise {
      medianAccumulatorReg := updatedMedian
      nonconstantHeaderIndexReg := nonconstantHeaderIndexReg + 1.U
      stateReg := NonconstantHeaderRead
    }
  }

  when(stateReg === LeadingRead) {
    requestStreamRead(LeadingCapture)
  }
  when(stateReg === LeadingCapture) {
    leadingByteReg := streamReadData
    leadingSlotReg := 0.U
    stateReg := LeadingUse
  }
  when(stateReg === LeadingUse) {
    stateReg := LeadingStore
  }
  when(stateReg === LeadingStore) {
    val position = (leadingByteIndexReg << 2) + leadingSlotReg
    val shift = 6.U - (leadingSlotReg << 1)
    val leading = (leadingByteReg >> shift)(1, 0)
    leadingMem.write(memoryAddress(scanBlockReg, position), leading)

    val finalPosition = position +& 1.U === blockItemCount(scanBlockReg)
    when(finalPosition) {
      val remainder = blockItemCount(scanBlockReg)(1, 0)
      val paddingMask = MuxLookup(remainder, 0.U(8.W), Seq(
        1.U -> "h3f".U,
        2.U -> "h0f".U,
        3.U -> "h03".U
      ))
      when((leadingByteReg & paddingMask).orR) {
        fail(StreamStatus.MalformedStream)
      }.otherwise {
        parsePositionReg := 0.U
        stateReg := ResidualLeadingRead
      }
    }.elsewhen(leadingSlotReg === 3.U) {
      leadingByteIndexReg := leadingByteIndexReg + 1.U
      stateReg := LeadingRead
    }.otherwise {
      leadingSlotReg := leadingSlotReg + 1.U
    }
  }

  private val parseLeadingReadEnable = stateReg === ResidualLeadingRead
  private val parseLeadingData = leadingMem.read(
    memoryAddress(scanBlockReg, parsePositionReg),
    parseLeadingReadEnable)
  when(stateReg === ResidualLeadingRead) {
    stateReg := ResidualLeadingCapture
  }
  when(stateReg === ResidualLeadingCapture) {
    parsedLeadingReg := parseLeadingData
    stateReg := ResidualLeadingUse
  }
  when(stateReg === ResidualLeadingUse) {
    val requiredBytes =
      ((requiredBitsRegs(scanBlockReg) + 7.U) >> 3)(2, 0)
    val reused = Mux(
      parsedLeadingReg > requiredBytes,
      requiredBytes,
      parsedLeadingReg)
    val transmitted = requiredBytes - reused
    parsedTransmittedReg := transmitted
    residualByteIndexReg := 0.U
    residualAccumulatorReg := 0.U
    when(transmitted === 0.U) {
      writeParsedResidual(parsedLeadingReg, transmitted, 0.U)
      advanceParsedPosition()
    }.otherwise {
      stateReg := ResidualRead
    }
  }

  when(stateReg === ResidualRead) {
    requestStreamRead(ResidualCapture)
  }
  when(stateReg === ResidualCapture) {
    readByteReg := streamReadData
    stateReg := ResidualUse
  }
  when(stateReg === ResidualUse) {
    val updated = residualAccumulatorReg |
      (readByteReg.pad(32) << (residualByteIndexReg << 3))(31, 0)
    when(residualByteIndexReg +& 1.U === parsedTransmittedReg) {
      writeParsedResidual(parsedLeadingReg, parsedTransmittedReg, updated)
      advanceParsedPosition()
    }.otherwise {
      residualAccumulatorReg := updated
      residualByteIndexReg := residualByteIndexReg + 1.U
      stateReg := ResidualRead
    }
  }

  when(stateReg === ReplayBlock) {
    io.block.valid := true.B
    io.block.bits.tag.frameId := frameIdReg
    io.block.bits.tag.blockIndex := replayBlockReg
    io.block.bits.tag.itemCount := blockItemCount(replayBlockReg)
    io.block.bits.tag.lastBlock :=
      replayBlockReg +& 1.U === blockCountReg
    io.block.bits.constantBlock := !stateBitsReg(replayBlockReg)
    io.block.bits.requiredBits := requiredBitsRegs(replayBlockReg)
    io.block.bits.storedMedianBits := medianRegs(replayBlockReg)
    io.block.bits.arithmeticExceptionFlags := 0.U
    io.block.bits.isValid := true.B
    io.block.bits.status := StreamStatus.Success
    when(io.block.fire) {
      when(!stateBitsReg(replayBlockReg)) {
        when(replayBlockReg +& 1.U === blockCountReg) {
          stateReg := Result
        }.otherwise {
          replayBlockReg := replayBlockReg + 1.U
        }
      }.otherwise {
        replayPositionReg := 0.U
        stateReg := ReplayResidualRead
      }
    }
  }

  private val replayResidualReadEnable =
    stateReg === ReplayResidualRead
  private val replayResidualData = residualMem.read(
    memoryAddress(replayBlockReg, replayPositionReg),
    replayResidualReadEnable)
  when(stateReg === ReplayResidualRead) {
    stateReg := ReplayResidualCapture
  }
  when(stateReg === ReplayResidualCapture) {
    replayResidualReg := replayResidualData
    stateReg := ReplayResidualUse
  }
  when(stateReg === ReplayResidualUse) {
    val requiredBytes =
      ((requiredBitsRegs(replayBlockReg) + 7.U) >> 3)(2, 0)
    io.residual.valid := true.B
    io.residual.bits.tag.frameId := frameIdReg
    io.residual.bits.tag.blockIndex := replayBlockReg
    io.residual.bits.tag.itemCount := blockItemCount(replayBlockReg)
    io.residual.bits.tag.lastBlock :=
      replayBlockReg +& 1.U === blockCountReg
    io.residual.bits.position := replayPositionReg
    io.residual.bits.requiredBytes := requiredBytes
    io.residual.bits.leadingBytes := replayResidualReg.leadingBytes
    io.residual.bits.transmittedBytes :=
      replayResidualReg.transmittedBytes
    io.residual.bits.residualBytes := replayResidualReg.residualBytes
    when(io.residual.fire) {
      when(replayPositionReg +& 1.U === blockItemCount(replayBlockReg)) {
        when(replayBlockReg +& 1.U === blockCountReg) {
          stateReg := Result
        }.otherwise {
          replayBlockReg := replayBlockReg + 1.U
          replayPositionReg := 0.U
          stateReg := ReplayBlock
        }
      }.otherwise {
        replayPositionReg := replayPositionReg + 1.U
        stateReg := ReplayResidualRead
      }
    }
  }

  when(io.result.fire) {
    stateReg := Idle
  }
}

object EmitSzxFp32BlockedStreamParser4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32BlockedStreamParser(4096),
    Array("--target-dir", "build/szx_fp32_blocked_stream_parser_4096")
  )
}
