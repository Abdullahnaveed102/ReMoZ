/*
 * ReMoZ | szx | SzxFp32BlockedStreamSerializer
 *
 * - Inputs: cfg, abort, block, residual.
 * - Outputs: out (ByteBeat), result (FrameResult), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.formats.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Compact durable record for one upstream SZx residual symbol. */
private class SzxFp32StoredResidual extends Bundle {
  val leadingBytes = UInt(2.W)
  val transmittedBytes = UInt(3.W)
  val residualBytes = UInt(32.W)
}

/**
  * Exact serializer for the selected upstream SZx 1.1 blocked FP32 stream.
  *
  * A parent first supplies one precision summary per 128-sample block and one
  * canonical residual fragment per sample of every nonconstant block. Nothing
  * is exposed until the whole frame has validated. Compact block descriptors
  * remain in registers and residual fragments remain in synchronous storage;
  * the serializer then emits the upstream header, MSB-first state bitmap,
  * constant medians, and nonconstant records in their required global order.
  *
  * This boundary does not calculate statistics, precision, or residuals. It
  * preserves those standardized module boundaries and owns only transaction
  * validation, bounded artifact storage, and external-format ordering.
  */
class SzxFp32BlockedStreamSerializer(
    val maxFrameSamples: Int = 4096
) extends Module {
  require(maxFrameSamples >= 128 && maxFrameSamples <= 4096,
    "SZx serializer frame capacity must be in [128, 4096]")
  require(maxFrameSamples % 128 == 0,
    "SZx serializer capacity must be a multiple of 128")

  private val BlockSize = 128
  private val MaxBlocks = maxFrameSamples / BlockSize
  private val SampleCountBits = log2Ceil(maxFrameSamples + 1)
  private val BlockCountBits = log2Ceil(MaxBlocks + 1)
  private val PositionBits = log2Ceil(BlockSize)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val ResidualCountBits = log2Ceil(BlockSize * 4 + 1)

  private object State extends ChiselEnum {
    val Idle,
        AwaitBlock,
        CheckBlock,
        CommitBlock,
        AwaitResidual,
        CheckResidual,
        CommitResidual,
        EmitHeader,
        EmitStateMap,
        ScanConstant,
        EmitConstantMedian,
        ScanNonconstant,
        EmitNonconstantHeader,
        LeadRead,
        LeadCapture,
        LeadUse,
        ResidualRead,
        ResidualCapture,
        ResidualUse,
        Failure, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    /** Parent-owned pre-emission terminal abort (for example, bound proof). */
    val abort = Flipped(Valid(StreamStatus()))
    val block = Flipped(Decoupled(new SzxFp32PrecisionSummary))
    val residual = Flipped(Decoupled(
      new SzxFp32ResidualFragment(BlockSize)))
    val out = Decoupled(new ByteBeat(1))
    val result = Decoupled(new FrameResult(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val stateReg = RegInit(Idle)
  private val frameIdReg = RegInit(0.U(16.W))
  private val sampleCountReg = RegInit(0.U(SampleCountBits.W))
  private val blockCountReg = RegInit(0.U(BlockCountBits.W))
  private val expectedBlockReg = RegInit(0.U(BlockCountBits.W))
  private val expectedPositionReg = RegInit(0.U(PositionBits.W))
  private val constantCountReg = RegInit(0.U(BlockCountBits.W))
  private val nonconstantCountReg = RegInit(0.U(BlockCountBits.W))
  private val lastNonconstantReg = RegInit(0.U(BlockCountBits.W))
  private val stateBitsReg = RegInit(0.U(MaxBlocks.W))
  private val scanStateBitsReg = RegInit(0.U(MaxBlocks.W))
  private val medianRegs = Reg(Vec(MaxBlocks, UInt(32.W)))
  private val requiredBitsRegs = Reg(Vec(MaxBlocks, UInt(6.W)))
  private val itemCountRegs = Reg(Vec(MaxBlocks, UInt(8.W)))
  private val residualCountRegs = RegInit(
    VecInit(Seq.fill(MaxBlocks)(0.U(ResidualCountBits.W))))
  private val residualMem =
    SyncReadMem(maxFrameSamples, new SzxFp32StoredResidual)

  private val pendingBlockReg = Reg(new SzxFp32PrecisionSummary)
  private val pendingResidualReg =
    Reg(new SzxFp32ResidualFragment(BlockSize))
  private val validationFailedReg = RegInit(false.B)
  private val headerIndexReg = RegInit(0.U(4.W))
  private val stateByteIndexReg = RegInit(0.U(BlockCountBits.W))
  private val scanBlockReg = RegInit(0.U(BlockCountBits.W))
  private val medianByteIndexReg = RegInit(0.U(2.W))
  private val nonconstantHeaderIndexReg = RegInit(0.U(3.W))
  private val emitPositionReg = RegInit(0.U(PositionBits.W))
  private val leadSlotReg = RegInit(0.U(2.W))
  private val leadAccumulatorReg = RegInit(0.U(8.W))
  private val residualByteIndexReg = RegInit(0.U(2.W))
  private val residualRemainingReg =
    RegInit(0.U(ResidualCountBits.W))
  private val readDataReg = Reg(new SzxFp32StoredResidual)
  private val emittedBytesReg = RegInit(0.U(64.W))
  private val resultStatusReg = RegInit(StreamStatus.Success)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private def tagsMatch(tag: BlockTag, blockIndex: UInt): Bool =
    tag.frameId === frameIdReg &&
      tag.blockIndex === blockIndex &&
      tag.itemCount === itemCountRegs(blockIndex) &&
      tag.lastBlock === (blockIndex +& 1.U === blockCountReg)

  private def expectedItems(blockIndex: UInt): UInt = Mux(
    blockIndex +& 1.U === blockCountReg,
    sampleCountReg - (blockIndex << 7),
    BlockSize.U
  )

  private def memoryAddress(
      blockIndex: UInt,
      position: UInt
  ): UInt =
    ((blockIndex << 7) + position)(AddressBits - 1, 0)

  private def bigEndian32(word: UInt, index: UInt): UInt =
    MuxLookup(index, word(7, 0), Seq(
      0.U -> word(31, 24),
      1.U -> word(23, 16),
      2.U -> word(15, 8),
      3.U -> word(7, 0)
    ))

  private def fail(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
    stateReg := Failure
  }

  private def beginEmission(): Unit = {
    headerIndexReg := 0.U
    stateByteIndexReg := 0.U
    scanBlockReg := 0.U
    medianByteIndexReg := 0.U
    nonconstantHeaderIndexReg := 0.U
    emitPositionReg := 0.U
    leadSlotReg := 0.U
    leadAccumulatorReg := 0.U
    residualByteIndexReg := 0.U
    residualRemainingReg := 0.U
    emittedBytesReg := 0.U
    resultStatusReg := StreamStatus.Success
    stateReg := EmitHeader
  }

  io.cfg.ready := stateReg === Idle
  io.block.ready := stateReg === AwaitBlock
  io.residual.ready := stateReg === AwaitResidual
  io.out.valid := false.B
  io.out.bits := 0.U.asTypeOf(new ByteBeat(1))
  io.result.valid := stateReg === Result
  io.result.bits := 0.U.asTypeOf(new FrameResult(1))
  io.result.bits.frameId := frameIdReg
  io.result.bits.status := resultStatusReg
  io.result.bits.sourceId := "h5358".U
  io.result.bits.inputItems := sampleCountReg
  io.result.bits.outputItems(0) := emittedBytesReg
  io.result.bits.outputBytes(0) := emittedBytesReg
  io.result.bits.blockCount := blockCountReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= Idle

  errorValidReg := false.B

  when(io.cfg.fire) {
    val sampleCount = io.cfg.bits.sourceItemCount
    val malformed =
      io.cfg.bits.contractVersion =/= ProtocolVersion.current.U ||
        io.cfg.bits.inputCountKnown ||
        !io.cfg.bits.sourceCountKnown ||
        sampleCount < 1.U ||
        sampleCount > maxFrameSamples.U ||
        io.cfg.bits.elementBits =/= 32.U
    frameIdReg := io.cfg.bits.frameId
    sampleCountReg := sampleCount(SampleCountBits - 1, 0)
    blockCountReg :=
      ((sampleCount + (BlockSize - 1).U) >> 7)(BlockCountBits - 1, 0)
    expectedBlockReg := 0.U
    expectedPositionReg := 0.U
    constantCountReg := 0.U
    nonconstantCountReg := 0.U
    lastNonconstantReg := 0.U
    stateBitsReg := 0.U
    emittedBytesReg := 0.U
    resultStatusReg := StreamStatus.Success
    for (index <- 0 until MaxBlocks) {
      residualCountRegs(index) := 0.U
    }
    when(malformed) {
      fail(StreamStatus.UnsupportedConfig)
    }.otherwise {
      stateReg := AwaitBlock
    }
  }

  when(io.block.fire) {
    pendingBlockReg := io.block.bits
    stateReg := CheckBlock
  }

  when(stateReg === CheckBlock) {
    val expectedCount = expectedItems(expectedBlockReg)
    val constantShape =
      pendingBlockReg.constantBlock &&
        pendingBlockReg.requiredBits === 0.U
    val nonconstantShape =
      !pendingBlockReg.constantBlock &&
        pendingBlockReg.requiredBits >= 9.U &&
        pendingBlockReg.requiredBits <= 32.U
    val malformed =
      !pendingBlockReg.isValid ||
        pendingBlockReg.status =/= StreamStatus.Success ||
        pendingBlockReg.tag.frameId =/= frameIdReg ||
        pendingBlockReg.tag.blockIndex =/= expectedBlockReg ||
        pendingBlockReg.tag.itemCount =/= expectedCount ||
        pendingBlockReg.tag.lastBlock =/=
          (expectedBlockReg +& 1.U === blockCountReg) ||
        !(constantShape || nonconstantShape)

    validationFailedReg := malformed
    stateReg := CommitBlock
  }

  when(stateReg === CommitBlock) {
    when(validationFailedReg) {
      fail(StreamStatus.ProtocolViolation)
    }.otherwise {
      stateBitsReg := stateBitsReg.bitSet(
        expectedBlockReg, !pendingBlockReg.constantBlock)
      medianRegs(expectedBlockReg) := pendingBlockReg.storedMedianBits
      requiredBitsRegs(expectedBlockReg) := pendingBlockReg.requiredBits
      itemCountRegs(expectedBlockReg) :=
        expectedItems(expectedBlockReg)(7, 0)
      residualCountRegs(expectedBlockReg) := 0.U

      when(pendingBlockReg.constantBlock) {
        constantCountReg := constantCountReg + 1.U
        when(expectedBlockReg +& 1.U === blockCountReg) {
          beginEmission()
        }.otherwise {
          expectedBlockReg := expectedBlockReg + 1.U
          stateReg := AwaitBlock
        }
      }.otherwise {
        nonconstantCountReg := nonconstantCountReg + 1.U
        lastNonconstantReg := expectedBlockReg
        expectedPositionReg := 0.U
        stateReg := AwaitResidual
      }
    }
  }

  private val ingestRequiredBytes =
    ((requiredBitsRegs(expectedBlockReg) + 7.U) >> 3)(2, 0)
  private val ingestReused = Mux(
    pendingResidualReg.leadingBytes > ingestRequiredBytes,
    ingestRequiredBytes,
    pendingResidualReg.leadingBytes
  )
  private val ingestTransmitted =
    ingestRequiredBytes - ingestReused
  private val ingestUsedBits =
    pendingResidualReg.transmittedBytes << 3
  private val ingestDirtyUnused = Mux(
    pendingResidualReg.transmittedBytes === 4.U,
    false.B,
    (pendingResidualReg.residualBytes >> ingestUsedBits).orR
  )

  when(io.residual.fire) {
    pendingResidualReg := io.residual.bits
    stateReg := CheckResidual
  }

  when(stateReg === CheckResidual) {
    val malformed =
      !tagsMatch(pendingResidualReg.tag, expectedBlockReg) ||
        pendingResidualReg.position =/= expectedPositionReg ||
        pendingResidualReg.requiredBytes =/= ingestRequiredBytes ||
        pendingResidualReg.transmittedBytes =/= ingestTransmitted ||
        ingestDirtyUnused
    validationFailedReg := malformed
    stateReg := CommitResidual
  }

  when(stateReg === CommitResidual) {
    when(validationFailedReg) {
      fail(StreamStatus.ProtocolViolation)
    }.otherwise {
      val stored = Wire(new SzxFp32StoredResidual)
      stored.leadingBytes := pendingResidualReg.leadingBytes
      stored.transmittedBytes := pendingResidualReg.transmittedBytes
      stored.residualBytes := pendingResidualReg.residualBytes
      residualMem.write(
        memoryAddress(expectedBlockReg, expectedPositionReg),
        stored
      )
      residualCountRegs(expectedBlockReg) :=
        residualCountRegs(expectedBlockReg) +
          pendingResidualReg.transmittedBytes

      val finalPosition =
        expectedPositionReg +& 1.U ===
          itemCountRegs(expectedBlockReg)
      when(finalPosition) {
        when(expectedBlockReg +& 1.U === blockCountReg) {
          beginEmission()
        }.otherwise {
          expectedBlockReg := expectedBlockReg + 1.U
          expectedPositionReg := 0.U
          stateReg := AwaitBlock
        }
      }.otherwise {
        expectedPositionReg := expectedPositionReg + 1.U
        stateReg := AwaitResidual
      }
    }
  }

  val stateByteBits = Wire(Vec(8, Bool()))
  for (slot <- 0 until 8) {
    val blockIndex = (stateByteIndexReg << 3) + slot.U
    stateByteBits(slot) := Mux(
      blockIndex < blockCountReg,
      stateBitsReg(blockIndex),
      false.B
    )
  }

  val readEnable =
    stateReg === LeadRead || stateReg === ResidualRead
  private val readData = residualMem.read(
    memoryAddress(scanBlockReg, emitPositionReg),
    readEnable
  )

  when(stateReg === EmitHeader) {
    io.out.valid := true.B
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := headerIndexReg === 0.U
    io.out.bits.frameEnd := false.B
    io.out.bits.data := MuxLookup(headerIndexReg, 0.U, Seq(
      0.U -> 1.U,
      1.U -> 1.U,
      2.U -> 1.U,
      3.U -> 0.U,
      4.U -> BlockSize.U,
      12.U -> constantCountReg
    ))
    when(io.out.fire) {
      when(headerIndexReg === 12.U) {
        stateByteIndexReg := 0.U
        stateReg := EmitStateMap
      }.otherwise {
        headerIndexReg := headerIndexReg + 1.U
      }
    }
  }

  when(stateReg === EmitStateMap) {
    io.out.valid := true.B
    io.out.bits.data := Cat(stateByteBits)
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := false.B
    io.out.bits.frameEnd := false.B
    when(io.out.fire) {
      val finalByte =
        ((stateByteIndexReg + 1.U) << 3) >= blockCountReg
      when(finalByte) {
        scanBlockReg := 0.U
        scanStateBitsReg := stateBitsReg
        stateReg := ScanConstant
      }.otherwise {
        stateByteIndexReg := stateByteIndexReg + 1.U
      }
    }
  }

  when(stateReg === ScanConstant) {
    when(scanBlockReg >= blockCountReg) {
      scanBlockReg := 0.U
      scanStateBitsReg := stateBitsReg
      stateReg := ScanNonconstant
    }.elsewhen(!scanStateBitsReg(0)) {
      medianByteIndexReg := 0.U
      stateReg := EmitConstantMedian
    }.otherwise {
      scanBlockReg := scanBlockReg + 1.U
      scanStateBitsReg := scanStateBitsReg >> 1
    }
  }

  when(stateReg === EmitConstantMedian) {
    io.out.valid := true.B
    io.out.bits.data :=
      bigEndian32(medianRegs(scanBlockReg), medianByteIndexReg)
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := false.B
    io.out.bits.frameEnd :=
      nonconstantCountReg === 0.U &&
        scanBlockReg +& 1.U === blockCountReg &&
        medianByteIndexReg === 3.U
    when(io.out.fire) {
      when(medianByteIndexReg === 3.U) {
        when(nonconstantCountReg === 0.U &&
            scanBlockReg +& 1.U === blockCountReg) {
          stateReg := Result
        }.otherwise {
          scanBlockReg := scanBlockReg + 1.U
          scanStateBitsReg := scanStateBitsReg >> 1
          stateReg := ScanConstant
        }
      }.otherwise {
        medianByteIndexReg := medianByteIndexReg + 1.U
      }
    }
  }

  when(stateReg === ScanNonconstant) {
    when(scanBlockReg >= blockCountReg) {
      fail(StreamStatus.InternalError)
    }.elsewhen(scanStateBitsReg(0)) {
      nonconstantHeaderIndexReg := 0.U
      stateReg := EmitNonconstantHeader
    }.otherwise {
      scanBlockReg := scanBlockReg + 1.U
      scanStateBitsReg := scanStateBitsReg >> 1
    }
  }

  when(stateReg === EmitNonconstantHeader) {
    io.out.valid := true.B
    io.out.bits.data := Mux(
      nonconstantHeaderIndexReg === 0.U,
      requiredBitsRegs(scanBlockReg),
      bigEndian32(
        medianRegs(scanBlockReg),
        nonconstantHeaderIndexReg - 1.U)
    )
    io.out.bits.nBytes := 1.U
    io.out.bits.frameStart := false.B
    io.out.bits.frameEnd := false.B
    when(io.out.fire) {
      when(nonconstantHeaderIndexReg === 4.U) {
        emitPositionReg := 0.U
        leadSlotReg := 0.U
        leadAccumulatorReg := 0.U
        stateReg := LeadRead
      }.otherwise {
        nonconstantHeaderIndexReg :=
          nonconstantHeaderIndexReg + 1.U
      }
    }
  }

  when(stateReg === LeadRead) {
    stateReg := LeadCapture
  }
  when(stateReg === LeadCapture) {
    readDataReg := readData
    stateReg := LeadUse
  }
  when(stateReg === LeadUse) {
    val shift = 6.U - (leadSlotReg << 1)
    val updated =
      leadAccumulatorReg |
        (readDataReg.leadingBytes.pad(8) << shift)(7, 0)
    val finalPosition =
      emitPositionReg +& 1.U === itemCountRegs(scanBlockReg)
    val completeByte = leadSlotReg === 3.U || finalPosition
    when(completeByte) {
      io.out.valid := true.B
      io.out.bits.data := updated
      io.out.bits.nBytes := 1.U
      io.out.bits.frameStart := false.B
      io.out.bits.frameEnd :=
        finalPosition &&
          residualCountRegs(scanBlockReg) === 0.U &&
          scanBlockReg === lastNonconstantReg
      when(io.out.fire) {
        when(finalPosition) {
          when(residualCountRegs(scanBlockReg) === 0.U) {
            when(scanBlockReg === lastNonconstantReg) {
              stateReg := Result
            }.otherwise {
              scanBlockReg := scanBlockReg + 1.U
              scanStateBitsReg := scanStateBitsReg >> 1
              stateReg := ScanNonconstant
            }
          }.otherwise {
            emitPositionReg := 0.U
            residualByteIndexReg := 0.U
            residualRemainingReg :=
              residualCountRegs(scanBlockReg)
            stateReg := ResidualRead
          }
        }.otherwise {
          emitPositionReg := emitPositionReg + 1.U
          leadSlotReg := 0.U
          leadAccumulatorReg := 0.U
          stateReg := LeadRead
        }
      }
    }.otherwise {
      leadAccumulatorReg := updated
      leadSlotReg := leadSlotReg + 1.U
      emitPositionReg := emitPositionReg + 1.U
      stateReg := LeadRead
    }
  }

  when(stateReg === ResidualRead) {
    stateReg := ResidualCapture
  }
  when(stateReg === ResidualCapture) {
    readDataReg := readData
    residualByteIndexReg := 0.U
    stateReg := ResidualUse
  }
  when(stateReg === ResidualUse) {
    when(readDataReg.transmittedBytes === 0.U) {
      when(emitPositionReg +& 1.U === itemCountRegs(scanBlockReg)) {
        fail(StreamStatus.InternalError)
      }.otherwise {
        emitPositionReg := emitPositionReg + 1.U
        stateReg := ResidualRead
      }
    }.otherwise {
      io.out.valid := true.B
      io.out.bits.data := MuxLookup(
        residualByteIndexReg,
        readDataReg.residualBytes(7, 0),
        Seq(
          0.U -> readDataReg.residualBytes(7, 0),
          1.U -> readDataReg.residualBytes(15, 8),
          2.U -> readDataReg.residualBytes(23, 16),
          3.U -> readDataReg.residualBytes(31, 24)
        )
      )
      io.out.bits.nBytes := 1.U
      io.out.bits.frameStart := false.B
      io.out.bits.frameEnd :=
        residualRemainingReg === 1.U &&
          scanBlockReg === lastNonconstantReg
      when(io.out.fire) {
        residualRemainingReg := residualRemainingReg - 1.U
        when(residualRemainingReg === 1.U) {
          when(scanBlockReg === lastNonconstantReg) {
            stateReg := Result
          }.otherwise {
            scanBlockReg := scanBlockReg + 1.U
            scanStateBitsReg := scanStateBitsReg >> 1
            stateReg := ScanNonconstant
          }
        }.elsewhen(
          residualByteIndexReg +& 1.U ===
            readDataReg.transmittedBytes) {
          emitPositionReg := emitPositionReg + 1.U
          stateReg := ResidualRead
        }.otherwise {
          residualByteIndexReg := residualByteIndexReg + 1.U
        }
      }
    }
  }

  when(io.out.fire) {
    emittedBytesReg := emittedBytesReg + 1.U
  }
  when(stateReg === Failure) {
    resultStatusReg := errorStatusReg
    stateReg := Result
  }

  // The selected complete compressor uses this only while the whole frame is
  // still buffered. Giving abort final priority guarantees a bounded terminal
  // result and prevents a child proof failure from leaving AwaitBlock or
  // AwaitResidual live forever.
  when(io.abort.valid && stateReg =/= Idle && stateReg =/= Result) {
    errorValidReg := true.B
    errorStatusReg := io.abort.bits
    resultStatusReg := io.abort.bits
    stateReg := Failure
  }


  when(io.result.fire) {
    stateReg := Idle
  }
}

object EmitSzxFp32BlockedStreamSerializer4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32BlockedStreamSerializer(4096),
    Array("--target-dir", "build/szx_fp32_blocked_stream_serializer_4096")
  )
}
