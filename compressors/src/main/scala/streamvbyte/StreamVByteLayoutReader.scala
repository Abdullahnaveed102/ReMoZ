/*
 * ReMoZ | streamvbyte | StreamVByteLayoutReader
 *
 * - Inputs: cfg (StreamVByteLayoutConfig), in (ByteBeat).
 * - Outputs: out (StreamVByteEncodedGroup), done (Bool), error (StreamStatus).
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Reconstructs encoded groups from a canonical key-before-data body.
  *
  * All bounded key bytes are retained first. The reader then uses each key to
  * collect exactly the required little-endian data bytes and releases one
  * combined encoded group. It rejects malformed partial keys, unsupported
  * 16-bit widths, scalar-byte violations, and early or missing frame endings.
  */
class StreamVByteLayoutReader(
    val valueBits: Int = 32,
    val maxValuesPerFrame: Int = 64,
    val useSynchronousKeyStorage: Boolean = false,
    val useExplicitBlockRamKeyStorage: Boolean = false
) extends Module {
  require(Seq(16, 32).contains(valueBits),
    "StreamVByteLayoutReader supports unsigned 16- or 32-bit values")
  require(maxValuesPerFrame >= 1,
    "StreamVByteLayoutReader maxValuesPerFrame must be positive")

  private val maxGroups = (maxValuesPerFrame + 3) / 4
  private val groupIndexBits = math.max(1, log2Ceil(maxGroups))
  private val groupCountBits = math.max(1, log2Ceil(maxGroups + 1))
  private val payloadBits = StreamVByteConstants.MaxDataBytesPerGroup * 8
  private val sIdle :: sKeys :: sKeyRequest :: sKeyCapture :: sData :: sOutput :: Nil = Enum(6)
  require(!useExplicitBlockRamKeyStorage || useSynchronousKeyStorage,
    "explicit key BRAM requires synchronous key storage")
  require(!useExplicitBlockRamKeyStorage || maxGroups >= 2,
    "explicit key BRAM requires at least two groups")

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new StreamVByteLayoutConfig))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new StreamVByteEncodedGroup)
    val done  = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val stateReg          = RegInit(sIdle)
  val expectedItemsReg  = RegInit(0.U(64.W))
  val expectedGroupsReg = RegInit(0.U(groupCountBits.W))
  val keyIndexReg       = RegInit(0.U(groupIndexBits.W))
  val groupIndexReg     = RegInit(0.U(groupIndexBits.W))
  val dataByteReg       = RegInit(0.U(5.W))
  val payloadReg        = RegInit(0.U(payloadBits.W))
  val outReg            = Reg(new StreamVByteEncodedGroup)
  val outValidReg       = RegInit(false.B)
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  val collectingKeys = stateReg === sKeys
  val collectingData = stateReg === sData
  val incomingKey = io.in.bits.data(7, 0)
  val keyIsLast = keyIndexReg === expectedGroupsReg - 1.U
  val keyNValuesWide = expectedItemsReg - (keyIndexReg << 2)
  val keyNValues = Mux(keyIsLast, keyNValuesWide(2, 0), 4.U(3.W))
  val noncanonicalKeyPadding = MuxLookup(keyNValues, true.B, Seq(
    1.U -> (incomingKey(7, 2) =/= 0.U),
    2.U -> (incomingKey(7, 4) =/= 0.U),
    3.U -> (incomingKey(7, 6) =/= 0.U),
    4.U -> false.B
  ))
  val unsupported16BitKey =
    if (valueBits == 16) {
      (0 until 4).map { index =>
        index.U < keyNValues && incomingKey(2 * index + 1, 2 * index) > 1.U
      }.reduce(_ || _)
    } else {
      false.B
    }

  val invalidKeyByte = io.in.bits.nBytes =/= 1.U ||
    io.in.bits.frameStart || io.in.bits.frameEnd ||
    noncanonicalKeyPadding || unsupported16BitKey
  val keyWrite = io.in.fire && collectingKeys && !invalidKeyByte
  val keyRead = stateReg === sKeyRequest
  val keyReadData = WireDefault(0.U(8.W))

  if (useSynchronousKeyStorage) {
    if (useExplicitBlockRamKeyStorage) {
      val keyMemory = Module(new ExplicitBlockRam1R1W(maxGroups, 8))
      keyMemory.io.clock := clock
      keyMemory.io.writeEnable := keyWrite
      keyMemory.io.writeAddress := keyIndexReg
      keyMemory.io.writeData := incomingKey
      keyMemory.io.readEnable := keyRead
      keyMemory.io.readAddress := groupIndexReg
      keyReadData := keyMemory.io.readData
    } else {
      val keyMemory = SyncReadMem(maxGroups, UInt(8.W))
      when(keyWrite) {
        keyMemory.write(keyIndexReg, incomingKey)
      }
      keyReadData := keyMemory.read(groupIndexReg, keyRead)
    }
  } else {
    val keyMemory = Reg(Vec(maxGroups, UInt(8.W)))
    when(keyWrite) {
      keyMemory(keyIndexReg) := incomingKey
    }
    keyReadData := keyMemory(groupIndexReg)
  }

  val currentKeyReg = RegInit(0.U(8.W))
  val currentKey = Mux(
    useSynchronousKeyStorage.B,
    currentKeyReg,
    keyReadData
  )
  val groupIsLast = groupIndexReg === expectedGroupsReg - 1.U
  val groupNValuesWide = expectedItemsReg - (groupIndexReg << 2)
  val groupNValues = Mux(groupIsLast, groupNValuesWide(2, 0), 4.U(3.W))
  val laneBytes = Wire(Vec(4, UInt(3.W)))
  for (index <- 0 until 4) {
    laneBytes(index) := Mux(
      index.U < groupNValues,
      currentKey(2 * index + 1, 2 * index) +& 1.U,
      0.U
    )
  }
  val targetBytes = laneBytes.reduce(_ +& _)
  val groupByteIsLast = dataByteReg === targetBytes - 1.U
  val allDataIsLast = groupIsLast && groupByteIsLast
  val shiftedByte = io.in.bits.data(7, 0).pad(payloadBits) << (dataByteReg << 3)
  val completedPayload = payloadReg | shiftedByte(payloadBits - 1, 0)

  io.cfg.ready := stateReg === sIdle && !outValidReg
  io.in.ready  := collectingKeys || collectingData
  io.out.valid := outValidReg
  io.out.bits  := outReg
  io.done := io.out.fire && io.out.bits.frameEnd
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val groupCount = (io.cfg.bits.sourceItemCount + 3.U) >> 2
    expectedItemsReg := io.cfg.bits.sourceItemCount
    keyIndexReg      := 0.U
    groupIndexReg    := 0.U
    dataByteReg      := 0.U
    payloadReg       := 0.U
    when(io.cfg.bits.sourceItemCount === 0.U) {
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.ProtocolViolation
    }.elsewhen(io.cfg.bits.sourceItemCount > maxValuesPerFrame.U) {
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.CapacityExceeded
    }.otherwise {
      expectedGroupsReg := groupCount
      stateReg := sKeys
    }
  }

  when(io.in.fire && collectingKeys) {
    when(invalidKeyByte) {
      stateReg      := sIdle
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.MalformedStream
    }.otherwise {
      when(keyIsLast) {
        groupIndexReg := 0.U
        dataByteReg   := 0.U
        payloadReg    := 0.U
        stateReg      := Mux(
          useSynchronousKeyStorage.B,
          sKeyRequest,
          sData
        )
      }.otherwise {
        keyIndexReg := keyIndexReg + 1.U
      }
    }
  }

  if (useSynchronousKeyStorage) {
    when(stateReg === sKeyRequest) {
      stateReg := sKeyCapture
    }
    when(stateReg === sKeyCapture) {
      currentKeyReg := keyReadData
      stateReg := sData
    }
  }

  when(io.in.fire && collectingData) {
    val invalidDataByte = io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart ||
      (io.in.bits.frameEnd =/= allDataIsLast)
    when(invalidDataByte) {
      stateReg      := sIdle
      payloadReg    := 0.U
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.MalformedStream
    }.elsewhen(groupByteIsLast) {
      outReg.key        := currentKey
      outReg.payload    := completedPayload
      outReg.nBytes     := targetBytes
      outReg.nValues    := groupNValues
      outReg.frameStart := groupIndexReg === 0.U
      outReg.frameEnd   := groupIsLast
      outValidReg       := true.B
      stateReg          := sOutput
    }.otherwise {
      payloadReg  := completedPayload
      dataByteReg := dataByteReg + 1.U
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
    payloadReg  := 0.U
    dataByteReg := 0.U
    when(io.out.bits.frameEnd) {
      groupIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      groupIndexReg := groupIndexReg + 1.U
      stateReg := Mux(
        useSynchronousKeyStorage.B,
        sKeyRequest,
        sData
      )
    }
  }
}

/** Emits a 32-bit, 64-value bounded layout reader for RTL inspection. */
object EmitStreamVByteLayoutReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteLayoutReader(valueBits = 32, maxValuesPerFrame = 64),
    Array("--target-dir", "build/streamvbyte_layout_reader")
  )
}

/** Emits a production-depth reader with retained keys in explicit BRAM. */
object EmitStreamVByteLayoutReaderExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteLayoutReader(
      valueBits = 32,
      maxValuesPerFrame = 4096,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
    ),
    Array("--target-dir", "build/streamvbyte_layout_reader_bram_4096")
  )
}
