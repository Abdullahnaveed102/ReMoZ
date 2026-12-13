/*
 * ReMoZ | streamvbyte | StreamVByteLayoutWriter
 *
 * - Inputs: cfg (StreamVByteLayoutConfig), in (StreamVByteEncodedGroup).
 * - Outputs: out (ByteBeat), done (Bool), error (StreamStatus).
 */

package modularhwcomp.formats.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol._

/**
  * Forms the canonical key-before-data StreamVByte body from encoded groups.
  *
  * The selectable storage backend retains each complete encoded group in
  * registers or synchronous memory. The writer first collects the configured
  * groups, then emits every key byte followed by each group's low payload bytes.
  * Explicit BRAM permits production-sized frames without a register-array cost.
  */
class StreamVByteLayoutWriter(
    val maxValuesPerFrame: Int = 64,
    val useSynchronousGroupStorage: Boolean = false,
    val useExplicitBlockRamGroupStorage: Boolean = false
) extends Module {
  require(maxValuesPerFrame >= 1,
    "StreamVByteLayoutWriter maxValuesPerFrame must be positive")

  private val maxGroups = (maxValuesPerFrame + 3) / 4
  private val groupIndexBits = math.max(1, log2Ceil(maxGroups))
  private val groupCountBits = math.max(1, log2Ceil(maxGroups + 1))
  private val payloadBits = StreamVByteConstants.MaxDataBytesPerGroup * 8
  private val recordBits = 8 + payloadBits + 5
  private val sIdle :: sCollect :: sKeyReadRequest :: sKeyReadCapture :: sKeys :: sDataReadRequest :: sDataReadCapture :: sData :: Nil = Enum(8)
  require(!useExplicitBlockRamGroupStorage || useSynchronousGroupStorage,
    "explicit group BRAM requires synchronous group storage")
  require(!useExplicitBlockRamGroupStorage || maxGroups >= 2,
    "explicit group BRAM requires at least two groups")

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new StreamVByteLayoutConfig))
    val in    = Flipped(Decoupled(new StreamVByteEncodedGroup))
    val out   = Decoupled(new ByteBeat(1))
    val done  = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val stateReg          = RegInit(sIdle)
  val expectedItemsReg  = RegInit(0.U(64.W))
  val expectedGroupsReg = RegInit(0.U(groupCountBits.W))
  val receivedGroupsReg = RegInit(0.U(groupCountBits.W))
  val emitGroupReg      = RegInit(0.U(groupIndexBits.W))
  val emitByteReg       = RegInit(0.U(5.W))
  val errorValidReg     = RegInit(false.B)
  val errorBitsReg      = RegInit(StreamStatus.Success)

  val incomingLaneBytes = Wire(Vec(4, UInt(3.W)))
  for (index <- 0 until 4) {
    incomingLaneBytes(index) := Mux(
      index.U < io.in.bits.nValues,
      io.in.bits.key(2 * index + 1, 2 * index) +& 1.U,
      0.U
    )
  }
  val incomingBytes = incomingLaneBytes.reduce(_ +& _)
  val incomingLast = receivedGroupsReg === expectedGroupsReg - 1.U
  val expectedNValuesWide = expectedItemsReg - (receivedGroupsReg << 2)
  val expectedNValues = Mux(incomingLast,
    expectedNValuesWide(2, 0), 4.U(3.W))
  val noncanonicalKeyPadding = MuxLookup(io.in.bits.nValues, true.B, Seq(
    1.U -> (io.in.bits.key(7, 2) =/= 0.U),
    2.U -> (io.in.bits.key(7, 4) =/= 0.U),
    3.U -> (io.in.bits.key(7, 6) =/= 0.U),
    4.U -> false.B
  ))
  val payloadMasks = (0 to StreamVByteConstants.MaxDataBytesPerGroup).map { bytes =>
    val mask = if (bytes == 0) BigInt(0) else (BigInt(1) << (bytes * 8)) - 1
    bytes.U -> mask.U(payloadBits.W)
  }
  val usedMask = MuxLookup(io.in.bits.nBytes, 0.U(payloadBits.W), payloadMasks)
  val invalidIncoming =
    io.in.bits.nValues =/= expectedNValues ||
    io.in.bits.nBytes < 1.U ||
    io.in.bits.nBytes > StreamVByteConstants.MaxDataBytesPerGroup.U ||
    io.in.bits.nBytes =/= incomingBytes ||
    io.in.bits.frameStart =/= (receivedGroupsReg === 0.U) ||
    io.in.bits.frameEnd =/= incomingLast ||
    noncanonicalKeyPadding ||
    (io.in.bits.payload & ~usedMask).orR

  val groupWrite = io.in.fire && !invalidIncoming
  val groupRead =
    stateReg === sKeyReadRequest || stateReg === sDataReadRequest
  val incomingRecord = Cat(
    io.in.bits.nBytes, io.in.bits.payload, io.in.bits.key)
  val groupReadData = WireDefault(0.U(recordBits.W))

  if (useSynchronousGroupStorage) {
    if (useExplicitBlockRamGroupStorage) {
      val groupMemory = Module(new ExplicitBlockRam1R1W(maxGroups, recordBits))
      groupMemory.io.clock := clock
      groupMemory.io.writeEnable := groupWrite
      groupMemory.io.writeAddress := receivedGroupsReg
      groupMemory.io.writeData := incomingRecord
      groupMemory.io.readEnable := groupRead
      groupMemory.io.readAddress := emitGroupReg
      groupReadData := groupMemory.io.readData
    } else {
      val groupMemory = SyncReadMem(maxGroups, UInt(recordBits.W))
      when(groupWrite) {
        groupMemory.write(receivedGroupsReg, incomingRecord)
      }
      groupReadData := groupMemory.read(emitGroupReg, groupRead)
    }
  } else {
    val keyMemory = Reg(Vec(maxGroups, UInt(8.W)))
    val payloadMemory = Reg(Vec(maxGroups, UInt(payloadBits.W)))
    val nBytesMemory = Reg(Vec(maxGroups, UInt(5.W)))
    when(groupWrite) {
      keyMemory(receivedGroupsReg) := io.in.bits.key
      payloadMemory(receivedGroupsReg) := io.in.bits.payload
      nBytesMemory(receivedGroupsReg) := io.in.bits.nBytes
    }
    groupReadData := Cat(
      nBytesMemory(emitGroupReg),
      payloadMemory(emitGroupReg),
      keyMemory(emitGroupReg)
    )
  }

  val currentRecordReg = RegInit(0.U(recordBits.W))
  val currentRecord = Mux(
    useSynchronousGroupStorage.B,
    currentRecordReg,
    groupReadData
  )
  val storedKey = currentRecord(7, 0)
  val storedPayload = currentRecord(8 + payloadBits - 1, 8)
  val storedNBytes = currentRecord(recordBits - 1, 8 + payloadBits)
  val shiftedPayload = storedPayload >> (emitByteReg << 3)
  val emittingKey = stateReg === sKeys
  val emittingData = stateReg === sData
  val finalDataByte = emittingData &&
    emitGroupReg === expectedGroupsReg - 1.U &&
    emitByteReg === storedNBytes - 1.U

  io.cfg.ready := stateReg === sIdle
  io.in.ready  := stateReg === sCollect
  io.out.valid := emittingKey || emittingData
  io.out.bits.data := Mux(emittingKey, storedKey, shiftedPayload(7, 0))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := false.B
  io.out.bits.frameEnd := finalDataByte
  io.done := io.out.fire && finalDataByte
  io.error.valid := errorValidReg
  io.error.bits := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val groupCount = (io.cfg.bits.sourceItemCount + 3.U) >> 2
    expectedItemsReg  := io.cfg.bits.sourceItemCount
    receivedGroupsReg := 0.U
    emitGroupReg      := 0.U
    emitByteReg       := 0.U
    when(io.cfg.bits.sourceItemCount === 0.U) {
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.ProtocolViolation
    }.elsewhen(io.cfg.bits.sourceItemCount > maxValuesPerFrame.U) {
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.CapacityExceeded
    }.otherwise {
      expectedGroupsReg := groupCount
      stateReg := sCollect
    }
  }

  when(io.in.fire) {
    when(invalidIncoming) {
      stateReg      := sIdle
      errorValidReg := true.B
      errorBitsReg  := StreamStatus.ProtocolViolation
    }.otherwise {
      when(incomingLast) {
        emitGroupReg := 0.U
        stateReg := Mux(
          useSynchronousGroupStorage.B, sKeyReadRequest, sKeys)
      }.otherwise {
        receivedGroupsReg := receivedGroupsReg + 1.U
      }
    }
  }

  if (useSynchronousGroupStorage) {
    when(stateReg === sKeyReadRequest) {
      stateReg := sKeyReadCapture
    }
    when(stateReg === sKeyReadCapture) {
      currentRecordReg := groupReadData
      stateReg := sKeys
    }
    when(stateReg === sDataReadRequest) {
      stateReg := sDataReadCapture
    }
    when(stateReg === sDataReadCapture) {
      currentRecordReg := groupReadData
      stateReg := sData
    }
  }

  when(io.out.fire && emittingKey) {
    when(emitGroupReg === expectedGroupsReg - 1.U) {
      emitGroupReg := 0.U
      emitByteReg  := 0.U
      stateReg := Mux(
        useSynchronousGroupStorage.B, sDataReadRequest, sData)
    }.otherwise {
      emitGroupReg := emitGroupReg + 1.U
      when(useSynchronousGroupStorage.B) {
        stateReg := sKeyReadRequest
      }
    }
  }

  when(io.out.fire && emittingData) {
    when(emitByteReg === storedNBytes - 1.U) {
      emitByteReg := 0.U
      when(emitGroupReg === expectedGroupsReg - 1.U) {
        emitGroupReg := 0.U
        stateReg := sIdle
      }.otherwise {
        emitGroupReg := emitGroupReg + 1.U
        when(useSynchronousGroupStorage.B) {
          stateReg := sDataReadRequest
        }
      }
    }.otherwise {
      emitByteReg := emitByteReg + 1.U
    }
  }
}

/** Emits a 64-value bounded layout writer for RTL inspection. */
object EmitStreamVByteLayoutWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteLayoutWriter(maxValuesPerFrame = 64),
    Array("--target-dir", "build/streamvbyte_layout_writer")
  )
}

/** Emits a production-depth writer with complete retained groups in explicit BRAM. */
object EmitStreamVByteLayoutWriterExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteLayoutWriter(
      maxValuesPerFrame = 4096,
      useSynchronousGroupStorage = true,
      useExplicitBlockRamGroupStorage = true
    ),
    Array("--target-dir", "build/streamvbyte_layout_writer_bram_4096")
  )
}
