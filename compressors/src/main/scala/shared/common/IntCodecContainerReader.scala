/*
 * ReMoZ | shared / common | IntCodecContainerReader
 *
 * - Input: in (ByteBeat).
 * - Outputs: header (IntCodecDecodedHeader), out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.common

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.AddressedByteStore
import modularhwcomp.protocol._

/**
  * Reusable validator/reader for the 24-byte simple-integer containers.
  *
  * Header fields are validated while the frame arrives; only the payload is
  * retained for replay after validation. Storage is selectable so small test
  * configurations can use registers while production capacities infer RAM.
  */
class IntCodecContainerReader(
    val maxPayloadBytes: Int,
    val maxDecodedBytes: Int,
    val magic: Seq[Int],
    val useBlockRamPayloadStorage: Boolean = false,
    val overlapRamReplay: Boolean = false
) extends Module {
  require(!overlapRamReplay || useBlockRamPayloadStorage,
    "overlapping replay requires a synchronous RAM-backed container")
  require(maxPayloadBytes >= 1)
  require(maxDecodedBytes >= 1)
  require(magic.size == 4 && magic.forall(byte => byte >= 0 && byte <= 255))

  private val headerBytes = 24
  private val maxFileBytes = headerBytes + maxPayloadBytes
  private val fileCountBits = log2Ceil(maxFileBytes + 1)
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))

  val io = IO(new Bundle {
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val header = Decoupled(new IntCodecDecodedHeader)
    val out    = Decoupled(new ByteBeat(1))
    val error  = Valid(StreamStatus())
  })

  val sCollect :: sValidate :: sHeader :: sPayloadRequest :: sPayloadWait :: sPayload :: Nil = Enum(6)
  val stateReg = RegInit(sCollect)

  val payloadStore = Module(new AddressedByteStore(
    math.max(2, maxPayloadBytes), useBlockRamPayloadStorage))
  val fileLengthReg    = RegInit(0.U(fileCountBits.W))
  val headerInvalidReg = RegInit(false.B)
  val elementBitsReg   = RegInit(0.U(8.W))
  val sourceBytesReg   = RegInit(0.U(64.W))
  val payloadOutReg    = Reg(UInt(8.W))
  val payloadBytesReg  = RegInit(0.U(64.W))
  val payloadIndexReg  = RegInit(0.U(log2Ceil(maxPayloadBytes + 1).W))
  val headerReg        = Reg(new IntCodecDecodedHeader)
  val errorValidReg    = RegInit(false.B)
  val errorBitsReg     = RegInit(StreamStatus.Success)

  val expectedMagic = MuxLookup(fileLengthReg, 0.U, magic.indices.map(
    index => index.U -> magic(index).U
  ))
  val finalPayloadByte = payloadIndexReg === payloadBytesReg - 1.U

  payloadStore.io.writeEnable  := false.B
  payloadStore.io.writeAddress := 0.U
  payloadStore.io.writeData    := io.in.bits.data(7, 0)
  payloadStore.io.readEnable   := stateReg === sPayloadRequest
  payloadStore.io.readAddress  := payloadIndexReg(payloadIndexBits - 1, 0)

  io.in.ready     := stateReg === sCollect
  io.header.valid := stateReg === sHeader
  io.header.bits  := headerReg
  io.out.valid    := stateReg === sPayload
  io.out.bits.data := payloadOutReg
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := stateReg === sPayload && payloadIndexReg === 0.U
  io.out.bits.frameEnd   := stateReg === sPayload && finalPayloadByte
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  if (overlapRamReplay) {
    // Validation and header acceptance still precede every payload transfer.
    // Launch the first RAM read on header acceptance and subsequent reads on
    // retirement. At most one byte is outstanding; never read past the frame.
    val hold = RegInit(false.B)
    val saved = Reg(UInt(8.W))
    val arriving = stateReg === sPayload && payloadStore.io.readValid
    io.out.valid := stateReg === sPayload && (arriving || hold)
    io.out.bits.data := Mux(arriving, payloadStore.io.readData, saved)
    payloadStore.io.readEnable := io.header.fire || (io.out.fire && !finalPayloadByte)
    payloadStore.io.readAddress := Mux(io.header.fire, 0.U,
      (payloadIndexReg +& 1.U)(payloadIndexBits - 1, 0))
    when(arriving && !io.out.ready) { hold := true.B; saved := payloadStore.io.readData }
    when(io.out.fire) { hold := false.B }
    assert(!(arriving && hold), "only one validated payload byte may be outstanding")
  }

  errorValidReg := false.B

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (fileLengthReg === 0.U)
    val capacityInvalid = fileLengthReg >= maxFileBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid
    val byte = io.in.bits.data(7, 0)

    when(invalid) {
      stateReg         := sCollect
      fileLengthReg    := 0.U
      headerInvalidReg := false.B
      sourceBytesReg   := 0.U
      payloadBytesReg  := 0.U
      errorValidReg    := true.B
      errorBitsReg     := Mux(
        capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation
      )
    }.otherwise {
      when(fileLengthReg >= headerBytes.U) {
        payloadStore.io.writeEnable := true.B
        payloadStore.io.writeAddress :=
          (fileLengthReg - headerBytes.U)(payloadIndexBits - 1, 0)
      }
      fileLengthReg := fileLengthReg + 1.U

      when(fileLengthReg < 4.U && byte =/= expectedMagic) {
        headerInvalidReg := true.B
      }
      when(fileLengthReg === 4.U) {
        elementBitsReg := byte
        when(byte =/= 8.U && byte =/= 16.U && byte =/= 32.U) {
          headerInvalidReg := true.B
        }
      }
      when(fileLengthReg >= 5.U && fileLengthReg <= 7.U &&
          byte =/= 0.U) {
        headerInvalidReg := true.B
      }
      for (index <- 0 until 8) {
        when(fileLengthReg === (8 + index).U) {
          sourceBytesReg := sourceBytesReg |
            (byte.asUInt << (8 * index))
        }
        when(fileLengthReg === (16 + index).U) {
          payloadBytesReg := payloadBytesReg |
            (byte.asUInt << (8 * index))
        }
      }

      when(io.in.bits.frameEnd) {
        stateReg := sValidate
      }
    }
  }

  when(stateReg === sValidate) {
    val aligned = MuxLookup(elementBitsReg, false.B, Seq(
      8.U  -> true.B,
      16.U -> !sourceBytesReg(0),
      32.U -> !sourceBytesReg(1, 0).orR
    ))
    val structuralInvalid = fileLengthReg < (headerBytes + 1).U ||
      headerInvalidReg ||
      payloadBytesReg === 0.U ||
      payloadBytesReg > maxPayloadBytes.U ||
      fileLengthReg =/= headerBytes.U + payloadBytesReg
    val capacityInvalid = sourceBytesReg > maxDecodedBytes.U

    when(structuralInvalid || capacityInvalid || !aligned) {
      stateReg         := sCollect
      fileLengthReg    := 0.U
      headerInvalidReg := false.B
      sourceBytesReg   := 0.U
      payloadBytesReg  := 0.U
      errorValidReg    := true.B
      errorBitsReg     := Mux(
        capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.MalformedStream
      )
    }.otherwise {
      headerReg.elementBits  := elementBitsReg(6, 0)
      headerReg.sourceBytes  := sourceBytesReg
      headerReg.payloadBytes := payloadBytesReg
      payloadIndexReg        := 0.U
      stateReg               := sHeader
    }
  }

  when(io.header.fire) {
    stateReg := (if (overlapRamReplay) sPayload else sPayloadRequest)
  }

  when(stateReg === sPayloadRequest) {
    if (useBlockRamPayloadStorage) {
      stateReg := sPayloadWait
    } else {
      payloadOutReg := payloadStore.io.readData
      stateReg := sPayload
    }
  }

  when(stateReg === sPayloadWait && payloadStore.io.readValid) {
    payloadOutReg := payloadStore.io.readData
    stateReg := sPayload
  }

  when(io.out.fire) {
    when(finalPayloadByte) {
      stateReg         := sCollect
      fileLengthReg    := 0.U
      headerInvalidReg := false.B
      elementBitsReg   := 0.U
      sourceBytesReg   := 0.U
      payloadBytesReg  := 0.U
      payloadIndexReg  := 0.U
    }.otherwise {
      payloadIndexReg := payloadIndexReg + 1.U
      stateReg := (if (overlapRamReplay) sPayload else sPayloadRequest)
    }
  }
  def this(payload: Int, decoded: Int, id: Seq[Int], ram: Boolean) =
    this(payload, decoded, id, ram, false)
}
