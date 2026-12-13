/*
 * ReMoZ | shared / common | IntCodecContainerWriter
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.common

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.AddressedByteStore
import modularhwcomp.protocol._

/**
  * Reusable writer for the project's 24-byte simple-integer containers.
  *
  * Only the four-byte magic is format-specific. The remaining layout is:
  * element width, three reserved zeros, raw bytes (u64le), payload bytes
  * (u64le), then the unchanged payload.
  */
class IntCodecContainerWriter(
    val maxPayloadBytes: Int,
    val magic: Seq[Int],
    val useBlockRamPayloadStorage: Boolean = false
) extends Module {
  require(maxPayloadBytes >= 1)
  require(magic.size == 4 && magic.forall(byte => byte >= 0 && byte <= 255))

  private val headerBytes = 24
  private val payloadCountBits = log2Ceil(maxPayloadBytes + 1)
  private val payloadIndexBits = math.max(1, log2Ceil(maxPayloadBytes))
  private val responseDepth = 3
  private val reservedBits = log2Ceil(responseDepth + 1)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new FrameCommand))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sCollect :: sHeader :: sPayload :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)

  val payloadStore = Module(new AddressedByteStore(
    math.max(2, maxPayloadBytes), useBlockRamPayloadStorage))
  val payloadResponses = Module(new Queue(
    UInt(8.W), responseDepth, pipe = true, flow = false))
  val payloadLengthReg = RegInit(0.U(payloadCountBits.W))
  val payloadIndexReg  = RegInit(0.U(payloadCountBits.W))
  val payloadEmittedReg = RegInit(0.U(payloadCountBits.W))
  val reservedReg = RegInit(0.U(reservedBits.W))
  val headerIndexReg   = RegInit(0.U(log2Ceil(headerBytes).W))
  val elementBitsReg   = RegInit(0.U(7.W))
  val sourceBytesReg   = RegInit(0.U(64.W))
  val errorValidReg    = RegInit(false.B)
  val errorBitsReg     = RegInit(StreamStatus.Success)

  val headerByte = WireDefault(0.U(8.W))
  for (index <- magic.indices) {
    when(headerIndexReg === index.U) {
      headerByte := magic(index).U
    }
  }
  when(headerIndexReg === 4.U) {
    headerByte := elementBitsReg
  }
  for (index <- 0 until 8) {
    when(headerIndexReg === (8 + index).U) {
      headerByte := sourceBytesReg(8 * index + 7, 8 * index)
    }
    when(headerIndexReg === (16 + index).U) {
      headerByte := payloadLengthReg.pad(64)(8 * index + 7, 8 * index)
    }
  }

  val emittingHeader = stateReg === sHeader
  val emittingPayload = stateReg === sPayload
  val finalPayloadByte =
    payloadEmittedReg === payloadLengthReg - 1.U
  val requestPayload = emittingPayload &&
    payloadIndexReg < payloadLengthReg &&
    reservedReg < responseDepth.U

  payloadStore.io.writeEnable := false.B
  payloadStore.io.writeAddress :=
    payloadLengthReg(payloadIndexBits - 1, 0)
  payloadStore.io.writeData := io.in.bits.data(7, 0)
  payloadStore.io.readEnable := requestPayload
  payloadStore.io.readAddress :=
    payloadIndexReg(payloadIndexBits - 1, 0)

  payloadResponses.io.enq.valid := payloadStore.io.readValid
  payloadResponses.io.enq.bits := payloadStore.io.readData
  payloadResponses.io.deq.ready := emittingPayload && io.out.ready
  when(payloadStore.io.readValid) {
    assert(payloadResponses.io.enq.ready,
      "container writer must reserve every payload response")
  }

  io.cfg.ready := stateReg === sIdle
  io.in.ready  := stateReg === sCollect
  io.out.valid := emittingHeader ||
    (emittingPayload && payloadResponses.io.deq.valid)
  io.out.bits.data := Mux(
    emittingHeader,
    headerByte,
    payloadResponses.io.deq.bits
  )
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := emittingHeader && headerIndexReg === 0.U
  io.out.bits.frameEnd   := emittingPayload && finalPayloadByte
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val aligned = MuxLookup(io.cfg.bits.elementBits, false.B, Seq(
      8.U  -> true.B,
      16.U -> !io.cfg.bits.sourceItemCount(0),
      32.U -> !io.cfg.bits.sourceItemCount(1, 0).orR
    ))
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      Seq(8, 16, 32).map(width =>
        io.cfg.bits.elementBits === width.U).reduce(_ || _) &&
      !io.cfg.bits.signedData && aligned

    elementBitsReg   := io.cfg.bits.elementBits
    sourceBytesReg   := io.cfg.bits.sourceItemCount
    payloadLengthReg := 0.U
    payloadIndexReg  := 0.U
    payloadEmittedReg := 0.U
    reservedReg      := 0.U
    headerIndexReg   := 0.U

    when(supported) {
      stateReg := sCollect
    }.otherwise {
      stateReg       := sIdle
      errorValidReg  := true.B
      errorBitsReg   := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    val markerInvalid =
      io.in.bits.frameStart =/= (payloadLengthReg === 0.U)
    val capacityInvalid = payloadLengthReg >= maxPayloadBytes.U
    val invalid = io.in.bits.nBytes =/= 1.U ||
      markerInvalid || capacityInvalid

    when(invalid) {
      stateReg         := sIdle
      payloadLengthReg := 0.U
      payloadIndexReg  := 0.U
      payloadEmittedReg := 0.U
      reservedReg      := 0.U
      errorValidReg    := true.B
      errorBitsReg     := Mux(
        capacityInvalid,
        StreamStatus.CapacityExceeded,
        StreamStatus.ProtocolViolation
      )
    }.otherwise {
      payloadStore.io.writeEnable := true.B
      payloadLengthReg := payloadLengthReg + 1.U
      when(io.in.bits.frameEnd) {
        headerIndexReg  := 0.U
        payloadIndexReg := 0.U
        payloadEmittedReg := 0.U
        stateReg        := sHeader
      }
    }
  }

  when(io.out.fire && emittingHeader) {
    when(headerIndexReg === (headerBytes - 1).U) {
      headerIndexReg  := 0.U
      payloadIndexReg := 0.U
      payloadEmittedReg := 0.U
      stateReg        := sPayload
    }.otherwise {
      headerIndexReg := headerIndexReg + 1.U
    }
  }

  when(io.out.fire && emittingPayload) {
    when(finalPayloadByte) {
      stateReg         := sIdle
      payloadLengthReg := 0.U
      payloadIndexReg  := 0.U
      payloadEmittedReg := 0.U
    }.otherwise {
      payloadEmittedReg := payloadEmittedReg + 1.U
    }
  }

  when(requestPayload) {
    payloadIndexReg := payloadIndexReg + 1.U
  }

  val payloadFire = io.out.fire && emittingPayload
  when(requestPayload && !payloadFire) {
    reservedReg := reservedReg + 1.U
  }.elsewhen(!requestPayload && payloadFire) {
    reservedReg := reservedReg - 1.U
  }

  assert(reservedReg <= responseDepth.U,
    "container writer payload reservations exceed response capacity")
}
