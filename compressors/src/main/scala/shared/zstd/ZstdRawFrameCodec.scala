/*
 * ReMoZ | shared / zstd | ZstdRawFrameCodec
 *
 * Transaction descriptor for the bounded native Zstandard raw-frame profile.
 * - Definitions: ZstdRawFrameConfig, ZstdRawFrameDescriptor, ZstdRawFrameDecodeConfig.
 */

package modularhwcomp.formats.zstd

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Transaction descriptor for the bounded native Zstandard raw-frame profile. */
class ZstdRawFrameConfig(
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  val frameId = UInt(frameIdBits.W)
  val byteCount = UInt(log2Ceil(maxBytes + 1).W)
}

/** Published size and identity of one encoded Zstandard frame. */
class ZstdRawFrameDescriptor(
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  val frameId = UInt(frameIdBits.W)
  val uncompressedByteCount = UInt(log2Ceil(maxBytes + 1).W)
  val frameByteCount = UInt(log2Ceil(maxBytes + 17).W)
}

/** Configuration for validating and decoding one bounded raw Zstandard frame. */
class ZstdRawFrameDecodeConfig(
    val maxBytes: Int,
    val frameIdBits: Int = 16
) extends Bundle {
  val frameId = UInt(frameIdBits.W)
  val expectedByteCount = UInt(log2Ceil(maxBytes + 1).W)
  val frameByteCount = UInt(log2Ceil(maxBytes + 17).W)
}

object ZstdRawFrameConstants {
  val HeaderBytes = 16
  val MagicBytes: Seq[Int] = Seq(0x28, 0xb5, 0x2f, 0xfd)
  // FCS flag 3, single-segment, no checksum, no dictionary: an eight-byte FCS.
  val FrameHeaderDescriptor = 0xe0
}

/**
  * Streaming encoder for a strict, standards-interoperable Zstandard subset.
  *
  * The emitted frame follows RFC 8878: standard magic, a single-segment
  * eight-byte Frame_Content_Size, no dictionary/checksum, and one final raw
  * block. Raw blocks are a normative Zstandard block type, so ordinary
  * libzstd decoders accept the result. This deliberately does not claim the
  * level-3 match finder, compressed-literals, or FSE sequence tokenization.
  *
  * `cfg.byteCount` is known before the payload. The encoder publishes the
  * exact output size, emits the fixed 16-byte framing overhead, and then
  * forwards one canonical byte per cycle with full Decoupled backpressure.
  */
class ZstdRawFrameEncoder(
    val maxBytes: Int = 8192,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBytes >= 1 && maxBytes <= 131072)

  private val HeaderBytes = ZstdRawFrameConstants.HeaderBytes
  private val payloadCountBits = log2Ceil(maxBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new ZstdRawFrameConfig(maxBytes, frameIdBits)))
    val descriptor = Decoupled(
      new ZstdRawFrameDescriptor(maxBytes, frameIdBits))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sDescriptor :: sHeader :: sPayload :: sDrain :: Nil = Enum(5)
  val stateReg = RegInit(sIdle)
  val configReg = Reg(new ZstdRawFrameConfig(maxBytes, frameIdBits))
  val headerIndexReg = RegInit(0.U(4.W))
  val payloadIndexReg = RegInit(0.U(payloadCountBits.W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  val cfgInvalid =
    io.cfg.bits.byteCount === 0.U || io.cfg.bits.byteCount > maxBytes.U
  io.cfg.ready := stateReg === sIdle

  io.descriptor.valid := stateReg === sDescriptor
  io.descriptor.bits.frameId := configReg.frameId
  io.descriptor.bits.uncompressedByteCount := configReg.byteCount
  io.descriptor.bits.frameByteCount := configReg.byteCount + HeaderBytes.U

  val magic = VecInit(ZstdRawFrameConstants.MagicBytes.map(_.U(8.W)))
  val blockHeader = (configReg.byteCount.pad(24) << 3) | 1.U
  val headerByte = WireDefault(0.U(8.W))
  when(headerIndexReg < 4.U) {
    headerByte := magic(headerIndexReg(1, 0))
  }.elsewhen(headerIndexReg === 4.U) {
    headerByte := ZstdRawFrameConstants.FrameHeaderDescriptor.U
  }.elsewhen(headerIndexReg < 13.U) {
    headerByte :=
      (configReg.byteCount.pad(64) >> ((headerIndexReg - 5.U) << 3))(7, 0)
  }.otherwise {
    headerByte :=
      (blockHeader >> ((headerIndexReg - 13.U) << 3))(7, 0)
  }

  val payloadMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (payloadIndexReg === 0.U) ||
      io.in.bits.frameEnd =/=
        (payloadIndexReg + 1.U === configReg.byteCount)

  io.in.ready := MuxLookup(stateReg, false.B, Seq(
    sPayload -> Mux(payloadMalformed, true.B, io.out.ready),
    sDrain -> true.B
  ))
  io.out.valid :=
    stateReg === sHeader ||
      (stateReg === sPayload && io.in.valid && !payloadMalformed)
  io.out.bits.data := Mux(stateReg === sHeader, headerByte, io.in.bits.data)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sHeader && headerIndexReg === 0.U
  io.out.bits.frameEnd :=
    stateReg === sPayload &&
      payloadIndexReg + 1.U === configReg.byteCount

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorStatusReg := StreamStatus.UnsupportedConfig
      errorValidReg := true.B
    }.otherwise {
      configReg := io.cfg.bits
      headerIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sDescriptor
    }
  }
  when(io.descriptor.fire) {
    headerIndexReg := 0.U
    stateReg := sHeader
  }
  when(io.out.fire && stateReg === sHeader) {
    when(headerIndexReg === (HeaderBytes - 1).U) {
      headerIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sPayload
    }.otherwise {
      headerIndexReg := headerIndexReg + 1.U
    }
  }
  when(stateReg === sPayload && io.in.valid && payloadMalformed) {
    errorStatusReg := StreamStatus.ProtocolViolation
    errorValidReg := true.B
    when(io.in.bits.frameEnd ||
        payloadIndexReg + 1.U >= configReg.byteCount) {
      stateReg := sIdle
      payloadIndexReg := 0.U
    }.otherwise {
      payloadIndexReg := payloadIndexReg + 1.U
      stateReg := sDrain
    }
  }.elsewhen(io.out.fire && stateReg === sPayload) {
    when(payloadIndexReg + 1.U === configReg.byteCount) {
      payloadIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      payloadIndexReg := payloadIndexReg + 1.U
    }
  }
  when(stateReg === sDrain && io.in.fire) {
    when(io.in.bits.frameEnd ||
        payloadIndexReg + 1.U >= configReg.byteCount) {
      stateReg := sIdle
      payloadIndexReg := 0.U
    }.otherwise {
      payloadIndexReg := payloadIndexReg + 1.U
    }
  }
}

/**
  * Reciprocal validating decoder for [[ZstdRawFrameEncoder]].
  *
  * The decoder accepts exactly the documented single-segment, no-checksum,
  * one-final-raw-block profile. Unsupported Zstandard features are rejected
  * explicitly instead of being interpreted as this subset. Header bytes and
  * both declared lengths are validated before any payload byte is released.
  */
class ZstdRawFrameDecoder(
    val maxBytes: Int = 8192,
    val frameIdBits: Int = 16
) extends Module {
  require(maxBytes >= 1 && maxBytes <= 131072)

  private val HeaderBytes = ZstdRawFrameConstants.HeaderBytes
  private val frameCountBits = log2Ceil(maxBytes + HeaderBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new ZstdRawFrameDecodeConfig(maxBytes, frameIdBits)))
    val descriptor = Decoupled(
      new ZstdRawFrameDescriptor(maxBytes, frameIdBits))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sHeader :: sDescriptor :: sPayload :: sDrain :: Nil = Enum(5)
  val stateReg = RegInit(sIdle)
  val configReg = Reg(new ZstdRawFrameDecodeConfig(maxBytes, frameIdBits))
  val inputIndexReg = RegInit(0.U(frameCountBits.W))
  val payloadIndexReg = RegInit(0.U(log2Ceil(maxBytes + 1).W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  val cfgInvalid =
    io.cfg.bits.expectedByteCount === 0.U ||
      io.cfg.bits.expectedByteCount > maxBytes.U ||
      io.cfg.bits.frameByteCount =/=
        io.cfg.bits.expectedByteCount + HeaderBytes.U
  io.cfg.ready := stateReg === sIdle

  io.descriptor.valid := stateReg === sDescriptor
  io.descriptor.bits.frameId := configReg.frameId
  io.descriptor.bits.uncompressedByteCount := configReg.expectedByteCount
  io.descriptor.bits.frameByteCount := configReg.frameByteCount

  val magic = VecInit(ZstdRawFrameConstants.MagicBytes.map(_.U(8.W)))
  val blockHeader = (configReg.expectedByteCount.pad(24) << 3) | 1.U
  val expectedHeaderByte = WireDefault(0.U(8.W))
  when(inputIndexReg < 4.U) {
    expectedHeaderByte := magic(inputIndexReg(1, 0))
  }.elsewhen(inputIndexReg === 4.U) {
    expectedHeaderByte := ZstdRawFrameConstants.FrameHeaderDescriptor.U
  }.elsewhen(inputIndexReg < 13.U) {
    expectedHeaderByte :=
      (configReg.expectedByteCount.pad(64) >>
        ((inputIndexReg - 5.U) << 3))(7, 0)
  }.otherwise {
    expectedHeaderByte :=
      (blockHeader >> ((inputIndexReg - 13.U) << 3))(7, 0)
  }

  val inputMarkerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (inputIndexReg === 0.U) ||
      io.in.bits.frameEnd =/=
        (inputIndexReg + 1.U === configReg.frameByteCount)
  val headerMalformed =
    inputMarkerMalformed || io.in.bits.data =/= expectedHeaderByte
  val payloadMalformed = inputMarkerMalformed

  io.in.ready := MuxLookup(stateReg, false.B, Seq(
    sHeader -> true.B,
    sPayload -> Mux(payloadMalformed, true.B, io.out.ready),
    sDrain -> true.B
  ))
  io.out.valid :=
    stateReg === sPayload && io.in.valid && !payloadMalformed
  io.out.bits.data := io.in.bits.data
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := payloadIndexReg === 0.U
  io.out.bits.frameEnd :=
    payloadIndexReg + 1.U === configReg.expectedByteCount

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorStatusReg := StreamStatus.UnsupportedConfig
      errorValidReg := true.B
    }.otherwise {
      configReg := io.cfg.bits
      inputIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sHeader
    }
  }
  when(stateReg === sHeader && io.in.fire) {
    when(headerMalformed) {
      errorStatusReg := StreamStatus.MalformedStream
      errorValidReg := true.B
      when(io.in.bits.frameEnd ||
          inputIndexReg + 1.U >= configReg.frameByteCount) {
        inputIndexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
        stateReg := sDrain
      }
    }.elsewhen(inputIndexReg === (HeaderBytes - 1).U) {
      inputIndexReg := inputIndexReg + 1.U
      payloadIndexReg := 0.U
      stateReg := sDescriptor
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
    }
  }
  when(io.descriptor.fire) {
    stateReg := sPayload
  }
  when(stateReg === sPayload && io.in.valid && payloadMalformed) {
    errorStatusReg := StreamStatus.MalformedStream
    errorValidReg := true.B
    when(io.in.bits.frameEnd ||
        inputIndexReg + 1.U >= configReg.frameByteCount) {
      inputIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
      payloadIndexReg := payloadIndexReg + 1.U
      stateReg := sDrain
    }
  }.elsewhen(io.out.fire && stateReg === sPayload) {
    when(payloadIndexReg + 1.U === configReg.expectedByteCount) {
      inputIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
      payloadIndexReg := payloadIndexReg + 1.U
    }
  }
  when(stateReg === sDrain && io.in.fire) {
    when(io.in.bits.frameEnd ||
        inputIndexReg + 1.U >= configReg.frameByteCount) {
      inputIndexReg := 0.U
      payloadIndexReg := 0.U
      stateReg := sIdle
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
    }
  }
}

object EmitZstdRawFrameEncoder8192 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZstdRawFrameEncoder(8192),
    Array("--target-dir", "build/zstd_raw_frame_encoder_8192")
  )
}

object EmitZstdRawFrameDecoder8192 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZstdRawFrameDecoder(8192),
    Array("--target-dir", "build/zstd_raw_frame_decoder_8192")
  )
}
