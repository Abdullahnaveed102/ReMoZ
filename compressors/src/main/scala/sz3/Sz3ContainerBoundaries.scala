/*
 * ReMoZ | sz3 | Sz3ContainerBoundaries
 *
 * Constants from the project-local SZ3 standalone integer file wrapper.
 * - Definitions: Sz3LocalContainerConstants, Sz3ExternalZstdWrapperWriter,
 *   Sz3ExternalZstdWrapperReader.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Constants from the project-local SZ3 standalone integer file wrapper. */
object Sz3LocalContainerConstants {
  val Magic: BigInt = BigInt("f342f310", 16)
  val Version: BigInt = BigInt("03030200", 16)
  val FileHeaderBytes: Int = 16
  val ZstdLengthPrefixBytes: Int = 8
}

/**
  * Prefixes opaque externally compressed bytes with staged length LE64.
  *
  * Zstd is deliberately outside this module. The input is a completed Zstd
  * frame. The parser does not depend on which backend produced it.
  */
class Sz3ExternalZstdWrapperWriter(
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  private val PrefixBytes = Sz3LocalContainerConstants.ZstdLengthPrefixBytes
  private val countBits = math.max(3, log2Ceil(maxCompressedBytes + 1))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3ExternalZstdDescriptor(
      maxStagedBytes,
      maxCompressedBytes,
      frameIdBits
    )))
    val compressed = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sPrefix :: sPayload :: Nil = Enum(3)
  val stateReg = RegInit(sIdle)
  val cfgReg = Reg(new Sz3ExternalZstdDescriptor(
    maxStagedBytes,
    maxCompressedBytes,
    frameIdBits
  ))
  val indexReg = RegInit(0.U(countBits.W))
  val errorValidReg = RegInit(false.B)

  val cfgInvalid =
    io.cfg.bits.stagedByteCount === 0.U ||
      io.cfg.bits.stagedByteCount > maxStagedBytes.U ||
      io.cfg.bits.compressedByteCount === 0.U ||
      io.cfg.bits.compressedByteCount > maxCompressedBytes.U
  val payloadMalformed =
    io.compressed.bits.nBytes =/= 1.U ||
      io.compressed.bits.frameStart =/= (indexReg === 0.U) ||
      io.compressed.bits.frameEnd =/=
        (indexReg + 1.U === cfgReg.compressedByteCount)

  io.cfg.ready := stateReg === sIdle
  io.compressed.ready :=
    stateReg === sPayload &&
      Mux(payloadMalformed, true.B, io.out.ready)
  io.out.valid :=
    stateReg === sPrefix ||
      (stateReg === sPayload &&
        io.compressed.valid && !payloadMalformed)
  io.out.bits.data := Mux(
    stateReg === sPrefix,
    (cfgReg.stagedByteCount.pad(64) >> (indexReg << 3))(7, 0),
    io.compressed.bits.data
  )
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sPrefix && indexReg === 0.U
  io.out.bits.frameEnd :=
    stateReg === sPayload &&
      indexReg + 1.U === cfgReg.compressedByteCount
  io.error.valid :=
    errorValidReg ||
      (stateReg === sPayload &&
        io.compressed.valid && payloadMalformed)
  io.error.bits := Mux(
    errorValidReg,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorValidReg := true.B
    }.otherwise {
      cfgReg := io.cfg.bits
      indexReg := 0.U
      stateReg := sPrefix
    }
  }
  when(stateReg === sPayload &&
      io.compressed.valid && payloadMalformed) {
    stateReg := sIdle
    indexReg := 0.U
  }
  when(io.out.fire) {
    when(stateReg === sPrefix) {
      when(indexReg === (PrefixBytes - 1).U) {
        indexReg := 0.U
        stateReg := sPayload
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sPayload) {
      when(indexReg + 1.U === cfgReg.compressedByteCount) {
        indexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

/** Parses the length prefix and re-exposes the opaque Zstd frame unchanged. */
class Sz3ExternalZstdWrapperReader(
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  private val PrefixBytes = Sz3LocalContainerConstants.ZstdLengthPrefixBytes
  private val maxWrappedBytes = maxCompressedBytes + PrefixBytes
  private val countBits = log2Ceil(maxWrappedBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3ExternalZstdReadConfig(
      maxCompressedBytes,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new Sz3ExternalZstdDescriptor(
      maxStagedBytes,
      maxCompressedBytes,
      frameIdBits
    ))
    val compressed = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sPrefix :: sDescriptor :: sPayload :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val wrappedCountReg = Reg(UInt(countBits.W))
  val stagedCountReg = RegInit(0.U(64.W))
  val indexReg = RegInit(0.U(countBits.W))
  val errorValidReg = RegInit(false.B)

  val compressedCount = wrappedCountReg - PrefixBytes.U
  val cfgInvalid =
    io.cfg.bits.wrappedByteCount <= PrefixBytes.U ||
      io.cfg.bits.wrappedByteCount > maxWrappedBytes.U
  val inputAtPayload = stateReg === sPayload
  val inputMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/=
        (stateReg === sPrefix && indexReg === 0.U) ||
      io.in.bits.frameEnd =/=
        (inputAtPayload && indexReg + 1.U === compressedCount)

  io.cfg.ready := stateReg === sIdle
  io.in.ready := Mux(
    stateReg === sPrefix,
    true.B,
    stateReg === sPayload &&
      Mux(inputMalformed, true.B, io.compressed.ready)
  )
  io.descriptor.valid := stateReg === sDescriptor
  io.descriptor.bits.frameId := frameIdReg
  io.descriptor.bits.stagedByteCount := stagedCountReg
  io.descriptor.bits.compressedByteCount := compressedCount
  io.compressed.valid :=
    stateReg === sPayload && io.in.valid && !inputMalformed
  io.compressed.bits.data := io.in.bits.data
  io.compressed.bits.nBytes := 1.U
  io.compressed.bits.frameStart := indexReg === 0.U
  io.compressed.bits.frameEnd :=
    indexReg + 1.U === compressedCount
  io.error.valid :=
    errorValidReg ||
      (io.in.valid && io.in.ready && inputMalformed)
  io.error.bits := Mux(
    errorValidReg,
    StreamStatus.UnsupportedConfig,
    StreamStatus.MalformedStream
  )
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorValidReg := true.B
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      wrappedCountReg := io.cfg.bits.wrappedByteCount
      stagedCountReg := 0.U
      indexReg := 0.U
      stateReg := sPrefix
    }
  }
  when(io.descriptor.fire) {
    indexReg := 0.U
    stateReg := sPayload
  }
  when(io.in.fire) {
    when(inputMalformed) {
      stateReg := sIdle
      indexReg := 0.U
    }.elsewhen(stateReg === sPrefix) {
      // The length prefix has exactly eight bytes. Keep the dynamic shift
      // bounded to those lanes so FIRRTL does not infer a countBits-wide
      // barrel shifter and enormous zero-extension constants.
      val prefixShift = Cat(indexReg(2, 0), 0.U(3.W))
      val shiftedByte = (io.in.bits.data.pad(64) << prefixShift)(63, 0)
      val completed = stagedCountReg | shiftedByte
      stagedCountReg := completed
      when(indexReg === (PrefixBytes - 1).U) {
        when(completed === 0.U || completed > maxStagedBytes.U) {
          stateReg := sIdle
          errorValidReg := true.B
        }.otherwise {
          stateReg := sDescriptor
        }
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sPayload) {
      when(indexReg + 1.U === compressedCount) {
        stateReg := sIdle
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

/**
  * Writes SZ3's outer 16-byte file header, payload, and saved-config tail.
  *
  * Magic, version, and payload length use the reference's native little-endian
  * representation. Payload/config input markers are local to each section.
  */
class Sz3FileEnvelopeWriter(
    val maxPayloadBytes: Int,
    val maxConfigBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  private val HeaderBytes = Sz3LocalContainerConstants.FileHeaderBytes
  private val maxSectionBytes = math.max(maxPayloadBytes, maxConfigBytes)
  private val countBits = math.max(4, log2Ceil(maxSectionBytes + 1))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3FileEnvelopeDescriptor(
      maxPayloadBytes,
      maxConfigBytes,
      frameIdBits
    )))
    val payload = Flipped(Decoupled(new ByteBeat(1)))
    val savedConfig = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sHeader :: sPayload :: sConfig :: Nil = Enum(4)
  val stateReg = RegInit(sIdle)
  val cfgReg = Reg(new Sz3FileEnvelopeDescriptor(
    maxPayloadBytes,
    maxConfigBytes,
    frameIdBits
  ))
  val indexReg = RegInit(0.U(countBits.W))
  val errorValidReg = RegInit(false.B)

  val cfgInvalid =
    io.cfg.bits.payloadByteCount === 0.U ||
      io.cfg.bits.payloadByteCount > maxPayloadBytes.U ||
      io.cfg.bits.configByteCount > maxConfigBytes.U
  val headerByte = WireDefault(0.U(8.W))
  when(indexReg < 4.U) {
    headerByte :=
      (Sz3LocalContainerConstants.Magic.U(32.W) >>
        (indexReg << 3))(7, 0)
  }.elsewhen(indexReg < 8.U) {
    headerByte :=
      (Sz3LocalContainerConstants.Version.U(32.W) >>
        ((indexReg - 4.U) << 3))(7, 0)
  }.otherwise {
    headerByte :=
      (cfgReg.payloadByteCount.pad(64) >> ((indexReg - 8.U) << 3))(7, 0)
  }

  val sectionValid = Mux(
    stateReg === sPayload,
    io.payload.valid,
    io.savedConfig.valid
  )
  val sectionBits = Mux(
    stateReg === sPayload,
    io.payload.bits,
    io.savedConfig.bits
  )
  val sectionLength = Mux(
    stateReg === sPayload,
    cfgReg.payloadByteCount,
    cfgReg.configByteCount
  )
  val sectionMalformed =
    sectionBits.nBytes =/= 1.U ||
      sectionBits.frameStart =/= (indexReg === 0.U) ||
      sectionBits.frameEnd =/= (indexReg + 1.U === sectionLength)

  io.cfg.ready := stateReg === sIdle
  io.payload.ready :=
    stateReg === sPayload &&
      Mux(sectionMalformed, true.B, io.out.ready)
  io.savedConfig.ready :=
    stateReg === sConfig &&
      Mux(sectionMalformed, true.B, io.out.ready)
  io.out.valid :=
    stateReg === sHeader ||
      ((stateReg === sPayload || stateReg === sConfig) &&
        sectionValid && !sectionMalformed)
  io.out.bits.data :=
    Mux(stateReg === sHeader, headerByte, sectionBits.data)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := stateReg === sHeader && indexReg === 0.U
  io.out.bits.frameEnd :=
    (stateReg === sPayload &&
      cfgReg.configByteCount === 0.U &&
      indexReg + 1.U === cfgReg.payloadByteCount) ||
      (stateReg === sConfig &&
        indexReg + 1.U === cfgReg.configByteCount)
  io.error.valid :=
    errorValidReg ||
      ((stateReg === sPayload || stateReg === sConfig) &&
        sectionValid && sectionMalformed)
  io.error.bits := Mux(
    errorValidReg,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(cfgInvalid) {
      errorValidReg := true.B
    }.otherwise {
      cfgReg := io.cfg.bits
      indexReg := 0.U
      stateReg := sHeader
    }
  }
  when((stateReg === sPayload || stateReg === sConfig) &&
      sectionValid && sectionMalformed) {
    stateReg := sIdle
    indexReg := 0.U
  }
  when(io.out.fire) {
    when(stateReg === sHeader) {
      when(indexReg === (HeaderBytes - 1).U) {
        indexReg := 0.U
        stateReg := sPayload
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sPayload) {
      when(indexReg + 1.U === cfgReg.payloadByteCount) {
        indexReg := 0.U
        stateReg := Mux(
          cfgReg.configByteCount === 0.U,
          sIdle,
          sConfig
        )
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }.elsewhen(stateReg === sConfig) {
      when(indexReg + 1.U === cfgReg.configByteCount) {
        indexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

/**
  * Splits a bounded SZ3 file into payload and saved-config byte streams.
  *
  * The caller supplies total file length because the trailing saved-config
  * section has no length field. The descriptor is released before either
  * variable section, allowing downstream routing to be configured atomically.
  */
class Sz3FileEnvelopeReader(
    val maxPayloadBytes: Int,
    val maxConfigBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  private val HeaderBytes = Sz3LocalContainerConstants.FileHeaderBytes
  private val maxFileBytes =
    HeaderBytes + maxPayloadBytes + maxConfigBytes
  private val countBits = log2Ceil(maxFileBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3FileReadConfig(
      maxFileBytes,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new Sz3FileEnvelopeDescriptor(
      maxPayloadBytes,
      maxConfigBytes,
      frameIdBits
    ))
    val payload = Decoupled(new ByteBeat(1))
    val savedConfig = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sHeader :: sHeaderValidate :: sDescriptor :: sPayload :: sConfig :: Nil =
    Enum(6)
  val stateReg = RegInit(sIdle)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val fileCountReg = Reg(UInt(countBits.W))
  val headerIndexReg = RegInit(0.U(4.W))
  val sectionIndexReg = RegInit(0.U(countBits.W))
  val magicReg = RegInit(0.U(32.W))
  val versionReg = RegInit(0.U(32.W))
  val payloadCountAssembleReg = RegInit(0.U(64.W))
  val payloadCountReg = RegInit(0.U(countBits.W))
  val errorValidReg = RegInit(false.B)

  val configCount = fileCountReg - HeaderBytes.U - payloadCountReg
  val completedMagic =
    magicReg | (io.in.bits.data << (headerIndexReg << 3))
  val completedVersion =
    versionReg |
      (io.in.bits.data << ((headerIndexReg - 4.U) << 3))
  val completedPayload =
    payloadCountAssembleReg |
      (io.in.bits.data << ((headerIndexReg - 8.U) << 3))
  val registeredPayloadNarrow =
    payloadCountAssembleReg(countBits - 1, 0)
  val registeredPayloadHighNonzero =
    payloadCountAssembleReg(63, countBits).orR
  val registeredPayloadEnd =
    registeredPayloadNarrow +& HeaderBytes.U
  val registeredHeaderInvalid =
    magicReg =/= Sz3LocalContainerConstants.Magic.U ||
      versionReg =/= Sz3LocalContainerConstants.Version.U ||
      payloadCountAssembleReg === 0.U ||
      registeredPayloadHighNonzero ||
      registeredPayloadNarrow > maxPayloadBytes.U ||
      registeredPayloadEnd > fileCountReg ||
      fileCountReg - registeredPayloadEnd > maxConfigBytes.U
  val currentSectionLength = Mux(
    stateReg === sPayload,
    payloadCountReg,
    configCount
  )
  val outerFinal =
    (stateReg === sPayload && configCount === 0.U &&
      sectionIndexReg + 1.U === payloadCountReg) ||
      (stateReg === sConfig &&
        sectionIndexReg + 1.U === configCount)
  val inputMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/=
        (stateReg === sHeader && headerIndexReg === 0.U) ||
      io.in.bits.frameEnd =/= outerFinal

  io.cfg.ready := stateReg === sIdle
  io.descriptor.valid := stateReg === sDescriptor
  io.descriptor.bits.frameId := frameIdReg
  io.descriptor.bits.payloadByteCount := payloadCountReg
  io.descriptor.bits.configByteCount := configCount
  io.payload.valid :=
    stateReg === sPayload && io.in.valid && !inputMalformed
  io.payload.bits.data := io.in.bits.data
  io.payload.bits.nBytes := 1.U
  io.payload.bits.frameStart := sectionIndexReg === 0.U
  io.payload.bits.frameEnd :=
    sectionIndexReg + 1.U === payloadCountReg
  io.savedConfig.valid :=
    stateReg === sConfig && io.in.valid && !inputMalformed
  io.savedConfig.bits.data := io.in.bits.data
  io.savedConfig.bits.nBytes := 1.U
  io.savedConfig.bits.frameStart := sectionIndexReg === 0.U
  io.savedConfig.bits.frameEnd :=
    sectionIndexReg + 1.U === configCount
  io.in.ready := Mux(
    stateReg === sHeader,
    true.B,
    Mux(
      stateReg === sPayload,
      Mux(inputMalformed, true.B, io.payload.ready),
      stateReg === sConfig &&
        Mux(inputMalformed, true.B, io.savedConfig.ready)
    )
  )
  io.error.valid := errorValidReg || (io.in.fire && inputMalformed)
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.fileByteCount <= HeaderBytes.U ||
        io.cfg.bits.fileByteCount > maxFileBytes.U) {
      errorValidReg := true.B
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      fileCountReg := io.cfg.bits.fileByteCount
      headerIndexReg := 0.U
      magicReg := 0.U
      versionReg := 0.U
      payloadCountAssembleReg := 0.U
      payloadCountReg := 0.U
      stateReg := sHeader
    }
  }
  when(stateReg === sHeaderValidate) {
    when(registeredHeaderInvalid) {
      stateReg := sIdle
      headerIndexReg := 0.U
      errorValidReg := true.B
    }.otherwise {
      payloadCountReg := registeredPayloadNarrow
      stateReg := sDescriptor
    }
  }
  when(io.descriptor.fire) {
    sectionIndexReg := 0.U
    stateReg := sPayload
  }
  when(io.in.fire) {
    when(inputMalformed) {
      stateReg := sIdle
      headerIndexReg := 0.U
      sectionIndexReg := 0.U
    }.elsewhen(stateReg === sHeader) {
      when(headerIndexReg < 4.U) {
        magicReg := completedMagic
      }.elsewhen(headerIndexReg < 8.U) {
        versionReg := completedVersion
      }.otherwise {
        payloadCountAssembleReg := completedPayload
      }
      when(headerIndexReg === 15.U) {
        stateReg := sHeaderValidate
        headerIndexReg := 0.U
      }.otherwise {
        headerIndexReg := headerIndexReg + 1.U
      }
    }.elsewhen(stateReg === sPayload) {
      when(sectionIndexReg + 1.U === payloadCountReg) {
        sectionIndexReg := 0.U
        stateReg := Mux(configCount === 0.U, sIdle, sConfig)
      }.otherwise {
        sectionIndexReg := sectionIndexReg + 1.U
      }
    }.elsewhen(stateReg === sConfig) {
      when(sectionIndexReg + 1.U === configCount) {
        sectionIndexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        sectionIndexReg := sectionIndexReg + 1.U
      }
    }
  }
}

object EmitSz3ContainerBoundaries extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3FileEnvelopeWriter(4096, 256),
    Array("--target-dir", "build/sz3_file_envelope_writer")
  )
}
