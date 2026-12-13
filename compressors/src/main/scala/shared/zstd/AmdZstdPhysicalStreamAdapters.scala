/*
 * ReMoZ | shared / zstd | AmdZstdPhysicalStreamAdapters
 *
 * One physical input transaction for the selected AMD Zstandard decoder.
 * - Definitions: AmdZstdDecoderInputWord, AmdZstdEncoderInputAdapter,
 *   AmdZstdDecoderInputAdapter.
 */

package modularhwcomp.formats.zstd

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/**
  * One physical input transaction for the selected AMD Zstandard decoder.
  *
  * Data is little-endian: lane zero occupies bits 7:0. nBytes == 0 is the
  * terminal transaction required by zstdDecompressStream; ordinary
  * transactions contain one through four contiguous low-order bytes.
  */
final class AmdZstdDecoderInputWord extends Bundle {
  val data = UInt(32.W)
  val nBytes = UInt(4.W)
}

/**
  * Adapts canonical scalar bytes to AMD's packed 9-bit encoder input.
  *
  * The HLS record layout is {strobe, data}. A canonical final byte is
  * followed by exactly one zero-strobe terminal record. Invalid byte counts
  * or frame markers are consumed, reported as ProtocolViolation, and never
  * forwarded; the enclosing backend wrapper uses the error to reset any
  * partially active vendor transaction.
  */
class AmdZstdEncoderInputAdapter extends Module {
  val io = IO(new Bundle {
    val abort = Input(Bool())
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(UInt(9.W))
    val error = Valid(StreamStatus())
  })

  private val frameOpenReg = RegInit(false.B)
  private val terminalPendingReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val malformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg

  io.out.valid :=
    !io.abort && (terminalPendingReg || (io.in.valid && !malformed))
  io.out.bits := Mux(
    terminalPendingReg,
    0.U,
    Cat(1.U(1.W), io.in.bits.data)
  )
  io.in.ready :=
    !io.abort && !terminalPendingReg && (malformed || io.out.ready)
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation

  errorValidReg := false.B
  when(io.abort) {
    frameOpenReg := false.B
    terminalPendingReg := false.B
    errorValidReg := false.B
  }.otherwise {
    when(io.in.fire) {
      when(malformed) {
        frameOpenReg := false.B
        terminalPendingReg := false.B
        errorValidReg := true.B
      }.otherwise {
        frameOpenReg := !io.in.bits.frameEnd
        when(io.in.bits.frameEnd) {
          terminalPendingReg := true.B
        }
      }
    }
    when(terminalPendingReg && io.out.fire) {
      terminalPendingReg := false.B
    }
  }
}

/**
  * Packs canonical scalar compressed bytes for AMD's 32-bit decoder input.
  *
  * Full words contain four bytes and a final partial word contains one to
  * three. The final data word is followed by the required (0, 0) terminal
  * pair. The output is a single atomic transaction; the physical core wrapper
  * below is responsible for holding the two HLS FIFO ports independently
  * until each has acknowledged the same pair.
  */
class AmdZstdDecoderInputAdapter extends Module {
  val io = IO(new Bundle {
    val abort = Input(Bool())
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new AmdZstdDecoderInputWord)
    val error = Valid(StreamStatus())
  })

  private val frameOpenReg = RegInit(false.B)
  private val wordReg = RegInit(0.U(32.W))
  private val byteIndexReg = RegInit(0.U(2.W))
  private val outValidReg = RegInit(false.B)
  private val outReg = Reg(new AmdZstdDecoderInputWord)
  private val terminalAfterWordReg = RegInit(false.B)
  private val outputIsTerminalReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val malformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg
  private val shiftedByte =
    (io.in.bits.data.pad(32) << (byteIndexReg << 3))(31, 0)
  private val completedWord = wordReg | shiftedByte
  private val completesPhysicalWord =
    byteIndexReg === 3.U || io.in.bits.frameEnd

  io.in.ready := !io.abort && !outValidReg
  io.out.valid := outValidReg && !io.abort
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation

  errorValidReg := false.B
  when(io.abort) {
    frameOpenReg := false.B
    wordReg := 0.U
    byteIndexReg := 0.U
    outValidReg := false.B
    terminalAfterWordReg := false.B
    outputIsTerminalReg := false.B
    errorValidReg := false.B
  }.otherwise {
    when(io.out.fire) {
      when(outputIsTerminalReg) {
        outValidReg := false.B
        outputIsTerminalReg := false.B
      }.elsewhen(terminalAfterWordReg) {
        outReg.data := 0.U
        outReg.nBytes := 0.U
        outValidReg := true.B
        terminalAfterWordReg := false.B
        outputIsTerminalReg := true.B
      }.otherwise {
        outValidReg := false.B
      }
    }

    when(io.in.fire) {
      when(malformed) {
        frameOpenReg := false.B
        wordReg := 0.U
        byteIndexReg := 0.U
        outValidReg := false.B
        terminalAfterWordReg := false.B
        outputIsTerminalReg := false.B
        errorValidReg := true.B
      }.otherwise {
        frameOpenReg := !io.in.bits.frameEnd
        when(completesPhysicalWord) {
          outReg.data := completedWord
          outReg.nBytes := byteIndexReg.pad(4) + 1.U
          outValidReg := true.B
          terminalAfterWordReg := io.in.bits.frameEnd
          outputIsTerminalReg := false.B
          wordReg := 0.U
          byteIndexReg := 0.U
        }.otherwise {
          wordReg := completedWord
          byteIndexReg := byteIndexReg + 1.U
        }
      }
    }
  }
}

/**
  * Shared look-ahead serializer for AMD's vector output records.
  *
  * HLS reports frame termination as a record after the last data record.
  * Retaining one data record until its successor arrives lets the adapter
  * mark the exact final scalar byte without changing the compressed or
  * decompressed data. This private physical adapter is intentionally not part
  * of the public reusable-module surface.
  */
private[zstd] class AmdZstdPhysicalOutputAdapter(
    val physicalBytes: Int,
    val decoderLayout: Boolean
) extends Module {
  require(physicalBytes == 4 || physicalBytes == 8)
  require(decoderLayout == (physicalBytes == 8))

  private val dataBits = physicalBytes * 8
  private val countBits = log2Ceil(physicalBytes + 1)
  private val packedBits = if (decoderLayout) 72 else 35

  val io = IO(new Bundle {
    val abort = Input(Bool())
    val in = Flipped(Decoupled(UInt(packedBits.W)))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val currentDataReg = Reg(UInt(dataBits.W))
  private val currentCountReg = Reg(UInt(countBits.W))
  private val currentValidReg = RegInit(false.B)
  private val currentFinalReg = RegInit(false.B)
  private val lookaheadDataReg = Reg(UInt(dataBits.W))
  private val lookaheadCountReg = Reg(UInt(countBits.W))
  private val lookaheadValidReg = RegInit(false.B)
  private val byteIndexReg = RegInit(0.U(log2Ceil(physicalBytes).W))
  private val firstByteReg = RegInit(true.B)
  private val doneReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val encoderCount =
    if (!decoderLayout) io.in.bits(34, 32) else 0.U
  private val decoderMask =
    if (decoderLayout) io.in.bits(7, 0) else 0.U
  private val decodedCount =
    if (decoderLayout) PopCount(decoderMask) else 0.U
  private val physicalCount =
    if (decoderLayout) decodedCount else encoderCount
  private val physicalData =
    if (decoderLayout) io.in.bits(71, 8) else io.in.bits(31, 0)
  private val decoderMaskLegal = if (decoderLayout) {
    Seq(1, 3, 7, 15, 31, 63, 127, 255)
      .map(value => decoderMask === value.U).reduce(_ || _)
  } else true.B
  private val terminal =
    if (decoderLayout) io.in.bits === 0.U else encoderCount === 0.U
  private val malformed =
    if (decoderLayout) {
      (decoderMask === 0.U && io.in.bits =/= 0.U) ||
        (decoderMask =/= 0.U && !decoderMaskLegal)
    } else {
      encoderCount > physicalBytes.U
    }

  private val mayAccept =
    !currentValidReg ||
      (!currentFinalReg && !lookaheadValidReg)
  private val mayEmit =
    currentValidReg && (currentFinalReg || lookaheadValidReg)
  private val currentLastByte =
    byteIndexReg.pad(countBits) + 1.U === currentCountReg

  io.in.ready := !io.abort && mayAccept
  io.out.valid := !io.abort && mayEmit
  io.out.bits.data :=
    (currentDataReg >> (byteIndexReg << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := firstByteReg
  io.out.bits.frameEnd := currentFinalReg && currentLastByte
  io.done := doneReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.InternalError

  doneReg := false.B
  errorValidReg := false.B
  when(io.abort) {
    currentValidReg := false.B
    currentFinalReg := false.B
    lookaheadValidReg := false.B
    byteIndexReg := 0.U
    firstByteReg := true.B
    doneReg := false.B
    errorValidReg := false.B
  }.otherwise {
    when(io.in.fire) {
      when(malformed || (terminal && !currentValidReg)) {
        currentValidReg := false.B
        currentFinalReg := false.B
        lookaheadValidReg := false.B
        byteIndexReg := 0.U
        firstByteReg := true.B
        errorValidReg := true.B
      }.elsewhen(terminal) {
        currentFinalReg := true.B
      }.elsewhen(!currentValidReg) {
        currentDataReg := physicalData
        currentCountReg := physicalCount
        currentValidReg := true.B
        currentFinalReg := false.B
        byteIndexReg := 0.U
      }.otherwise {
        lookaheadDataReg := physicalData
        lookaheadCountReg := physicalCount
        lookaheadValidReg := true.B
      }
    }

    when(io.out.fire) {
      when(currentLastByte) {
        byteIndexReg := 0.U
        when(currentFinalReg) {
          currentValidReg := false.B
          currentFinalReg := false.B
          firstByteReg := true.B
          doneReg := true.B
        }.otherwise {
          currentDataReg := lookaheadDataReg
          currentCountReg := lookaheadCountReg
          lookaheadValidReg := false.B
          firstByteReg := false.B
        }
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
        firstByteReg := false.B
      }
    }
  }
}

/** Converts AMD encoder count[2:0]/data[31:0] records to scalar bytes. */
final class AmdZstdEncoderOutputAdapter
    extends AmdZstdPhysicalOutputAdapter(
      physicalBytes = 4,
      decoderLayout = false
    )

/** Converts AMD decoder data[63:0]/validMask[7:0] records to scalar bytes. */
final class AmdZstdDecoderOutputAdapter
    extends AmdZstdPhysicalOutputAdapter(
      physicalBytes = 8,
      decoderLayout = true
    )
