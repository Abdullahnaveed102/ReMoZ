/*
 * ReMoZ | lz4 | Lz4BlockSerializer
 *
 * - Input: in (Lz4Sequence).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes semantic sequences into the standard raw LZ4 block format.
  *
  * It emits the token nibbles, canonical base-255 length extensions, literal
  * bytes, and little-endian 16-bit offset. The output is a byte stream so this
  * module can feed either the project `L4I1` wrapper or another LZ4 container.
  */
class Lz4BlockSerializer(val maxLiteralBytes: Int = 64) extends Module {
  require(maxLiteralBytes >= 1)

  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new Lz4Sequence(maxLiteralBytes)))
    val out   = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sToken :: sLiteralExtension :: sLiterals :: sOffsetLow :: sOffsetHigh :: sMatchExtension :: Nil = Enum(7)
  val stateReg = RegInit(sIdle)

  val sequenceReg     = Reg(new Lz4Sequence(maxLiteralBytes))
  val literalIndexReg =
    RegInit(0.U(log2Ceil(maxLiteralBytes + 1).W))
  val extensionReg    = RegInit(0.U(32.W))
  val frameActiveReg  = RegInit(false.B)
  val errorValidReg   = RegInit(false.B)
  val errorBitsReg    = RegInit(StreamStatus.Success)

  val literalNibble = Mux(
    sequenceReg.literalLength < 15.U,
    sequenceReg.literalLength,
    15.U
  )
  val matchCode = sequenceReg.matchLength - 4.U
  val matchNibble = Mux(matchCode < 15.U, matchCode, 15.U)
  val tokenByte = Cat(
    literalNibble(3, 0),
    Mux(sequenceReg.hasMatch, matchNibble(3, 0), 0.U(4.W))
  )
  val literalByte =
    (sequenceReg.literalData >> (literalIndexReg << 3))(7, 0)
  val extensionByte = Mux(extensionReg >= 255.U, 255.U, extensionReg(7, 0))

  val outputByte = MuxLookup(stateReg, 0.U, Seq(
    sToken            -> tokenByte,
    sLiteralExtension -> extensionByte,
    sLiterals         -> literalByte,
    sOffsetLow        -> sequenceReg.offset(7, 0),
    sOffsetHigh       -> sequenceReg.offset(15, 8),
    sMatchExtension   -> extensionByte
  ))
  val finalLiteralByte = stateReg === sLiterals &&
    literalIndexReg === sequenceReg.literalLength - 1.U
  val finalByte = (stateReg === sToken &&
      sequenceReg.literalLength === 0.U && !sequenceReg.hasMatch) ||
    (finalLiteralByte && !sequenceReg.hasMatch) ||
    (stateReg === sOffsetHigh && matchCode < 15.U) ||
    (stateReg === sMatchExtension && extensionReg < 255.U)

  io.in.ready := stateReg === sIdle
  io.out.valid := stateReg =/= sIdle
  io.out.bits.data       := outputByte
  io.out.bits.nBytes     := 1.U
  io.out.bits.frameStart := stateReg === sToken && sequenceReg.frameStart
  io.out.bits.frameEnd   := finalByte && sequenceReg.frameEnd
  io.error.valid := errorValidReg
  io.error.bits  := errorBitsReg

  errorValidReg := false.B

  when(io.in.fire) {
    val literalPaddingInvalid = (0 until maxLiteralBytes).map { index =>
      index.U >= io.in.bits.literalLength &&
        io.in.bits.literalData(8 * index + 7, 8 * index).orR
    }.reduce(_ || _)
    val matchInvalid = Mux(
      io.in.bits.hasMatch,
      io.in.bits.offset === 0.U || io.in.bits.matchLength < 4.U,
      io.in.bits.offset =/= 0.U || io.in.bits.matchLength =/= 0.U
    )
    val nonterminalLiteralOnly = !io.in.bits.hasMatch && !io.in.bits.frameEnd
    val markerInvalid = io.in.bits.frameStart =/= !frameActiveReg
    val invalid = io.in.bits.literalLength > maxLiteralBytes.U ||
      literalPaddingInvalid || matchInvalid ||
      nonterminalLiteralOnly || markerInvalid

    when(invalid) {
      errorValidReg := true.B
      errorBitsReg  := Mux(
        markerInvalid || nonterminalLiteralOnly,
        StreamStatus.ProtocolViolation,
        StreamStatus.MalformedStream
      )
      frameActiveReg := false.B
    }.otherwise {
      sequenceReg     := io.in.bits
      literalIndexReg := 0.U
      extensionReg    := 0.U
      frameActiveReg  := true.B
      stateReg        := sToken
    }
  }

  when(io.out.fire) {
    switch(stateReg) {
      is(sToken) {
        when(sequenceReg.literalLength >= 15.U) {
          extensionReg := sequenceReg.literalLength - 15.U
          stateReg     := sLiteralExtension
        }.elsewhen(sequenceReg.literalLength =/= 0.U) {
          stateReg := sLiterals
        }.elsewhen(sequenceReg.hasMatch) {
          stateReg := sOffsetLow
        }.otherwise {
          stateReg       := sIdle
          frameActiveReg := false.B
        }
      }

      is(sLiteralExtension) {
        when(extensionReg >= 255.U) {
          extensionReg := extensionReg - 255.U
        }.otherwise {
          literalIndexReg := 0.U
          when(sequenceReg.literalLength =/= 0.U) {
            stateReg := sLiterals
          }.elsewhen(sequenceReg.hasMatch) {
            stateReg := sOffsetLow
          }.otherwise {
            stateReg       := sIdle
            frameActiveReg := false.B
          }
        }
      }

      is(sLiterals) {
        when(finalLiteralByte) {
          literalIndexReg := 0.U
          when(sequenceReg.hasMatch) {
            stateReg := sOffsetLow
          }.otherwise {
            stateReg := sIdle
            when(sequenceReg.frameEnd) {
              frameActiveReg := false.B
            }
          }
        }.otherwise {
          literalIndexReg := literalIndexReg + 1.U
        }
      }

      is(sOffsetLow) {
        stateReg := sOffsetHigh
      }

      is(sOffsetHigh) {
        when(matchCode >= 15.U) {
          extensionReg := matchCode - 15.U
          stateReg     := sMatchExtension
        }.otherwise {
          stateReg := sIdle
          when(sequenceReg.frameEnd) {
            frameActiveReg := false.B
          }
        }
      }

      is(sMatchExtension) {
        when(extensionReg >= 255.U) {
          extensionReg := extensionReg - 255.U
        }.otherwise {
          stateReg := sIdle
          when(sequenceReg.frameEnd) {
            frameActiveReg := false.B
          }
        }
      }
    }
  }
}

object EmitLz4BlockSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4BlockSerializer(64),
    Array("--target-dir", "build/lz4_block_serializer")
  )
}
