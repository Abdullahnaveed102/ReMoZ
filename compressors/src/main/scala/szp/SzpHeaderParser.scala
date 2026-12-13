/*
 * ReMoZ | szp | SzpHeaderParser
 *
 * - Inputs: cfg (SzpHeaderParseConfig), in (ByteBeat).
 * - Outputs: out (SzpDecodedHeader), error (StreamStatus).
 */

package modularhwcomp.formats.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Parses and validates the count-external 14-byte project-local SZp header. */
class SzpHeaderParser(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(Seq(16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpHeaderParseConfig))
    val in    = Flipped(Decoupled(new ByteBeat(1)))
    val out   = Decoupled(new SzpDecodedHeader(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val sourceCountReg = RegInit(0.U(64.W))
  val indexReg       = RegInit(0.U(log2Ceil(SzpConstants.HeaderBytes).W))
  val blockSizeReg   = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val numerReg       = RegInit(0.U(32.W))
  val denomReg       = RegInit(0.U(32.W))
  val firstReg       = RegInit(0.U(32.W))
  val outReg         = Reg(new SzpDecodedHeader(maxBlockSize))
  val outValidReg    = RegInit(false.B)
  val errorValidReg  = RegInit(false.B)

  val byte = io.in.bits.data(7, 0)
  val completedNumer = numerReg | (byte.asUInt << 24)
  val completedDenom = denomReg | (byte.asUInt << 24)
  val completedFirst = firstReg | (byte.asUInt << 24)
  val finalByte = indexReg === (SzpConstants.HeaderBytes - 1).U
  val wrongMarkers = io.in.bits.frameStart =/= (indexReg === 0.U) ||
    io.in.bits.frameEnd =/= (finalByte && sourceCountReg === 1.U)
  val badField = (indexReg === 0.U && byte =/= sampleBits.U) ||
    (indexReg === 1.U && (byte === 0.U || byte > maxBlockSize.U)) ||
    (indexReg === 5.U && completedNumer === 0.U) ||
    (indexReg === 9.U && completedDenom === 0.U) ||
    (indexReg === 13.U && completedFirst(31))
  val malformed = io.in.bits.nBytes =/= 1.U || wrongMarkers || badField

  io.cfg.ready   := !configuredReg && !outValidReg
  io.in.ready    := configuredReg && !outValidReg
  io.out.valid   := outValidReg
  io.out.bits    := outReg
  io.error.valid := errorValidReg
  io.error.bits  := StreamStatus.MalformedStream
  errorValidReg  := false.B

  when(io.cfg.fire) {
    assert(io.cfg.bits.sourceItemCount >= 1.U,
      "SzpHeaderParser: the local format requires at least q0")
    configuredReg := true.B
    sourceCountReg := io.cfg.bits.sourceItemCount
    indexReg := 0.U
    numerReg := 0.U
    denomReg := 0.U
    firstReg := 0.U
  }

  when(io.out.fire) {
    outValidReg    := false.B
    configuredReg  := false.B
    sourceCountReg := 0.U
  }

  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      outValidReg   := false.B
      errorValidReg := true.B
      indexReg      := 0.U
    }.otherwise {
      when(indexReg === 1.U) { blockSizeReg := byte }
      when(indexReg >= 2.U && indexReg <= 5.U) {
        numerReg := numerReg | (byte.asUInt << ((indexReg - 2.U) << 3))
      }
      when(indexReg >= 6.U && indexReg <= 9.U) {
        denomReg := denomReg | (byte.asUInt << ((indexReg - 6.U) << 3))
      }
      when(indexReg >= 10.U && indexReg <= 13.U) {
        firstReg := firstReg | (byte.asUInt << ((indexReg - 10.U) << 3))
      }

      when(finalByte) {
        outReg.elementBits := sampleBits.U
        outReg.blockSize   := blockSizeReg
        outReg.errNumer    := numerReg
        outReg.errDenom    := denomReg
        outReg.firstQuant  := completedFirst
        outValidReg        := true.B
        indexReg           := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitSzpHeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpHeaderParser(32, 64),
    Array("--target-dir", "build/szp_header_parser")
  )
}
