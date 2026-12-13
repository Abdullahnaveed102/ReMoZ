/*
 * ReMoZ | szp | SzpFp32Header
 *
 * Selected one-thread upstream SZp FP32 header constants.
 * - Definitions: SzpFp32HeaderConstants, SzpFp32HeaderSerializer, SzpFp32HeaderParser.
 */

package modularhwcomp.formats.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Selected one-thread upstream SZp FP32 header constants. */
object SzpFp32HeaderConstants {
  val PrefixBytes: Int = 16
  val BlockSize: Int = 64
}

/**
  * Emits the exact selected upstream SZp FP32 non-random-access prefix.
  *
  * Bytes 0..3 are the absolute error bound in upstream big-endian parameter
  * order, bytes 4..11 are the single-thread zero offset in native LP64
  * little-endian order, and bytes 12..15 are signed q0 in little-endian order.
  * The source extent remains out of band, matching the upstream API.
  */
class SzpFp32HeaderSerializer extends Module {
  private val HeaderBytes = SzpFp32HeaderConstants.PrefixBytes
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpFp32CodecConfig))
    val first = Flipped(Decoupled(new CodeBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
  })

  private val cfgReg = Reg(new SzpFp32CodecConfig)
  private val firstReg = Reg(UInt(32.W))
  private val cfgValidReg = RegInit(false.B)
  private val firstValidReg = RegInit(false.B)
  private val emitReg = RegInit(false.B)
  private val indexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))

  private val byte = WireDefault(0.U(8.W))
  switch(indexReg) {
    is(0.U) { byte := cfgReg.errorBoundBits(31, 24) }
    is(1.U) { byte := cfgReg.errorBoundBits(23, 16) }
    is(2.U) { byte := cfgReg.errorBoundBits(15, 8) }
    is(3.U) { byte := cfgReg.errorBoundBits(7, 0) }
    is(12.U) { byte := firstReg(7, 0) }
    is(13.U) { byte := firstReg(15, 8) }
    is(14.U) { byte := firstReg(23, 16) }
    is(15.U) { byte := firstReg(31, 24) }
  }

  io.cfg.ready := !cfgValidReg && !emitReg
  io.first.ready := !firstValidReg && !emitReg
  io.out.valid := emitReg
  io.out.bits.data := byte
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := indexReg === 0.U
  io.out.bits.frameEnd := indexReg === (HeaderBytes - 1).U &&
    cfgReg.frame.sourceItemCount === 1.U
  io.done := io.out.fire && indexReg === (HeaderBytes - 1).U

  when(io.cfg.fire) {
    assert(io.cfg.bits.frame.sourceItemCount >= 1.U)
    assert(io.cfg.bits.frame.elementBits === 32.U)
    val bound = io.cfg.bits.errorBoundBits
    assert(!bound(31) && bound(30, 23) =/= 255.U && bound(30, 0).orR,
      "upstream SZp FP32 header requires a positive finite nonzero bound")
    cfgReg := io.cfg.bits
    cfgValidReg := true.B
  }
  when(io.first.fire) {
    assert(io.first.bits.nCodes === 1.U && io.first.bits.frameStart)
    firstReg := io.first.bits.codes(0)
    firstValidReg := true.B
  }
  when(!emitReg && cfgValidReg && firstValidReg) {
    emitReg := true.B
    indexReg := 0.U
  }
  when(io.out.fire) {
    when(indexReg === (HeaderBytes - 1).U) {
      emitReg := false.B
      cfgValidReg := false.B
      firstValidReg := false.B
      indexReg := 0.U
    }.otherwise {
      indexReg := indexReg + 1.U
    }
  }
}

/**
  * Count-driven validating inverse of [[SzpFp32HeaderSerializer]].
  *
  * It rejects noncanonical thread offsets, invalid bounds, dirty markers, and
  * malformed one-byte beats before publishing the bound and signed q0.
  */
class SzpFp32HeaderParser extends Module {
  private val HeaderBytes = SzpFp32HeaderConstants.PrefixBytes
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpHeaderParseConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SzpFp32DecodedHeader)
    val error = Valid(StreamStatus())
  })

  private val configuredReg = RegInit(false.B)
  private val sourceCountReg = Reg(UInt(64.W))
  private val indexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  private val boundReg = RegInit(0.U(32.W))
  private val firstReg = RegInit(0.U(32.W))
  private val resultReg = Reg(new SzpFp32DecodedHeader)
  private val resultValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val inputByte = io.in.bits.data(7, 0)
  private val completedBound = boundReg | inputByte
  private val completedFirst = firstReg | (inputByte << 24)
  private val finalByte = indexReg === (HeaderBytes - 1).U
  private val markersWrong =
    io.in.bits.frameStart =/= (indexReg === 0.U) ||
      io.in.bits.frameEnd =/= (finalByte && sourceCountReg === 1.U)
  private val boundInvalid = indexReg === 3.U &&
    (completedBound(31) || completedBound(30, 23) === 255.U ||
      !completedBound(30, 0).orR)
  private val offsetInvalid = indexReg >= 4.U && indexReg <= 11.U &&
    inputByte =/= 0.U
  private val malformed = io.in.bits.nBytes =/= 1.U || markersWrong ||
    boundInvalid || offsetInvalid

  io.cfg.ready := !configuredReg && !resultValidReg
  io.in.ready := configuredReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  when(io.cfg.fire) {
    assert(io.cfg.bits.sourceItemCount >= 1.U)
    configuredReg := true.B
    sourceCountReg := io.cfg.bits.sourceItemCount
    indexReg := 0.U
    boundReg := 0.U
    firstReg := 0.U
  }
  when(io.out.fire) {
    resultValidReg := false.B
    configuredReg := false.B
  }
  when(io.in.fire) {
    when(malformed) {
      configuredReg := false.B
      resultValidReg := false.B
      errorValidReg := true.B
      indexReg := 0.U
    }.otherwise {
      switch(indexReg) {
        is(0.U) { boundReg := inputByte << 24 }
        is(1.U) { boundReg := boundReg | (inputByte << 16) }
        is(2.U) { boundReg := boundReg | (inputByte << 8) }
        is(3.U) { boundReg := completedBound }
        is(12.U) { firstReg := inputByte }
        is(13.U) { firstReg := firstReg | (inputByte << 8) }
        is(14.U) { firstReg := firstReg | (inputByte << 16) }
        is(15.U) { firstReg := completedFirst }
      }
      when(finalByte) {
        resultReg.errorBoundBits := boundReg
        resultReg.firstQuantBits := completedFirst
        resultValidReg := true.B
        indexReg := 0.U
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitSzpFp32HeaderSerializer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32HeaderSerializer,
    Array("--target-dir", "build/szp_fp32_header_serializer"))
}

object EmitSzpFp32HeaderParser extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpFp32HeaderParser,
    Array("--target-dir", "build/szp_fp32_header_parser"))
}
