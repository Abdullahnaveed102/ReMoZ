/*
 * ReMoZ | zfp | ZfpInt32FileReader
 *
 * - Inputs: cfg (ZfpInt32FileReadCommand), in (LsbBitWord).
 * - Outputs: header (ZfpInt32DecodedHeader), out (ZfpInt32EmbeddedBlock), error
 *   (StreamStatus).
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.coding.LsbBitReservoirReader
import modularhwcomp.protocol._

/**
  * Parses a complete zfp reversible 1D int32 file at the 64-bit boundary.
  *
  * One shared reservoir serves the 64+32 header requests and every later
  * embedded grammar request. This preserves the first record at physical bit
  * 96 without a realignment buffer. The decoded source count is released
  * before any record, then reused to reconstruct exact block tags.
  */
class ZfpInt32FileReader extends Module {
  import ZfpInt32FileFormat.HeaderBits

  private object State extends ChiselEnum {
    val Idle,
        HeaderLowRequest, HeaderLowWait,
        HeaderHighRequest, HeaderHighWait,
        HeaderParse, HeaderOutput,
        BodyConfig, Body = Value
  }

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new ZfpInt32FileReadCommand))
    val in     = Flipped(Decoupled(new LsbBitWord(64)))
    val header = Decoupled(new ZfpInt32DecodedHeader)
    val out    = Decoupled(new ZfpInt32EmbeddedBlock)
    val error  = Valid(StreamStatus())
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val reservoir = withReset(childReset) {
    Module(new LsbBitReservoirReader(64, 64))
  }
  private val headerParser = withReset(childReset) {
    Module(new ZfpHeaderParser)
  }
  private val recordParser = withReset(childReset) {
    Module(new ZfpEmbeddedRecordParser)
  }

  private val stateReg = RegInit(State.Idle)
  val activeReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val headerLowReg = RegInit(0.U(64.W))
  val headerHighReg = RegInit(0.U(32.W))
  val sourceItemCountReg = RegInit(0.U(64.W))

  io.cfg.ready := stateReg === State.Idle && !activeReg
  reservoir.io.in.valid := activeReg && io.in.valid
  reservoir.io.in.bits := io.in.bits
  io.in.ready := activeReg && reservoir.io.in.ready

  reservoir.io.request.valid := false.B
  reservoir.io.request.bits.bitCount := 0.U
  reservoir.io.request.bits.finishFrame := false.B
  reservoir.io.out.ready := false.B

  headerParser.io.in.valid := false.B
  headerParser.io.in.bits.data := Cat(headerHighReg, headerLowReg)
  headerParser.io.in.bits.bitCount := HeaderBits.U
  headerParser.io.in.bits.frameStart := true.B
  headerParser.io.in.bits.frameEnd := false.B
  headerParser.io.out.ready :=
    stateReg === State.HeaderOutput && io.header.ready

  recordParser.io.cfg.valid := stateReg === State.BodyConfig
  recordParser.io.cfg.bits.frameId := frameIdReg
  recordParser.io.cfg.bits.sourceItemCount := sourceItemCountReg
  recordParser.io.request.ready := false.B
  recordParser.io.response.valid := false.B
  recordParser.io.response.bits := reservoir.io.out.bits
  recordParser.io.out.ready := stateReg === State.Body && io.out.ready
  recordParser.io.abort := reservoir.io.error.valid ||
    headerParser.io.error.valid

  io.header.valid :=
    stateReg === State.HeaderOutput && headerParser.io.out.valid
  io.header.bits := headerParser.io.out.bits
  io.out.valid := stateReg === State.Body && recordParser.io.out.valid
  io.out.bits := recordParser.io.out.bits
  io.error.valid := reservoir.io.error.valid ||
    headerParser.io.error.valid || recordParser.io.error.valid
  io.error.bits := MuxCase(StreamStatus.MalformedStream, Seq(
    recordParser.io.error.valid -> recordParser.io.error.bits,
    headerParser.io.error.valid -> headerParser.io.error.bits
  ))

  when(io.cfg.fire) {
    activeReg := true.B
    frameIdReg := io.cfg.bits.frameId
    headerLowReg := 0.U
    headerHighReg := 0.U
    sourceItemCountReg := 0.U
    stateReg := State.HeaderLowRequest
  }

  when(stateReg === State.HeaderLowRequest) {
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 64.U
    when(reservoir.io.request.fire) {
      stateReg := State.HeaderLowWait
    }
  }

  when(stateReg === State.HeaderLowWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      headerLowReg := reservoir.io.out.bits.data
      stateReg := State.HeaderHighRequest
    }
  }

  when(stateReg === State.HeaderHighRequest) {
    reservoir.io.request.valid := true.B
    reservoir.io.request.bits.bitCount := 32.U
    when(reservoir.io.request.fire) {
      stateReg := State.HeaderHighWait
    }
  }

  when(stateReg === State.HeaderHighWait) {
    reservoir.io.out.ready := true.B
    when(reservoir.io.out.fire) {
      headerHighReg := reservoir.io.out.bits.data(31, 0)
      stateReg := State.HeaderParse
    }
  }

  when(stateReg === State.HeaderParse) {
    headerParser.io.in.valid := true.B
    when(headerParser.io.in.fire) {
      stateReg := State.HeaderOutput
    }
  }

  when(io.header.fire) {
    sourceItemCountReg := headerParser.io.out.bits.sourceItemCount
    stateReg := State.BodyConfig
  }

  when(stateReg === State.BodyConfig && recordParser.io.cfg.fire) {
    stateReg := State.Body
  }

  when(stateReg === State.Body) {
    reservoir.io.request.valid := recordParser.io.request.valid
    reservoir.io.request.bits := recordParser.io.request.bits
    recordParser.io.request.ready := reservoir.io.request.ready
    recordParser.io.response.valid := reservoir.io.out.valid
    recordParser.io.response.bits := reservoir.io.out.bits
    reservoir.io.out.ready := recordParser.io.response.ready
  }

  when(io.out.fire && io.out.bits.tag.lastBlock) {
    activeReg := false.B
    frameIdReg := 0.U
    headerLowReg := 0.U
    headerHighReg := 0.U
    sourceItemCountReg := 0.U
    stateReg := State.Idle
  }

  when(io.error.valid) {
    pipelineResetReg := true.B
    activeReg := false.B
    frameIdReg := 0.U
    headerLowReg := 0.U
    headerHighReg := 0.U
    sourceItemCountReg := 0.U
    stateReg := State.Idle
  }
}

object EmitZfpInt32FileReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpInt32FileReader,
    Array("--target-dir", "build/zfp_int32_file_reader")
  )
}
