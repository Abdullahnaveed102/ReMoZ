/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadByteDecoder16x16
 *
 * - Inputs: config, treeBytes, entropyBytes, unpredictableBytes.
 * - Outputs: out (SampleBeat), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.FixedInt32LittleEndianParser
import modularhwcomp.protocol.{ByteBeat, SampleBeat, StreamStatus}

/**
  * Byte-complete HPEZ project-payload inverse below the container header.
  *
  * Tree, entropy, and unpredictable sections all enter as scalar bytes. The
  * existing connected HPEZ inverse handles tree/Huffman/prediction semantics,
  * while the reusable counted little-endian parser reconstructs exact FP32 raw
  * side patterns. The parent contributes only atomic configuration, the narrow
  * bare-word-to-side-value wiring, and common child fault reset.
  */
class HpezFp32EntropyPayloadByteDecoder16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new HpezFp32EntropyPayloadDecodeConfig16x16))
    val treeBytes = Flipped(Decoupled(new ByteBeat(1)))
    val entropyBytes = Flipped(Decoupled(new ByteBeat(1)))
    val unpredictableBytes = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val payload = withReset(childReset) {
    Module(new HpezFp32EntropyPayloadDecoder16x16)
  }
  private val sideParser = withReset(childReset) {
    Module(new FixedInt32LittleEndianParser(maxItems = 256))
  }

  payload.io.config.bits := io.config.bits
  sideParser.io.cfg.bits.frameId := io.config.bits.frameId
  sideParser.io.cfg.bits.itemCount := io.config.bits.unpredictableCount
  payload.io.config.valid := io.config.valid && sideParser.io.cfg.ready
  sideParser.io.cfg.valid := io.config.valid && payload.io.config.ready
  io.config.ready := payload.io.config.ready && sideParser.io.cfg.ready

  payload.io.treeBytes <> io.treeBytes
  payload.io.entropyBytes <> io.entropyBytes
  sideParser.io.in <> io.unpredictableBytes
  payload.io.unpredictable.valid := sideParser.io.out.valid
  payload.io.unpredictable.bits.data := sideParser.io.out.bits
  sideParser.io.out.ready := payload.io.unpredictable.ready
  io.out <> payload.io.out

  private val childErrors = Seq(payload.io.error, sideParser.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := childError
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  abortChildrenReg := childError
  io.busy := payload.io.busy || sideParser.io.busy || abortChildrenReg
}

object EmitHpezFp32EntropyPayloadByteDecoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyPayloadByteDecoder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_payload_byte_decoder16x16"))
}
