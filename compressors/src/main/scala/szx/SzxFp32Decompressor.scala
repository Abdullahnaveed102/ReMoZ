/*
 * ReMoZ | szx | SzxFp32Decompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chisel3.util._
import modularhwcomp.families.szx.SzxFp32ResidualDecoder
import modularhwcomp.formats.szx.SzxFp32BlockedStreamParser
import modularhwcomp.protocol._

/**
  * Complete inverse for the selected upstream SZx 1.1 FP32 profile.
  *
  * The exact external parser first validates one entire serial stream and then
  * replays block-order artifacts. Constant summaries expand directly to their
  * stored median; nonconstant summaries configure the upstream residual
  * decoder and feed its canonical per-sample fragments. The parent restores
  * one framed SampleBeat per source sample and does not expose any output for
  * malformed external streams.
  */
class SzxFp32Decompressor(
    val maxFrameSamples: Int = 4096,
    val moduleId: Int = 0x535b
) extends Module {
  require(maxFrameSamples >= 128 && maxFrameSamples <= 4096,
    "SZx FP32 decompressor capacity must be in [128,4096]")
  require(maxFrameSamples % 128 == 0,
    "SZx FP32 decompressor capacity must be a multiple of 128")
  require(moduleId >= 0 && moduleId < (1 << 16),
    "SZx FP32 decompressor moduleId must fit in 16 bits")

  private val BlockSize = 128

  private object State extends ChiselEnum {
    val Idle, AwaitBlock, EmitConstant, ConfigureResidual,
        DecodeResidual, AwaitParserResult, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val parser =
    Module(new SzxFp32BlockedStreamParser(maxFrameSamples))
  private val residual = Module(new SzxFp32ResidualDecoder(BlockSize))

  private val stateReg = RegInit(Idle)
  private val configReg = Reg(new FrameCommand)
  private val parserCfgPendingReg = RegInit(false.B)
  private val blockReg = Reg(new SzxFp32PrecisionSummary)
  private val constantPositionReg = RegInit(0.U(7.W))
  private val outputSamplesReg = RegInit(0.U(64.W))
  private val resultReg = Reg(new FrameResult(1))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  errorValidReg := false.B
  io.cfg.ready := stateReg === Idle && !parserCfgPendingReg

  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits := configReg
  when(parser.io.cfg.fire) {
    parserCfgPendingReg := false.B
    stateReg := AwaitBlock
  }

  parser.io.in <> io.in

  parser.io.block.ready := stateReg === AwaitBlock
  when(parser.io.block.fire) {
    blockReg := parser.io.block.bits
    constantPositionReg := 0.U
    when(parser.io.block.bits.constantBlock) {
      stateReg := EmitConstant
    }.otherwise {
      stateReg := ConfigureResidual
    }
  }

  residual.io.cfg.valid := stateReg === ConfigureResidual
  residual.io.cfg.bits.tag := blockReg.tag
  residual.io.cfg.bits.requiredBits := blockReg.requiredBits
  residual.io.cfg.bits.storedMedianBits := blockReg.storedMedianBits
  when(residual.io.cfg.fire) {
    stateReg := DecodeResidual
  }

  residual.io.in.valid :=
    stateReg === DecodeResidual && parser.io.residual.valid
  residual.io.in.bits := parser.io.residual.bits
  parser.io.residual.ready :=
    stateReg === DecodeResidual && residual.io.in.ready

  io.out.valid := false.B
  io.out.bits := 0.U.asTypeOf(new SampleBeat(1, 32))
  when(stateReg === EmitConstant) {
    io.out.valid := true.B
    io.out.bits.samples(0) := blockReg.storedMedianBits
    io.out.bits.nSamples := 1.U
    io.out.bits.frameStart :=
      blockReg.tag.blockIndex === 0.U && constantPositionReg === 0.U
    io.out.bits.frameEnd := blockReg.tag.lastBlock &&
      constantPositionReg.pad(32) + 1.U === blockReg.tag.itemCount
  }
  when(stateReg === DecodeResidual) {
    io.out.valid := residual.io.out.valid
    io.out.bits.samples(0) := residual.io.out.bits.storedBits
    io.out.bits.nSamples := 1.U
    io.out.bits.frameStart :=
      residual.io.out.bits.tag.blockIndex === 0.U &&
        residual.io.out.bits.position === 0.U
    io.out.bits.frameEnd := residual.io.out.bits.tag.lastBlock &&
      residual.io.out.bits.position.pad(32) + 1.U ===
        residual.io.out.bits.tag.itemCount
  }
  residual.io.out.ready :=
    stateReg === DecodeResidual && io.out.ready

  when(io.out.fire) {
    outputSamplesReg := outputSamplesReg + 1.U
    when(stateReg === EmitConstant) {
      when(constantPositionReg.pad(32) + 1.U === blockReg.tag.itemCount) {
        when(blockReg.tag.lastBlock) {
          stateReg := AwaitParserResult
        }.otherwise {
          stateReg := AwaitBlock
        }
      }.otherwise {
        constantPositionReg := constantPositionReg + 1.U
      }
    }.otherwise {
      when(residual.io.out.bits.position.pad(32) + 1.U ===
          residual.io.out.bits.tag.itemCount) {
        when(residual.io.out.bits.tag.lastBlock) {
          stateReg := AwaitParserResult
        }.otherwise {
          stateReg := AwaitBlock
        }
      }
    }
  }

  private val parserFailure =
    parser.io.result.valid &&
      parser.io.result.bits.status =/= StreamStatus.Success
  parser.io.result.ready :=
    (stateReg === AwaitParserResult || parserFailure) &&
      stateReg =/= Result
  when(parser.io.result.fire) {
    val successful =
      parser.io.result.bits.status === StreamStatus.Success &&
        stateReg === AwaitParserResult &&
        outputSamplesReg === configReg.sourceItemCount
    resultReg.frameId := configReg.frameId
    resultReg.status := Mux(
      successful,
      StreamStatus.Success,
      Mux(
        parser.io.result.bits.status =/= StreamStatus.Success,
        parser.io.result.bits.status,
        StreamStatus.InternalError))
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := parser.io.result.bits.inputItems
    resultReg.outputItems(0) := outputSamplesReg
    resultReg.outputBytes(0) := outputSamplesReg << 2
    resultReg.blockCount := parser.io.result.bits.blockCount
    stateReg := Result
  }

  io.result.valid := stateReg === Result
  io.result.bits := resultReg
  when(io.result.fire) {
    stateReg := Idle
  }

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    outputSamplesReg := 0.U
    parserCfgPendingReg := true.B
  }

  private val childErrorValid =
    parser.io.error.valid || residual.io.cfgError.valid
  private val childErrorStatus = Mux(
    parser.io.error.valid,
    parser.io.error.bits,
    residual.io.cfgError.bits)
  when(childErrorValid) {
    errorValidReg := true.B
    errorStatusReg := childErrorStatus
  }
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= Idle || parserCfgPendingReg || parser.io.busy
}

object EmitSzxFp32Decompressor4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32Decompressor(4096),
    Array("--target-dir", "build/szx_fp32_decompressor_4096")
  )
}
