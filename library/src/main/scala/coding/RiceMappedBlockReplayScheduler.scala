/*
 * ReMoZ | coding | RiceMappedBlockReplayScheduler
 *
 * Reuses one retained reference-plus-mapped block for CCSDS/Rice analysis and selected
 * payload generation.
 * - RTL emitter: EmitRiceMappedBlockReplaySchedulerUInt16B64K13.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Reuses one retained reference-plus-mapped block for CCSDS/Rice analysis and
  * selected payload generation.
  *
  * A successful artifact descriptor first drives the exact raw-versus-Rice
  * cost analyzer: the scalar reference is emitted locally, then every mapped
  * residual is fetched through the sole addressed read port. After the result
  * is accepted, one formatter configuration is published. Raw selection
  * replays the residuals once. Rice selection replays them twice through one
  * shared [[RiceMappedValueSplitter]], exposing all quotients before all
  * remainders to match the constrained Basic block grammar.
  *
  * Completion means the selected final source-code beat was accepted. It does
  * not release the physical store and does not claim that downstream unary,
  * remainder, formatter, or byte-packer state has drained. The enclosing
  * parent owns that final retirement and exact full-tag release.
  */
class RiceMappedBlockReplayScheduler(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63,
    val maxK: Int = 13,
    val optionIdBits: Int = 4,
    val frameIdBits: Int = 16
) extends Module {
  RiceFieldWidths.requireParameters(sampleBits, maxCodes, maxK, frameIdBits)
  require(frameIdBits == 16,
    "BlockTag-backed Rice replay currently requires frameIdBits=16")
  RiceRawBlockOptionCostWidths.requireParameters(
    sampleBits, maxCodes + 1, maxK, optionIdBits)

  private val AddressBits = MappedBlockArtifactWidths.addressBits(maxCodes)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new MappedBlockArtifactDescriptor(sampleBits, maxCodes)))
    val read = Decoupled(new MappedBlockArtifactReadRequest(maxCodes))
    val readIn = Flipped(Decoupled(
      new MappedBlockArtifactReadResponse(sampleBits, maxCodes)))

    val decision = Decoupled(new RiceRawBlockOptionCostResult(
      sampleBits, maxCodes + 1, maxK, optionIdBits))
    val formatCfg = Decoupled(new CcsdsBasicBlockFormatConfig(
      sampleBits, maxCodes, maxK, frameIdBits))
    val unaryCfg = Decoupled(new RiceFieldFrameConfig(
      sampleBits, maxCodes, maxK, frameIdBits))
    val remainderCfg = Decoupled(new RiceFieldFrameConfig(
      sampleBits, maxCodes, maxK, frameIdBits))
    val raw = Decoupled(new CodeBeat(1, sampleBits))
    val quotient = Decoupled(new CodeBeat(1, sampleBits))
    val remainder = Decoupled(new CodeBeat(1, sampleBits))

    val complete = Valid(new RiceMappedBlockReplayCompletion(frameIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val analyzer = withReset(childReset) {
    Module(new RiceRawBlockOptionCostAnalyzer(
      sampleBits, maxCodes + 1, maxK, optionIdBits))
  }
  private val splitter = withReset(childReset) {
    Module(new RiceMappedValueSplitter(
      sampleBits, maxCodes, maxK, frameIdBits))
  }

  private object State extends ChiselEnum {
    val idle,
        analyzeReference,
        analyzeRequest,
        analyzeResponse,
        awaitDecision,
        formatConfig,
        rawRequest,
        rawResponse,
        quotientConfig,
        quotientRequest,
        quotientResponse,
        quotientDrain,
        remainderConfig,
        remainderRequest,
        remainderResponse,
        remainderDrain = Value
  }

  private val stateReg = RegInit(State.idle)
  private val descriptorReg =
    Reg(new MappedBlockArtifactDescriptor(sampleBits, maxCodes))
  private val decisionReg = Reg(new RiceRawBlockOptionCostResult(
    sampleBits, maxCodes + 1, maxK, optionIdBits))
  private val readPositionReg = RegInit(0.U(AddressBits.W))
  private val formatCfgAcceptedReg = RegInit(false.B)
  private val unaryCfgAcceptedReg = RegInit(false.B)
  private val remainderCfgAcceptedReg = RegInit(false.B)

  private val completeValidReg = RegInit(false.B)
  private val completeReg =
    Reg(new RiceMappedBlockReplayCompletion(frameIdBits))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  abortChildrenReg := false.B
  completeValidReg := false.B
  errorValidReg := false.B

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private def responseMatches: Bool =
    tagsMatch(io.readIn.bits.tag, descriptorReg.tag) &&
      io.readIn.bits.position === readPositionReg

  private def abort(status: StreamStatus.Type): Unit = {
    stateReg := State.idle
    readPositionReg := 0.U
    abortChildrenReg := true.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  private def finish(): Unit = {
    completeReg.frameId := descriptorReg.tag.frameId
    completeReg.blockIndex := descriptorReg.tag.blockIndex
    completeReg.raw := decisionReg.selectedRaw
    completeReg.k := decisionReg.selectedK.pad(5)
    completeValidReg := true.B
    stateReg := State.idle
    readPositionReg := 0.U
  }

  private val requestState = stateReg === State.analyzeRequest ||
    stateReg === State.rawRequest ||
    stateReg === State.quotientRequest ||
    stateReg === State.remainderRequest

  io.descriptor.ready := stateReg === State.idle
  io.read.valid := requestState
  io.read.bits.tag := descriptorReg.tag
  io.read.bits.position := readPositionReg

  analyzer.io.in.valid := false.B
  analyzer.io.in.bits.codes(0) := 0.U
  analyzer.io.in.bits.nCodes := 0.U
  analyzer.io.in.bits.frameStart := false.B
  analyzer.io.in.bits.frameEnd := false.B
  analyzer.io.out.ready := false.B

  splitter.io.cfg.valid := false.B
  splitter.io.cfg.bits.frameId := descriptorReg.tag.frameId
  splitter.io.cfg.bits.codeCount := descriptorReg.mappedCount
  splitter.io.cfg.bits.k := decisionReg.selectedK
  splitter.io.in.valid := false.B
  splitter.io.in.bits.codes(0) := 0.U
  splitter.io.in.bits.nCodes := 0.U
  splitter.io.in.bits.frameStart := false.B
  splitter.io.in.bits.frameEnd := false.B
  splitter.io.quotient.ready := false.B
  splitter.io.remainder.ready := false.B

  io.decision.valid := stateReg === State.awaitDecision &&
    analyzer.io.out.valid
  io.decision.bits := analyzer.io.out.bits
  when(stateReg === State.awaitDecision) {
    analyzer.io.out.ready := io.decision.ready
  }

  io.formatCfg.valid := stateReg === State.formatConfig &&
    !formatCfgAcceptedReg
  io.formatCfg.bits.frameId := descriptorReg.tag.frameId
  io.formatCfg.bits.codeCount := descriptorReg.mappedCount
  io.formatCfg.bits.raw := decisionReg.selectedRaw
  io.formatCfg.bits.k := decisionReg.selectedK
  io.formatCfg.bits.reference := descriptorReg.reference
  io.unaryCfg.valid := stateReg === State.formatConfig &&
    !decisionReg.selectedRaw && !unaryCfgAcceptedReg
  io.unaryCfg.bits.frameId := descriptorReg.tag.frameId
  io.unaryCfg.bits.codeCount := descriptorReg.mappedCount
  io.unaryCfg.bits.k := decisionReg.selectedK
  io.remainderCfg.valid := stateReg === State.formatConfig &&
    !decisionReg.selectedRaw && !remainderCfgAcceptedReg
  io.remainderCfg.bits := io.unaryCfg.bits

  io.raw.valid := false.B
  io.raw.bits.codes(0) := io.readIn.bits.mappedValue
  io.raw.bits.nCodes := 1.U
  io.raw.bits.frameStart := readPositionReg === 0.U
  io.raw.bits.frameEnd :=
    readPositionReg + 1.U === descriptorReg.mappedCount

  private val quotientPhase = stateReg === State.quotientResponse ||
    stateReg === State.quotientDrain
  private val remainderPhase = stateReg === State.remainderResponse ||
    stateReg === State.remainderDrain
  io.quotient.valid := quotientPhase && splitter.io.quotient.valid
  io.quotient.bits := splitter.io.quotient.bits
  io.remainder.valid := remainderPhase && splitter.io.remainder.valid
  io.remainder.bits := splitter.io.remainder.bits
  splitter.io.quotient.ready := Mux(
    quotientPhase, io.quotient.ready,
    Mux(remainderPhase, true.B, false.B))
  splitter.io.remainder.ready := Mux(
    remainderPhase, io.remainder.ready,
    Mux(quotientPhase, true.B, false.B))

  io.readIn.ready := false.B
  when(stateReg === State.analyzeResponse) {
    io.readIn.ready := Mux(responseMatches, analyzer.io.in.ready, true.B)
    analyzer.io.in.valid := io.readIn.valid && responseMatches
    analyzer.io.in.bits.codes(0) := io.readIn.bits.mappedValue
    analyzer.io.in.bits.nCodes := 1.U
    analyzer.io.in.bits.frameStart := false.B
    analyzer.io.in.bits.frameEnd :=
      readPositionReg + 1.U === descriptorReg.mappedCount
  }
  when(stateReg === State.rawResponse) {
    io.readIn.ready := Mux(responseMatches, io.raw.ready, true.B)
    io.raw.valid := io.readIn.valid && responseMatches
  }
  when(stateReg === State.quotientResponse ||
      stateReg === State.remainderResponse) {
    io.readIn.ready := Mux(responseMatches, splitter.io.in.ready, true.B)
    splitter.io.in.valid := io.readIn.valid && responseMatches
    splitter.io.in.bits.codes(0) := io.readIn.bits.mappedValue
    splitter.io.in.bits.nCodes := 1.U
    splitter.io.in.bits.frameStart := readPositionReg === 0.U
    splitter.io.in.bits.frameEnd :=
      readPositionReg + 1.U === descriptorReg.mappedCount
  }

  io.complete.valid := completeValidReg
  io.complete.bits := completeReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle

  when(io.descriptor.fire) {
    val invalid = !io.descriptor.bits.artifactAvailable ||
      io.descriptor.bits.selectionStatus =/= StreamStatus.Success ||
      io.descriptor.bits.mappedCount === 0.U ||
      io.descriptor.bits.mappedCount > maxCodes.U ||
      io.descriptor.bits.tag.itemCount =/=
        io.descriptor.bits.mappedCount.pad(32) + 1.U
    when(invalid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      descriptorReg := io.descriptor.bits
      readPositionReg := 0.U
      stateReg := State.analyzeReference
    }
  }

  when(stateReg === State.analyzeReference) {
    analyzer.io.in.valid := true.B
    analyzer.io.in.bits.codes(0) := descriptorReg.reference
    analyzer.io.in.bits.nCodes := 1.U
    analyzer.io.in.bits.frameStart := true.B
    analyzer.io.in.bits.frameEnd := false.B
    when(analyzer.io.in.fire) {
      readPositionReg := 0.U
      stateReg := State.analyzeRequest
    }
  }

  when(requestState && io.read.fire) {
    when(stateReg === State.analyzeRequest) {
      stateReg := State.analyzeResponse
    }.elsewhen(stateReg === State.rawRequest) {
      stateReg := State.rawResponse
    }.elsewhen(stateReg === State.quotientRequest) {
      stateReg := State.quotientResponse
    }.elsewhen(stateReg === State.remainderRequest) {
      stateReg := State.remainderResponse
    }.otherwise {
      stateReg := State.idle
    }
  }

  private val readResponseState = stateReg === State.analyzeResponse ||
    stateReg === State.rawResponse ||
    stateReg === State.quotientResponse ||
    stateReg === State.remainderResponse
  when(readResponseState && io.readIn.fire && !responseMatches) {
    abort(StreamStatus.ProtocolViolation)
  }

  when(stateReg === State.analyzeResponse &&
      io.readIn.fire && responseMatches) {
    when(readPositionReg + 1.U === descriptorReg.mappedCount) {
      stateReg := State.awaitDecision
    }.otherwise {
      readPositionReg := readPositionReg + 1.U
      stateReg := State.analyzeRequest
    }
  }

  when(io.decision.fire) {
    decisionReg := analyzer.io.out.bits
    formatCfgAcceptedReg := false.B
    unaryCfgAcceptedReg := false.B
    remainderCfgAcceptedReg := false.B
    stateReg := State.formatConfig
  }

  when(stateReg === State.formatConfig) {
    when(io.formatCfg.fire) {
      formatCfgAcceptedReg := true.B
    }
    when(io.unaryCfg.fire) {
      unaryCfgAcceptedReg := true.B
    }
    when(io.remainderCfg.fire) {
      remainderCfgAcceptedReg := true.B
    }
    val formatterReady = formatCfgAcceptedReg || io.formatCfg.fire
    val unaryReady = unaryCfgAcceptedReg || io.unaryCfg.fire
    val remainderReady = remainderCfgAcceptedReg || io.remainderCfg.fire
    val configurationComplete = formatterReady &&
      (decisionReg.selectedRaw || (unaryReady && remainderReady))
    when(configurationComplete) {
      readPositionReg := 0.U
      stateReg := Mux(
        decisionReg.selectedRaw, State.rawRequest, State.quotientConfig)
    }
  }

  when(stateReg === State.rawResponse &&
      io.readIn.fire && responseMatches) {
    when(readPositionReg + 1.U === descriptorReg.mappedCount) {
      finish()
    }.otherwise {
      readPositionReg := readPositionReg + 1.U
      stateReg := State.rawRequest
    }
  }

  when(stateReg === State.quotientConfig ||
      stateReg === State.remainderConfig) {
    splitter.io.cfg.valid := true.B
    when(splitter.io.cfg.fire) {
      readPositionReg := 0.U
      stateReg := Mux(
        stateReg === State.quotientConfig,
        State.quotientRequest,
        State.remainderRequest)
    }
  }

  when(stateReg === State.quotientResponse &&
      io.readIn.fire && responseMatches) {
    when(readPositionReg + 1.U === descriptorReg.mappedCount) {
      stateReg := State.quotientDrain
    }.otherwise {
      readPositionReg := readPositionReg + 1.U
      stateReg := State.quotientRequest
    }
  }
  when(stateReg === State.quotientDrain &&
      io.quotient.fire && io.quotient.bits.frameEnd) {
    stateReg := State.remainderConfig
  }

  when(stateReg === State.remainderResponse &&
      io.readIn.fire && responseMatches) {
    when(readPositionReg + 1.U === descriptorReg.mappedCount) {
      stateReg := State.remainderDrain
    }.otherwise {
      readPositionReg := readPositionReg + 1.U
      stateReg := State.remainderRequest
    }
  }
  when(stateReg === State.remainderDrain &&
      io.remainder.fire && io.remainder.bits.frameEnd) {
    finish()
  }

  when(analyzer.io.error.valid) {
    abort(analyzer.io.error.bits)
  }
  when(splitter.io.error.valid) {
    abort(splitter.io.error.bits)
  }
}

/** Emits the selected CCSDS UInt16, 64-sample replay scheduler. */
object EmitRiceMappedBlockReplaySchedulerUInt16B64K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceMappedBlockReplayScheduler(16, 63, 13, 4, 16),
    Array(
      "--target-dir",
      "build/rice_mapped_block_replay_scheduler_uint16_b64_k13"))
}
