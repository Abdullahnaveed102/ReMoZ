/*
 * ReMoZ | hpez | HpezFp32PredictiveFrontEnd16x16
 *
 * - Inputs: config (HpezFp32FrontEndConfig16x16), in (SampleBeat).
 * - Outputs: out (HpezFp32EncodedSample16x16), error (StreamStatus).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.blocking.{
  AddressedStencilContextGatherer,
  StencilContextGatherResult
}
import modularhwcomp.protocol.{
  IndexLevelScheduleCommand,
  SampleBeat,
  StreamStatus
}
import modularhwcomp.storage.FramedAddressedScratchpad

/** Locked HPEZ Q2 front-end configuration with exact binary64 level bounds. */
final class HpezFp32FrontEndConfig16x16 extends Bundle {
  val frameId = UInt(16.W)
  // Lane zero is level 1; lane three is level 4.
  val levelErrorBoundBits = Vec(4, UInt(64.W))
}

/** One address-qualified HPEZ quantization record in algorithm order. */
final class HpezFp32EncodedSample16x16 extends Bundle {
  val frameId = UInt(16.W)
  val ordinal = UInt(8.W)
  val address = UInt(8.W)
  val level = UInt(3.W)
  val quantIndex = UInt(16.W)
  val reconstructedBits = UInt(32.W)
  val unpredictable = Bool()
  val unpredictableBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Stateful reference HPEZ/QoZ 2.0 Q2 predictive front end for one 16x16 tile.
  *
  * The family controller contributes only the fixed HPEZ anchor rule, level
  * transitions, and wiring between independently contracted services. A generic
  * framed scratchpad owns the original/reconstructed FP32 state; a generic
  * addressed gatherer fetches each destination and ordered stencil; the HPEZ
  * family traversal and formula selector drive a generic rational arithmetic
  * kernel; and the HPEZ quantizer composes generic mixed-precision primitives.
  * Every reconstruction is written before the next visit can read it.
  *
  * The output contains the raw address-zero anchor followed by all 255 official
  * Q2 visits. Exact per-level binary64 bounds are supplied as locked metadata,
  * allowing upstream CPU selection/autotuning without duplicating it in this
  * datapath. This module ends at quantization records; Huffman, unpredictable
  * side storage, Zstd, and project-container serialization remain later stages.
  */
class HpezFp32PredictiveFrontEnd16x16 extends Module {
  private object State extends ChiselEnum {
    val Idle, Loading, PublishAnchor, StartTraversal, CaptureVisit,
        ConfigureLevel, SendGather, WaitGather, SendPredictor,
        WaitQuantizer, WriteReconstructed, PublishVisit, ReleaseStore = Value
  }
  import State._

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new HpezFp32EncodedSample16x16)
    val error = Valid(StreamStatus())
  })

  private val store = Module(new FramedAddressedScratchpad(
    capacity = 256, dataWidth = 32, useExplicitBlockRam = true))
  private val traversal = Module(new HpezFp32Traversal16x16)
  private val gather = Module(new AddressedStencilContextGatherer(
    scheduleLength = 255,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4,
    dataWidth = 32))
  private val predictor = Module(new HpezBinary32InterpolationPredictor)
  private val quantizer = Module(new HpezBinary32LinearQuantizer)

  private val stateReg = RegInit(Idle)
  private val frameIdReg = Reg(UInt(16.W))
  private val boundsReg = Reg(Vec(4, UInt(64.W)))
  private val loadIndexReg = RegInit(0.U(8.W))
  private val anchorReg = Reg(UInt(32.W))
  private val visitReg = Reg(new HpezFp32TraversalVisit16x16)
  private val contextReg = Reg(new StencilContextGatherResult(
    scheduleLength = 255,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4,
    dataWidth = 32))
  private val quantizedReg = Reg(new HpezBinary32QuantizedSample)
  private val quantizerConfiguredReg = RegInit(false.B)
  private val quantizerLevelReg = RegInit(0.U(3.W))
  private val localErrorValidReg = RegInit(false.B)
  private val localErrorStatusReg =
    RegInit(StreamStatus.ProtocolViolation)

  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR
  private val configBoundsValid =
    VecInit(io.config.bits.levelErrorBoundBits.map(positiveFinite64))
      .asUInt.andR

  localErrorValidReg := false.B
  io.error.valid := localErrorValidReg || store.io.error.valid ||
    quantizer.io.cfgError.valid
  io.error.bits := Mux(
    localErrorValidReg, localErrorStatusReg,
    Mux(store.io.error.valid, store.io.error.bits,
      quantizer.io.cfgError.bits))

  // Defaults for every owned child transaction.
  store.io.cfg.valid := false.B
  store.io.cfg.bits := io.config.bits.frameId
  store.io.load.valid := false.B
  store.io.load.bits := io.in.bits
  store.io.write.valid := false.B
  store.io.write.bits.address := visitReg.address
  store.io.write.bits.data := quantizedReg.reconstructedBits
  store.io.release.valid := false.B
  store.io.release.bits := frameIdReg

  traversal.io.command.valid := false.B
  traversal.io.command.bits.frameId := frameIdReg
  traversal.io.command.bits.reverse := false.B
  traversal.io.out.ready := false.B

  gather.io.in.valid := false.B
  gather.io.in.bits := 0.U.asTypeOf(gather.io.in.bits)
  gather.io.out.ready := false.B
  store.io.readRequest <> gather.io.readRequest
  gather.io.readResponse <> store.io.readResponse

  predictor.io.in.valid := false.B
  predictor.io.in.bits := 0.U.asTypeOf(predictor.io.in.bits)
  predictor.io.out.ready := false.B

  quantizer.io.cfg.valid := false.B
  quantizer.io.cfg.bits.frameId := frameIdReg
  quantizer.io.cfg.bits.level := visitReg.level
  quantizer.io.cfg.bits.errorBoundBits :=
    boundsReg(visitReg.level - 1.U)
  quantizer.io.in.valid := false.B
  quantizer.io.in.bits := predictor.io.out.bits
  quantizer.io.out.ready := false.B

  io.config.ready := stateReg === Idle &&
    Mux(configBoundsValid, store.io.cfg.ready, true.B)
  io.in.ready := stateReg === Loading && store.io.load.ready
  io.out.valid := false.B
  io.out.bits := 0.U.asTypeOf(io.out.bits)

  when(stateReg === Idle) {
    store.io.cfg.valid := io.config.valid && configBoundsValid
    when(io.config.fire) {
      when(configBoundsValid) {
        frameIdReg := io.config.bits.frameId
        boundsReg := io.config.bits.levelErrorBoundBits
        loadIndexReg := 0.U
        quantizerConfiguredReg := false.B
        quantizerLevelReg := 0.U
        stateReg := Loading
      }.otherwise {
        localErrorValidReg := true.B
        localErrorStatusReg := StreamStatus.UnsupportedConfig
      }
    }
  }

  when(stateReg === Loading) {
    store.io.load.valid := io.in.valid
    when(io.in.fire) {
      when(loadIndexReg === 0.U) { anchorReg := io.in.bits.samples(0) }
      when(loadIndexReg === 255.U) {
        stateReg := PublishAnchor
      }.otherwise {
        loadIndexReg := loadIndexReg + 1.U
      }
    }
  }

  when(stateReg === PublishAnchor) {
    io.out.valid := store.io.active
    io.out.bits.frameId := frameIdReg
    io.out.bits.ordinal := 0.U
    io.out.bits.address := 0.U
    io.out.bits.level := 0.U
    io.out.bits.quantIndex := 0.U
    io.out.bits.reconstructedBits := anchorReg
    io.out.bits.unpredictable := true.B
    io.out.bits.unpredictableBits := anchorReg
    io.out.bits.arithmeticExceptionFlags := 0.U
    io.out.bits.isValid := true.B
    io.out.bits.status := StreamStatus.Success
    io.out.bits.frameStart := true.B
    io.out.bits.frameEnd := false.B
    when(io.out.fire) { stateReg := StartTraversal }
  }

  when(stateReg === StartTraversal) {
    traversal.io.command.valid := true.B
    when(traversal.io.command.fire) { stateReg := CaptureVisit }
  }

  when(stateReg === CaptureVisit) {
    traversal.io.out.ready := true.B
    when(traversal.io.out.fire) {
      visitReg := traversal.io.out.bits
      when(!quantizerConfiguredReg ||
          quantizerLevelReg =/= traversal.io.out.bits.level) {
        stateReg := ConfigureLevel
      }.otherwise {
        stateReg := SendGather
      }
    }
  }

  when(stateReg === ConfigureLevel) {
    quantizer.io.cfg.valid := true.B
    when(quantizer.io.cfg.fire) {
      quantizerConfiguredReg := true.B
      quantizerLevelReg := visitReg.level
      stateReg := SendGather
    }
  }

  when(stateReg === SendGather) {
    gather.io.in.valid := true.B
    gather.io.in.bits.frameId := visitReg.frameId
    gather.io.in.bits.schedulePosition := visitReg.schedulePosition
    gather.io.in.bits.address := visitReg.address
    gather.io.in.bits.level := visitReg.level
    gather.io.in.bits.kernelTag := visitReg.kind.asUInt
    gather.io.in.bits.operandCount := visitReg.operandCount
    gather.io.in.bits.operandAddresses := visitReg.operandAddresses
    gather.io.in.bits.includeDestination := true.B
    gather.io.in.bits.frameStart := visitReg.frameStart
    gather.io.in.bits.frameEnd := visitReg.frameEnd
    when(gather.io.in.fire) { stateReg := WaitGather }
  }

  when(stateReg === WaitGather) {
    gather.io.out.ready := true.B
    when(gather.io.out.fire) {
      contextReg := gather.io.out.bits
      when(gather.io.out.bits.isValid &&
          gather.io.out.bits.destinationValid) {
        stateReg := SendPredictor
      }.otherwise {
        localErrorValidReg := true.B
        localErrorStatusReg := gather.io.out.bits.status
        stateReg := ReleaseStore
      }
    }
  }

  when(stateReg === SendPredictor) {
    predictor.io.in.valid := true.B
    predictor.io.in.bits.originalBits := contextReg.destinationBits
    predictor.io.in.bits.kind := contextReg.kernelTag
      .asTypeOf(HpezBinary32InterpolationKind())
    predictor.io.in.bits.operandBits := contextReg.operandBits
    predictor.io.in.bits.frameStart := contextReg.frameStart
    predictor.io.in.bits.frameEnd := contextReg.frameEnd

    quantizer.io.in.valid := predictor.io.out.valid
    quantizer.io.in.bits := predictor.io.out.bits
    predictor.io.out.ready := quantizer.io.in.ready
    when(quantizer.io.in.fire) { stateReg := WaitQuantizer }
  }

  when(stateReg === WaitQuantizer) {
    quantizer.io.out.ready := true.B
    when(quantizer.io.out.fire) {
      quantizedReg := quantizer.io.out.bits
      when(quantizer.io.out.bits.isValid) {
        stateReg := WriteReconstructed
      }.otherwise {
        localErrorValidReg := true.B
        localErrorStatusReg := quantizer.io.out.bits.status
        stateReg := ReleaseStore
      }
    }
  }

  when(stateReg === WriteReconstructed) {
    store.io.write.valid := true.B
    when(store.io.write.fire) { stateReg := PublishVisit }
  }

  when(stateReg === PublishVisit) {
    io.out.valid := true.B
    io.out.bits.frameId := frameIdReg
    io.out.bits.ordinal := visitReg.schedulePosition + 1.U
    io.out.bits.address := visitReg.address
    io.out.bits.level := visitReg.level
    io.out.bits.quantIndex := quantizedReg.quantIndex
    io.out.bits.reconstructedBits := quantizedReg.reconstructedBits
    io.out.bits.unpredictable := quantizedReg.unpredictable
    io.out.bits.unpredictableBits := quantizedReg.unpredictableBits
    io.out.bits.arithmeticExceptionFlags :=
      quantizedReg.arithmeticExceptionFlags
    io.out.bits.isValid := quantizedReg.isValid
    io.out.bits.status := quantizedReg.status
    io.out.bits.frameStart := false.B
    io.out.bits.frameEnd := visitReg.frameEnd
    when(io.out.fire) {
      stateReg := Mux(visitReg.frameEnd, ReleaseStore, CaptureVisit)
    }
  }

  when(stateReg === ReleaseStore) {
    store.io.release.valid := true.B
    when(store.io.release.fire) {
      quantizerConfiguredReg := false.B
      quantizerLevelReg := 0.U
      stateReg := Idle
    }
  }
}

object EmitHpezFp32PredictiveFrontEnd16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32PredictiveFrontEnd16x16,
    Array("--target-dir", "build/hpez_fp32_predictive_front_end16x16"))
}
