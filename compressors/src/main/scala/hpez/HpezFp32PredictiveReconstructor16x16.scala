/*
 * ReMoZ | hpez | HpezFp32PredictiveReconstructor16x16
 *
 * - Inputs: config, indices, unpredictable.
 * - Outputs: out (SampleBeat), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.blocking.{
  AddressedStencilContextGatherer,
  StencilContextGatherResult
}
import modularhwcomp.coding.{
  DenseSideJoiner,
  SentinelEntropySymbolToDenseSideBeat
}
import modularhwcomp.protocol.{
  DenseSideAtom,
  DenseSideValue,
  EntropySymbolBeat,
  SampleBeat,
  StreamStatus
}
import modularhwcomp.storage.FramedAddressedScratchpad

/** Locked inverse metadata for one HPEZ/QoZ Q2 FP32 16x16 tile. */
final class HpezFp32ReconstructorConfig16x16 extends Bundle {
  val frameId = UInt(16.W)
  // Lane zero is level 1; lane three is level 4.
  val levelErrorBoundBits = Vec(4, UInt(64.W))
  // Includes the mandatory raw address-zero anchor.
  val unpredictableCount = UInt(9.W)
}

/**
  * Stateful reciprocal of the HPEZ/QoZ Q2 predictive front end.
  *
  * The module accepts the exact 256-index entropy-decoder stream and its
  * ordered raw FP32 side words. A generic sentinel adapter marks index zero as
  * a side-stream escape, and a generic dense/side joiner makes each index/raw
  * pair atomic. The HPEZ traversal and interpolation selector then reuse the
  * same generic addressed scratchpad, stencil gatherer, rational predictor,
  * and mixed-precision reconstruction arithmetic as compression.
  *
  * Reconstructed values are first committed in dependency order and only then
  * read in natural raster order. This deliberately separates algorithm order
  * from the public SampleBeat frame and guarantees that output backpressure
  * cannot corrupt predictor state. The fixed profile requires one raw anchor,
  * exact markers, an exact configured raw-side count, and finite arithmetic.
  */
class HpezFp32PredictiveReconstructor16x16 extends Module {
  private object State extends ChiselEnum {
    val Idle, ZeroLoad, CaptureAnchor, WriteAnchor, StartTraversal,
        CaptureVisit, CaptureIndex, ConfigureLevel, SendGather, WaitGather,
        SendPredictor, WaitPredictor, SendReconstruct, WaitReconstruct,
        WriteReconstructed, OutputReadIssue, OutputReadWait, PublishOutput,
        ReleaseStore = Value
  }
  import State._

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32ReconstructorConfig16x16))
    val indices = Flipped(Decoupled(new EntropySymbolBeat(16)))
    val unpredictable = Flipped(Decoupled(new DenseSideValue(32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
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
  private val reconstructor = Module(new HpezBinary32LinearReconstructor)
  private val sentinel = Module(new SentinelEntropySymbolToDenseSideBeat(
    symbolBits = 16, sideSentinel = 0))
  private val joiner = Module(new DenseSideJoiner(
    denseBits = 16, sideBits = 32))

  private val stateReg = RegInit(Idle)
  private val frameIdReg = Reg(UInt(16.W))
  private val boundsReg = Reg(Vec(4, UInt(64.W)))
  private val expectedSideCountReg = Reg(UInt(9.W))
  private val observedSideCountReg = RegInit(0.U(9.W))
  private val zeroIndexReg = RegInit(0.U(8.W))
  private val outputAddressReg = RegInit(0.U(8.W))
  private val outputBitsReg = Reg(UInt(32.W))
  private val anchorBitsReg = Reg(UInt(32.W))
  private val visitReg = Reg(new HpezFp32TraversalVisit16x16)
  private val atomReg = Reg(new DenseSideAtom(16, 32))
  private val contextReg = Reg(new StencilContextGatherResult(
    scheduleLength = 255,
    addressSpaceSize = 256,
    levelCount = 5,
    maxOperands = 6,
    kernelTagBits = 4,
    dataWidth = 32))
  private val predictionReg = Reg(new HpezBinary32PredictionResult)
  private val reconstructedReg = Reg(new HpezBinary32ReconstructedSample)
  private val reconstructorConfiguredReg = RegInit(false.B)
  private val reconstructorLevelReg = RegInit(0.U(3.W))
  private val localErrorValidReg = RegInit(false.B)
  private val localErrorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR
  private val configBoundsValid =
    VecInit(io.config.bits.levelErrorBoundBits.map(positiveFinite64))
      .asUInt.andR
  private val configValid = configBoundsValid &&
    io.config.bits.unpredictableCount >= 1.U &&
    io.config.bits.unpredictableCount <= 256.U

  localErrorValidReg := false.B
  io.error.valid := localErrorValidReg || store.io.error.valid ||
    reconstructor.io.cfgError.valid
  io.error.bits := Mux(
    localErrorValidReg, localErrorStatusReg,
    Mux(store.io.error.valid, store.io.error.bits,
      reconstructor.io.cfgError.bits))
  io.busy := stateReg =/= Idle

  private def fail(status: StreamStatus.Type): Unit = {
    localErrorValidReg := true.B
    localErrorStatusReg := status
    stateReg := ReleaseStore
  }

  // Scratchpad ownership and deterministic zero initialization.
  store.io.cfg.valid := false.B
  store.io.cfg.bits := io.config.bits.frameId
  store.io.load.valid := false.B
  store.io.load.bits.samples(0) := 0.U
  store.io.load.bits.nSamples := 1.U
  store.io.load.bits.frameStart := zeroIndexReg === 0.U
  store.io.load.bits.frameEnd := zeroIndexReg === 255.U
  store.io.write.valid := false.B
  store.io.write.bits.address := visitReg.address
  store.io.write.bits.data := reconstructedReg.reconstructedBits
  store.io.release.valid := false.B
  store.io.release.bits := frameIdReg

  // The joiner publishes one atomic algorithm record. Its dense and optional
  // side inputs remain independent Decoupled channels, so either input may be
  // accepted first and must then remain stable until the matching input arrives.
  private val acceptingAtom =
    stateReg === CaptureAnchor || stateReg === CaptureIndex
  sentinel.io.in.valid := io.indices.valid && acceptingAtom
  sentinel.io.in.bits := io.indices.bits
  io.indices.ready := acceptingAtom && sentinel.io.in.ready
  joiner.io.dense <> sentinel.io.out
  joiner.io.side.valid := io.unpredictable.valid && acceptingAtom
  joiner.io.side.bits := io.unpredictable.bits
  io.unpredictable.ready := acceptingAtom && joiner.io.side.ready
  joiner.io.out.ready := acceptingAtom

  traversal.io.command.valid := false.B
  traversal.io.command.bits.frameId := frameIdReg
  traversal.io.command.bits.reverse := false.B
  traversal.io.out.ready := false.B

  gather.io.in.valid := false.B
  gather.io.in.bits := 0.U.asTypeOf(gather.io.in.bits)
  gather.io.out.ready := false.B

  predictor.io.in.valid := false.B
  predictor.io.in.bits := 0.U.asTypeOf(predictor.io.in.bits)
  predictor.io.out.ready := false.B

  reconstructor.io.cfg.valid := false.B
  reconstructor.io.cfg.bits.frameId := frameIdReg
  reconstructor.io.cfg.bits.level := visitReg.level
  reconstructor.io.cfg.bits.errorBoundBits :=
    boundsReg(visitReg.level - 1.U)
  reconstructor.io.in.valid := false.B
  reconstructor.io.in.bits := 0.U.asTypeOf(reconstructor.io.in.bits)
  reconstructor.io.out.ready := false.B

  // The gatherer owns the scratchpad read port during dependency reconstruction;
  // the parent owns it afterward for raster-order publication.
  private val gatherOwnsRead = stateReg === WaitGather
  store.io.readRequest.valid := Mux(
    gatherOwnsRead, gather.io.readRequest.valid,
    stateReg === OutputReadIssue)
  store.io.readRequest.bits := Mux(
    gatherOwnsRead, gather.io.readRequest.bits, outputAddressReg)
  gather.io.readRequest.ready :=
    gatherOwnsRead && store.io.readRequest.ready
  gather.io.readResponse.valid :=
    gatherOwnsRead && store.io.readResponse.valid
  gather.io.readResponse.bits := store.io.readResponse.bits
  store.io.readResponse.ready := Mux(
    gatherOwnsRead, gather.io.readResponse.ready,
    stateReg === OutputReadWait)

  io.config.ready := stateReg === Idle &&
    Mux(configValid, store.io.cfg.ready, true.B)
  io.out.valid := stateReg === PublishOutput
  io.out.bits.samples(0) := outputBitsReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputAddressReg === 0.U
  io.out.bits.frameEnd := outputAddressReg === 255.U

  when(stateReg === Idle) {
    store.io.cfg.valid := io.config.valid && configValid
    when(io.config.fire) {
      when(configValid) {
        frameIdReg := io.config.bits.frameId
        boundsReg := io.config.bits.levelErrorBoundBits
        expectedSideCountReg := io.config.bits.unpredictableCount
        observedSideCountReg := 0.U
        zeroIndexReg := 0.U
        outputAddressReg := 0.U
        reconstructorConfiguredReg := false.B
        reconstructorLevelReg := 0.U
        stateReg := ZeroLoad
      }.otherwise {
        localErrorValidReg := true.B
        localErrorStatusReg := StreamStatus.UnsupportedConfig
      }
    }
  }

  when(stateReg === ZeroLoad) {
    store.io.load.valid := true.B
    when(store.io.load.fire) {
      when(zeroIndexReg === 255.U) {
        stateReg := CaptureAnchor
      }.otherwise {
        zeroIndexReg := zeroIndexReg + 1.U
      }
    }
  }

  when(stateReg === CaptureAnchor && joiner.io.out.fire) {
    val validAnchor = joiner.io.out.bits.frameStart &&
      !joiner.io.out.bits.frameEnd &&
      joiner.io.out.bits.denseData === 0.U &&
      joiner.io.out.bits.needsSide
    when(validAnchor) {
      anchorBitsReg := joiner.io.out.bits.sideData
      observedSideCountReg := 1.U
      when(expectedSideCountReg >= 1.U) {
        stateReg := WriteAnchor
      }.otherwise {
        fail(StreamStatus.MalformedStream)
      }
    }.otherwise {
      fail(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === WriteAnchor) {
    store.io.write.valid := true.B
    store.io.write.bits.address := 0.U
    store.io.write.bits.data := anchorBitsReg
    when(store.io.write.fire) { stateReg := StartTraversal }
  }

  when(stateReg === StartTraversal) {
    traversal.io.command.valid := true.B
    when(traversal.io.command.fire) { stateReg := CaptureVisit }
  }

  when(stateReg === CaptureVisit) {
    traversal.io.out.ready := true.B
    when(traversal.io.out.fire) {
      visitReg := traversal.io.out.bits
      stateReg := CaptureIndex
    }
  }

  when(stateReg === CaptureIndex && joiner.io.out.fire) {
    val markerValid = !joiner.io.out.bits.frameStart &&
      joiner.io.out.bits.frameEnd === visitReg.frameEnd
    val nextSideCount = observedSideCountReg +&
      joiner.io.out.bits.needsSide.asUInt
    atomReg := joiner.io.out.bits
    when(!markerValid || nextSideCount > expectedSideCountReg) {
      fail(StreamStatus.MalformedStream)
    }.elsewhen(visitReg.frameEnd &&
        nextSideCount =/= expectedSideCountReg) {
      fail(StreamStatus.MalformedStream)
    }.otherwise {
      observedSideCountReg := nextSideCount(8, 0)
      when(!reconstructorConfiguredReg ||
          reconstructorLevelReg =/= visitReg.level) {
        stateReg := ConfigureLevel
      }.otherwise {
        stateReg := SendGather
      }
    }
  }

  when(stateReg === ConfigureLevel) {
    reconstructor.io.cfg.valid := true.B
    when(reconstructor.io.cfg.fire) {
      reconstructorConfiguredReg := true.B
      reconstructorLevelReg := visitReg.level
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
    gather.io.in.bits.includeDestination := false.B
    gather.io.in.bits.frameStart := visitReg.frameStart
    gather.io.in.bits.frameEnd := visitReg.frameEnd
    when(gather.io.in.fire) { stateReg := WaitGather }
  }

  when(stateReg === WaitGather) {
    gather.io.out.ready := true.B
    when(gather.io.out.fire) {
      contextReg := gather.io.out.bits
      when(gather.io.out.bits.isValid &&
          !gather.io.out.bits.destinationValid) {
        stateReg := SendPredictor
      }.otherwise {
        fail(gather.io.out.bits.status)
      }
    }
  }

  when(stateReg === SendPredictor) {
    predictor.io.in.valid := true.B
    predictor.io.in.bits.originalBits := 0.U
    predictor.io.in.bits.kind := contextReg.kernelTag
      .asTypeOf(HpezBinary32InterpolationKind())
    predictor.io.in.bits.operandBits := contextReg.operandBits
    predictor.io.in.bits.frameStart := contextReg.frameStart
    predictor.io.in.bits.frameEnd := contextReg.frameEnd
    when(predictor.io.in.fire) { stateReg := WaitPredictor }
  }

  when(stateReg === WaitPredictor) {
    predictor.io.out.ready := true.B
    when(predictor.io.out.fire) {
      predictionReg := predictor.io.out.bits
      when(predictor.io.out.bits.isValid) {
        stateReg := SendReconstruct
      }.otherwise {
        fail(predictor.io.out.bits.status)
      }
    }
  }

  when(stateReg === SendReconstruct) {
    reconstructor.io.in.valid := true.B
    reconstructor.io.in.bits.quantIndex := atomReg.denseData
    reconstructor.io.in.bits.predictedBits := predictionReg.predictedBits
    reconstructor.io.in.bits.unpredictableBits := atomReg.sideData
    reconstructor.io.in.bits.arithmeticExceptionFlags :=
      predictionReg.arithmeticExceptionFlags
    reconstructor.io.in.bits.isValid := true.B
    reconstructor.io.in.bits.status := StreamStatus.Success
    reconstructor.io.in.bits.frameStart := visitReg.frameStart
    reconstructor.io.in.bits.frameEnd := visitReg.frameEnd
    when(reconstructor.io.in.fire) { stateReg := WaitReconstruct }
  }

  when(stateReg === WaitReconstruct) {
    reconstructor.io.out.ready := true.B
    when(reconstructor.io.out.fire) {
      reconstructedReg := reconstructor.io.out.bits
      when(reconstructor.io.out.bits.isValid) {
        stateReg := WriteReconstructed
      }.otherwise {
        fail(reconstructor.io.out.bits.status)
      }
    }
  }

  when(stateReg === WriteReconstructed) {
    store.io.write.valid := true.B
    when(store.io.write.fire) {
      when(visitReg.frameEnd) {
        outputAddressReg := 0.U
        stateReg := OutputReadIssue
      }.otherwise {
        stateReg := CaptureVisit
      }
    }
  }

  when(stateReg === OutputReadIssue) {
    when(store.io.readRequest.fire) { stateReg := OutputReadWait }
  }

  when(stateReg === OutputReadWait) {
    when(store.io.readResponse.fire) {
      outputBitsReg := store.io.readResponse.bits
      stateReg := PublishOutput
    }
  }

  when(stateReg === PublishOutput && io.out.fire) {
    when(outputAddressReg === 255.U) {
      stateReg := ReleaseStore
    }.otherwise {
      outputAddressReg := outputAddressReg + 1.U
      stateReg := OutputReadIssue
    }
  }

  when(stateReg === ReleaseStore) {
    store.io.release.valid := store.io.active
    when(store.io.release.fire || !store.io.active) {
      reconstructorConfiguredReg := false.B
      reconstructorLevelReg := 0.U
      stateReg := Idle
    }
  }
}

object EmitHpezFp32PredictiveReconstructor16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32PredictiveReconstructor16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_predictive_reconstructor16x16"))
}
