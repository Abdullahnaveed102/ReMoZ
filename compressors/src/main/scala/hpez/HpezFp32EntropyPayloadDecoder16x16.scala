/*
 * ReMoZ | hpez | HpezFp32EntropyPayloadDecoder16x16
 *
 * - Inputs: config, treeBytes, entropyBytes, unpredictable.
 * - Outputs: out (SampleBeat), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideAddressedSymbolReplay
import modularhwcomp.manifest.DenseSideAddressedSymbolReplayInstanceGraphs
import modularhwcomp.manifest.registry.{ContractBoundModule, ContractCheckedConnectionLedger}
import modularhwcomp.manifest.schema.PortDirection
import modularhwcomp.protocol.{
  ByteBeat,
  DenseSideValue,
  SampleBeat,
  StreamStatus
}
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/** Complete metadata needed to decode one project-format HPEZ entropy payload. */
final class HpezFp32EntropyPayloadDecodeConfig16x16 extends Bundle {
  val frameId = UInt(16.W)
  val leafCount = UInt(9.W)
  val treeByteCount = UInt(10.W)
  val entropyBitCount = UInt(13.W)
  val entropyByteCount = UInt(10.W)
  val levelErrorBoundBits = Vec(4, UInt(64.W))
  val unpredictableCount = UInt(9.W)
}

/**
  * Connected inverse from compact HPEZ entropy artifacts to a reconstructed tile.
  *
  * The first child validates and parses the compact project tree, consumes the
  * exact MSB-first payload, and emits 256 HPEZ indices. A generic addressed
  * dense/side store accepts those indices independently from the ordered raw
  * FP32 values. This is essential for a serialized container: an early escape
  * index must not block the entropy section while its raw value is carried by
  * a later section. Once both streams are complete, a generic addressed replay
  * feeds the exact Q2 dependency-ordered reconstruction. The only family work
  * here is atomic configuration, replay ownership, and fault containment; all
  * parsing, Huffman traversal, dense/side storage, joining, stencil gathering,
  * prediction, and arithmetic remain independently reusable services.
  */
class HpezFp32EntropyPayloadDecoder16x16 extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new HpezFp32EntropyPayloadDecodeConfig16x16))
    val treeBytes = Flipped(Decoupled(new ByteBeat(1)))
    val entropyBytes = Flipped(Decoupled(new ByteBeat(1)))
    val unpredictable = Flipped(Decoupled(new DenseSideValue(32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val storeReplayContractInstances =
    DenseSideAddressedSymbolReplayInstanceGraphs.instances(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 256,
      maxSideItems = 256,
      frameIdBits = 16,
      metadataBits = 1,
      sideSentinel = Some(0),
      useExplicitBlockRam = true)

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val entropy = withReset(childReset) {
    Module(new HpezFp32EntropyByteDecoder16x16)
  }
  private val artifacts = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = 16,
      sideBits = 32,
      maxDenseItems = 256,
      maxSideItems = 256,
      frameIdBits = 16,
      metadataBits = 1,
      sideSentinel = Some(0),
      useExplicitBlockRam = true) with ContractBoundModule {
      override val nativeModuleContract = storeReplayContractInstances.store.contract
    })
  }
  private val replay = withReset(childReset) {
    Module(new DenseSideAddressedSymbolReplay(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 256,
      maxSideItems = 256,
      frameIdBits = 16,
      metadataBits = 1,
      sideSentinel = Some(0)) with ContractBoundModule {
      override val nativeModuleContract = storeReplayContractInstances.replay.contract
    })
  }
  private val reconstruction = withReset(childReset) {
    Module(new HpezFp32PredictiveReconstructor16x16)
  }

  private object State extends ChiselEnum {
    val Idle, Capture, Replay, Release = Value
  }
  import State._
  private val stateReg = RegInit(Idle)
  private val frameIdReg = Reg(UInt(16.W))
  private val expectedSideCountReg = Reg(UInt(9.W))
  private val observedNeedCountReg = RegInit(0.U(9.W))
  private val sideReadIndexReg = RegInit(0.U(9.W))
  private val localErrorValidReg = RegInit(false.B)

  localErrorValidReg := false.B

  entropy.io.cfg.bits.frameId := io.config.bits.frameId
  entropy.io.cfg.bits.leafCount := io.config.bits.leafCount
  entropy.io.cfg.bits.treeByteCount := io.config.bits.treeByteCount
  entropy.io.cfg.bits.entropyBitCount := io.config.bits.entropyBitCount
  entropy.io.cfg.bits.entropyByteCount := io.config.bits.entropyByteCount
  reconstruction.io.config.bits.frameId := io.config.bits.frameId
  reconstruction.io.config.bits.levelErrorBoundBits :=
    io.config.bits.levelErrorBoundBits
  reconstruction.io.config.bits.unpredictableCount :=
    io.config.bits.unpredictableCount

  // No child may reserve a frame unless every other owner can reserve the same
  // frame in the same cycle.
  private val childrenReady =
    entropy.io.cfg.ready && reconstruction.io.config.ready &&
      artifacts.io.cfg.ready
  entropy.io.cfg.valid := io.config.valid && stateReg === Idle &&
    reconstruction.io.config.ready && artifacts.io.cfg.ready
  reconstruction.io.config.valid := io.config.valid && stateReg === Idle &&
    entropy.io.cfg.ready && artifacts.io.cfg.ready
  artifacts.io.cfg.valid := io.config.valid && stateReg === Idle &&
    entropy.io.cfg.ready && reconstruction.io.config.ready
  artifacts.io.cfg.bits.frameId := io.config.bits.frameId
  artifacts.io.cfg.bits.denseCount := 256.U
  artifacts.io.cfg.bits.metadata := 0.U
  io.config.ready := stateReg === Idle && childrenReady

  entropy.io.treeBytes <> io.treeBytes
  entropy.io.entropyBytes <> io.entropyBytes

  artifacts.io.denseIn.valid := entropy.io.out.valid && stateReg === Capture
  artifacts.io.denseIn.bits.data := entropy.io.out.bits.symbol
  artifacts.io.denseIn.bits.needsSide := entropy.io.out.bits.symbol === 0.U
  artifacts.io.denseIn.bits.frameStart := entropy.io.out.bits.frameStart
  artifacts.io.denseIn.bits.frameEnd := entropy.io.out.bits.frameEnd
  entropy.io.out.ready := stateReg === Capture && artifacts.io.denseIn.ready
  artifacts.io.sideIn.valid := io.unpredictable.valid && stateReg === Capture
  artifacts.io.sideIn.bits := io.unpredictable.bits
  io.unpredictable.ready := stateReg === Capture && artifacts.io.sideIn.ready

  replay.io.descriptor.valid :=
    artifacts.io.descriptor.valid && stateReg === Capture
  replay.io.descriptor.bits := artifacts.io.descriptor.bits
  artifacts.io.descriptor.ready :=
    stateReg === Capture && replay.io.descriptor.ready
  // Only the request/response pair is a direct store/replay connection in this
  // implementation. Descriptor admission is state-gated below and is recorded
  // as parent-owned rather than overstated as a direct graph edge.
  private val storeReplayPhysicalConnections =
    new ContractCheckedConnectionLedger(
      DenseSideAddressedSymbolReplayInstanceGraphs.checkedStoreReplayIdentity,
      storeReplayContractInstances.entries)
  storeReplayPhysicalConnections.connect(
    storeReplayPhysicalConnections.bindOutput(
      replay, replay.io.denseRead, storeReplayContractInstances.replay, "dense_read"),
    storeReplayPhysicalConnections.bindInput(
      artifacts, artifacts.io.denseRead, storeReplayContractInstances.store, "dense_read"))
  storeReplayPhysicalConnections.connect(
    storeReplayPhysicalConnections.bindOutput(
      artifacts, artifacts.io.denseOut, storeReplayContractInstances.store, "dense_out"),
    storeReplayPhysicalConnections.bindInput(
      replay, replay.io.denseIn, storeReplayContractInstances.replay, "dense_in"))
  storeReplayPhysicalConnections.parentOwned(
    storeReplayContractInstances.store, PortDirection.Output, "descriptor",
    "decoder state gate controls descriptor admission into replay")
  storeReplayPhysicalConnections.parentOwned(
    storeReplayContractInstances.replay, PortDirection.Input, "descriptor",
    "decoder state gate controls descriptor admission into replay")
  storeReplayPhysicalConnections.externallyExposed(
    storeReplayContractInstances.replay, PortDirection.Output, "out",
    "ordered symbols leave the selected storage/replay subgraph for reconstruction")
  storeReplayPhysicalConnections.parentOwnRemaining(
    storeReplayContractInstances.store,
    "surrounding decoder owns capture, side reads, release and error handling")
  storeReplayPhysicalConnections.parentOwnRemaining(
    storeReplayContractInstances.replay,
    "surrounding decoder owns replay status and fault containment")
  private[modularhwcomp] val checkedPhysicalStoreReplay =
    storeReplayPhysicalConnections.seal()
  reconstruction.io.indices <> replay.io.out

  artifacts.io.sideRead.valid :=
    stateReg === Replay && sideReadIndexReg < expectedSideCountReg
  artifacts.io.sideRead.bits := sideReadIndexReg(7, 0)
  reconstruction.io.unpredictable <> artifacts.io.sideOut

  artifacts.io.release.valid := stateReg === Release
  artifacts.io.release.bits := frameIdReg
  io.out <> reconstruction.io.out

  private val denseCapture = entropy.io.out.fire
  private val nextNeedCount = observedNeedCountReg +
    (entropy.io.out.bits.symbol === 0.U).asUInt
  private val countMismatch = denseCapture && entropy.io.out.bits.frameEnd &&
    nextNeedCount =/= expectedSideCountReg

  when(io.config.fire) {
    frameIdReg := io.config.bits.frameId
    expectedSideCountReg := io.config.bits.unpredictableCount
    observedNeedCountReg := 0.U
    sideReadIndexReg := 0.U
    stateReg := Capture
  }
  when(denseCapture) {
    observedNeedCountReg := nextNeedCount
    when(countMismatch) {
      localErrorValidReg := true.B
      stateReg := Idle
    }
  }
  when(artifacts.io.descriptor.fire) {
    sideReadIndexReg := 0.U
    stateReg := Replay
  }
  when(artifacts.io.sideRead.fire) {
    sideReadIndexReg := sideReadIndexReg + 1.U
  }
  when(io.out.fire && io.out.bits.frameEnd) {
    stateReg := Release
  }
  when(artifacts.io.release.fire) {
    stateReg := Idle
    observedNeedCountReg := 0.U
    sideReadIndexReg := 0.U
  }

  private val childErrors = Seq(
    entropy.io.error,
    artifacts.io.error,
    replay.io.error,
    reconstruction.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  io.error.valid := localErrorValidReg || childError
  io.error.bits := MuxCase(
    StreamStatus.InternalError,
    (localErrorValidReg -> StreamStatus.MalformedStream) +:
      childErrors.map(error => error.valid -> error.bits))

  abortChildrenReg := localErrorValidReg || childError
  when(childError) {
    stateReg := Idle
    observedNeedCountReg := 0.U
    sideReadIndexReg := 0.U
  }
  io.busy := stateReg =/= Idle || entropy.io.busy ||
    artifacts.io.descriptor.valid || replay.io.busy ||
    reconstruction.io.busy || abortChildrenReg
}

object EmitHpezFp32EntropyPayloadDecoder16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EntropyPayloadDecoder16x16,
    Array(
      "--target-dir",
      "build/hpez_fp32_entropy_payload_decoder16x16"))
}
