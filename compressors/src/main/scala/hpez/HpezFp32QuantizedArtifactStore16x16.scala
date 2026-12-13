/*
 * ReMoZ | hpez | HpezFp32QuantizedArtifactStore16x16
 *
 * - Inputs: config, in, denseRead, sideRead, release.
 * - Outputs: descriptor, denseOut, sideOut, error, busy.
 */

package modularhwcomp.families.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideSplitter
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/**
  * Converts one valid HPEZ quantization result into the library's canonical
  * dense/optional-side atom. Index zero is the unpredictable escape; every
  * other index must carry canonical-zero side data.
  *
  * This is intentionally family-specific adaptation. Storage, stream
  * splitting, and the inverse join operation remain generic modules.
  */
class HpezFp32EncodedSampleToDenseSideAtom16x16 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HpezFp32EncodedSample16x16))
    val out = Decoupled(new DenseSideAtom(16, 32))
    val error = Valid(StreamStatus())
  })

  private val indexIsEscape = io.in.bits.quantIndex === 0.U
  private val markerValid =
    io.in.bits.frameStart === (io.in.bits.ordinal === 0.U) &&
      io.in.bits.frameEnd === (io.in.bits.ordinal === 255.U)
  private val anchorValid = Mux(
    io.in.bits.ordinal === 0.U,
    io.in.bits.address === 0.U && io.in.bits.level === 0.U &&
      indexIsEscape,
    io.in.bits.level >= 1.U && io.in.bits.level <= 4.U)
  private val recordValid =
    io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success &&
      io.in.bits.unpredictable === indexIsEscape &&
      (io.in.bits.unpredictable ||
        io.in.bits.unpredictableBits === 0.U) &&
      markerValid && anchorValid
  private val malformed = io.in.valid && !recordValid

  io.out.valid := io.in.valid && recordValid
  io.out.bits.denseData := io.in.bits.quantIndex
  io.out.bits.needsSide := io.in.bits.unpredictable
  io.out.bits.sideData := Mux(
    io.in.bits.unpredictable, io.in.bits.unpredictableBits, 0.U)
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := Mux(recordValid, io.out.ready, true.B)
  io.error.valid := malformed && io.in.ready
  io.error.bits := StreamStatus.ProtocolViolation
}

/**
  * Reference-locked HPEZ Q2 front end with production-style artifact retention.
  *
  * The HPEZ controller produces address-qualified quantization results. A
  * narrow family adapter maps those records onto the canonical dense/side
  * boundary, then the generic splitter and explicit-BRAM addressed store retain
  * all 256 UInt16 indices and only the ordered FP32 unpredictable values.
  * Four binary64 level bounds are retained opaquely in descriptor metadata,
  * with level one in the least-significant 64 bits.
  *
  * The store remains live after publishing its descriptor so entropy analysis,
  * serialization, and inverse reconstruction can issue independent addressed
  * reads. The caller releases the frame explicitly after all clients finish.
  */
class HpezFp32QuantizedArtifactStore16x16 extends Module {
  private val DenseCount = 256
  private val MetadataBits = 256
  private val DenseAddressBits = 8
  private val SideAddressBits = 8

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(new HpezFp32FrontEndConfig16x16))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val descriptor = Decoupled(new DenseSideFrameMetadata(
      DenseCount, DenseCount, 16, MetadataBits))
    val denseRead = Flipped(Decoupled(UInt(DenseAddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(16))
    val sideRead = Flipped(Decoupled(UInt(SideAddressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(32))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val front = withReset(childReset) {
    Module(new HpezFp32PredictiveFrontEnd16x16)
  }
  private val adapter = withReset(childReset) {
    Module(new HpezFp32EncodedSampleToDenseSideAtom16x16)
  }
  private val splitter = withReset(childReset) {
    Module(new DenseSideSplitter(16, 32))
  }
  private val store = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = 16,
      sideBits = 32,
      maxDenseItems = DenseCount,
      maxSideItems = DenseCount,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = true))
  }

  private val transactionActiveReg = RegInit(false.B)
  private val configReg = Reg(new HpezFp32FrontEndConfig16x16)
  private val frontConfigPendingReg = RegInit(false.B)
  private val storeConfigPendingReg = RegInit(false.B)
  private val expectedOrdinalReg = RegInit(0.U(8.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  abortChildrenReg := false.B
  errorValidReg := false.B
  io.config.ready := !transactionActiveReg && !abortChildrenReg
  when(io.config.fire) {
    configReg := io.config.bits
    transactionActiveReg := true.B
    frontConfigPendingReg := true.B
    storeConfigPendingReg := true.B
    expectedOrdinalReg := 0.U
  }

  front.io.config.valid := frontConfigPendingReg
  front.io.config.bits := configReg
  store.io.cfg.valid := storeConfigPendingReg
  store.io.cfg.bits.frameId := configReg.frameId
  store.io.cfg.bits.denseCount := DenseCount.U
  store.io.cfg.bits.metadata := configReg.levelErrorBoundBits.asUInt
  when(front.io.config.fire) { frontConfigPendingReg := false.B }
  when(store.io.cfg.fire) { storeConfigPendingReg := false.B }
  private val configurationComplete =
    transactionActiveReg &&
      !frontConfigPendingReg && !storeConfigPendingReg

  front.io.in.valid := io.in.valid && configurationComplete
  front.io.in.bits := io.in.bits
  io.in.ready := configurationComplete && front.io.in.ready

  private val sequenceInvalid =
    front.io.out.bits.frameId =/= configReg.frameId ||
      front.io.out.bits.ordinal =/= expectedOrdinalReg
  adapter.io.in.valid := front.io.out.valid && !sequenceInvalid
  adapter.io.in.bits := front.io.out.bits
  front.io.out.ready := Mux(sequenceInvalid, true.B, adapter.io.in.ready)
  private val sequenceError =
    front.io.out.fire && sequenceInvalid
  when(front.io.out.fire && !sequenceInvalid) {
    expectedOrdinalReg := expectedOrdinalReg + 1.U
  }

  splitter.io.in <> adapter.io.out
  store.io.denseIn <> splitter.io.dense
  store.io.sideIn <> splitter.io.side

  io.descriptor <> store.io.descriptor
  store.io.denseRead <> io.denseRead
  io.denseOut <> store.io.denseOut
  store.io.sideRead <> io.sideRead
  io.sideOut <> store.io.sideOut
  store.io.release.valid := io.release.valid && transactionActiveReg
  store.io.release.bits := io.release.bits
  io.release.ready := transactionActiveReg && store.io.release.ready
  when(store.io.release.fire) {
    transactionActiveReg := false.B
    frontConfigPendingReg := false.B
    storeConfigPendingReg := false.B
  }

  private val childErrors = Seq(
    front.io.error,
    adapter.io.error,
    splitter.io.error,
    store.io.error)
  private val childError = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  when(sequenceError || childError) {
    errorValidReg := true.B
    errorStatusReg := Mux(
      sequenceError, StreamStatus.ProtocolViolation, childErrorStatus)
    abortChildrenReg := true.B
    transactionActiveReg := false.B
    frontConfigPendingReg := false.B
    storeConfigPendingReg := false.B
    expectedOrdinalReg := 0.U
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := transactionActiveReg || frontConfigPendingReg ||
    storeConfigPendingReg || abortChildrenReg
}

object EmitHpezFp32EncodedSampleToDenseSideAtom16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32EncodedSampleToDenseSideAtom16x16,
    Array("--target-dir",
      "build/hpez_fp32_encoded_sample_to_dense_side_atom16x16"))
}

object EmitHpezFp32QuantizedArtifactStore16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32QuantizedArtifactStore16x16,
    Array("--target-dir",
      "build/hpez_fp32_quantized_artifact_store16x16"))
}
