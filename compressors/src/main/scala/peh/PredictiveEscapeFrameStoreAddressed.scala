/*
 * ReMoZ | peh | PredictiveEscapeFrameStoreAddressed
 *
 * - Inputs: config, in, denseRead, sideRead, release.
 * - Outputs: descriptor, denseOut, sideOut, error.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideSplitter
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/**
  * PEH1 adapter that retains mapped atoms directly in reusable addressed
  * storage instead of publishing a frame-wide canonical record.
  *
  * The PEH1-specific work is deliberately narrow: validate runtime prediction
  * configuration, preserve error-bound/restart metadata, and separate each
  * mapper atom into generic dense and ordered-side streams. The reusable store
  * owns all memory, descriptor, addressed-read, release, and bounds behavior.
  * A stored frame may be scanned repeatedly by sequential analysis/format
  * phases before its matching frame id is released.
  */
class PredictiveEscapeFrameStoreAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val metadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val addressBits = log2Ceil(maxFrameSamples)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new DenseSideAtom(7, sampleBits)))

    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    ))
    val denseRead = Flipped(Decoupled(UInt(addressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(7))
    val sideRead = Flipped(Decoupled(UInt(addressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(sampleBits))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  val frameActiveReg = RegInit(false.B)
  val descriptorConsumedReg = RegInit(false.B)
  val activeFrameIdReg = Reg(UInt(16.W))
  val childReset = reset.asBool || abortChildrenReg

  private val splitter = withReset(childReset) {
    Module(new DenseSideSplitter(7, sampleBits))
  }
  private val store = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = 7,
      sideBits = sampleBits,
      maxDenseItems = maxFrameSamples,
      maxSideItems = maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }

  val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > maxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount

  store.io.cfg.valid :=
    io.config.valid && !configMalformed &&
      !abortChildrenReg && !frameActiveReg
  store.io.cfg.bits.frameId := io.config.bits.frameId
  store.io.cfg.bits.denseCount := io.config.bits.sampleCount
  store.io.cfg.bits.metadata := Cat(
    io.config.bits.restartInterval,
    io.config.bits.errorBound
  )
  io.config.ready :=
    !abortChildrenReg && !frameActiveReg && store.io.cfg.ready

  splitter.io.in.valid :=
    io.in.valid && !abortChildrenReg && frameActiveReg
  splitter.io.in.bits := io.in.bits
  io.in.ready :=
    !abortChildrenReg && frameActiveReg && splitter.io.in.ready
  store.io.denseIn <> splitter.io.dense
  store.io.sideIn <> splitter.io.side

  io.descriptor <> store.io.descriptor

  store.io.denseRead.valid := io.denseRead.valid
  store.io.denseRead.bits := io.denseRead.bits
  io.denseRead.ready := store.io.denseRead.ready
  io.denseOut <> store.io.denseOut

  store.io.sideRead.valid := io.sideRead.valid
  store.io.sideRead.bits := io.sideRead.bits
  io.sideRead.ready := store.io.sideRead.ready
  io.sideOut <> store.io.sideOut

  store.io.release.valid := io.release.valid
  store.io.release.bits := io.release.bits
  io.release.ready := store.io.release.ready

  val localConfigError = io.config.fire && configMalformed
  val inputStoreError =
    store.io.error.valid && !descriptorConsumedReg
  val abortingError = splitter.io.error.valid || inputStoreError

  io.error.valid :=
    localConfigError || splitter.io.error.valid || store.io.error.valid
  io.error.bits := Mux(
    localConfigError,
    StreamStatus.UnsupportedConfig,
    Mux(
      splitter.io.error.valid,
      splitter.io.error.bits,
      store.io.error.bits
    )
  )

  abortChildrenReg := false.B
  when(io.config.fire && !configMalformed) {
    frameActiveReg := true.B
    descriptorConsumedReg := false.B
    activeFrameIdReg := io.config.bits.frameId
  }
  when(io.descriptor.fire) {
    descriptorConsumedReg := true.B
  }
  when(io.release.fire && io.release.bits === activeFrameIdReg) {
    frameActiveReg := false.B
    descriptorConsumedReg := false.B
  }
  when(abortingError) {
    abortChildrenReg := true.B
    frameActiveReg := false.B
    descriptorConsumedReg := false.B
  }
}

/** Emits the production-depth UInt16 PEH1 mapped-frame storage adapter. */
object EmitPredictiveEscapeFrameStoreAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFrameStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_frame_store_addressed_uint16_4096"
    )
  )
}
