/*
 * ReMoZ | peh | PredictiveEscapeRawFrameStoreAddressed
 *
 * - Inputs: config (PredictiveEscapeConfig), in (SampleBeat), denseRead (UInt), release
 *   (UInt).
 * - Outputs: descriptor (DenseSideFrameMetadata), denseOut (DenseSideDenseBeat), error
 *   (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/**
  * Retains the exact raw PEH1 candidate in addressed sample memory.
  *
  * Raw samples are represented as a dense-only generic frame with an empty
  * side stream. The adapter validates PEH1 configuration and preserves the
  * error-bound/restart metadata, while the reusable store owns all capacity,
  * markers, addressed replay, and release behavior. No frame-wide raw record
  * is materialized at the public boundary.
  */
class PredictiveEscapeRawFrameStoreAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val useExplicitBlockRam: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)
    ))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, 2, 16, MetadataBits
    ))
    val denseRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(sampleBits))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
  })

  private val abortChildReg = RegInit(false.B)
  private val frameActiveReg = RegInit(false.B)
  private val descriptorConsumedReg = RegInit(false.B)
  private val activeFrameIdReg = Reg(UInt(16.W))
  private val childReset = reset.asBool || abortChildReg
  private val store = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = sampleBits,
      sideBits = 1,
      maxDenseItems = maxFrameSamples,
      maxSideItems = 2,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = None,
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }

  private val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > MaxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount

  store.io.cfg.valid :=
    io.config.valid && !configMalformed && !frameActiveReg
  store.io.cfg.bits.frameId := io.config.bits.frameId
  store.io.cfg.bits.denseCount := io.config.bits.sampleCount
  store.io.cfg.bits.metadata := Cat(
    io.config.bits.restartInterval,
    io.config.bits.errorBound
  )
  io.config.ready := !frameActiveReg && store.io.cfg.ready

  store.io.denseIn.valid := frameActiveReg && io.in.valid
  store.io.denseIn.bits.data := io.in.bits.samples(0)
  store.io.denseIn.bits.needsSide := false.B
  store.io.denseIn.bits.frameStart := io.in.bits.frameStart
  store.io.denseIn.bits.frameEnd := io.in.bits.frameEnd
  io.in.ready := frameActiveReg && store.io.denseIn.ready
  store.io.sideIn.valid := false.B
  store.io.sideIn.bits.data := 0.U

  io.descriptor <> store.io.descriptor
  store.io.denseRead <> io.denseRead
  io.denseOut <> store.io.denseOut
  store.io.sideRead.valid := false.B
  store.io.sideRead.bits := 0.U
  store.io.sideOut.ready := false.B
  store.io.release <> io.release

  private val configError = io.config.fire && configMalformed
  private val inputStoreError =
    store.io.error.valid && !descriptorConsumedReg
  io.error.valid := configError || store.io.error.valid
  io.error.bits := Mux(
    configError,
    StreamStatus.UnsupportedConfig,
    store.io.error.bits
  )

  abortChildReg := false.B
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
  when(inputStoreError) {
    abortChildReg := true.B
    frameActiveReg := false.B
    descriptorConsumedReg := false.B
  }
}

object EmitPredictiveEscapeRawFrameStoreAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawFrameStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_raw_frame_store_addressed_uint16_4096"
    )
  )
}
