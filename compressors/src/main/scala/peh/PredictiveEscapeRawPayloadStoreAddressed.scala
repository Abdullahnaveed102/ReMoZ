/*
 * ReMoZ | peh | PredictiveEscapeRawPayloadStoreAddressed
 *
 * - Inputs: cfg (PredictiveEscapeHeader), in (ByteBeat), denseRead (UInt), release
 *   (UInt).
 * - Outputs: descriptor (DenseSideFrameMetadata), denseOut (DenseSideDenseBeat), error
 *   (StreamStatus).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ScalarSampleLittleEndianParser
import modularhwcomp.families.predictiveescapehuffman.PredictiveEscapeRawFrameStoreAddressed
import modularhwcomp.protocol._

/**
  * Parses an exact PEH1 raw payload directly into addressed sample storage.
  *
  * The byte parser and reusable store remain scalar throughout: a complete
  * 4,096-sample frame is never materialized as a public or retained `Vec`.
  * Header arithmetic, little-endian sample framing, store cardinality, and
  * release identity are all checked before the next transaction is accepted.
  */
class PredictiveEscapeRawPayloadStoreAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val validateHeaderInput: Boolean = true,
    val useExplicitBlockRam: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val AddressBits = log2Ceil(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, 2, 16, MetadataBits))
    val denseRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(sampleBits))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  abortChildrenReg := false.B
  val childReset = reset.asBool || abortChildrenReg
  private val parser = withReset(childReset) {
    Module(new ScalarSampleLittleEndianParser(sampleBits))
  }
  private val store = withReset(childReset) {
    Module(new PredictiveEscapeRawFrameStoreAddressed(
      sampleBits,
      signedData,
      maxFrameSamples,
      useExplicitBlockRam
    ))
  }

  val activeReg = RegInit(false.B)
  val descriptorConsumedReg = RegInit(false.B)
  val activeFrameIdReg = Reg(UInt(16.W))
  val localErrorValidReg = RegInit(false.B)
  val localErrorStatusReg = RegInit(StreamStatus.MalformedStream)
  localErrorValidReg := false.B

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.rawHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B

  store.io.config.valid :=
    io.cfg.valid && headerValid && !activeReg && !abortChildrenReg
  store.io.config.bits.frameId := io.cfg.bits.frameId
  store.io.config.bits.sampleCount :=
    io.cfg.bits.sampleCount(log2Ceil(maxFrameSamples + 1) - 1, 0)
  store.io.config.bits.errorBound := io.cfg.bits.errorBound
  store.io.config.bits.restartInterval :=
    io.cfg.bits.restartInterval(log2Ceil(maxFrameSamples + 1) - 1, 0)
  io.cfg.ready := !activeReg && !abortChildrenReg && Mux(
    io.cfg.valid && !headerValid,
    true.B,
    store.io.config.ready
  )

  parser.io.in.valid := activeReg && io.in.valid
  parser.io.in.bits := io.in.bits
  io.in.ready := activeReg && parser.io.in.ready
  store.io.in <> parser.io.out

  io.descriptor <> store.io.descriptor
  store.io.denseRead <> io.denseRead
  io.denseOut <> store.io.denseOut
  store.io.release <> io.release

  val configError = io.cfg.fire && !headerValid
  val parseError = parser.io.error.valid
  val inputStoreError = store.io.error.valid && !descriptorConsumedReg
  val abortingError = parseError || inputStoreError

  io.error.valid :=
    localErrorValidReg || configError || parser.io.error.valid || store.io.error.valid
  io.error.bits := MuxCase(
    store.io.error.bits,
    Seq(
      localErrorValidReg -> localErrorStatusReg,
      configError -> StreamStatus.UnsupportedConfig,
      parser.io.error.valid -> parser.io.error.bits
    )
  )

  when(io.cfg.fire && headerValid) {
    activeReg := true.B
    descriptorConsumedReg := false.B
    activeFrameIdReg := io.cfg.bits.frameId
  }
  when(io.descriptor.fire) {
    descriptorConsumedReg := true.B
  }
  when(io.release.fire && io.release.bits === activeFrameIdReg) {
    activeReg := false.B
    descriptorConsumedReg := false.B
  }
  when(abortingError) {
    abortChildrenReg := true.B
    activeReg := false.B
    descriptorConsumedReg := false.B
  }
}

object EmitPredictiveEscapeRawPayloadStoreAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeRawPayloadStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_raw_payload_store_addressed_uint16_4096"
    )
  )
}
