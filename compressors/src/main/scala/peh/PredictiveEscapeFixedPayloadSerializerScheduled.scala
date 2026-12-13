/*
 * ReMoZ | peh | PredictiveEscapeFixedPayloadSerializerScheduled
 *
 * - Inputs: cfg (PredictiveEscapeHeader), in (DenseSideStoredFrame).
 * - Outputs: out (ByteBeat), error (StreamStatus).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ScalarSampleLittleEndianSerializer
import modularhwcomp.coding.LsbBitReservoirWriter
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameReaderAddressed

/**
  * Scheduled physical implementation of the exact PEH1 fixed payload.
  *
  * The semantic serializer accepts a prepacked whole-frame record and copies
  * that record into a second wide register before emitting bytes. This variant
  * instead accepts the canonical dense/side record, reuses the generic
  * addressed reader to validate and retain it, packs replayed seven-bit codes
  * with [[LsbBitReservoirWriter]], and emits side samples through
  * [[ScalarSampleLittleEndianSerializer]].
  *
  * The frame is fully captured and validated before the configuration handshake
  * is released. This ordering prevents the complete-file assembler from
  * emitting any header byte before deep padding, cardinality, sentinel, and
  * metadata checks pass. Arbitrary output stalls cannot change bytes or markers.
  */
class PredictiveEscapeFixedPayloadSerializerScheduled(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val useExplicitBlockRam: Boolean = false,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)

  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      16,
      MetadataBits
    )))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  abortChildrenReg := false.B
  val childReset = reset.asBool || abortChildrenReg
  private val reader = withReset(childReset) {
    Module(new DenseSideFrameReaderAddressed(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }
  private val densePacker = withReset(childReset) {
    Module(new LsbBitReservoirWriter(maxFieldBits = 7, wordBits = 8))
  }
  private val sideSerializer = withReset(childReset) {
    Module(new ScalarSampleLittleEndianSerializer(sampleBits))
  }

  val sAwaitFrame :: sAwaitMetadata :: sAwaitConfig :: sDense :: sSide :: Nil =
    Enum(5)
  val stateReg = RegInit(sAwaitFrame)
  val capturedMetadataReg = Reg(new DenseSideFrameMetadata(
    maxFrameSamples,
    maxFrameSamples,
    16,
    MetadataBits
  ))
  val sideInputCountReg = RegInit(0.U(CountBits.W))

  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B

  val incomingHeaderValid =
    if (validateHeaderInput) {
      PredictiveEscapePayloadChecks.fixedHeaderValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples)
    } else true.B
  val incomingExpectedMetadata =
    PredictiveEscapePayloadChecks.metadataFromHeader(
      io.cfg.bits, maxFrameSamples)
  val incomingConfigMatchesFrame =
    io.cfg.bits.frameId === capturedMetadataReg.frameId &&
      io.cfg.bits.sampleCount(CountBits - 1, 0) ===
        capturedMetadataReg.denseCount &&
      io.cfg.bits.sideCount(CountBits - 1, 0) ===
        capturedMetadataReg.sideCount &&
      incomingExpectedMetadata === capturedMetadataReg.metadata
  val incomingConfigAccepted =
    incomingHeaderValid && incomingConfigMatchesFrame
  val configError =
    stateReg === sAwaitConfig && io.cfg.valid && !incomingConfigAccepted

  reader.io.in.valid := stateReg === sAwaitFrame && io.in.valid
  reader.io.in.bits := io.in.bits
  io.in.ready := stateReg === sAwaitFrame && reader.io.in.ready
  reader.io.metadata.ready := stateReg === sAwaitMetadata

  densePacker.io.in.valid := stateReg === sDense && reader.io.dense.valid
  densePacker.io.in.bits.data := reader.io.dense.bits.data
  densePacker.io.in.bits.bitCount := 7.U
  densePacker.io.in.bits.frameStart := reader.io.dense.bits.frameStart
  densePacker.io.in.bits.frameEnd := reader.io.dense.bits.frameEnd
  reader.io.dense.ready := stateReg === sDense && densePacker.io.in.ready

  val nextSideInputCount = sideInputCountReg + 1.U
  sideSerializer.io.in.valid := stateReg === sSide && reader.io.side.valid
  sideSerializer.io.in.bits.samples(0) := reader.io.side.bits.data
  sideSerializer.io.in.bits.nSamples := 1.U
  sideSerializer.io.in.bits.frameStart := sideInputCountReg === 0.U
  sideSerializer.io.in.bits.frameEnd :=
    nextSideInputCount === capturedMetadataReg.sideCount
  reader.io.side.ready := stateReg === sSide && sideSerializer.io.in.ready

  val denseOutputSelected = stateReg === sDense
  val sideOutputSelected = stateReg === sSide
  val selectedOutputValid = Mux(
    denseOutputSelected,
    densePacker.io.out.valid,
    Mux(sideOutputSelected, sideSerializer.io.out.valid, false.B)
  )
  val selectedOutputData = Mux(
    denseOutputSelected,
    densePacker.io.out.bits.data,
    sideSerializer.io.out.bits.data
  )
  val densePayloadEnds =
    densePacker.io.out.bits.frameEnd &&
      capturedMetadataReg.sideCount === 0.U
  val selectedOutputFrameStart =
    denseOutputSelected && densePacker.io.out.bits.frameStart
  val selectedOutputFrameEnd = Mux(
    denseOutputSelected,
    densePayloadEnds,
    Mux(sideOutputSelected, sideSerializer.io.out.bits.frameEnd, false.B)
  )

  // The configuration cannot be accepted until deep frame validation and
  // metadata publication have completed. A bad configuration is consumed with
  // a same-cycle error so a connected file assembler is reset before emitting.
  io.cfg.ready := stateReg === sAwaitConfig
  io.out.valid := selectedOutputValid
  io.out.bits.data := selectedOutputData
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := selectedOutputFrameStart
  io.out.bits.frameEnd := selectedOutputFrameEnd
  densePacker.io.out.ready := denseOutputSelected && io.out.ready
  sideSerializer.io.out.ready := sideOutputSelected && io.out.ready
  io.error.valid := errorValidReg || configError
  io.error.bits := Mux(
    configError, StreamStatus.ProtocolViolation, errorStatusReg)

  def clearTransactionState(): Unit = {
    sideInputCountReg := 0.U
  }

  def fail(status: StreamStatus.Type): Unit = {
    stateReg := sAwaitFrame
    abortChildrenReg := true.B
    clearTransactionState()
    errorValidReg := true.B
    errorStatusReg := status
  }

  // The addressed reader accepts the input only after its final validation
  // cycle, so the upstream retained record is never copied into this module.
  when(io.in.fire) {
    stateReg := sAwaitMetadata
  }

  when(reader.io.metadata.fire) {
    capturedMetadataReg := reader.io.metadata.bits
    stateReg := sAwaitConfig
  }

  when(io.cfg.fire) {
    when(incomingConfigAccepted) {
      clearTransactionState()
      stateReg := sDense
    }.otherwise {
      // configError is also visible combinationally on this handshake.
      stateReg := sAwaitFrame
      abortChildrenReg := true.B
      clearTransactionState()
    }
  }

  when(densePacker.io.out.fire && densePacker.io.out.bits.frameEnd &&
      capturedMetadataReg.sideCount =/= 0.U) {
    sideInputCountReg := 0.U
    stateReg := sSide
  }

  when(sideSerializer.io.in.fire) {
    sideInputCountReg := nextSideInputCount
  }

  when(io.out.fire && io.out.bits.frameEnd) {
    stateReg := sAwaitFrame
    clearTransactionState()
  }

  when(reader.io.error.valid) {
    fail(reader.io.error.bits)
  }
  when(sideSerializer.io.error.valid) {
    fail(sideSerializer.io.error.bits)
  }
}

/** Emits the explicit-memory UInt16 scheduled serializer for characterization. */
object EmitPredictiveEscapeFixedPayloadSerializerScheduledUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFixedPayloadSerializerScheduled(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_fixed_payload_serializer_scheduled_u16"
    )
  )
}
