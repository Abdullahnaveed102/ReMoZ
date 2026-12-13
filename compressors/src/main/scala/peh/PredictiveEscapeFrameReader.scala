/*
 * ReMoZ | peh | PredictiveEscapeFrameReader
 *
 * - Input: in (DenseSideStoredFrame).
 * - Outputs: config (PredictiveEscapeConfig), out (DenseSideAtom), error (StreamStatus).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.DenseSideJoiner
import modularhwcomp.protocol._
import modularhwcomp.storage.{
  DenseSideFrameReader,
  DenseSideFrameReaderAddressed
}

/**
  * Validating PEH1 view of generic bounded dense/side frame replay.
  *
  * Configuration metadata is released before any atom. The adapter verifies
  * PEH1's code-zero/side invariant and runtime bounds before generic storage
  * accepts the record, then uses the reusable joiner to restore atomic mapper
  * decisions. Restart-position anchors and reconstructed arithmetic remain the
  * responsibility of [[PredictiveEscapeReconstructor]], which checks them as
  * it commits the replayed stream.
  *
  * The addressed option preserves the same public semantic contract while
  * scanning the held input into independent memories. It replaces the
  * parallel code/side comparison and dynamically indexed retained record used
  * by the reference path; no metadata or atom is exposed before validation.
  */
class PredictiveEscapeFrameReader(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val useAddressedStorage: Boolean = false,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)
  require(!useAddressedStorage || maxFrameSamples >= 2,
    "addressed storage requires at least two frame slots")
  require(!useExplicitBlockRam || useAddressedStorage,
    "explicit block RAM requires addressed storage")

  private val metadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)
  private val maxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new DenseSideStoredFrame(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    )))
    val config = Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits))
    val out = Decoupled(new DenseSideAtom(7, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val joiner = Module(new DenseSideJoiner(7, sampleBits))

  val incomingErrorBound = io.in.bits.metadata(31, 0)
  val incomingRestartInterval =
    io.in.bits.metadata(metadataBits - 1, 32)
  val configMalformed = io.in.bits.denseCount === 0.U ||
    io.in.bits.denseCount > maxFrameSamples.U ||
    incomingErrorBound === 0.U || incomingErrorBound > maxError.U(32.W) ||
    incomingRestartInterval === 0.U ||
    incomingRestartInterval > io.in.bits.denseCount

  // The reference implementation checks every code/side pair in one cycle.
  // The addressed reader instead enforces the zero-code sentinel while it
  // captures one entry per cycle, avoiding a second parallel comparison cone.
  val semanticMismatch = if (useAddressedStorage) {
    configMalformed
  } else {
    val codeSideMismatch = (0 until maxFrameSamples).map { index =>
      index.U < io.in.bits.denseCount &&
        (io.in.bits.denseNeedsSide(index) =/=
          (io.in.bits.denseData(index) === 0.U))
    }.reduce(_ || _)
    configMalformed || codeSideMismatch
  }

  val readerInputReady = WireDefault(false.B)
  val readerMetadataValid = WireDefault(false.B)
  val readerMetadataBits = WireDefault(0.U.asTypeOf(
    new DenseSideFrameMetadata(
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    )
  ))
  val readerError = Wire(Valid(StreamStatus()))
  readerError.valid := false.B
  readerError.bits := StreamStatus.Success

  if (useAddressedStorage) {
    val reader = Module(new DenseSideFrameReaderAddressed(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
    reader.io.in.valid := io.in.valid && !semanticMismatch
    reader.io.in.bits := io.in.bits
    readerInputReady := reader.io.in.ready
    readerMetadataValid := reader.io.metadata.valid
    readerMetadataBits := reader.io.metadata.bits
    reader.io.metadata.ready := io.config.ready
    joiner.io.dense <> reader.io.dense
    joiner.io.side <> reader.io.side
    readerError := reader.io.error
  } else {
    val reader = Module(new DenseSideFrameReader(
      7,
      sampleBits,
      maxFrameSamples,
      maxFrameSamples,
      frameIdBits = 16,
      metadataBits = metadataBits
    ))
    reader.io.in.valid := io.in.valid && !semanticMismatch
    reader.io.in.bits := io.in.bits
    readerInputReady := reader.io.in.ready
    readerMetadataValid := reader.io.metadata.valid
    readerMetadataBits := reader.io.metadata.bits
    reader.io.metadata.ready := io.config.ready
    joiner.io.dense <> reader.io.dense
    joiner.io.side <> reader.io.side
    readerError := reader.io.error
  }

  io.in.ready := Mux(
    io.in.valid && semanticMismatch,
    true.B,
    readerInputReady
  )
  val semanticError = io.in.fire && semanticMismatch

  io.config.valid := readerMetadataValid
  io.config.bits.frameId := readerMetadataBits.frameId
  io.config.bits.sampleCount := readerMetadataBits.denseCount
  io.config.bits.errorBound := readerMetadataBits.metadata(31, 0)
  io.config.bits.restartInterval :=
    readerMetadataBits.metadata(metadataBits - 1, 32)

  io.out <> joiner.io.out

  io.error.valid := semanticError || readerError.valid
  io.error.bits := Mux(
    semanticError,
    Mux(configMalformed,
      StreamStatus.UnsupportedConfig,
      StreamStatus.MalformedStream),
    readerError.bits
  )
}

/** Emits the initial UInt16 PEH1 bounded-frame reader adapter. */
object EmitPredictiveEscapeFrameReaderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFrameReader(16, signedData = false, 64),
    Array("--target-dir", "build/predictive_escape_frame_reader_u16")
  )
}

/** Emits the selected addressed explicit-memory UInt16 PEH1 frame reader. */
object EmitPredictiveEscapeFrameReaderAddressedUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeFrameReader(
      16,
      signedData = false,
      maxFrameSamples = 64,
      useAddressedStorage = true,
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/predictive_escape_frame_reader_addressed_u16")
  )
}
