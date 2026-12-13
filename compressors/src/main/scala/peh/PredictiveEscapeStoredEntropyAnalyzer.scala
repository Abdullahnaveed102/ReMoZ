/*
 * ReMoZ | peh | PredictiveEscapeStoredEntropyAnalyzer
 *
 * - Inputs: config (PredictiveEscapeConfig), in (DenseSideAtom).
 * - Outputs: out (PredictiveEscapeEntropyAnalysis), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Connected PEH1 mapped-frame store and address-driven entropy-analysis client.
  *
  * This boundary proves that mapper atoms can be captured once in shared BRAM
  * and analyzed without constructing or recapturing a frame-wide canonical
  * bundle. The wrapper releases the retained frame only after its analysis is
  * accepted, making it a self-contained characterization target. A complete
  * compressor will move release ownership to its phase scheduler so the same
  * stored frame can subsequently feed fixed-width and Huffman payload writers.
  */
class PredictiveEscapeStoredEntropyAnalyzer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= math.max(1, maxCodeEntries - 1))

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new DenseSideAtom(7, sampleBits)))
    val out = Decoupled(new PredictiveEscapeEntropyAnalysis(
      maxFrameSamples, maxCodeEntries, maxCodeBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val store = Module(new PredictiveEscapeFrameStoreAddressed(
    sampleBits = sampleBits,
    signedData = signedData,
    maxFrameSamples = maxFrameSamples,
    useExplicitBlockRam = useExplicitBlockRam
  ))
  private val analyzer = Module(new PredictiveEscapeEntropyAnalyzerReadClient(
    sampleBits = sampleBits,
    signedData = signedData,
    maxFrameSamples = maxFrameSamples,
    maxCodeEntries = maxCodeEntries,
    maxCodeBits = maxCodeBits
  ))

  store.io.config <> io.config
  store.io.in <> io.in
  analyzer.io.descriptor <> store.io.descriptor
  store.io.denseRead <> analyzer.io.denseRead
  analyzer.io.denseIn <> store.io.denseOut

  // Entropy analysis needs only the validated side cardinality in the scalar
  // descriptor; the retained side values stay untouched for later payload use.
  store.io.sideRead.valid := false.B
  store.io.sideRead.bits := 0.U
  store.io.sideOut.ready := false.B

  io.out <> analyzer.io.out

  val frameBusyReg = RegInit(false.B)
  val descriptorAcceptedReg = RegInit(false.B)
  val releasePendingReg = RegInit(false.B)
  val releaseFrameIdReg = Reg(UInt(16.W))

  store.io.release.valid := releasePendingReg
  store.io.release.bits := releaseFrameIdReg

  val storeError = store.io.error.valid
  val analyzerError = analyzer.io.error.valid
  io.error.valid := storeError || analyzerError
  io.error.bits := Mux(
    storeError,
    store.io.error.bits,
    analyzer.io.error.bits
  )
  io.busy := frameBusyReg || analyzer.io.busy || releasePendingReg

  when(io.config.fire) {
    frameBusyReg := true.B
    descriptorAcceptedReg := false.B
    releasePendingReg := false.B
    releaseFrameIdReg := io.config.bits.frameId
  }
  when(analyzer.io.descriptor.fire) {
    descriptorAcceptedReg := true.B
    releaseFrameIdReg := analyzer.io.descriptor.bits.frameId
  }
  when(io.out.fire) {
    releasePendingReg := true.B
    releaseFrameIdReg := io.out.bits.frameId
  }
  when(analyzerError) {
    releasePendingReg := descriptorAcceptedReg
    when(!descriptorAcceptedReg) {
      frameBusyReg := false.B
    }
  }
  when(storeError) {
    when(descriptorAcceptedReg) {
      releasePendingReg := true.B
    }.otherwise {
      frameBusyReg := false.B
      releasePendingReg := false.B
    }
  }
  when(store.io.release.fire) {
    frameBusyReg := false.B
    descriptorAcceptedReg := false.B
    releasePendingReg := false.B
  }
}

/** Emits the connected production-capacity PEH1 store/analyzer boundary. */
object EmitPredictiveEscapeStoredEntropyAnalyzerUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeStoredEntropyAnalyzer(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_stored_entropy_analyzer_uint16_4096"
    )
  )
}
