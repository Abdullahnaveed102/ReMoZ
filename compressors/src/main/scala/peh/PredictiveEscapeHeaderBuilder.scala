/*
 * ReMoZ | peh | PredictiveEscapeHeaderBuilder
 *
 * - Inputs: config (PredictiveEscapeConfig), selected
 *   (PredictiveEscapeSelectedCandidate).
 * - Outputs: out (PredictiveEscapeHeader), error (StreamStatus).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Converts one PEH1 configuration and selected candidate into exact metadata.
  *
  * Configuration arrives at frame start and is retained in a small register;
  * the much larger entropy-artifact record remains under upstream Decoupled
  * ownership until selection completes. The adapter independently recomputes
  * the winning mode's payload size, checks frame identity and prediction bounds,
  * and publishes only the fields relevant to that mode. Raw mode therefore
  * carries no mapped side count, while fixed mode omits tree/entropy metadata.
  */
class PredictiveEscapeHeaderBuilder(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val SampleBytes = sampleBits / 8
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val selected = Flipped(Decoupled(new PredictiveEscapeSelectedCandidate(
      maxFrameSamples, maxCodeEntries, maxCodeBits)))
    val out = Decoupled(new PredictiveEscapeHeader)
    val error = Valid(StreamStatus())
  })

  val configReg = Reg(new PredictiveEscapeConfig(maxFrameSamples, sampleBits))
  val configValidReg = RegInit(false.B)
  val outReg = Reg(new PredictiveEscapeHeader)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > MaxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount

  val decision = io.selected.bits.decision
  val sampleCount = decision.sampleCount.pad(64)
  val sideCount = decision.sideCount.pad(64)
  val leafCount = decision.leafCount.pad(64)
  val entropyBits = decision.entropyBitCount.pad(64)
  val rawBytes = sampleCount * SampleBytes.U
  val fixedBytes = ((sampleCount * 7.U + 7.U) >> 3) +
    sideCount * SampleBytes.U
  val expectedTreeBytes = leafCount * 3.U - 1.U
  val huffmanBytes = expectedTreeBytes + ((entropyBits + 7.U) >> 3) +
    sideCount * SampleBytes.U
  val maxEntropyBits = sampleCount * maxCodeBits.U

  val identityValid =
    decision.frameId === configReg.frameId &&
      decision.sampleCount === configReg.sampleCount &&
      decision.sampleCount =/= 0.U &&
      decision.sampleCount <= maxFrameSamples.U &&
      decision.sideCount <= decision.sampleCount
  val rawValid =
    decision.selectedPayloadBytes.pad(64) === rawBytes &&
      decision.rawPayloadBytes.pad(64) === rawBytes
  val fixedValid =
    decision.selectedPayloadBytes.pad(64) === fixedBytes &&
      decision.fixedPayloadBytes.pad(64) === fixedBytes
  val huffmanValid =
    decision.leafCount =/= 0.U &&
      decision.leafCount <= maxCodeEntries.U &&
      decision.leafCount.pad(64) <= sampleCount &&
      decision.treeByteCount.pad(64) === expectedTreeBytes &&
      entropyBits >= sampleCount && entropyBits <= maxEntropyBits &&
      decision.selectedPayloadBytes.pad(64) === huffmanBytes &&
      decision.huffmanPayloadBytes.pad(64) === huffmanBytes
  val selectedValid = identityValid && MuxLookup(
    decision.mode,
    false.B,
    Seq(
      PredictiveEscapeMode.raw -> rawValid,
      PredictiveEscapeMode.fixed -> fixedValid,
      PredictiveEscapeMode.huffman -> huffmanValid
    )
  )

  io.config.ready := !configValidReg && !outValidReg
  io.selected.ready := configValidReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.config.fire) {
    when(configMalformed) {
      configValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.config.bits
      configValidReg := true.B
    }
  }

  when(io.selected.fire) {
    configValidReg := false.B
    when(selectedValid) {
      outReg.mode := decision.mode
      outReg.signedData := signedData.B
      outReg.sampleBytes := SampleBytes.U
      outReg.frameId := decision.frameId
      outReg.sampleCount := decision.sampleCount
      outReg.errorBound := configReg.errorBound
      outReg.restartInterval := configReg.restartInterval
      outReg.sideCount := Mux(
        decision.mode === PredictiveEscapeMode.raw,
        0.U,
        decision.sideCount
      )
      outReg.leafCount := Mux(
        decision.mode === PredictiveEscapeMode.huffman,
        decision.leafCount,
        0.U
      )
      outReg.treeBytes := Mux(
        decision.mode === PredictiveEscapeMode.huffman,
        decision.treeByteCount,
        0.U
      )
      outReg.entropyBitCount := Mux(
        decision.mode === PredictiveEscapeMode.huffman,
        decision.entropyBitCount,
        0.U
      )
      outReg.payloadByteCount := decision.selectedPayloadBytes
      outValidReg := true.B
    }.otherwise {
      outValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }
}

object EmitPredictiveEscapeHeaderBuilderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHeaderBuilder(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63
    ),
    Array("--target-dir", "build/predictive_escape_header_builder_u16")
  )
}
