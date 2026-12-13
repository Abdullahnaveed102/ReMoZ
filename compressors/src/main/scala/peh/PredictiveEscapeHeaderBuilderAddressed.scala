/*
 * ReMoZ | peh | PredictiveEscapeHeaderBuilderAddressed
 *
 * - Inputs: config (PredictiveEscapeConfig), decision
 *   (PredictiveEscapeCandidateDecision).
 * - Outputs: out (PredictiveEscapeHeader), error (StreamStatus).
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Builds an exact PEH1 header from scalar addressed-store selection metadata.
  *
  * This is the production counterpart of [[PredictiveEscapeHeaderBuilder]].
  * It accepts only [[PredictiveEscapeCandidateDecision]]; the codebook and tree
  * remain in their owner store instead of crossing the header boundary inside
  * a frame-wide selected-candidate record.
  */
class PredictiveEscapeHeaderBuilderAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val SampleBytes = sampleBits / 8
  private val MaxError =
    if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
    else (BigInt(1) << sampleBits) - 1

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)
    ))
    val decision = Flipped(Decoupled(new PredictiveEscapeCandidateDecision(
      maxFrameSamples, maxCodeEntries, maxCodeBits
    )))
    val out = Decoupled(new PredictiveEscapeHeader)
    val error = Valid(StreamStatus())
  })

  private val configReg = Reg(
    new PredictiveEscapeConfig(maxFrameSamples, sampleBits)
  )
  private val configValidReg = RegInit(false.B)
  private val outReg = Reg(new PredictiveEscapeHeader)
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  private val configMalformed =
    io.config.bits.sampleCount === 0.U ||
      io.config.bits.sampleCount > maxFrameSamples.U ||
      io.config.bits.errorBound === 0.U ||
      io.config.bits.errorBound > MaxError.U(32.W) ||
      io.config.bits.restartInterval === 0.U ||
      io.config.bits.restartInterval > io.config.bits.sampleCount

  private val decision = io.decision.bits
  private val sampleCount = decision.sampleCount.pad(64)
  private val sideCount = decision.sideCount.pad(64)
  private val leafCount = decision.leafCount.pad(64)
  private val entropyBits = decision.entropyBitCount.pad(64)
  private val rawBytes = sampleCount * SampleBytes.U
  private val fixedBytes = ((sampleCount * 7.U + 7.U) >> 3) +
    sideCount * SampleBytes.U
  private val expectedTreeBytes = leafCount * 3.U - 1.U
  private val huffmanBytes = expectedTreeBytes +
    ((entropyBits + 7.U) >> 3) + sideCount * SampleBytes.U
  // PEH1's production code bound is 127. Expressing x*127 as (x<<7)-x
  // prevents a frame-level validity predicate from consuming a DSP and then
  // driving every header-register clock enable. Other bounds stay exact.
  private val maxEntropyBits =
    if ((maxCodeBits & (maxCodeBits + 1)) == 0) {
      val shifted = sampleCount << log2Ceil(maxCodeBits + 1)
      (shifted - sampleCount)(63, 0)
    } else {
      sampleCount * maxCodeBits.U
    }

  private val identityValid =
    decision.frameId === configReg.frameId &&
      decision.sampleCount === configReg.sampleCount &&
      decision.sampleCount =/= 0.U &&
      decision.sampleCount <= maxFrameSamples.U &&
      decision.sideCount <= decision.sampleCount
  private val rawValid =
    decision.selectedPayloadBytes.pad(64) === rawBytes &&
      decision.rawPayloadBytes.pad(64) === rawBytes
  private val fixedValid =
    decision.selectedPayloadBytes.pad(64) === fixedBytes &&
      decision.fixedPayloadBytes.pad(64) === fixedBytes
  private val huffmanValid =
    decision.leafCount =/= 0.U &&
      decision.leafCount <= maxCodeEntries.U &&
      decision.leafCount.pad(64) <= sampleCount &&
      decision.treeByteCount.pad(64) === expectedTreeBytes &&
      entropyBits >= sampleCount && entropyBits <= maxEntropyBits &&
      decision.selectedPayloadBytes.pad(64) === huffmanBytes &&
      decision.huffmanPayloadBytes.pad(64) === huffmanBytes
  private val selectedValid = identityValid && MuxLookup(
    decision.mode,
    false.B,
    Seq(
      PredictiveEscapeMode.raw -> rawValid,
      PredictiveEscapeMode.fixed -> fixedValid,
      PredictiveEscapeMode.huffman -> huffmanValid
    )
  )

  io.config.ready := !configValidReg && !outValidReg
  io.decision.ready := configValidReg && !outValidReg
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
  when(io.decision.fire) {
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

object EmitPredictiveEscapeHeaderBuilderAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHeaderBuilderAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_header_builder_addressed_uint16_4096"
    )
  )
}
