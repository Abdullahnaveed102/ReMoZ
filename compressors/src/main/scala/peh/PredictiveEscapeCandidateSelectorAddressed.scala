/*
 * ReMoZ | peh | PredictiveEscapeCandidateSelectorAddressed
 *
 * - Inputs: descriptor (SparseHuffmanArtifactDescriptor), entropy
 *   (SparseHuffmanEntropyBitCountResult).
 * - Outputs: out (PredictiveEscapeCandidateDecision), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Scalar PEH1 raw/fixed/Huffman candidate selection for retained artifacts.
  *
  * The whole-record selector remains the bounded semantic oracle. This client
  * accepts the addressed store's scalar descriptor independently from the
  * exact addressed entropy-count result and publishes only the section-cost
  * decision. The codebook and tree stay in their owner store for later payload
  * clients, eliminating two frame-wide records from the selection boundary.
  *
  * Raw, fixed, Huffman, and compact-tree byte costs cross one register stage
  * before mode comparison. This keeps the exact strict-smaller tie policy
  * while isolating the multiply/add cone from the selection/output cone.
  *
  * The low `sideCountBits` of descriptor metadata carry the validated PEH1
  * side-value count; higher metadata bits are uninterpreted by this module.
  */
class PredictiveEscapeCandidateSelectorAddressed(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val metadataBits: Int = 32,
    val frameIdBits: Int = 16
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1)
  require(maxCodeEntries >= 2 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1)
  require(metadataBits >= log2Ceil(maxFrameSamples + 1))
  require(frameIdBits == 16,
    "PEH1 serialized frame identifiers are fixed at 16 bits")

  private val SampleBytes = sampleBits / 8
  private val SideCountBits = log2Ceil(maxFrameSamples + 1)
  private val MaxNodes = 2 * maxCodeEntries - 1
  private val NodeCountBits = log2Ceil(MaxNodes + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new SparseHuffmanArtifactDescriptor(
        7,
        maxFrameSamples,
        maxCodeEntries,
        metadataBits,
        frameIdBits
      )
    ))
    val entropy = Flipped(Decoupled(
      new SparseHuffmanEntropyBitCountResult(
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits
      )
    ))
    val out = Decoupled(new PredictiveEscapeCandidateDecision(
      maxFrameSamples, maxCodeEntries, maxCodeBits
    ))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val descriptorHeldReg = RegInit(false.B)
  private val entropyHeldReg = RegInit(false.B)
  private val costPendingReg = RegInit(false.B)
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val rawBytesReg = Reg(UInt(32.W))
  private val fixedBytesReg = Reg(UInt(32.W))
  private val huffmanBytesReg = Reg(UInt(32.W))
  private val treeBytesReg = Reg(UInt(16.W))
  private val descriptorReg = Reg(new SparseHuffmanArtifactDescriptor(
    7,
    maxFrameSamples,
    maxCodeEntries,
    metadataBits,
    frameIdBits
  ))
  private val entropyReg = Reg(new SparseHuffmanEntropyBitCountResult(
    maxFrameSamples,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  private val outReg = Reg(new PredictiveEscapeCandidateDecision(
    maxFrameSamples, maxCodeEntries, maxCodeBits
  ))

  io.descriptor.ready :=
    !descriptorHeldReg && !costPendingReg && !outValidReg
  io.entropy.ready :=
    !entropyHeldReg && !costPendingReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.busy := descriptorHeldReg || entropyHeldReg ||
    costPendingReg || outValidReg
  errorValidReg := false.B

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    descriptorHeldReg := true.B
  }
  when(io.entropy.fire) {
    entropyReg := io.entropy.bits
    entropyHeldReg := true.B
  }
  when(io.out.fire) {
    outValidReg := false.B
  }

  private val pairReady = descriptorHeldReg && entropyHeldReg &&
    !costPendingReg && !outValidReg
  private val expectedNodeCount =
    (descriptorReg.entryCount << 1) - 1.U
  private val sideCount =
    descriptorReg.metadata(SideCountBits - 1, 0)
  private val pairInvalid =
    descriptorReg.frameId =/= entropyReg.frameId ||
      descriptorReg.symbolCount =/= entropyReg.symbolCount ||
      descriptorReg.entryCount =/= entropyReg.entryCount ||
      descriptorReg.symbolCount === 0.U ||
      descriptorReg.symbolCount > maxFrameSamples.U ||
      descriptorReg.entryCount === 0.U ||
      descriptorReg.entryCount > maxCodeEntries.U ||
      descriptorReg.entryCount > descriptorReg.symbolCount ||
      descriptorReg.nodeCount =/= expectedNodeCount ||
      descriptorReg.rootIndex.pad(NodeCountBits) + 1.U =/=
        descriptorReg.nodeCount ||
      sideCount > descriptorReg.symbolCount ||
      entropyReg.bitCount < descriptorReg.symbolCount ||
      entropyReg.bitCount >
        descriptorReg.symbolCount * maxCodeBits.U

  private val rawBytesWide =
    descriptorReg.symbolCount.pad(32) * SampleBytes.U
  private val denseBitsWide =
    descriptorReg.symbolCount.pad(32) * 7.U
  private val fixedDenseBytesWide = (denseBitsWide + 7.U) >> 3
  private val sideBytesWide = sideCount.pad(32) * SampleBytes.U
  private val fixedBytesWide = fixedDenseBytesWide + sideBytesWide
  private val treeBytesWide =
    descriptorReg.entryCount.pad(32) * 3.U - 1.U
  private val entropyBytesWide =
    (entropyReg.bitCount.pad(32) + 7.U) >> 3
  private val huffmanBytesWide =
    treeBytesWide + entropyBytesWide + sideBytesWide
  private val fixedWins = fixedBytesReg < rawBytesReg
  private val bestBeforeHuffman =
    Mux(fixedWins, fixedBytesReg, rawBytesReg)
  private val huffmanWins = huffmanBytesReg < bestBeforeHuffman
  private val selectedMode = Mux(
    huffmanWins,
    PredictiveEscapeMode.huffman,
    Mux(fixedWins, PredictiveEscapeMode.fixed, PredictiveEscapeMode.raw)
  )
  private val selectedBytes = Mux(
    huffmanWins,
    huffmanBytesReg,
    Mux(fixedWins, fixedBytesReg, rawBytesReg)
  )

  when(pairReady) {
    descriptorHeldReg := false.B
    entropyHeldReg := false.B
    when(pairInvalid) {
      errorValidReg := true.B
    }.otherwise {
      outReg.frameId := descriptorReg.frameId
      outReg.sampleCount := descriptorReg.symbolCount
      outReg.sideCount := sideCount
      outReg.leafCount := descriptorReg.entryCount
      outReg.entropyBitCount := entropyReg.bitCount
      rawBytesReg := rawBytesWide(31, 0)
      fixedBytesReg := fixedBytesWide(31, 0)
      huffmanBytesReg := huffmanBytesWide(31, 0)
      treeBytesReg := treeBytesWide(15, 0)
      costPendingReg := true.B
    }
  }

  when(costPendingReg) {
    costPendingReg := false.B
    outReg.mode := selectedMode
    outReg.treeByteCount := treeBytesReg
    outReg.rawPayloadBytes := rawBytesReg
    outReg.fixedPayloadBytes := fixedBytesReg
    outReg.huffmanPayloadBytes := huffmanBytesReg
    outReg.selectedPayloadBytes := selectedBytes
    outValidReg := true.B
  }
}

object EmitPredictiveEscapeCandidateSelectorAddressedUInt16_4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeCandidateSelectorAddressed(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      metadataBits = 32
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_candidate_selector_addressed_uint16_4096"
    )
  )
}
