/*
 * ReMoZ | boh | BlockOffsetHuffmanRetentionController
 *
 * - Inputs: cfg (BlockOffsetHuffmanCodecConfig), in (OffsetBlock), candidate
 *   (BlockOffsetHuffmanCandidate).
 * - Outputs: firstPass, decision, rawOut, baseOut, offsetOut, done, error.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chisel3.util._
import modularhwcomp.formats.blockoffsethuffman.BlockOffsetHuffmanHeader
import modularhwcomp.infrastructure.SynchronousScalarFifo
import modularhwcomp.protocol._

/**
  * Memory-backed two-pass retention and exact fallback decision for BOH1.
  *
  * The first pass accepts minimum-relative blocks, atomically retains every
  * base, offset, and reconstructed source sample, and streams the offsets to a
  * sparse histogram. Once the entropy path supplies its bounded leaf/bit
  * counts, this controller applies BOH1's strict-smaller rule and publishes the
  * exact header. It then replays either raw samples or bases followed by
  * offsets; unselected stores are drained before another frame is accepted.
  *
  * Frame-sized payloads live behind [[SynchronousScalarFifo]], whose explicit
  * implementation is a 1R1W addressed block-memory interface. The small block
  * record and counters remain registers. This separation prevents a 4,096-way
  * register mux from becoming part of the eventual compressor datapath.
  */
class BlockOffsetHuffmanRetentionController(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxBlockSize: Int = 64,
    val maxLeaves: Int = 128,
    val maxCodeBits: Int = 32,
    val useExplicitBlockRam: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)

  private val sampleCountBits = log2Ceil(maxFrameSamples + 1)
  private val blockIndexBits = math.max(1, log2Ceil(maxBlockSize))
  private val sampleBytes = sampleBits / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new BlockOffsetHuffmanCodecConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))

    // First-pass symbols feed the reusable sparse histogram/tree path.
    val firstPass = Decoupled(new EntropySymbolBeat(sampleBits))
    val candidate = Flipped(Decoupled(new BlockOffsetHuffmanCandidate(
      maxFrameSamples, maxLeaves, maxCodeBits)))

    // The header selects exactly one of the replay interfaces below.
    val decision = Decoupled(new BlockOffsetHuffmanHeader)
    val rawOut = Decoupled(new SampleBeat(1, sampleBits))
    val baseOut = Decoupled(new SampleBeat(1, sampleBits))
    val offsetOut = Decoupled(new EntropySymbolBeat(sampleBits))

    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val rawStore = Module(new SynchronousScalarFifo(
    maxFrameSamples, sampleBits, useExplicitBlockRam = useExplicitBlockRam))
  private val offsetStore = Module(new SynchronousScalarFifo(
    maxFrameSamples, sampleBits, useExplicitBlockRam = useExplicitBlockRam))
  // A runtime block size of one requires one base per input sample.
  private val baseStore = Module(new SynchronousScalarFifo(
    maxFrameSamples, sampleBits, useExplicitBlockRam = useExplicitBlockRam))

  private val states = Enum(9)
  private val sIdle = states(0)
  private val sWaitBlock = states(1)
  private val sStoreBase = states(2)
  private val sStoreSamples = states(3)
  private val sWaitCandidate = states(4)
  private val sPublishDecision = states(5)
  private val sReplayRaw = states(6)
  private val sReplayBases = states(7)
  private val sReplayOffsets = states(8)
  private val stateReg = RegInit(sIdle)

  private val configReg = Reg(new BlockOffsetHuffmanCodecConfig(maxBlockSize))
  private val blockReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  private val decisionReg = Reg(new BlockOffsetHuffmanHeader)
  private val storedSamplesReg = RegInit(0.U(sampleCountBits.W))
  private val storedBlocksReg = RegInit(0.U(sampleCountBits.W))
  private val blockSampleIndexReg = RegInit(0.U(blockIndexBits.W))
  private val rawReplayIndexReg = RegInit(0.U(sampleCountBits.W))
  private val baseReplayIndexReg = RegInit(0.U(sampleCountBits.W))
  private val offsetReplayIndexReg = RegInit(0.U(sampleCountBits.W))
  private val doneReg = RegInit(false.B)

  private def setRawHeader(sampleCount: UInt): Unit = {
    decisionReg.raw := true.B
    decisionReg.signedData := configReg.frame.signedData
    decisionReg.sampleBytes := sampleBytes.U
    decisionReg.blockSize := configReg.blockSize
    decisionReg.sampleCount := sampleCount
    decisionReg.blockCount := 0.U
    decisionReg.leafCount := 0.U
    decisionReg.treeBytes := 0.U
    decisionReg.entropyBitCount := 0.U
    decisionReg.payloadByteCount := sampleCount * sampleBytes.U
  }

  private val cfgCount = io.cfg.bits.frame.sourceItemCount
  private val cfgSupported =
    io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown &&
      io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount === cfgCount &&
      cfgCount <= maxFrameSamples.U &&
      io.cfg.bits.frame.elementBits === sampleBits.U &&
      io.cfg.bits.blockSize =/= 0.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U
  private val cfgError = io.cfg.fire && !cfgSupported
  private val candidateFrameError = io.candidate.fire &&
    io.candidate.bits.frameId =/= configReg.frame.frameId

  io.cfg.ready := stateReg === sIdle
  io.in.ready := stateReg === sWaitBlock
  io.candidate.ready := stateReg === sWaitCandidate
  io.done := doneReg
  doneReg := false.B
  io.error.valid := cfgError || candidateFrameError
  io.error.bits := Mux(cfgError,
    StreamStatus.UnsupportedConfig, StreamStatus.ProtocolViolation)

  io.firstPass.valid := false.B
  io.firstPass.bits.symbol := 0.U
  io.firstPass.bits.frameStart := false.B
  io.firstPass.bits.frameEnd := false.B

  io.decision.valid := stateReg === sPublishDecision
  io.decision.bits := decisionReg

  io.rawOut.valid := false.B
  io.rawOut.bits.samples(0) := rawStore.io.deq.bits
  io.rawOut.bits.nSamples := 1.U
  io.rawOut.bits.frameStart := rawReplayIndexReg === 0.U
  io.rawOut.bits.frameEnd :=
    rawReplayIndexReg + 1.U === configReg.frame.sourceItemCount

  io.baseOut.valid := false.B
  io.baseOut.bits.samples(0) := baseStore.io.deq.bits
  io.baseOut.bits.nSamples := 1.U
  io.baseOut.bits.frameStart := baseReplayIndexReg === 0.U
  io.baseOut.bits.frameEnd :=
    baseReplayIndexReg + 1.U === storedBlocksReg

  io.offsetOut.valid := false.B
  io.offsetOut.bits.symbol := offsetStore.io.deq.bits
  io.offsetOut.bits.frameStart := offsetReplayIndexReg === 0.U
  io.offsetOut.bits.frameEnd :=
    offsetReplayIndexReg + 1.U === configReg.frame.sourceItemCount

  rawStore.io.enq.valid := false.B
  rawStore.io.enq.bits := 0.U
  offsetStore.io.enq.valid := false.B
  offsetStore.io.enq.bits := 0.U
  baseStore.io.enq.valid := false.B
  baseStore.io.enq.bits := blockReg.base
  rawStore.io.deq.ready := false.B
  offsetStore.io.deq.ready := false.B
  baseStore.io.deq.ready := false.B

  when(io.cfg.fire) {
    configReg := io.cfg.bits
    storedSamplesReg := 0.U
    storedBlocksReg := 0.U
    blockSampleIndexReg := 0.U
    rawReplayIndexReg := 0.U
    baseReplayIndexReg := 0.U
    offsetReplayIndexReg := 0.U
    when(cfgSupported) {
      when(cfgCount === 0.U) {
        // Use incoming fields because configReg updates after this edge.
        decisionReg.raw := true.B
        decisionReg.signedData := io.cfg.bits.frame.signedData
        decisionReg.sampleBytes := sampleBytes.U
        decisionReg.blockSize := io.cfg.bits.blockSize
        decisionReg.sampleCount := 0.U
        decisionReg.blockCount := 0.U
        decisionReg.leafCount := 0.U
        decisionReg.treeBytes := 0.U
        decisionReg.entropyBitCount := 0.U
        decisionReg.payloadByteCount := 0.U
        stateReg := sPublishDecision
      }.otherwise {
        stateReg := sWaitBlock
      }
    }.otherwise {
      stateReg := sIdle
    }
  }

  when(io.in.fire) {
    val remaining =
      configReg.frame.sourceItemCount - storedSamplesReg
    val expectedItems = Mux(
      remaining > configReg.blockSize,
      configReg.blockSize,
      remaining
    )
    val expectedLast = expectedItems === remaining
    assert(io.in.bits.tag.frameId === configReg.frame.frameId,
      "BOH1 retention: frame identity changed")
    assert(io.in.bits.tag.blockIndex === storedBlocksReg,
      "BOH1 retention: block index is not contiguous")
    assert(io.in.bits.tag.itemCount === expectedItems,
      "BOH1 retention: block item count disagrees with configuration")
    assert(io.in.bits.tag.lastBlock === expectedLast,
      "BOH1 retention: lastBlock disagrees with source count")
    blockReg := io.in.bits
    blockSampleIndexReg := 0.U
    stateReg := sStoreBase
  }

  when(stateReg === sStoreBase) {
    baseStore.io.enq.valid := true.B
    when(baseStore.io.enq.fire) {
      stateReg := sStoreSamples
    }
  }

  when(stateReg === sStoreSamples) {
    val offset = blockReg.offsets(blockSampleIndexReg)
    val raw = blockReg.base + offset
    // All three first-pass destinations commit atomically.
    io.firstPass.valid := rawStore.io.enq.ready && offsetStore.io.enq.ready
    io.firstPass.bits.symbol := offset
    io.firstPass.bits.frameStart := storedSamplesReg === 0.U
    io.firstPass.bits.frameEnd :=
      storedSamplesReg + 1.U === configReg.frame.sourceItemCount
    rawStore.io.enq.valid :=
      io.firstPass.ready && offsetStore.io.enq.ready
    rawStore.io.enq.bits := raw
    offsetStore.io.enq.valid :=
      io.firstPass.ready && rawStore.io.enq.ready
    offsetStore.io.enq.bits := offset

    when(io.firstPass.fire) {
      assert(rawStore.io.enq.fire && offsetStore.io.enq.fire,
        "BOH1 retention: first-pass storage must commit atomically")
      val nextSamples = storedSamplesReg + 1.U
      val blockDone =
        blockSampleIndexReg +& 1.U === blockReg.tag.itemCount
      val frameDone = nextSamples === configReg.frame.sourceItemCount
      storedSamplesReg := nextSamples
      when(blockDone) {
        assert(blockReg.tag.lastBlock === frameDone,
          "BOH1 retention: final stored block marker is inconsistent")
        storedBlocksReg := storedBlocksReg + 1.U
        blockSampleIndexReg := 0.U
        stateReg := Mux(frameDone, sWaitCandidate, sWaitBlock)
      }.otherwise {
        blockSampleIndexReg := blockSampleIndexReg + 1.U
      }
    }
  }

  when(io.candidate.fire) {
    val leafCountWide = io.candidate.bits.leafCount.pad(32)
    val entropyBitsWide = io.candidate.bits.entropyBitCount.pad(64)
    val sampleCountWide = storedSamplesReg.pad(64)
    val blockCountWide = storedBlocksReg.pad(64)
    val treeBytesWide =
      (leafCountWide << 1) - 1.U + leafCountWide * sampleBytes.U
    val entropyBytesWide = (entropyBitsWide + 7.U) >> 3
    val compressedPayload =
      blockCountWide * sampleBytes.U + treeBytesWide + entropyBytesWide
    val rawPayload = sampleCountWide * sampleBytes.U
    val countsBounded =
      io.candidate.bits.bounded && !candidateFrameError &&
        io.candidate.bits.leafCount =/= 0.U &&
        io.candidate.bits.leafCount <= maxLeaves.U &&
        entropyBitsWide >= sampleCountWide &&
        entropyBitsWide <= sampleCountWide * maxCodeBits.U
    val useCompressed = countsBounded && compressedPayload < rawPayload

    when(useCompressed) {
      decisionReg.raw := false.B
      decisionReg.signedData := configReg.frame.signedData
      decisionReg.sampleBytes := sampleBytes.U
      decisionReg.blockSize := configReg.blockSize
      decisionReg.sampleCount := storedSamplesReg
      decisionReg.blockCount := storedBlocksReg
      decisionReg.leafCount := io.candidate.bits.leafCount
      decisionReg.treeBytes := treeBytesWide(15, 0)
      decisionReg.entropyBitCount := io.candidate.bits.entropyBitCount
      decisionReg.payloadByteCount := compressedPayload(31, 0)
    }.otherwise {
      setRawHeader(storedSamplesReg)
    }
    stateReg := sPublishDecision
  }

  when(io.decision.fire) {
    when(configReg.frame.sourceItemCount === 0.U) {
      doneReg := true.B
      stateReg := sIdle
    }.elsewhen(decisionReg.raw) {
      stateReg := sReplayRaw
    }.otherwise {
      stateReg := sReplayBases
    }
  }

  when(stateReg === sReplayRaw) {
    io.rawOut.valid := rawStore.io.deq.valid
    rawStore.io.deq.ready := io.rawOut.ready
    // The unselected compressed candidate must not occupy the next frame.
    offsetStore.io.deq.ready := true.B
    baseStore.io.deq.ready := true.B
    when(io.rawOut.fire) {
      rawReplayIndexReg := rawReplayIndexReg + 1.U
    }
    when(rawStore.io.count === 0.U && offsetStore.io.count === 0.U &&
        baseStore.io.count === 0.U) {
      doneReg := true.B
      stateReg := sIdle
    }
  }

  when(stateReg === sReplayBases) {
    // Raw storage is unselected in compressed mode and drains in parallel.
    rawStore.io.deq.ready := true.B
    io.baseOut.valid := baseStore.io.deq.valid
    baseStore.io.deq.ready := io.baseOut.ready
    when(io.baseOut.fire) {
      baseReplayIndexReg := baseReplayIndexReg + 1.U
    }
    when(baseStore.io.count === 0.U) {
      stateReg := sReplayOffsets
    }
  }

  when(stateReg === sReplayOffsets) {
    rawStore.io.deq.ready := true.B
    io.offsetOut.valid := offsetStore.io.deq.valid
    offsetStore.io.deq.ready := io.offsetOut.ready
    when(io.offsetOut.fire) {
      offsetReplayIndexReg := offsetReplayIndexReg + 1.U
    }
    when(rawStore.io.count === 0.U && offsetStore.io.count === 0.U) {
      doneReg := true.B
      stateReg := sIdle
    }
  }
}

/** Production-sized UInt16 boundary used by the next complete BOH1 recipe. */
object EmitBlockOffsetHuffmanRetentionUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanRetentionController(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/block_offset_huffman_retention_uint16")
  )
}
