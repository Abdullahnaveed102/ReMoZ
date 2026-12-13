/*
 * ReMoZ | boh | BlockOffsetHuffmanDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  ByteUnpacker,
  ScalarSampleLittleEndianParser
}
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.coding.{
  BlockOffsetDecoder,
  HuffmanTreeMsbByteDecoder
}
import modularhwcomp.formats.blockoffsethuffman.{
  BlockOffsetHuffmanHeader,
  BlockOffsetHuffmanHeaderParser,
  BlockOffsetHuffmanTreeParser
}
import modularhwcomp.infrastructure.{
  ElasticBuffer,
  SynchronousScalarFifo
}
import modularhwcomp.protocol._

/**
  * Complete validating inverse of [[BlockOffsetHuffmanCompressor]].
  *
  * A scalar-byte router checks the one global BOH1 frame while synthesizing
  * exact local frames for the header, raw samples, retained block bases, tree,
  * and entropy sections. Compressed frames load the validated preorder tree
  * into the reusable memory-walking Huffman decoder, regroup decoded offsets
  * with their retained bases, reconstruct blocks, and expand them to samples.
  *
  * The declared entropy bit count is authoritative: the final decoded symbol
  * must end on that exact bit and all physical padding must be zero. Any
  * malformed section, count mismatch, or child error terminates the command
  * and resets every stateful child before another frame can be accepted.
  */
class BlockOffsetHuffmanDecompressor(
    val sampleBits: Int = 16,
    val maxFrameSamples: Int = 4096,
    val maxBlockSize: Int = 64,
    val maxLeaves: Int = 128,
    val maxCodeBits: Int = 32,
    val inBytes: Int = 4,
    val signedData: Boolean = false,
    val useExplicitBlockRam: Boolean = true,
    val moduleId: Int = 641
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(maxLeaves >= 1 && maxLeaves <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 32)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val HeaderBytes = 28
  private val SampleBytes = sampleBits / 8
  private val MaxNodes = 2 * maxLeaves - 1
  private val MaxEntropyBytes =
    (maxFrameSamples * maxCodeBits + 7) / 8
  private val OffsetIndexBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetRequestReg = RegInit(false.B)
  val pipelineResetReg = RegNext(pipelineResetRequestReg, false.B)
  dontTouch(pipelineResetRequestReg)
  dontTouch(pipelineResetReg)
  pipelineResetRequestReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpack = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val byteStage = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
  }
  private val headerParser = withReset(childReset) {
    Module(new BlockOffsetHuffmanHeaderParser(
      sampleBits, maxFrameSamples, maxBlockSize, maxLeaves, maxCodeBits))
  }
  private val rawParser = withReset(childReset) {
    Module(new ScalarSampleLittleEndianParser(sampleBits))
  }
  private val baseParser = withReset(childReset) {
    Module(new ScalarSampleLittleEndianParser(sampleBits))
  }
  private val baseFifo = withReset(childReset) {
    Module(new SynchronousScalarFifo(
      maxFrameSamples,
      sampleBits,
      responseDepth = 3,
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }
  private val treeParser = withReset(childReset) {
    Module(new BlockOffsetHuffmanTreeParser(
      sampleBits, maxFrameSamples, maxLeaves, maxCodeBits))
  }
  private val treeByteStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new ByteBeat(1),
      entries = 2,
      isolateReady = true
    ))
  }
  private val treeNodeStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new HuffmanDecodeNode(sampleBits, MaxNodes),
      entries = 2,
      isolateReady = true
    ))
  }
  private val entropyDecoder = withReset(childReset) {
    Module(new HuffmanTreeMsbByteDecoder(
      sampleBits,
      maxFrameSamples,
      MaxNodes,
      MaxEntropyBytes
    ))
  }
  private val offsetDecoder = withReset(childReset) {
    Module(new BlockOffsetDecoder(sampleBits, maxBlockSize))
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize))
  }

  byteStage.io.in <> byteUnpack.io.out
  baseFifo.io.enq.valid := baseParser.io.out.valid
  baseFifo.io.enq.bits := baseParser.io.out.bits.samples(0)
  baseParser.io.out.ready := baseFifo.io.enq.ready

  treeParser.io.info.ready := entropyDecoder.io.cfg.ready
  entropyDecoder.io.cfg.valid := treeParser.io.info.valid
  entropyDecoder.io.cfg.bits.frameId := treeParser.io.info.bits.frameId
  entropyDecoder.io.cfg.bits.symbolCount :=
    treeParser.io.info.bits.symbolCount
  entropyDecoder.io.cfg.bits.nodeCount :=
    treeParser.io.info.bits.nodeCount
  treeNodeStage.io.in <> treeParser.io.node
  entropyDecoder.io.node <> treeNodeStage.io.out

  offsetDecoder.io.in.valid := false.B
  offsetDecoder.io.in.bits := 0.U.asTypeOf(
    new OffsetBlock(maxBlockSize, sampleBits))
  expander.io.in <> offsetDecoder.io.out

  val states = Enum(6)
  val sIdle = states(0)
  val sHeader = states(1)
  val sRaw = states(2)
  val sBases = states(3)
  val sTree = states(4)
  val sEntropy = states(5)
  val stateReg = RegInit(sIdle)

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val commandReg = Reg(new FrameCommand)
  val headerReg = Reg(new BlockOffsetHuffmanHeader)
  val headerKnownReg = RegInit(false.B)
  val treeCfgPendingReg = RegInit(false.B)
  val resultReg = Reg(new FrameResult(1))

  // BOH1 validation bounds every legal frame well below 2^32 bytes.
  val inputBytesReg = RegInit(0.U(32.W))
  val inputEndedReg = RegInit(false.B)
  val scalarBytesReg = RegInit(0.U(32.W))
  val sectionBytesReg = RegInit(0.U(32.W))
  val expectedTotalBytesReg = RegInit(0.U(32.W))
  val headerFinalEndReg = RegInit(false.B)
  val outputItemsReg = RegInit(0.U(64.W))
  val emittedBlocksReg = RegInit(0.U(32.W))

  val offsetRegs = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val offsetIndexReg = RegInit(0.U(OffsetIndexBits.W))
  val remainingSamplesReg = RegInit(0.U(32.W))
  val blockIndexReg = RegInit(0.U(32.W))
  val blockReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val blockPendingReg = RegInit(false.B)

  io.cfg.ready :=
    stateReg === sIdle && !activeReg && !resultValidReg &&
      !pipelineResetRequestReg && !pipelineResetReg
  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  def terminate(
      status: StreamStatus.Type,
      inputItems: UInt,
      outputItems: UInt,
      blockCount: UInt
  ): Unit = {
    activeReg := false.B
    stateReg := sIdle
    pipelineResetRequestReg := true.B
    resultReg.frameId := commandReg.frameId
    resultReg.status := status
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItems
    resultReg.outputItems(0) := outputItems
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCount
    resultValidReg := true.B
  }

  val physicalNextBytes = inputBytesReg +& io.in.bits.nBytes
  val physicalMalformed =
    io.in.bits.nBytes === 0.U ||
      io.in.bits.nBytes > inBytes.U ||
      io.in.bits.frameStart =/= (inputBytesReg === 0.U) ||
      inputEndedReg ||
      (commandReg.inputCountKnown &&
        (physicalNextBytes > commandReg.inputItemCount ||
          io.in.bits.frameEnd =/=
            (physicalNextBytes === commandReg.inputItemCount)))

  byteUnpack.io.in.valid :=
    activeReg && io.in.valid && !physicalMalformed
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready :=
    activeReg && (physicalMalformed || byteUnpack.io.in.ready)

  // A malformed beat is always consumed locally; a clean beat is counted only
  // when the unpacker accepts it. Keeping these conditions separate prevents
  // the unpacker's ready cone from entering the termination state update.
  when(activeReg && io.in.valid && physicalMalformed) {
    terminate(
      StreamStatus.ProtocolViolation,
      inputBytesReg,
      outputItemsReg,
      emittedBlocksReg
    )
  }.elsewhen(byteUnpack.io.in.fire) {
    inputBytesReg := physicalNextBytes(31, 0)
    when(io.in.bits.frameEnd) {
      inputEndedReg := true.B
    }
  }

  headerParser.io.in.valid := false.B
  headerParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  headerParser.io.out.ready := activeReg && stateReg === sHeader
  rawParser.io.in.valid := false.B
  rawParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  baseParser.io.in.valid := false.B
  baseParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  treeByteStage.io.in.valid := false.B
  treeByteStage.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  treeParser.io.in <> treeByteStage.io.out
  entropyDecoder.io.in.valid := false.B
  entropyDecoder.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))

  treeParser.io.cfg.valid := treeCfgPendingReg
  treeParser.io.cfg.bits.frameId := commandReg.frameId
  treeParser.io.cfg.bits.symbolCount := headerReg.sampleCount
  treeParser.io.cfg.bits.leafCount := headerReg.leafCount
  treeParser.io.cfg.bits.treeBytes := headerReg.treeBytes
  when(treeParser.io.cfg.fire) {
    treeCfgPendingReg := false.B
  }

  val entropyByteCount =
    (headerReg.entropyBitCount.pad(64) + 7.U) >> 3
  entropyDecoder.io.cfg.bits.byteCount := entropyByteCount
  entropyDecoder.io.cfg.bits.bitCount := headerReg.entropyBitCount

  val sectionTarget = MuxCase(1.U(32.W), Seq(
    (stateReg === sHeader) -> HeaderBytes.U(32.W),
    (stateReg === sRaw) -> headerReg.payloadByteCount,
    (stateReg === sBases) ->
      (headerReg.blockCount.pad(32) * SampleBytes.U),
    (stateReg === sTree) -> headerReg.treeBytes.pad(32),
    (stateReg === sEntropy) -> entropyByteCount(31, 0)
  ))
  val sectionFinal = sectionBytesReg + 1.U === sectionTarget

  val routedByte = Wire(new ByteBeat(1))
  routedByte.data := byteStage.io.out.bits.data
  routedByte.nBytes := 1.U
  routedByte.frameStart := sectionBytesReg === 0.U
  routedByte.frameEnd := sectionFinal

  val sectionReady = MuxCase(false.B, Seq(
    (stateReg === sHeader) -> headerParser.io.in.ready,
    (stateReg === sRaw) -> rawParser.io.in.ready,
    (stateReg === sBases) -> baseParser.io.in.ready,
    (stateReg === sTree) -> treeByteStage.io.in.ready,
    (stateReg === sEntropy) -> entropyDecoder.io.in.ready
  ))

  val scalarNextBytes = scalarBytesReg + 1.U
  val scalarMarkerMalformed =
    byteStage.io.out.bits.nBytes =/= 1.U ||
      byteStage.io.out.bits.frameStart =/= (scalarBytesReg === 0.U) ||
      Mux(
        headerKnownReg,
        scalarNextBytes > expectedTotalBytesReg ||
          byteStage.io.out.bits.frameEnd =/=
            (scalarNextBytes === expectedTotalBytesReg),
        byteStage.io.out.bits.frameEnd &&
          scalarNextBytes < HeaderBytes.U
      )
  val routeValid =
    activeReg && byteStage.io.out.valid && !scalarMarkerMalformed
  byteStage.io.out.ready := activeReg &&
    Mux(scalarMarkerMalformed, true.B, sectionReady)

  headerParser.io.in.valid := routeValid && stateReg === sHeader
  headerParser.io.in.bits := routedByte
  rawParser.io.in.valid := routeValid && stateReg === sRaw
  rawParser.io.in.bits := routedByte
  baseParser.io.in.valid := routeValid && stateReg === sBases
  baseParser.io.in.bits := routedByte
  treeByteStage.io.in.valid := routeValid && stateReg === sTree
  treeByteStage.io.in.bits := routedByte
  entropyDecoder.io.in.valid := routeValid && stateReg === sEntropy
  entropyDecoder.io.in.bits := routedByte

  when(byteStage.io.out.fire) {
    when(scalarMarkerMalformed) {
      terminate(
        StreamStatus.MalformedStream,
        inputBytesReg,
        outputItemsReg,
        emittedBlocksReg
      )
    }.otherwise {
      scalarBytesReg := scalarNextBytes
      sectionBytesReg := sectionBytesReg + 1.U

      when(stateReg === sHeader && sectionFinal) {
        headerFinalEndReg := byteStage.io.out.bits.frameEnd
      }.elsewhen(stateReg === sBases && sectionFinal) {
        stateReg := sTree
        sectionBytesReg := 0.U
      }.elsewhen(stateReg === sTree && sectionFinal) {
        stateReg := sEntropy
        sectionBytesReg := 0.U
      }
    }
  }

  when(headerParser.io.out.fire) {
    val expectedTotal =
      HeaderBytes.U(32.W) +
        headerParser.io.out.bits.payloadByteCount
    val commandLengthMismatch =
      commandReg.inputCountKnown &&
        commandReg.inputItemCount =/= expectedTotal
    val sourceMismatch =
      commandReg.sourceCountKnown &&
        commandReg.sourceItemCount =/=
          headerParser.io.out.bits.sampleCount
    val signedMismatch =
      commandReg.signedData =/=
        headerParser.io.out.bits.signedData
    val endedAtHeaderMismatch =
      headerFinalEndReg =/= (expectedTotal === HeaderBytes.U) ||
        inputBytesReg > expectedTotal

    when(commandLengthMismatch || sourceMismatch ||
        signedMismatch || endedAtHeaderMismatch) {
      terminate(
        Mux(
          signedMismatch,
          StreamStatus.UnsupportedConfig,
          Mux(
            sourceMismatch || commandLengthMismatch,
            StreamStatus.LengthMismatch,
            StreamStatus.MalformedStream
          )
        ),
        inputBytesReg,
        0.U,
        0.U
      )
    }.otherwise {
      headerReg := headerParser.io.out.bits
      headerKnownReg := true.B
      expectedTotalBytesReg := expectedTotal
      sectionBytesReg := 0.U
      remainingSamplesReg := headerParser.io.out.bits.sampleCount
      offsetIndexReg := 0.U
      blockIndexReg := 0.U

      when(headerParser.io.out.bits.sampleCount === 0.U) {
        terminate(
          StreamStatus.Success,
          inputBytesReg,
          0.U,
          0.U
        )
      }.elsewhen(headerParser.io.out.bits.raw) {
        stateReg := sRaw
      }.otherwise {
        stateReg := sBases
        treeCfgPendingReg := true.B
      }
    }
  }

  val blockTarget = Mux(
    remainingSamplesReg > headerReg.blockSize,
    headerReg.blockSize.pad(32),
    remainingSamplesReg
  )
  val finishingBlock =
    offsetIndexReg +& 1.U === blockTarget
  entropyDecoder.io.out.ready :=
    activeReg && stateReg === sEntropy && !blockPendingReg &&
      (!finishingBlock || baseFifo.io.deq.valid)
  baseFifo.io.deq.ready :=
    entropyDecoder.io.out.fire && finishingBlock

  when(entropyDecoder.io.out.fire) {
    when(finishingBlock) {
      blockReg.tag.frameId := commandReg.frameId
      blockReg.tag.blockIndex := blockIndexReg
      blockReg.tag.itemCount := blockTarget
      blockReg.tag.lastBlock :=
        remainingSamplesReg === blockTarget
      blockReg.base := baseFifo.io.deq.bits
      blockReg.bitWidth := sampleBits.U
      for (index <- 0 until maxBlockSize) {
        blockReg.offsets(index) := Mux(
          offsetIndexReg === index.U,
          entropyDecoder.io.out.bits.symbol,
          Mux(index.U < blockTarget, offsetRegs(index), 0.U)
        )
      }
      blockPendingReg := true.B
      offsetIndexReg := 0.U
      remainingSamplesReg := remainingSamplesReg - blockTarget
      blockIndexReg := blockIndexReg + 1.U
    }.otherwise {
      offsetRegs(offsetIndexReg) :=
        entropyDecoder.io.out.bits.symbol
      offsetIndexReg := offsetIndexReg + 1.U
    }
  }

  offsetDecoder.io.in.valid := blockPendingReg
  offsetDecoder.io.in.bits := blockReg
  when(offsetDecoder.io.in.fire) {
    blockPendingReg := false.B
    emittedBlocksReg := emittedBlocksReg + 1.U
  }

  val rawOutput = stateReg === sRaw
  io.out.valid := Mux(
    rawOutput,
    rawParser.io.out.valid,
    activeReg && stateReg === sEntropy && expander.io.out.valid
  )
  io.out.bits := Mux(rawOutput, rawParser.io.out.bits, expander.io.out.bits)
  rawParser.io.out.ready := rawOutput && io.out.ready
  expander.io.out.ready :=
    activeReg && stateReg === sEntropy && !rawOutput && io.out.ready

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val frameMalformed =
      io.out.bits.nSamples =/= 1.U ||
        io.out.bits.frameStart =/= (outputItemsReg === 0.U) ||
        io.out.bits.frameEnd =/=
          (nextItems === headerReg.sampleCount.pad(64))
    val compressedCountMismatch =
      !headerReg.raw && io.out.bits.frameEnd &&
        (emittedBlocksReg =/= headerReg.blockCount ||
          baseFifo.io.count =/= 0.U)

    outputItemsReg := nextItems
    when(frameMalformed || compressedCountMismatch) {
      terminate(
        StreamStatus.LengthMismatch,
        inputBytesReg,
        nextItems,
        emittedBlocksReg
      )
    }.elsewhen(io.out.bits.frameEnd) {
      val inputComplete =
        inputEndedReg &&
          scalarBytesReg === expectedTotalBytesReg
      when(inputComplete) {
        terminate(
          StreamStatus.Success,
          inputBytesReg,
          nextItems,
          emittedBlocksReg
        )
      }.otherwise {
        terminate(
          StreamStatus.LengthMismatch,
          inputBytesReg,
          nextItems,
          emittedBlocksReg
        )
      }
    }
  }

  val fatalErrors = Seq(
    headerParser.io.error,
    rawParser.io.error,
    baseParser.io.error,
    treeParser.io.error,
    entropyDecoder.io.error
  )
  val fatalErrorValid = fatalErrors.map(_.valid).reduce(_ || _)
  val fatalErrorStatus = MuxCase(
    StreamStatus.InternalError,
    fatalErrors.map(error => error.valid -> error.bits)
  )
  when(activeReg && fatalErrorValid) {
    terminate(
      fatalErrorStatus,
      inputBytesReg,
      outputItemsReg,
      emittedBlocksReg
    )
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
        io.cfg.bits.elementBits === sampleBits.U &&
        io.cfg.bits.signedData === signedData.B &&
        io.cfg.bits.flags === 0.U &&
        (!io.cfg.bits.inputCountKnown ||
          io.cfg.bits.inputItemCount >= HeaderBytes.U) &&
        (!io.cfg.bits.sourceCountKnown ||
          io.cfg.bits.sourceItemCount <= maxFrameSamples.U)

    commandReg := io.cfg.bits
    inputBytesReg := 0.U
    inputEndedReg := false.B
    scalarBytesReg := 0.U
    sectionBytesReg := 0.U
    expectedTotalBytesReg := 0.U
    headerFinalEndReg := false.B
    outputItemsReg := 0.U
    emittedBlocksReg := 0.U
    headerKnownReg := false.B
    treeCfgPendingReg := false.B
    offsetIndexReg := 0.U
    remainingSamplesReg := 0.U
    blockIndexReg := 0.U
    blockPendingReg := false.B

    when(supported) {
      activeReg := true.B
      stateReg := sHeader
    }.otherwise {
      activeReg := false.B
      stateReg := sIdle
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }
}

object EmitBlockOffsetHuffmanDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BlockOffsetHuffmanDecompressor(
      sampleBits = 16,
      maxFrameSamples = 4096,
      maxBlockSize = 64,
      maxLeaves = 128,
      maxCodeBits = 32,
      inBytes = 4,
      signedData = false,
      useExplicitBlockRam = true
    ),
    Array("--target-dir", "build/block_offset_huffman_decompressor_uint16")
  )
}
