/*
 * ReMoZ | sz3 | Sz3StagedEntropyReader
 *
 * - Inputs: cfg (Sz3StagedPayloadReadConfig), in (ByteBeat).
 * - Outputs: descriptor, unpredictable, index, error.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{HuffmanMsbByteDecoder, HuffmanTreeMsbByteDecoder}
import modularhwcomp.families.sz3.Sz3EntropySymbolToQuantIndex
import modularhwcomp.protocol._

/**
  * Recovers SZ3 quantization indices directly from a bounded staged payload.
  *
  * The existing staged reader supplies validated section lengths and preorder
  * tree metadata. This controller rebuilds the executable codebook, atomically
  * pairs it with the descriptor's entropy-byte count, decodes until the exact
  * sample count, and validates final-byte zero padding. Descriptor and raw
  * unpredictable bytes remain explicit so the later traversal inverse can
  * consume them without coupling entropy logic to prediction.
  */
class Sz3StagedEntropyReader(
    val maxSamples: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val maxEntropyBytes: Int,
    val maxStagedBytes: Int,
    val frameIdBits: Int = 16,
    val useRegisteredTreeByteHandoff: Boolean = false,
    val useSynchronousPayloadStorage: Boolean = false,
    val useIncrementalTreeValidation: Boolean = false,
    val useDirectTreeDecoder: Boolean = false,
    val useStreamingTreeParser: Boolean = false,
    val useRegisteredCollectionDecode: Boolean = false,
    val usePipelinedCollectionDecode: Boolean = false,
    val useRegisteredDescriptorHandoff: Boolean = false
) extends Module {
  require(maxSamples >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useDirectTreeDecoder ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))
  require(maxEntropyBytes >= 1)
  require(!useStreamingTreeParser || useDirectTreeDecoder,
    "the streaming tree parser requires the direct tree decoder")

  private val symbolBits = Sz3IntConstants.QuantIndexBits
  private val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
  private val maxNodes = math.max(1, 2 * maxCodeEntries - 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3StagedPayloadReadConfig(
      maxStagedBytes,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new Sz3StagedPayloadDescriptor(
      maxSamples,
      maxTreeBytes,
      maxEntropyBytes,
      frameIdBits
    ))
    val unpredictable = Decoupled(new ByteBeat(1))
    val index = Decoupled(new Sz3QuantizationIndex)
    val error = Valid(StreamStatus())
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val reader = withReset(childReset) {
    Module(new Sz3PreZstdPayloadReader(
      maxSamples,
      maxCodeEntries,
      maxEntropyBytes,
      maxStagedBytes,
      frameIdBits,
      useRegisteredTreeByteHandoff,
      useSynchronousPayloadStorage,
      useIncrementalTreeValidation =
        useIncrementalTreeValidation || useDirectTreeDecoder,
      useStreamingTreeParser =
        useStreamingTreeParser,
      useRegisteredCollectionDecode =
        useRegisteredCollectionDecode,
      usePipelinedCollectionDecode =
        usePipelinedCollectionDecode,
      useRegisteredDescriptorHandoff =
        useRegisteredDescriptorHandoff
    ))
  }
  val indexAdapter = withReset(childReset) {
    Module(new Sz3EntropySymbolToQuantIndex)
  }
  val entropySymbols = Wire(Decoupled(
    new EntropySymbolBeat(symbolBits)
  ))
  val entropyError = Wire(Valid(StreamStatus()))
  val pairError = WireDefault(false.B)
  entropyError.valid := false.B
  entropyError.bits := StreamStatus.InternalError

  val descriptorReg = Reg(new Sz3StagedPayloadDescriptor(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    frameIdBits
  ))
  val descriptorPendingReg = RegInit(false.B)

  reader.io.cfg <> io.cfg
  reader.io.in <> io.in
  io.descriptor <> reader.io.descriptor
  io.unpredictable <> reader.io.unpredictable
  // Defaults terminate whichever parser representation is not selected.
  reader.io.tree.ready := false.B
  reader.io.treeInfo.ready := false.B
  reader.io.treeNode.ready := false.B

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    descriptorPendingReg := true.B
  }

  if (useDirectTreeDecoder) {
    /*
     * The direct candidate holds the parser's validated metadata transaction
     * while serializing one narrow node per cycle into the generic decoder.
     * No second full tree or parallel codebook is materialized.
     */
    val decoder = withReset(childReset) {
      Module(new HuffmanTreeMsbByteDecoder(
        symbolBits,
        maxSamples,
        maxNodes,
        maxEntropyBytes,
        frameIdBits
      ))
    }
    val invalidPairFire = WireDefault(false.B)

    if (useStreamingTreeParser) {
      /*
       * The parser publishes frame identity only after iterative validation,
       * then replays already restored nodes directly into decoder memory.
       */
      val pairInvalid =
        reader.io.treeInfo.bits.frameId =/= descriptorReg.frameId ||
          reader.io.treeInfo.bits.symbolCount =/=
            descriptorReg.sampleCount
      invalidPairFire :=
        reader.io.treeInfo.valid && descriptorPendingReg &&
          pairInvalid
      val validPair =
        reader.io.treeInfo.valid && descriptorPendingReg &&
          !pairInvalid

      decoder.io.cfg.valid := validPair
      decoder.io.cfg.bits.frameId := descriptorReg.frameId
      decoder.io.cfg.bits.symbolCount := descriptorReg.sampleCount
      decoder.io.cfg.bits.nodeCount :=
        reader.io.treeInfo.bits.nodeCount
      decoder.io.cfg.bits.byteCount :=
        descriptorReg.entropyByteCount
      decoder.io.cfg.bits.bitCount := 0.U
      reader.io.treeInfo.ready :=
        descriptorPendingReg &&
          Mux(pairInvalid, true.B, decoder.io.cfg.ready)
      decoder.io.node <> reader.io.treeNode

      when(reader.io.treeInfo.fire) {
        descriptorPendingReg := false.B
      }
    } else {
      /*
       * The first direct candidate holds the validated full-tree transaction
       * and serializes it into the same generic decoder node boundary.
       */
      val loadingTreeReg = RegInit(false.B)
      val nodeIndexBits = math.max(1, log2Ceil(maxNodes))
      val nodeIndexReg = RegInit(0.U(nodeIndexBits.W))

      val pairInvalid =
        reader.io.tree.bits.frameId =/= descriptorReg.frameId ||
          reader.io.tree.bits.symbolCount =/= descriptorReg.sampleCount
      invalidPairFire :=
        reader.io.tree.valid && descriptorPendingReg &&
          !loadingTreeReg && pairInvalid
      val validPair =
        reader.io.tree.valid && descriptorPendingReg &&
          !loadingTreeReg && !pairInvalid

      decoder.io.cfg.valid := validPair
      decoder.io.cfg.bits.frameId := descriptorReg.frameId
      decoder.io.cfg.bits.symbolCount := descriptorReg.sampleCount
      decoder.io.cfg.bits.nodeCount := reader.io.tree.bits.nodeCount
      decoder.io.cfg.bits.byteCount := descriptorReg.entropyByteCount
      decoder.io.cfg.bits.bitCount := 0.U

      val finalNode =
        nodeIndexReg === reader.io.tree.bits.nodeCount - 1.U
      val nodeTerminal =
        reader.io.tree.bits.terminal(nodeIndexReg)
      val restoredSymbol =
        reader.io.tree.bits.symbolOffset +
          reader.io.tree.bits.values(nodeIndexReg)
      decoder.io.node.valid :=
        loadingTreeReg && reader.io.tree.valid
      decoder.io.node.bits.index := nodeIndexReg
      decoder.io.node.bits.terminal := nodeTerminal
      decoder.io.node.bits.left :=
        reader.io.tree.bits.left(nodeIndexReg)
      decoder.io.node.bits.right :=
        reader.io.tree.bits.right(nodeIndexReg)
      decoder.io.node.bits.symbol := Mux(
        nodeTerminal,
        restoredSymbol(symbolBits - 1, 0),
        0.U
      )
      decoder.io.node.bits.frameStart := nodeIndexReg === 0.U
      decoder.io.node.bits.frameEnd := finalNode

      reader.io.tree.ready :=
        invalidPairFire ||
          (loadingTreeReg && decoder.io.node.ready && finalNode)

      when(decoder.io.cfg.fire) {
        loadingTreeReg := true.B
        nodeIndexReg := 0.U
      }
      when(decoder.io.node.fire) {
        when(finalNode) {
          loadingTreeReg := false.B
          descriptorPendingReg := false.B
        }.otherwise {
          nodeIndexReg := nodeIndexReg + 1.U
        }
      }
    }

    when(invalidPairFire) {
      descriptorPendingReg := false.B
    }

    decoder.io.in <> reader.io.entropy
    entropySymbols <> decoder.io.out
    entropyError.valid := decoder.io.error.valid
    entropyError.bits := decoder.io.error.bits
    pairError := invalidPairFire
  } else {
    val converter = withReset(childReset) {
      Module(new Sz3HuffmanTreeToCodebook(
        symbolBits,
        maxSamples,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits,
        trustValidatedInput = useIncrementalTreeValidation
      ))
    }
    val decoder = withReset(childReset) {
      Module(new HuffmanMsbByteDecoder(
        symbolBits,
        maxSamples,
        maxCodeEntries,
        maxCodeBits,
        maxEntropyBytes,
        frameIdBits
      ))
    }

    converter.io.in <> reader.io.tree
    val pairInvalid =
      converter.io.out.bits.frameId =/= descriptorReg.frameId ||
        converter.io.out.bits.symbolCount =/= descriptorReg.sampleCount
    val decoderPairReady =
      decoder.io.codebook.ready && decoder.io.cfg.ready
    val validPair =
      converter.io.out.valid && descriptorPendingReg && !pairInvalid
    val invalidPairFire =
      converter.io.out.valid && descriptorPendingReg && pairInvalid

    decoder.io.codebook.valid := validPair
    decoder.io.codebook.bits := converter.io.out.bits
    decoder.io.cfg.valid := validPair
    decoder.io.cfg.bits.frameId := descriptorReg.frameId
    decoder.io.cfg.bits.byteCount := descriptorReg.entropyByteCount
    converter.io.out.ready :=
      descriptorPendingReg &&
        Mux(pairInvalid, true.B, decoderPairReady)

    when(converter.io.out.fire) {
      descriptorPendingReg := false.B
    }

    decoder.io.in <> reader.io.entropy
    entropySymbols <> decoder.io.out
    entropyError.valid :=
      converter.io.error.valid || decoder.io.error.valid
    entropyError.bits := Mux(
      converter.io.error.valid,
      converter.io.error.bits,
      decoder.io.error.bits
    )
    pairError := invalidPairFire
  }

  indexAdapter.io.in <> entropySymbols
  io.index <> indexAdapter.io.out

  val childErrors = Seq(reader.io.error, entropyError)
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val anyError = pairError || childError
  io.error.valid := anyError
  io.error.bits := Mux(
    pairError,
    StreamStatus.ProtocolViolation,
    MuxCase(
      StreamStatus.InternalError,
      childErrors.map(error => error.valid -> error.bits)
    )
  )

  when(anyError) {
    pipelineResetReg := true.B
    descriptorPendingReg := false.B
  }
}

object EmitSz3StagedEntropyReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedEntropyReader(64, 16, 16, 128, 1024),
    Array("--target-dir", "build/sz3_staged_entropy_reader")
  )
}
