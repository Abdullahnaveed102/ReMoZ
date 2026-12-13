/*
 * ReMoZ | sz3 | Sz3BoundedEntropyEncoder
 *
 * - Inputs: cfg (SparseSymbolHistogramConfig), in (Sz3QuantizationIndex).
 * - Outputs: tree, info, out, busy, error.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.formats.sz3.Sz3HuffmanTreePreorderAdapter
import modularhwcomp.infrastructure.{ElasticBuffer, SynchronousScalarFifo}
import modularhwcomp.protocol._

/**
  * Complete bounded SZ3 index-to-tree-and-entropy-byte middle controller.
  *
  * The existing two-pass controller builds one deterministic tree/codebook and
  * replays the stored index frame. This controller encodes that replay, packs
  * the variable bit frame without requiring an advance bit count, retains the
  * resulting bytes until their exact count is known, and then publishes count
  * metadata before replaying the byte frame. The preorder tree and byte stream
  * may stall independently, but a new command is not accepted until both have
  * completed.
  * Tree construction, sparse histogram, and tree-to-codebook conversion are
  * selected only at elaboration time and remain invisible to this module's
  * tree, byte, and status contracts.
  */
class Sz3BoundedEntropyEncoder(
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val frameIdBits: Int = 16,
    val useIterativeHuffmanBuilder: Boolean = false,
    val usePipelinedSparseHistogram: Boolean = false,
    val useParentTableCodebookConverter: Boolean = false,
    val useEagerCaptureDenseSideReader: Boolean = false,
    val useTrustedCodebookHandoff: Boolean = false,
    val useRegisteredReplayHandoff: Boolean = false,
    val useRegisteredTreeHandoff: Boolean = false,
    val useExplicitBlockRamByteStorage: Boolean = false,
    val useExplicitBlockRamSymbolReplayStorage: Boolean = false
) extends Module {
  require(maxFrameSymbols >= 1)
  require(
    maxCodeEntries >= 1 &&
      maxCodeEntries <= maxFrameSymbols &&
      maxCodeEntries <= 128)
  require(maxCodeBits >= 1 &&
    (useParentTableCodebookConverter ||
      maxCodeBits >= math.max(1, maxCodeEntries - 1)))

  private val symbolBits = Sz3IntConstants.QuantIndexBits
  private val maxEntropyBits = maxFrameSymbols * maxCodeBits
  private val maxEntropyBytes = (maxEntropyBits + 7) / 8
  private val byteCountBits = log2Ceil(maxEntropyBytes + 1)
  private val byteIndexBits =
    math.max(1, log2Ceil(maxEntropyBytes))
  private val physicalByteStorageDepth = math.max(2, maxEntropyBytes)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new Sz3QuantizationIndex))
    val tree = Decoupled(new Sz3HuffmanTreeMetadata(
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val info = Decoupled(new EntropyByteFrameInfo(
      maxEntropyBits,
      frameIdBits
    ))
    val out = Decoupled(new ByteBeat(1))
    val busy = Output(Bool())
    val error = Valid(StreamStatus())
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val twoPass = withReset(childReset) {
    Module(new Sz3TwoPassEntropyController(
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits,
      useIterativeHuffmanBuilder = useIterativeHuffmanBuilder,
      usePipelinedSparseHistogram = usePipelinedSparseHistogram,
      useParentTableCodebookConverter = useParentTableCodebookConverter,
      useEagerCaptureDenseSideReader = useEagerCaptureDenseSideReader,
      useExplicitBlockRamSymbolReplayStorage =
        useExplicitBlockRamSymbolReplayStorage
    ))
  }
  val preorder = withReset(childReset) {
    Module(new Sz3HuffmanTreePreorderAdapter(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits,
      validateInput = !useTrustedCodebookHandoff
    ))
  }
  val symbolAdapter = withReset(childReset) {
    Module(new Sz3QuantIndexToEntropySymbol)
  }
  val encoder = withReset(childReset) {
    Module(new HuffmanPrefixEncoder(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits,
      validateCodebook = !useTrustedCodebookHandoff
    ))
  }
  val packer = withReset(childReset) {
    Module(new FramedMsbEntropyBitToByte(
      maxEntropyBits,
      frameIdBits
    ))
  }

  val activeReg = RegInit(false.B)
  val treeDoneReg = RegInit(false.B)
  val entropyDoneReg = RegInit(false.B)
  val packedBytesDoneReg = RegInit(false.B)
  val replayActiveReg = RegInit(false.B)
  val writeCountReg = RegInit(0.U(byteCountBits.W))
  val readIndexReg = RegInit(0.U(byteIndexBits.W))
  // The register array remains the compact semantic baseline. The selectable
  // FIFO maps retained entropy bytes into the shared explicit 1R1W block-memory
  // primitive and hides its synchronous read latency behind a three-entry
  // response queue. Both recipes retain the same collect-before-info and
  // info-before-byte ordering at this module boundary.
  val registerByteStorage =
    if (useExplicitBlockRamByteStorage) None
    else Some(Reg(Vec(maxEntropyBytes, UInt(8.W))))
  val blockRamByteStorage =
    if (useExplicitBlockRamByteStorage)
      Some(withReset(childReset) {
        Module(new SynchronousScalarFifo(
          physicalByteStorageDepth,
          dataBits = 8,
          responseDepth = 3,
          useExplicitBlockRam = true
        ))
      })
    else None

  twoPass.io.cfg.valid := io.cfg.valid && !activeReg
  twoPass.io.cfg.bits := io.cfg.bits
  io.cfg.ready := twoPass.io.cfg.ready && !activeReg
  twoPass.io.in <> io.in

  val generatedTree = Wire(Decoupled(new HuffmanTreeRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  )))
  if (useRegisteredTreeHandoff) {
    // The deterministic builder has already validated this artifact. A
    // one-entry boundary keeps its high-fanout completion logic out of the
    // independently reusable preorder traversal and serializer.
    val treeHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new HuffmanTreeRecord(
          symbolBits,
          maxFrameSymbols,
          maxCodeEntries,
          frameIdBits
        ),
        entries = 1
      ))
    }
    treeHandoff.io.in <> twoPass.io.tree
    generatedTree <> treeHandoff.io.out
  } else {
    generatedTree <> twoPass.io.tree
  }
  preorder.io.in <> generatedTree
  io.tree <> preorder.io.out

  val generatedCodebook = Wire(Decoupled(new HuffmanCodebook(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  )))

  if (useTrustedCodebookHandoff) {
    // The sole producer is the validated deterministic tree builder. A
    // one-entry elastic register cuts the hierarchy boundary before the
    // encoder and packer consume the already-proven artifact.
    val codebookHandoff = withReset(childReset) {
      Module(new ElasticBuffer(
        new HuffmanCodebook(
          symbolBits,
          maxFrameSymbols,
          maxCodeEntries,
          maxCodeBits,
          frameIdBits
        ),
        entries = 1
      ))
    }
    codebookHandoff.io.in <> twoPass.io.codebook
    generatedCodebook.valid := codebookHandoff.io.out.valid
    generatedCodebook.bits := codebookHandoff.io.out.bits
    codebookHandoff.io.out.ready := generatedCodebook.ready
  } else {
    generatedCodebook.valid := twoPass.io.codebook.valid
    generatedCodebook.bits := twoPass.io.codebook.bits
    twoPass.io.codebook.ready := generatedCodebook.ready
  }

  val codebookPairReady =
    encoder.io.codebook.ready && packer.io.cfg.ready
  encoder.io.codebook.valid :=
    generatedCodebook.valid && packer.io.cfg.ready
  encoder.io.codebook.bits := generatedCodebook.bits
  packer.io.cfg.valid :=
    generatedCodebook.valid && encoder.io.codebook.ready
  packer.io.cfg.bits.frameId := generatedCodebook.bits.frameId
  generatedCodebook.ready := codebookPairReady

  val replayHandoff = Wire(Decoupled(new Sz3QuantizationIndex))
  if (useRegisteredReplayHandoff) {
    // Replay symbols are already validated and materialized by the two-pass
    // controller. Registering this narrow boundary separates dense-frame
    // selection from prefix lookup and byte accounting without changing the
    // replay contract or serialized entropy stream.
    val replayBuffer = withReset(childReset) {
      Module(new ElasticBuffer(new Sz3QuantizationIndex, entries = 1))
    }
    replayBuffer.io.in <> twoPass.io.replay
    replayHandoff <> replayBuffer.io.out
  } else {
    replayHandoff <> twoPass.io.replay
  }
  symbolAdapter.io.in <> replayHandoff
  encoder.io.in <> symbolAdapter.io.out
  packer.io.in <> encoder.io.out

  val byteMalformed =
    packer.io.out.bits.nBytes =/= 1.U ||
      packer.io.out.bits.frameStart =/= (writeCountReg === 0.U) ||
      (packedBytesDoneReg && packer.io.out.valid)
  val byteStorageReady = blockRamByteStorage
    .map(_.io.enq.ready)
    .getOrElse(true.B)
  packer.io.out.ready :=
    activeReg && !packedBytesDoneReg &&
      writeCountReg < maxEntropyBytes.U &&
      (byteMalformed || byteStorageReady)
  val byteFire = packer.io.out.fire
  val byteError = byteFire && byteMalformed
  blockRamByteStorage.foreach { storage =>
    storage.io.enq.valid :=
      packer.io.out.valid && activeReg && !packedBytesDoneReg &&
        writeCountReg < maxEntropyBytes.U && !byteMalformed
    storage.io.enq.bits := packer.io.out.bits.data(7, 0)
  }
  when(byteFire && !byteMalformed) {
    registerByteStorage.foreach { storage =>
      storage(writeCountReg) := packer.io.out.bits.data(7, 0)
    }
    writeCountReg := writeCountReg + 1.U
    when(packer.io.out.bits.frameEnd) {
      packedBytesDoneReg := true.B
    }
  }

  val infoMalformed =
    packer.io.info.valid && packedBytesDoneReg &&
      (packer.io.info.bits.byteCount =/= writeCountReg ||
        packer.io.info.bits.byteCount === 0.U ||
        packer.io.info.bits.byteCount > maxEntropyBytes.U)
  io.info.valid :=
    packer.io.info.valid && packedBytesDoneReg && !infoMalformed
  io.info.bits := packer.io.info.bits
  packer.io.info.ready :=
    io.info.ready && packedBytesDoneReg && !infoMalformed

  val replayByteValid = blockRamByteStorage
    .map(_.io.deq.valid)
    .getOrElse(replayActiveReg)
  val replayByteData = blockRamByteStorage
    .map(_.io.deq.bits)
    .getOrElse(registerByteStorage.get(readIndexReg))
  blockRamByteStorage.foreach { storage =>
    storage.io.deq.ready := replayActiveReg && io.out.ready
  }

  io.out.valid := replayActiveReg && replayByteValid
  io.out.bits.data := replayByteData
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := readIndexReg === 0.U
  io.out.bits.frameEnd :=
    readIndexReg + 1.U === writeCountReg

  io.busy := activeReg

  val childErrors = Seq(
    twoPass.io.error,
    preorder.io.error,
    encoder.io.error,
    packer.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val localError = byteError || infoMalformed
  val anyError = childError || localError
  io.error.valid := anyError
  io.error.bits := Mux(
    localError,
    StreamStatus.InternalError,
    MuxCase(
      StreamStatus.InternalError,
      childErrors.map(error => error.valid -> error.bits)
    )
  )

  when(io.cfg.fire) {
    activeReg := true.B
    treeDoneReg := false.B
    entropyDoneReg := false.B
    packedBytesDoneReg := false.B
    replayActiveReg := false.B
    writeCountReg := 0.U
    readIndexReg := 0.U
  }

  val treeDoneNext = treeDoneReg || io.tree.fire
  val entropyLastFire =
    io.out.fire && io.out.bits.frameEnd
  val entropyDoneNext =
    entropyDoneReg || entropyLastFire

  when(io.tree.fire) {
    treeDoneReg := true.B
  }
  when(io.info.fire) {
    blockRamByteStorage.foreach { storage =>
      assert(storage.io.count === writeCountReg,
        "entropy-byte storage count must match published byte count")
    }
    replayActiveReg := true.B
    readIndexReg := 0.U
  }
  when(io.out.fire) {
    when(io.out.bits.frameEnd) {
      replayActiveReg := false.B
      entropyDoneReg := true.B
    }.otherwise {
      readIndexReg := readIndexReg + 1.U
    }
  }
  when(activeReg && treeDoneNext && entropyDoneNext) {
    activeReg := false.B
  }

  when(anyError) {
    pipelineResetReg := true.B
    activeReg := false.B
    treeDoneReg := false.B
    entropyDoneReg := false.B
    packedBytesDoneReg := false.B
    replayActiveReg := false.B
    writeCountReg := 0.U
    readIndexReg := 0.U
  }
}

object EmitSz3BoundedEntropyEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3BoundedEntropyEncoder(64, 16, 16),
    Array("--target-dir", "build/sz3_bounded_entropy_encoder")
  )
}
