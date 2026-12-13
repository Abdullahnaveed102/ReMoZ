/*
 * ReMoZ | sz3 | Sz3StagedPayloadSplitter
 *
 * - Inputs: cfg (Sz3StagedPayloadReadConfig), in (ByteBeat).
 * - Outputs: descriptor, unpredictable, tree, entropy, error.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.SynchronousByteStore
import modularhwcomp.protocol._

/**
  * Parses and splits the exact project-local pre-Zstd SZ3 staged payload.
  *
  * The staged format puts its variable-length Huffman record before the two
  * entropy-length fields, so a descriptor cannot be released before those
  * bytes have arrived. This bounded correctness baseline retains one complete
  * staged frame, validates all derived offsets and duplicated sample counts,
  * releases the descriptor, and then replays unpredictable, tree, and entropy
  * sections as independently framed byte streams.
  */
class Sz3StagedPayloadSplitter(
    val maxSamples: Int,
    val maxTreeBytes: Int,
    val maxEntropyBytes: Int,
    val maxStagedBytes: Int,
    val frameIdBits: Int = 16,
    val useSynchronousPayloadStorage: Boolean = false,
    val useRegisteredCollectionDecode: Boolean = false,
    val usePipelinedCollectionDecode: Boolean = false
) extends Module {
  private val PrefixBytes = 65
  private val TreeHeaderBytes = 13
  private val TrailerBytes = 16
  private val MinimumTreeBytes = 20 // one node: 13 + 7
  private val MinimumStagedBytes =
    PrefixBytes + MinimumTreeBytes + TrailerBytes + 1

  require(maxSamples >= 1)
  require(maxTreeBytes >= MinimumTreeBytes)
  require(maxEntropyBytes >= 1)
  require(maxStagedBytes >= MinimumStagedBytes)
  require(!usePipelinedCollectionDecode ||
    useRegisteredCollectionDecode,
    "pipelined collection requires the registered validation boundary")

  private val countBits = log2Ceil(maxStagedBytes + 1)
  private val sectionBits = math.max(
    1,
    log2Ceil(math.max(4 * maxSamples,
      math.max(maxTreeBytes, maxEntropyBytes)) + 1)
  )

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
    val tree = Decoupled(new ByteBeat(1))
    val entropy = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sCollect :: sDescriptor :: sUnpredictable :: sTree :: sEntropy :: Nil = Enum(6)
  val stateReg = RegInit(sIdle)
  val frameIdReg = Reg(UInt(frameIdBits.W))
  val stagedCountReg = Reg(UInt(countBits.W))
  val indexReg = RegInit(0.U(countBits.W))
  val collectionIndexReg = RegInit(0.U(countBits.W))
  val collectionCompleteReg = RegInit(false.B)
  val collectionTreeStartReg =
    RegInit(PrefixBytes.U(countBits.W))
  private val addressBits = log2Ceil(maxStagedBytes)
  private val registerStorage =
    if (useSynchronousPayloadStorage) None
    else Some(Reg(Vec(maxStagedBytes, UInt(8.W))))
  private val synchronousStorage =
    if (useSynchronousPayloadStorage) {
      Some(Module(new SynchronousByteStore(
        maxStagedBytes,
        tagBits = 2,
        responseDepth = 3
      )))
    } else {
      None
    }
  val replayAllIssuedReg = RegInit(false.B)

  val sampleCountReg = RegInit(0.U(64.W))
  val blockSizeReg = RegInit(0.U(32.W))
  val interpolationIdReg = RegInit(0.U(32.W))
  val traversalDirectionReg = RegInit(0.U(32.W))
  val anchorStrideReg = RegInit(0.U(64.W))
  val ebAlphaBitsReg = RegInit(0.U(64.W))
  val ebBetaBitsReg = RegInit(0.U(64.W))
  val errorBoundBitsReg = RegInit(0.U(64.W))
  val quantizerRadiusReg = RegInit(0.U(32.W))
  val unpredictableCountReg = RegInit(0.U(64.W))
  val treeStartReg = RegInit(PrefixBytes.U(countBits.W))
  val treeByteCountReg = RegInit(0.U(countBits.W))
  val trailerStartReg = RegInit(0.U(countBits.W))
  val nodeCountReg = RegInit(0.U(8.W))
  val halfStateNumReg = RegInit(0.U(32.W))
  val qSizeReg = RegInit(0.U(64.W))
  val entropyByteCountReg = RegInit(0.U(64.W))
  val entropyLengthKnownReg = RegInit(false.B)

  val errorValidReg = RegInit(false.B)
  /*
   * Optional two-cycle collection timing boundary. It latches the byte's
   * already-decoded field identity and arithmetic, then updates the wide
   * descriptor registers on the following cycle. This deliberately trades
   * collection throughput for removing the absolute-position/trailer
   * arithmetic from every descriptor register enable and error-reset path.
   */
  val pendingPrefixFieldReg = RegInit(0.U(4.W))
  val pendingPrefixOffsetReg = RegInit(0.U(3.W))
  val collectPendingReg = RegInit(false.B)
  val pendingMalformedReg = RegInit(false.B)
  val pendingByteReg = RegInit(0.U(8.W))
  val pendingIndexReg = RegInit(0.U(countBits.W))
  val pendingCompletedSampleReg = RegInit(0.U(64.W))
  val pendingCompletedBlockReg = RegInit(0.U(32.W))
  val pendingCompletedUnpredictableReg = RegInit(0.U(64.W))
  val pendingInTreeHeaderReg = RegInit(false.B)
  val pendingTreeHeaderOffsetReg = RegInit(0.U(4.W))
  val pendingCompletedHalfStateReg = RegInit(0.U(32.W))
  val pendingDiscoveredTreeBytesReg = RegInit(0.U(countBits.W))
  val pendingDiscoveredTrailerStartReg = RegInit(0.U(countBits.W))
  val pendingInTrailerReg = RegInit(false.B)
  val pendingTrailerOffsetReg = RegInit(0.U(4.W))
  val pendingCompletedQSizeReg = RegInit(0.U(64.W))
  val pendingCompletedEntropyCountReg = RegInit(0.U(64.W))
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val byte = io.in.bits.data(7, 0)

  /**
    * Inserts one little-endian byte using only the bits required by its field.
    *
    * The surrounding state checks guarantee the offset range. Narrowing here
    * is also structurally important: shifting by the full frame index makes
    * width inference build a temporary sized for every possible frame offset
    * even though each parsed scalar is only four or eight bytes.
    */
  private def insertLittleEndianByte(
      current: UInt,
      incoming: UInt,
      byteOffset: UInt,
      offsetBits: Int
  ): UInt = {
    require(offsetBits >= 1)
    val bitOffset = Cat(
      byteOffset(offsetBits - 1, 0),
      0.U(3.W)
    )
    (current | (incoming << bitOffset))(current.getWidth - 1, 0)
  }

  /*
   * In pipelined mode the capture stage validates byte N while byte N-1
   * commits. These bypasses expose the pending byte's completed scalar state
   * to the next byte without reconnecting validation to the wide commit path.
   */
  /*
   * A malformed pending byte already forces io.in.ready low until its error
   * commits, so it can never be used to capture a following byte. Keeping the
   * malformed flag out of these bypass muxes removes an unnecessary
   * validation-register recurrence without weakening error handling.
   */
  val pendingValidForBypass = collectPendingReg
  val collectionIndex =
    if (usePipelinedCollectionDecode) collectionIndexReg
    else indexReg
  val collectionSampleCount =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass &&
        pendingPrefixFieldReg === 1.U,
        pendingCompletedSampleReg, sampleCountReg)
    } else sampleCountReg
  val collectionBlockSize =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass &&
        pendingPrefixFieldReg === 2.U,
        pendingCompletedBlockReg, blockSizeReg)
    } else blockSizeReg
  val collectionUnpredictableCount =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass &&
        pendingPrefixFieldReg === 10.U,
        pendingCompletedUnpredictableReg, unpredictableCountReg)
    } else unpredictableCountReg
  val collectionHalfState =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass && pendingInTreeHeaderReg &&
        pendingTreeHeaderOffsetReg >= 8.U &&
        pendingTreeHeaderOffsetReg <= 11.U,
        pendingCompletedHalfStateReg, halfStateNumReg)
    } else halfStateNumReg
  val collectionQSize =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass && pendingInTrailerReg &&
        pendingTrailerOffsetReg < 8.U,
        pendingCompletedQSizeReg, qSizeReg)
    } else qSizeReg
  val collectionEntropyCount =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass && pendingInTrailerReg &&
        pendingTrailerOffsetReg >= 8.U,
        pendingCompletedEntropyCountReg, entropyByteCountReg)
    } else entropyByteCountReg

  val completedSample = insertLittleEndianByte(
    collectionSampleCount, byte, collectionIndex, 3)
  val completedBlock = insertLittleEndianByte(
    collectionBlockSize, byte, collectionIndex - 8.U, 2)
  val completedUnpredictable = insertLittleEndianByte(
    collectionUnpredictableCount, byte, collectionIndex - 57.U, 3)

  /*
   * The variable tree boundary is capture state, not descriptor commit state.
   * Registering it at prefix byte 64 prevents the pending field tag and wide
   * count arithmetic from feeding validation of byte 65.
   */
  val collectionTreeStart =
    if (usePipelinedCollectionDecode) collectionTreeStartReg
    else treeStartReg
  val inTreeHeader =
    collectionIndex >= collectionTreeStart &&
      collectionIndex < collectionTreeStart + TreeHeaderBytes.U
  val treeHeaderOffset = collectionIndex - collectionTreeStart
  val completedHalfState = (collectionHalfState << 8) | byte
  val discoveredTreeBytes =
    TreeHeaderBytes.U + 7.U * byte
  val discoveredTrailerStart =
    collectionTreeStart + discoveredTreeBytes

  val collectionTrailerStart =
    if (usePipelinedCollectionDecode) {
      Mux(pendingValidForBypass && pendingInTreeHeaderReg &&
        pendingTreeHeaderOffsetReg === 7.U,
        pendingDiscoveredTrailerStartReg, trailerStartReg)
    } else trailerStartReg
  val inTrailer =
    collectionTrailerStart =/= 0.U &&
      collectionIndex >= collectionTrailerStart &&
      collectionIndex < collectionTrailerStart + TrailerBytes.U
  val trailerOffset = collectionIndex - collectionTrailerStart
  val completedQSize = insertLittleEndianByte(
    collectionQSize, byte, trailerOffset, 3)
  val completedEntropyCount = insertLittleEndianByte(
    collectionEntropyCount, byte, trailerOffset - 8.U, 3)

  val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (collectionIndex === 0.U) ||
      io.in.bits.frameEnd =/=
        (collectionIndex + 1.U === stagedCountReg)

  val fixedPrefixMalformed =
    (collectionIndex === 7.U &&
      (completedSample === 0.U ||
        completedSample > maxSamples.U)) ||
      (collectionIndex === 11.U && completedBlock === 0.U) ||
      (collectionIndex === 44.U && byte =/= 2.U) ||
      (collectionIndex === 64.U &&
        (completedUnpredictable > completedSample ||
          completedUnpredictable > maxSamples.U ||
          PrefixBytes.U + (completedUnpredictable << 2) +
            MinimumTreeBytes.U + TrailerBytes.U + 1.U >
            stagedCountReg))

  val treeHeaderMalformed =
    inTreeHeader && (
      (treeHeaderOffset >= 4.U && treeHeaderOffset <= 6.U &&
        byte =/= 0.U) ||
        (treeHeaderOffset === 7.U &&
          (byte === 0.U || !byte(0) ||
            discoveredTreeBytes > maxTreeBytes.U ||
            discoveredTrailerStart + TrailerBytes.U + 1.U >
              stagedCountReg)) ||
        (treeHeaderOffset === 11.U && completedHalfState === 0.U) ||
        (treeHeaderOffset === 12.U && byte =/= 0.U)
    )

  val trailerMalformed =
    inTrailer && (
      (trailerOffset === 7.U &&
        completedQSize =/= collectionSampleCount) ||
        (trailerOffset === 15.U &&
          (completedEntropyCount === 0.U ||
            completedEntropyCount > maxEntropyBytes.U ||
            collectionTrailerStart + TrailerBytes.U +
              completedEntropyCount =/= stagedCountReg))
    )

  val collectionEntropyLengthKnown =
    if (usePipelinedCollectionDecode) {
      entropyLengthKnownReg ||
        (pendingValidForBypass && pendingInTrailerReg &&
          pendingTrailerOffsetReg === 15.U)
    } else entropyLengthKnownReg
  val prematureEnd =
    collectionIndex + 1.U === stagedCountReg &&
      !collectionEntropyLengthKnown
  val malformed =
    markerMalformed || fixedPrefixMalformed ||
      treeHeaderMalformed || trailerMalformed || prematureEnd

  io.cfg.ready := stateReg === sIdle

  io.descriptor.valid := stateReg === sDescriptor
  io.descriptor.bits.frameId := frameIdReg
  io.descriptor.bits.sampleCount := sampleCountReg
  io.descriptor.bits.blockSize := blockSizeReg
  val collectionPrefixField = WireDefault(0.U(4.W))
  val collectionPrefixOffset = WireDefault(0.U(3.W))
  when(collectionIndex < 8.U) {
    collectionPrefixField := 1.U
    collectionPrefixOffset := collectionIndex(2, 0)
  }.elsewhen(collectionIndex < 12.U) {
    collectionPrefixField := 2.U
    collectionPrefixOffset := (collectionIndex - 8.U)(2, 0)
  }.elsewhen(collectionIndex < 16.U) {
    collectionPrefixField := 3.U
    collectionPrefixOffset := (collectionIndex - 12.U)(2, 0)
  }.elsewhen(collectionIndex < 20.U) {
    collectionPrefixField := 4.U
    collectionPrefixOffset := (collectionIndex - 16.U)(2, 0)
  }.elsewhen(collectionIndex < 28.U) {
    collectionPrefixField := 5.U
    collectionPrefixOffset := (collectionIndex - 20.U)(2, 0)
  }.elsewhen(collectionIndex < 36.U) {
    collectionPrefixField := 6.U
    collectionPrefixOffset := (collectionIndex - 28.U)(2, 0)
  }.elsewhen(collectionIndex < 44.U) {
    collectionPrefixField := 7.U
    collectionPrefixOffset := (collectionIndex - 36.U)(2, 0)
  }.elsewhen(collectionIndex >= 45.U && collectionIndex < 53.U) {
    collectionPrefixField := 8.U
    collectionPrefixOffset := (collectionIndex - 45.U)(2, 0)
  }.elsewhen(collectionIndex >= 53.U && collectionIndex < 57.U) {
    collectionPrefixField := 9.U
    collectionPrefixOffset := (collectionIndex - 53.U)(2, 0)
  }.elsewhen(collectionIndex >= 57.U && collectionIndex < 65.U) {
    collectionPrefixField := 10.U
    collectionPrefixOffset := (collectionIndex - 57.U)(2, 0)
  }

  io.descriptor.bits.interpolationId := interpolationIdReg
  io.descriptor.bits.traversalDirection := traversalDirectionReg
  io.descriptor.bits.anchorStride := anchorStrideReg
  io.descriptor.bits.ebAlphaBits := ebAlphaBitsReg
  io.descriptor.bits.ebBetaBits := ebBetaBitsReg
  io.descriptor.bits.errorBoundBits := errorBoundBitsReg
  io.descriptor.bits.quantizerRadius := quantizerRadiusReg
  io.descriptor.bits.unpredictableCount := unpredictableCountReg
  io.descriptor.bits.treeByteCount := treeByteCountReg
  io.descriptor.bits.entropyByteCount := entropyByteCountReg

  val unpredictableBytes =
    (unpredictableCountReg << 2)(sectionBits - 1, 0)
  val replayIsUnpredictable = stateReg === sUnpredictable
  val replayIsTree = stateReg === sTree
  val replayIsEntropy = stateReg === sEntropy
  val replayActive =
    replayIsUnpredictable || replayIsTree || replayIsEntropy

  io.unpredictable.valid := false.B
  io.unpredictable.bits.data := 0.U
  io.unpredictable.bits.nBytes := 1.U
  io.unpredictable.bits.frameStart := false.B
  io.unpredictable.bits.frameEnd := false.B
  io.tree.valid := false.B
  io.tree.bits.data := 0.U
  io.tree.bits.nBytes := 1.U
  io.tree.bits.frameStart := false.B
  io.tree.bits.frameEnd := false.B
  io.entropy.valid := false.B
  io.entropy.bits.data := 0.U
  io.entropy.bits.nBytes := 1.U
  io.entropy.bits.frameStart := false.B
  io.entropy.bits.frameEnd := false.B

  if (useSynchronousPayloadStorage) {
    val storage = synchronousStorage.get

    // Collection and replay are phase-disjoint, allowing one physical memory
    // to serve both ports without read/write ambiguity.
    if (useRegisteredCollectionDecode) {
      /*
       * Store only after validation is registered. During collection the
       * byte store never issues reads, so its write port is provably ready
       * for every non-malformed pending byte.
       */
      storage.io.write.valid :=
        stateReg === sCollect && collectPendingReg &&
          !pendingMalformedReg
      storage.io.write.bits.address :=
        pendingIndexReg(addressBits - 1, 0)
      storage.io.write.bits.data := pendingByteReg
      io.in.ready :=
        stateReg === sCollect &&
          (if (usePipelinedCollectionDecode) {
            !collectionCompleteReg &&
              !(collectPendingReg && pendingMalformedReg)
          } else !collectPendingReg)
      when(storage.io.write.valid) {
        assert(storage.io.write.ready,
          "collection-phase byte-store writes cannot backpressure")
      }
    } else {
      storage.io.write.valid :=
        stateReg === sCollect && io.in.valid && !malformed
      storage.io.write.bits.address :=
        indexReg(addressBits - 1, 0)
      storage.io.write.bits.data := byte
      io.in.ready :=
        stateReg === sCollect && storage.io.write.ready
    }
    val replayLength = Wire(UInt(countBits.W))
    replayLength := Mux(
      replayIsUnpredictable,
      unpredictableBytes.pad(countBits),
      Mux(
        replayIsTree,
        treeByteCountReg,
        entropyByteCountReg(countBits - 1, 0)
      )
    )
    val replayBase = Wire(UInt(countBits.W))
    replayBase := Mux(
      replayIsUnpredictable,
      PrefixBytes.U(countBits.W),
      Mux(
        replayIsTree,
        treeStartReg,
        (trailerStartReg + TrailerBytes.U)(countBits - 1, 0)
      )
    )
    val replayLastIssue = indexReg + 1.U === replayLength
    storage.io.read.valid := replayActive && !replayAllIssuedReg
    storage.io.read.bits.address :=
      (replayBase + indexReg)(addressBits - 1, 0)
    // Bit 0 marks section start; bit 1 marks section end.
    storage.io.read.bits.tag :=
      Cat(replayLastIssue, indexReg === 0.U)

    val responseValid = storage.io.out.valid
    val responseStart = storage.io.out.bits.tag(0)
    val responseEnd = storage.io.out.bits.tag(1)
    storage.io.out.ready := Mux(
      replayIsUnpredictable,
      io.unpredictable.ready,
      Mux(replayIsTree, io.tree.ready,
        Mux(replayIsEntropy, io.entropy.ready, false.B))
    )

    io.unpredictable.valid :=
      replayIsUnpredictable && responseValid
    io.unpredictable.bits.data := storage.io.out.bits.data
    io.unpredictable.bits.frameStart := responseStart
    io.unpredictable.bits.frameEnd := responseEnd

    io.tree.valid := replayIsTree && responseValid
    io.tree.bits.data := storage.io.out.bits.data
    io.tree.bits.frameStart := responseStart
    io.tree.bits.frameEnd := responseEnd

    io.entropy.valid := replayIsEntropy && responseValid
    io.entropy.bits.data := storage.io.out.bits.data
    io.entropy.bits.frameStart := responseStart
    io.entropy.bits.frameEnd := responseEnd

    when(storage.io.read.fire) {
      when(replayLastIssue) {
        replayAllIssuedReg := true.B
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }

    when(storage.io.out.fire && responseEnd) {
      indexReg := 0.U
      replayAllIssuedReg := false.B
      when(replayIsUnpredictable) {
        stateReg := sTree
      }.elsewhen(replayIsTree) {
        stateReg := sEntropy
      }.otherwise {
        stateReg := sIdle
      }
    }
  } else {
    val storage = registerStorage.get
    io.in.ready :=
      stateReg === sCollect &&
        (if (usePipelinedCollectionDecode) {
          !collectionCompleteReg &&
            !(collectPendingReg && pendingMalformedReg)
        } else if (useRegisteredCollectionDecode) {
          !collectPendingReg
        } else true.B)

    io.unpredictable.valid := replayIsUnpredictable
    io.unpredictable.bits.data :=
      storage(PrefixBytes.U + indexReg)
    io.unpredictable.bits.frameStart := indexReg === 0.U
    io.unpredictable.bits.frameEnd :=
      indexReg + 1.U === unpredictableBytes

    io.tree.valid := replayIsTree
    io.tree.bits.data := storage(treeStartReg + indexReg)
    io.tree.bits.frameStart := indexReg === 0.U
    io.tree.bits.frameEnd :=
      indexReg + 1.U === treeByteCountReg

    io.entropy.valid := replayIsEntropy
    io.entropy.bits.data :=
      storage(trailerStartReg + TrailerBytes.U + indexReg)
    io.entropy.bits.frameStart := indexReg === 0.U
    io.entropy.bits.frameEnd :=
      indexReg + 1.U === entropyByteCountReg
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    when(io.cfg.bits.stagedByteCount < MinimumStagedBytes.U ||
        io.cfg.bits.stagedByteCount > maxStagedBytes.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      frameIdReg := io.cfg.bits.frameId
      stagedCountReg := io.cfg.bits.stagedByteCount
      indexReg := 0.U
      collectionIndexReg := 0.U
      collectionCompleteReg := false.B
      collectionTreeStartReg := PrefixBytes.U
      replayAllIssuedReg := false.B
      sampleCountReg := 0.U
      blockSizeReg := 0.U
      interpolationIdReg := 0.U
      traversalDirectionReg := 0.U
      collectPendingReg := false.B
      anchorStrideReg := 0.U
      ebAlphaBitsReg := 0.U
      ebBetaBitsReg := 0.U
      errorBoundBitsReg := 0.U
      quantizerRadiusReg := 0.U
      unpredictableCountReg := 0.U
      treeStartReg := PrefixBytes.U
      treeByteCountReg := 0.U
      trailerStartReg := 0.U
      nodeCountReg := 0.U
      halfStateNumReg := 0.U
      qSizeReg := 0.U
      entropyByteCountReg := 0.U
      entropyLengthKnownReg := false.B
      stateReg := sCollect
    }
  }

  if (!useRegisteredCollectionDecode) {
    when(io.in.fire) {
      when(malformed) {
        stateReg := sIdle
        indexReg := 0.U
        replayAllIssuedReg := false.B
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.otherwise {
        if (!useSynchronousPayloadStorage) {
          registerStorage.get(indexReg) := byte
        }

        when(indexReg < 8.U) {
          sampleCountReg := completedSample
        }.elsewhen(indexReg < 12.U) {
          blockSizeReg := completedBlock
        }.elsewhen(indexReg < 16.U) {
          interpolationIdReg := insertLittleEndianByte(
            interpolationIdReg, byte, indexReg - 12.U, 2)
        }.elsewhen(indexReg < 20.U) {
          traversalDirectionReg := insertLittleEndianByte(
            traversalDirectionReg, byte, indexReg - 16.U, 2)
        }.elsewhen(indexReg < 28.U) {
          anchorStrideReg := insertLittleEndianByte(
            anchorStrideReg, byte, indexReg - 20.U, 3)
        }.elsewhen(indexReg < 36.U) {
          ebAlphaBitsReg := insertLittleEndianByte(
            ebAlphaBitsReg, byte, indexReg - 28.U, 3)
        }.elsewhen(indexReg < 44.U) {
          ebBetaBitsReg := insertLittleEndianByte(
            ebBetaBitsReg, byte, indexReg - 36.U, 3)
        }.elsewhen(indexReg >= 45.U && indexReg < 53.U) {
          errorBoundBitsReg := insertLittleEndianByte(
            errorBoundBitsReg, byte, indexReg - 45.U, 3)
        }.elsewhen(indexReg >= 53.U && indexReg < 57.U) {
          quantizerRadiusReg := insertLittleEndianByte(
            quantizerRadiusReg, byte, indexReg - 53.U, 2)
        }.elsewhen(indexReg >= 57.U && indexReg < 65.U) {
          unpredictableCountReg := completedUnpredictable
          when(indexReg === 64.U) {
            treeStartReg :=
              PrefixBytes.U + (completedUnpredictable << 2)
          }
        }

        when(inTreeHeader) {
          when(treeHeaderOffset >= 4.U &&
              treeHeaderOffset <= 7.U) {
            nodeCountReg := (nodeCountReg << 8) | byte
          }.elsewhen(treeHeaderOffset >= 8.U &&
              treeHeaderOffset <= 11.U) {
            halfStateNumReg := completedHalfState
          }
          when(treeHeaderOffset === 7.U) {
            treeByteCountReg := discoveredTreeBytes
            trailerStartReg := discoveredTrailerStart
          }
        }

        when(inTrailer) {
          when(trailerOffset < 8.U) {
            qSizeReg := completedQSize
          }.otherwise {
            entropyByteCountReg := completedEntropyCount
            when(trailerOffset === 15.U) {
              entropyLengthKnownReg := true.B
            }
          }
        }

        when(indexReg + 1.U === stagedCountReg) {
          indexReg := 0.U
          stateReg := sDescriptor
        }.otherwise {
          indexReg := indexReg + 1.U
        }
      }
    }
  }
  if (useRegisteredCollectionDecode) {
    /*
     * Capture the byte and its decoded role. The baseline stalls while it
     * commits; the pipelined option overlaps capture and commit and forwards
     * the pending scalar state into validation of the following byte.
     */
    when(io.in.fire) {
      collectPendingReg := true.B
      pendingMalformedReg := malformed
      pendingByteReg := byte
      pendingIndexReg := collectionIndex
      pendingPrefixFieldReg := collectionPrefixField
      pendingPrefixOffsetReg := collectionPrefixOffset
      pendingCompletedSampleReg := completedSample
      pendingCompletedBlockReg := completedBlock
      pendingCompletedUnpredictableReg := completedUnpredictable
      pendingInTreeHeaderReg := inTreeHeader
      pendingTreeHeaderOffsetReg := treeHeaderOffset(3, 0)
      pendingCompletedHalfStateReg := completedHalfState
      pendingDiscoveredTreeBytesReg := discoveredTreeBytes
      pendingDiscoveredTrailerStartReg :=
        discoveredTrailerStart(countBits - 1, 0)
      pendingInTrailerReg := inTrailer
      pendingTrailerOffsetReg := trailerOffset(3, 0)
      pendingCompletedQSizeReg := completedQSize
      pendingCompletedEntropyCountReg := completedEntropyCount

      if (usePipelinedCollectionDecode) {
        /*
         * This shadow may update speculatively on malformed byte 64. The
         * pending error blocks the next input and resets the shadow on commit,
         * so validation cannot observe invalid state. Keeping malformed out
         * of this enable also avoids pulling the full validation cone into CE.
         */
        when(collectionIndex === 64.U) {
          collectionTreeStartReg :=
            PrefixBytes.U + (completedUnpredictable << 2)
        }
        when(collectionIndex + 1.U === stagedCountReg) {
          collectionCompleteReg := true.B
        }.otherwise {
          collectionIndexReg := collectionIndex + 1.U
        }
      }

      if (!useSynchronousPayloadStorage) {
        when(!malformed) {
          registerStorage.get(collectionIndex) := byte
        }
      }
    }

    when(collectPendingReg) {
      if (usePipelinedCollectionDecode) {
        // When capture and commit overlap, the newly captured byte remains
        // pending; otherwise the one-entry validation stage becomes empty.
        collectPendingReg := io.in.fire
      } else {
        collectPendingReg := false.B
      }
      when(pendingMalformedReg) {
        stateReg := sIdle
        indexReg := 0.U
        collectionIndexReg := 0.U
        collectionCompleteReg := false.B
        collectionTreeStartReg := PrefixBytes.U
        replayAllIssuedReg := false.B
        errorValidReg := true.B
        errorStatusReg := StreamStatus.MalformedStream
      }.otherwise {
        switch(pendingPrefixFieldReg) {
          is(1.U) { sampleCountReg := pendingCompletedSampleReg }
          is(2.U) { blockSizeReg := pendingCompletedBlockReg }
          is(3.U) {
            interpolationIdReg := insertLittleEndianByte(
              interpolationIdReg, pendingByteReg,
              pendingPrefixOffsetReg, 2)
          }
          is(4.U) {
            traversalDirectionReg := insertLittleEndianByte(
              traversalDirectionReg, pendingByteReg,
              pendingPrefixOffsetReg, 2)
          }
          is(5.U) {
            anchorStrideReg := insertLittleEndianByte(
              anchorStrideReg, pendingByteReg,
              pendingPrefixOffsetReg, 3)
          }
          is(6.U) {
            ebAlphaBitsReg := insertLittleEndianByte(
              ebAlphaBitsReg, pendingByteReg,
              pendingPrefixOffsetReg, 3)
          }
          is(7.U) {
            ebBetaBitsReg := insertLittleEndianByte(
              ebBetaBitsReg, pendingByteReg,
              pendingPrefixOffsetReg, 3)
          }
          is(8.U) {
            errorBoundBitsReg := insertLittleEndianByte(
              errorBoundBitsReg, pendingByteReg,
              pendingPrefixOffsetReg, 3)
          }
          is(9.U) {
            quantizerRadiusReg := insertLittleEndianByte(
              quantizerRadiusReg, pendingByteReg,
              pendingPrefixOffsetReg, 2)
          }
          is(10.U) {
            unpredictableCountReg := pendingCompletedUnpredictableReg
            when(pendingPrefixOffsetReg === 7.U) {
              treeStartReg := PrefixBytes.U +
                (pendingCompletedUnpredictableReg << 2)
            }
          }
        }

        when(pendingInTreeHeaderReg) {
          when(pendingTreeHeaderOffsetReg >= 4.U &&
              pendingTreeHeaderOffsetReg <= 7.U) {
            nodeCountReg := (nodeCountReg << 8) | pendingByteReg
          }.elsewhen(pendingTreeHeaderOffsetReg >= 8.U &&
              pendingTreeHeaderOffsetReg <= 11.U) {
            halfStateNumReg := pendingCompletedHalfStateReg
          }
          when(pendingTreeHeaderOffsetReg === 7.U) {
            treeByteCountReg := pendingDiscoveredTreeBytesReg
            trailerStartReg := pendingDiscoveredTrailerStartReg
          }
        }

        when(pendingInTrailerReg) {
          when(pendingTrailerOffsetReg < 8.U) {
            qSizeReg := pendingCompletedQSizeReg
          }.otherwise {
            entropyByteCountReg := pendingCompletedEntropyCountReg
            when(pendingTrailerOffsetReg === 15.U) {
              entropyLengthKnownReg := true.B
            }
          }
        }

        if (usePipelinedCollectionDecode) {
          when(pendingIndexReg + 1.U === stagedCountReg) {
            indexReg := 0.U
            collectionIndexReg := 0.U
            collectionCompleteReg := false.B
            collectionTreeStartReg := PrefixBytes.U
            stateReg := sDescriptor
          }
        } else {
          when(pendingIndexReg + 1.U === stagedCountReg) {
            indexReg := 0.U
            stateReg := sDescriptor
          }.otherwise {
            indexReg := pendingIndexReg + 1.U
          }
        }
      }
    }
  }


  when(io.descriptor.fire) {
    indexReg := 0.U
    replayAllIssuedReg := false.B
    stateReg := Mux(
      unpredictableCountReg === 0.U,
      sTree,
      sUnpredictable
    )
  }

  if (!useSynchronousPayloadStorage) {
    when(io.unpredictable.fire) {
      when(indexReg + 1.U === unpredictableBytes) {
        indexReg := 0.U
        stateReg := sTree
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }

    when(io.tree.fire) {
      when(indexReg + 1.U === treeByteCountReg) {
        indexReg := 0.U
        stateReg := sEntropy
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }

    when(io.entropy.fire) {
      when(indexReg + 1.U === entropyByteCountReg) {
        indexReg := 0.U
        stateReg := sIdle
      }.otherwise {
        indexReg := indexReg + 1.U
      }
    }
  }
}

object EmitSz3StagedPayloadSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedPayloadSplitter(64, 512, 512, 4096),
    Array("--target-dir", "build/sz3_staged_payload_splitter")
  )
}

/** Emits the BRAM-backed splitter with a registered collection boundary. */
object EmitSz3StagedPayloadSplitterRegisteredCollectionCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedPayloadSplitter(
      64, 230, 128, 8192,
      useSynchronousPayloadStorage = true,
      useRegisteredCollectionDecode = true
    ),
    Array(
      "--target-dir",
      "build/sz3_staged_payload_splitter_registered_collection_candidate"
    )
  )
}

/**
  * Emits the BRAM-backed splitter with overlapped byte capture and commit.
  * The staged format and validation policy are identical to the registered
  * baseline; only the clean-frame collection initiation interval changes.
  */
object EmitSz3StagedPayloadSplitterPipelinedCollectionCandidate
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3StagedPayloadSplitter(
      64, 230, 128, 8192,
      useSynchronousPayloadStorage = true,
      useRegisteredCollectionDecode = true,
      usePipelinedCollectionDecode = true
    ),
    Array(
      "--target-dir",
      "build/sz3_staged_payload_splitter_pipelined_collection_candidate"
    )
  )
}
