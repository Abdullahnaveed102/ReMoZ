/*
 * ReMoZ | peh | PredictiveEscapeHuffmanPayloadFormat
 *
 * Header arithmetic shared by the exact PEH1 Huffman payload pair.
 * - Methods: headerValid, metadata.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{
  HuffmanPrefixEncoder,
  HuffmanPrefixEncoderAddressed,
  HuffmanTreeMsbByteDecoder,
  MsbEntropyBitToByte
}
import modularhwcomp.protocol._
import modularhwcomp.storage.{
  DenseSideFrameReader,
  DenseSideFrameReaderAddressed,
  DenseSideFrameWriter
}

/** Header arithmetic shared by the exact PEH1 Huffman payload pair. */
private[predictiveescapehuffman] object PredictiveEscapeHuffmanPayloadChecks {
  def headerValid(
      header: PredictiveEscapeHeader,
      sampleBits: Int,
      signedData: Boolean,
      maxFrameSamples: Int,
      maxCodeEntries: Int,
      maxCodeBits: Int
  ): Bool = {
    val maxError =
      if (signedData) (BigInt(1) << (sampleBits - 1)) - 1
      else (BigInt(1) << sampleBits) - 1
    val sampleCount = header.sampleCount.pad(64)
    val sideCount = header.sideCount.pad(64)
    val leafCount = header.leafCount.pad(64)
    val entropyBits = header.entropyBitCount.pad(64)
    val treeBytes = leafCount * 3.U - 1.U
    val entropyBytes = (entropyBits + 7.U) >> 3
    val sideBytes = sideCount * (sampleBits / 8).U

    header.mode === PredictiveEscapeMode.huffman &&
      header.signedData === signedData.B &&
      header.sampleBytes === (sampleBits / 8).U &&
      header.sampleCount =/= 0.U &&
      header.sampleCount <= maxFrameSamples.U &&
      header.errorBound =/= 0.U &&
      header.errorBound <= maxError.U(32.W) &&
      header.restartInterval =/= 0.U &&
      header.restartInterval <= header.sampleCount &&
      header.sideCount <= header.sampleCount &&
      header.leafCount =/= 0.U &&
      header.leafCount <= maxCodeEntries.U &&
      header.leafCount <= header.sampleCount &&
      header.treeBytes.pad(64) === treeBytes &&
      entropyBits >= sampleCount &&
      entropyBits <= sampleCount * maxCodeBits.U &&
      header.payloadByteCount.pad(64) ===
        treeBytes + entropyBytes + sideBytes
  }

  def metadata(
      header: PredictiveEscapeHeader,
      maxFrameSamples: Int
  ): UInt = {
    val restartBits = PredictiveEscapeStorage.restartBits(maxFrameSamples)
    Cat(header.restartInterval(restartBits - 1, 0), header.errorBound)
  }
}

/**
  * Serializes the exact PEH1 Huffman payload section.
  *
  * The external order is compact preorder tree bytes, MSB-first entropy bytes,
  * then little-endian escape values. The family boundary only schedules and
  * cross-checks those sections: tree validation, prefix lookup, bit packing,
  * and canonical dense/side replay remain reusable modules. This whole-record
  * implementation is the correctness baseline; a production top can replace
  * record transport with addressed memory without changing these bytes.
  */
class PredictiveEscapeHuffmanPayloadSerializer(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val useAddressedPrefixEncoder: Boolean = false,
    val validateAddressedCodebook: Boolean = true,
    val validateTreeInput: Boolean = true,
    val useAddressedFrameReader: Boolean = false,
    val useExplicitFrameBlockRam: Boolean = false,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)
  require(!useExplicitFrameBlockRam || useAddressedFrameReader,
    "explicit frame block RAM requires the addressed frame reader")

  private val SampleBytes = sampleBits / 8
  private val CountBits = log2Ceil(maxFrameSamples + 1)
  private val MaxEntropyBits = maxFrameSamples * maxCodeBits
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val frame = Flipped(Decoupled(new DenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits)))
    val analysis = Flipped(Decoupled(new PredictiveEscapeEntropyAnalysis(
      maxFrameSamples, maxCodeEntries, maxCodeBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  val childReset = reset.asBool || abortChildrenReg
  private val treeSerializer = withReset(childReset) {
    Module(new PredictiveEscapeTreeSerializer(
      maxFrameSamples,
      maxCodeEntries,
      validateLeafUniqueness = validateTreeInput,
      validateInput = validateTreeInput
    ))
  }
  private val entropyPacker = withReset(childReset) {
    Module(new MsbEntropyBitToByte(MaxEntropyBits, frameIdBits = 16))
  }

  val Seq(
    sIdle,
    sFrame,
    sAnalysis,
    sAnalysisCheck,
    sTreeLaunch,
    sTree,
    sEntropySetup,
    sEntropy,
    sSide
  ) = Enum(9)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val frameReg = if (useAddressedFrameReader) None else Some(Reg(
    new DenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits)))
  val analysisReg = Reg(new PredictiveEscapeEntropyAnalysis(
    maxFrameSamples, maxCodeEntries, maxCodeBits))
  val readerPendingReg = RegInit(false.B)
  val codebookPendingReg = RegInit(false.B)
  val codebookEntriesPendingReg = RegInit(false.B)
  val codebookLoadedReg = RegInit(false.B)
  val codebookLoadIndexReg = RegInit(0.U(
    math.max(1, log2Ceil(maxCodeEntries)).W))
  val codebookEntryValidReg = RegInit(false.B)
  val codebookEntryIndexReg = Reg(UInt(
    math.max(1, log2Ceil(maxCodeEntries)).W))
  val codebookEntryReg = Reg(new HuffmanCodeEntry(7, maxCodeBits))
  val entropyCfgPendingReg = RegInit(false.B)
  val sideIndexReg = RegInit(0.U(CountBits.W))
  val sideByteIndexReg = RegInit(0.U(
    math.max(1, log2Ceil(SampleBytes)).W))
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  // The common narrow replay boundary keeps entropy coding and side-byte
  // scheduling independent of whether the input record is captured in a wide
  // reference register or scanned into addressed memories. Only the addressed
  // implementation participates in the production candidate.
  val readerInputReady = WireDefault(false.B)
  val readerInputFire = WireDefault(false.B)
  val readerMetadataFire = WireDefault(false.B)
  val readerDenseValid = WireDefault(false.B)
  val readerDenseBits = WireDefault(
    0.U.asTypeOf(new DenseSideDenseBeat(7)))
  val readerDenseReady = WireDefault(false.B)
  val readerSideValid = WireDefault(false.B)
  val readerSideBits = WireDefault(
    0.U.asTypeOf(new DenseSideValue(sampleBits)))
  val readerSideReady = WireDefault(false.B)
  val readerError = Wire(Valid(StreamStatus()))
  readerError.valid := false.B
  readerError.bits := StreamStatus.Success

  if (useAddressedFrameReader) {
    val reader = withReset(childReset) {
      Module(new DenseSideFrameReaderAddressed(
        7,
        sampleBits,
        maxFrameSamples,
        maxFrameSamples,
        16,
        MetadataBits,
        sideSentinel = Some(0),
        useExplicitBlockRam = useExplicitFrameBlockRam
      ))
    }
    reader.io.in.valid := stateReg === sFrame && io.frame.valid
    reader.io.in.bits := io.frame.bits
    readerInputReady := reader.io.in.ready
    readerInputFire := reader.io.in.fire
    reader.io.metadata.ready :=
      stateReg === sEntropySetup && readerPendingReg
    readerMetadataFire := reader.io.metadata.fire
    readerDenseValid := reader.io.dense.valid
    readerDenseBits := reader.io.dense.bits
    reader.io.dense.ready := readerDenseReady
    readerSideValid := reader.io.side.valid
    readerSideBits := reader.io.side.bits
    reader.io.side.ready := readerSideReady
    readerError := reader.io.error
  } else {
    val reader = withReset(childReset) {
      Module(new DenseSideFrameReader(
        7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    }
    reader.io.in.valid :=
      stateReg === sEntropySetup && readerPendingReg
    reader.io.in.bits := frameReg.get
    readerInputReady := reader.io.in.ready
    readerInputFire := reader.io.in.fire
    reader.io.metadata.ready := true.B
    readerMetadataFire := reader.io.metadata.fire
    readerDenseValid := reader.io.dense.valid
    readerDenseBits := reader.io.dense.bits
    reader.io.dense.ready := readerDenseReady
    readerSideValid := reader.io.side.valid
    readerSideBits := reader.io.side.bits
    reader.io.side.ready := readerSideReady
    readerError := reader.io.error
  }

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapeHuffmanPayloadChecks.headerValid(
        io.cfg.bits,
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits
      )
    } else true.B
  val expectedMetadata = PredictiveEscapeHuffmanPayloadChecks.metadata(
    headerReg, maxFrameSamples)
  val frameIdentityValid =
    io.frame.bits.frameId === headerReg.frameId &&
      io.frame.bits.denseCount === headerReg.sampleCount(CountBits - 1, 0) &&
      io.frame.bits.sideCount === headerReg.sideCount(CountBits - 1, 0) &&
      io.frame.bits.metadata === expectedMetadata
  val frameValid = if (useAddressedFrameReader) {
    // The addressed reader checks padding, cardinality, and the PEH1 zero-code
    // sentinel sequentially before asserting ready. Keep only the header
    // identity check here to avoid rebuilding the original wide fan-in cone.
    frameIdentityValid
  } else {
    val codeSideCanonical = (0 until maxFrameSamples).map { index =>
      val used = index.U < io.frame.bits.denseCount
      Mux(
        used,
        io.frame.bits.denseNeedsSide(index) ===
          (io.frame.bits.denseData(index) === 0.U),
        io.frame.bits.denseData(index) === 0.U &&
          !io.frame.bits.denseNeedsSide(index)
      )
    }.reduce(_ && _)
    val derivedSideCount = PopCount((0 until maxFrameSamples).map { index =>
      index.U < io.frame.bits.denseCount &&
        io.frame.bits.denseNeedsSide(index)
    })
    val sidePaddingCanonical = (0 until maxFrameSamples).map { index =>
      index.U < io.frame.bits.sideCount ||
        io.frame.bits.sideData(index) === 0.U
    }.reduce(_ && _)
    frameIdentityValid &&
      derivedSideCount === io.frame.bits.sideCount &&
      codeSideCanonical && sidePaddingCanonical
  }

  val expectedNodeCount = (headerReg.leafCount << 1) - 1.U
  val analysisValid =
    analysisReg.frameId === headerReg.frameId &&
      analysisReg.sampleCount === headerReg.sampleCount(CountBits - 1, 0) &&
      analysisReg.sideCount === headerReg.sideCount(CountBits - 1, 0) &&
      analysisReg.entropyBitCount === headerReg.entropyBitCount &&
      analysisReg.codebook.frameId === headerReg.frameId &&
      analysisReg.codebook.symbolCount ===
        headerReg.sampleCount(CountBits - 1, 0) &&
      analysisReg.codebook.entryCount === headerReg.leafCount &&
      analysisReg.tree.frameId === headerReg.frameId &&
      analysisReg.tree.symbolCount ===
        headerReg.sampleCount(CountBits - 1, 0) &&
      analysisReg.tree.nodeCount === expectedNodeCount

  io.cfg.ready := stateReg === sIdle && !abortChildrenReg
  io.frame.ready := stateReg === sFrame && !abortChildrenReg &&
    (if (useAddressedFrameReader) readerInputReady else true.B)
  io.analysis.ready := stateReg === sAnalysis && !abortChildrenReg

  treeSerializer.io.in.valid := stateReg === sTreeLaunch
  treeSerializer.io.in.bits := analysisReg.tree
  treeSerializer.io.out.ready := stateReg === sTree && io.out.ready

  // A common narrow boundary lets this family wrapper select the semantic
  // parallel oracle or the production addressed implementation at elaboration
  // time without changing entropy bits, byte packing, or outer scheduling.
  val prefixCodebookFire = WireDefault(false.B)
  val prefixEntryFire = WireDefault(false.B)
  val prefixEntryFinal = WireDefault(false.B)
  val prefixInReady = WireDefault(false.B)
  val prefixOutValid = WireDefault(false.B)
  val prefixOutBits = WireDefault(0.U.asTypeOf(new EntropyBitBeat))
  val prefixOutReady = Wire(Bool())
  val prefixError = Wire(Valid(StreamStatus()))
  prefixError.valid := false.B
  prefixError.bits := StreamStatus.Success

  if (useAddressedPrefixEncoder) {
    val prefixEncoder = withReset(childReset) {
      Module(new HuffmanPrefixEncoderAddressed(
        7,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits,
        frameIdBits = 16,
        validateCodebook = validateAddressedCodebook
      ))
    }
    prefixEncoder.io.cfg.valid :=
      stateReg === sEntropySetup && codebookPendingReg
    prefixEncoder.io.cfg.bits.frameId := analysisReg.codebook.frameId
    prefixEncoder.io.cfg.bits.symbolCount :=
      analysisReg.codebook.symbolCount
    prefixEncoder.io.cfg.bits.entryCount := analysisReg.codebook.entryCount
    prefixCodebookFire := prefixEncoder.io.cfg.fire

    prefixEncoder.io.entry.valid :=
      stateReg === sEntropySetup && codebookEntryValidReg
    prefixEncoder.io.entry.bits.index := codebookEntryIndexReg
    prefixEncoder.io.entry.bits.entry := codebookEntryReg
    prefixEncoder.io.entry.bits.frameStart := codebookEntryIndexReg === 0.U
    prefixEncoder.io.entry.bits.frameEnd :=
      codebookEntryIndexReg +& 1.U === analysisReg.codebook.entryCount
    prefixEntryFire := prefixEncoder.io.entry.fire
    prefixEntryFinal := prefixEncoder.io.entry.fire &&
      prefixEncoder.io.entry.bits.frameEnd

    prefixEncoder.io.in.valid :=
      stateReg === sEntropy && readerDenseValid
    prefixEncoder.io.in.bits.symbol := readerDenseBits.data
    prefixEncoder.io.in.bits.frameStart := readerDenseBits.frameStart
    prefixEncoder.io.in.bits.frameEnd := readerDenseBits.frameEnd
    prefixInReady := prefixEncoder.io.in.ready
    prefixOutValid := prefixEncoder.io.out.valid
    prefixOutBits := prefixEncoder.io.out.bits
    prefixEncoder.io.out.ready := prefixOutReady
    prefixError := prefixEncoder.io.error
  } else {
    val prefixEncoder = withReset(childReset) {
      Module(new HuffmanPrefixEncoder(
        7, maxFrameSamples, maxCodeEntries, maxCodeBits,
        frameIdBits = 16, validateCodebook = true))
    }
    prefixEncoder.io.codebook.valid :=
      stateReg === sEntropySetup && codebookPendingReg
    prefixEncoder.io.codebook.bits := analysisReg.codebook
    prefixCodebookFire := prefixEncoder.io.codebook.fire

    prefixEncoder.io.in.valid :=
      stateReg === sEntropy && readerDenseValid
    prefixEncoder.io.in.bits.symbol := readerDenseBits.data
    prefixEncoder.io.in.bits.frameStart := readerDenseBits.frameStart
    prefixEncoder.io.in.bits.frameEnd := readerDenseBits.frameEnd
    prefixInReady := prefixEncoder.io.in.ready
    prefixOutValid := prefixEncoder.io.out.valid
    prefixOutBits := prefixEncoder.io.out.bits
    prefixEncoder.io.out.ready := prefixOutReady
    prefixError := prefixEncoder.io.error
  }
  readerDenseReady := stateReg === sEntropy && prefixInReady

  entropyPacker.io.cfg.valid :=
    stateReg === sEntropySetup && entropyCfgPendingReg
  entropyPacker.io.cfg.bits.frameId := headerReg.frameId
  entropyPacker.io.cfg.bits.bitCount := headerReg.entropyBitCount
  entropyPacker.io.in.valid := prefixOutValid
  entropyPacker.io.in.bits := prefixOutBits
  prefixOutReady := entropyPacker.io.in.ready
  entropyPacker.io.out.ready := stateReg === sEntropy && io.out.ready
  entropyPacker.io.info.ready := true.B

  val sideFinalByte = sideByteIndexReg === (SampleBytes - 1).U
  val sideFinalValue = sideIndexReg + 1.U === headerReg.sideCount
  val sideOutputFinal = sideFinalByte && sideFinalValue
  val sideByte =
    (readerSideBits.data >> (sideByteIndexReg << 3))(7, 0)

  io.out.valid := MuxCase(false.B, Seq(
    (stateReg === sTree) -> treeSerializer.io.out.valid,
    (stateReg === sEntropy) -> entropyPacker.io.out.valid,
    (stateReg === sSide) -> readerSideValid
  ))
  io.out.bits.data := MuxCase(0.U, Seq(
    (stateReg === sTree) -> treeSerializer.io.out.bits.data,
    (stateReg === sEntropy) -> entropyPacker.io.out.bits.data,
    (stateReg === sSide) -> sideByte
  ))
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    stateReg === sTree && treeSerializer.io.out.bits.frameStart
  io.out.bits.frameEnd :=
    (stateReg === sEntropy && entropyPacker.io.out.bits.frameEnd &&
      headerReg.sideCount === 0.U) ||
      (stateReg === sSide && sideOutputFinal)
  readerSideReady :=
    stateReg === sSide && io.out.ready && sideFinalByte

  val setupReaderFire = if (useAddressedFrameReader) {
    readerMetadataFire
  } else {
    readerInputFire
  }
  val setupCodebookComplete = if (useAddressedPrefixEncoder) {
    codebookLoadedReg || prefixEntryFinal
  } else {
    codebookLoadedReg || prefixCodebookFire
  }
  val setupEntropyFire = entropyPacker.io.cfg.fire
  val setupComplete =
    (!readerPendingReg || setupReaderFire) &&
      setupCodebookComplete &&
      (!entropyCfgPendingReg || setupEntropyFire)
  val infoMismatch = entropyPacker.io.info.fire && (
    entropyPacker.io.info.bits.frameId =/= headerReg.frameId ||
      entropyPacker.io.info.bits.bitCount =/= headerReg.entropyBitCount ||
      entropyPacker.io.info.bits.byteCount =/=
        ((headerReg.entropyBitCount + 7.U) >> 3))
  val childErrors = Seq(
    treeSerializer.io.error,
    readerError,
    prefixError,
    entropyPacker.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _) || infoMismatch

  io.error.valid := errorValidReg || childError
  io.error.bits := Mux(
    errorValidReg,
    errorStatusReg,
    Mux(
      infoMismatch,
      StreamStatus.InternalError,
      MuxCase(StreamStatus.InternalError,
        childErrors.map(error => error.valid -> error.bits))))
  errorValidReg := false.B
  abortChildrenReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      stateReg := sFrame
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.frame.fire) {
    when(frameValid) {
      if (!useAddressedFrameReader) {
        frameReg.get := io.frame.bits
      }
      stateReg := sAnalysis
    }.otherwise {
      if (useAddressedFrameReader) {
        abortChildrenReg := true.B
      }
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }

  when(io.analysis.fire) {
    analysisReg := io.analysis.bits
    stateReg := sAnalysisCheck
  }

  // Register the large entropy artifact before validating its narrow identity
  // fields. Malformed artifacts still cannot reach tree serialization, while
  // header comparisons no longer drive every bit's capture enable.
  when(stateReg === sAnalysisCheck) {
    when(analysisValid) {
      stateReg := sTreeLaunch
    }.otherwise {
      stateReg := sIdle
      if (useAddressedFrameReader) {
        abortChildrenReg := true.B
      }
      readerPendingReg := false.B
      codebookPendingReg := false.B
      codebookEntriesPendingReg := false.B
      codebookLoadedReg := false.B
      codebookLoadIndexReg := 0.U
      codebookEntryValidReg := false.B
      entropyCfgPendingReg := false.B
      when(!childError) {
        errorValidReg := true.B
        errorStatusReg := StreamStatus.ProtocolViolation
      }
    }
  }

  when(treeSerializer.io.in.fire) {
    stateReg := sTree
  }
  when(stateReg === sTree && treeSerializer.io.out.fire &&
      treeSerializer.io.out.bits.frameEnd) {
    readerPendingReg := true.B
    codebookPendingReg := true.B
    codebookEntriesPendingReg := false.B
    codebookLoadedReg := false.B
    codebookLoadIndexReg := 0.U
    codebookEntryValidReg := false.B
    entropyCfgPendingReg := true.B
    stateReg := sEntropySetup
  }

  when(stateReg === sEntropySetup) {
    when(setupReaderFire) {
      readerPendingReg := false.B
    }
    when(prefixCodebookFire) {
      codebookPendingReg := false.B
      if (useAddressedPrefixEncoder) {
        codebookEntriesPendingReg := true.B
        codebookLoadIndexReg := 0.U
        codebookEntryValidReg := false.B
      } else {
        codebookLoadedReg := true.B
      }
    }
    if (useAddressedPrefixEncoder) {
      // Register the wide dynamic Vec selection before it reaches the narrow
      // encoder and its error/recovery network. This intentionally inserts one
      // load bubble per codebook entry to isolate the complete-top critical
      // path without changing entry order or encoded bits.
      when(codebookEntriesPendingReg && !codebookEntryValidReg) {
        codebookEntryIndexReg := codebookLoadIndexReg
        codebookEntryReg :=
          analysisReg.codebook.entries(codebookLoadIndexReg)
        codebookEntryValidReg := true.B
      }
    }
    when(prefixEntryFire) {
      codebookEntryValidReg := false.B
      when(prefixEntryFinal) {
        codebookEntriesPendingReg := false.B
        codebookLoadedReg := true.B
      }.otherwise {
        codebookLoadIndexReg := codebookLoadIndexReg + 1.U
      }
    }
    when(setupEntropyFire) {
      entropyCfgPendingReg := false.B
    }
    when(setupComplete) {
      stateReg := sEntropy
    }
  }

  when(stateReg === sEntropy && entropyPacker.io.out.fire &&
      entropyPacker.io.out.bits.frameEnd) {
    sideIndexReg := 0.U
    sideByteIndexReg := 0.U
    stateReg := Mux(headerReg.sideCount === 0.U, sIdle, sSide)
  }

  when(stateReg === sSide && io.out.fire) {
    when(sideFinalByte) {
      sideByteIndexReg := 0.U
      sideIndexReg := sideIndexReg + 1.U
      when(sideFinalValue) {
        stateReg := sIdle
      }
    }.otherwise {
      sideByteIndexReg := sideByteIndexReg + 1.U
    }
  }

  when(childError) {
    abortChildrenReg := true.B
    stateReg := sIdle
    readerPendingReg := false.B
    codebookPendingReg := false.B
    codebookEntriesPendingReg := false.B
    codebookLoadedReg := false.B
    codebookLoadIndexReg := 0.U
    codebookEntryValidReg := false.B
    entropyCfgPendingReg := false.B
  }
}

/**
  * Parses the exact PEH1 tree/entropy/side grammar into one canonical record.
  *
  * Tree bytes are validated and replayed into the reusable memory-walking
  * decoder. Decoded code zero regenerates `needsSide`; following little-endian
  * escape values enter the generic frame writer independently. The writer's
  * cardinality check therefore rejects a header whose side count disagrees
  * with the decoded entropy stream before publishing any record.
  */
class PredictiveEscapeHuffmanPayloadParser(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val validateHeaderInput: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 1 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val SampleBytes = sampleBits / 8
  private val MaxNodes = 2 * maxCodeEntries - 1
  private val MaxEntropyBytes =
    (maxFrameSamples * maxCodeBits + 7) / 8
  private val MaxPayloadBytes =
    (3 * maxCodeEntries - 1) + MaxEntropyBytes +
      maxFrameSamples * SampleBytes
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new DenseSideStoredFrame(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  val childReset = reset.asBool || abortChildrenReg
  private val treeParser = withReset(childReset) {
    Module(new PredictiveEscapeTreeParser(
      maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  }
  private val entropyDecoder = withReset(childReset) {
    Module(new HuffmanTreeMsbByteDecoder(
      7, maxFrameSamples, MaxNodes, MaxEntropyBytes, frameIdBits = 16))
  }
  private val writer = withReset(childReset) {
    Module(new DenseSideFrameWriter(
      7, sampleBits, maxFrameSamples, maxFrameSamples, 16, MetadataBits))
  }

  val sIdle :: sSetup :: sTree :: sEntropy :: sSide :: sWait :: Nil = Enum(6)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val treeCfgPendingReg = RegInit(false.B)
  val writerCfgPendingReg = RegInit(false.B)
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val sideWordReg = RegInit(0.U(sampleBits.W))
  val sideByteIndexReg = RegInit(0.U(
    math.max(1, log2Ceil(SampleBytes)).W))
  val sideValueReg = RegInit(0.U(sampleBits.W))
  val sideValueValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapeHuffmanPayloadChecks.headerValid(
        io.cfg.bits,
        sampleBits,
        signedData,
        maxFrameSamples,
        maxCodeEntries,
        maxCodeBits
      )
    } else true.B
  val entropyBytes =
    (headerReg.entropyBitCount.pad(ByteCountBits + 3) + 7.U) >> 3
  val treeEndOffset = headerReg.treeBytes.pad(ByteCountBits)
  val finalPayloadByte =
    byteCountReg + 1.U === headerReg.payloadByteCount
  val globalMarkerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalPayloadByte

  treeParser.io.cfg.valid :=
    stateReg === sSetup && treeCfgPendingReg
  treeParser.io.cfg.bits.frameId := headerReg.frameId
  treeParser.io.cfg.bits.symbolCount := headerReg.sampleCount
  treeParser.io.cfg.bits.leafCount := headerReg.leafCount
  treeParser.io.cfg.bits.treeBytes := headerReg.treeBytes

  writer.io.cfg.valid := stateReg === sSetup && writerCfgPendingReg
  writer.io.cfg.bits.frameId := headerReg.frameId
  writer.io.cfg.bits.denseCount := headerReg.sampleCount
  writer.io.cfg.bits.metadata :=
    PredictiveEscapeHuffmanPayloadChecks.metadata(
      headerReg, maxFrameSamples)

  entropyDecoder.io.cfg.valid := treeParser.io.info.valid
  entropyDecoder.io.cfg.bits.frameId := treeParser.io.info.bits.frameId
  entropyDecoder.io.cfg.bits.symbolCount :=
    treeParser.io.info.bits.symbolCount
  entropyDecoder.io.cfg.bits.nodeCount := treeParser.io.info.bits.nodeCount
  entropyDecoder.io.cfg.bits.byteCount := entropyBytes
  entropyDecoder.io.cfg.bits.bitCount := headerReg.entropyBitCount
  treeParser.io.info.ready := entropyDecoder.io.cfg.ready
  entropyDecoder.io.node <> treeParser.io.node

  treeParser.io.in.valid := false.B
  treeParser.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  entropyDecoder.io.in.valid := false.B
  entropyDecoder.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))

  writer.io.dense.valid := entropyDecoder.io.out.valid
  writer.io.dense.bits.data := entropyDecoder.io.out.bits.symbol
  writer.io.dense.bits.needsSide :=
    entropyDecoder.io.out.bits.symbol === 0.U
  writer.io.dense.bits.frameStart := entropyDecoder.io.out.bits.frameStart
  writer.io.dense.bits.frameEnd := entropyDecoder.io.out.bits.frameEnd
  entropyDecoder.io.out.ready := writer.io.dense.ready

  writer.io.side.valid := sideValueValidReg
  writer.io.side.bits.data := sideValueReg
  when(writer.io.side.fire) {
    sideValueValidReg := false.B
  }

  val treeSectionIndex = byteCountReg
  val entropySectionIndex = byteCountReg - treeEndOffset
  val treeSectionFinal = treeSectionIndex + 1.U === treeEndOffset
  val entropySectionFinal =
    entropySectionIndex + 1.U === entropyBytes
  val treeRoutedByte = Wire(new ByteBeat(1))
  treeRoutedByte.data := io.in.bits.data
  treeRoutedByte.nBytes := 1.U
  treeRoutedByte.frameStart := treeSectionIndex === 0.U
  treeRoutedByte.frameEnd := treeSectionFinal
  val entropyRoutedByte = Wire(new ByteBeat(1))
  entropyRoutedByte.data := io.in.bits.data
  entropyRoutedByte.nBytes := 1.U
  entropyRoutedByte.frameStart := entropySectionIndex === 0.U
  entropyRoutedByte.frameEnd := entropySectionFinal

  val selectedSectionReady = MuxCase(false.B, Seq(
    (stateReg === sTree) -> treeParser.io.in.ready,
    (stateReg === sEntropy) -> entropyDecoder.io.in.ready,
    (stateReg === sSide) -> !sideValueValidReg
  ))
  val activeInputState =
    stateReg === sTree || stateReg === sEntropy || stateReg === sSide
  io.in.ready := activeInputState &&
    Mux(io.in.valid && globalMarkerMalformed, true.B, selectedSectionReady)
  // Child valid follows upstream valid independently of ready, preserving the
  // Decoupled contract while the selected child's ready drives backpressure.
  val routedValid = io.in.valid && activeInputState && !globalMarkerMalformed
  treeParser.io.in.valid := routedValid && stateReg === sTree
  treeParser.io.in.bits := treeRoutedByte
  entropyDecoder.io.in.valid := routedValid && stateReg === sEntropy
  entropyDecoder.io.in.bits := entropyRoutedByte

  val insertedSideByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (sideByteIndexReg << 3)
  val completedSideWord =
    sideWordReg | insertedSideByte(sampleBits - 1, 0)
  val finalSideByte = sideByteIndexReg === (SampleBytes - 1).U

  io.cfg.ready := stateReg === sIdle && !abortChildrenReg
  io.out.valid := writer.io.out.valid && stateReg === sWait
  io.out.bits := writer.io.out.bits
  writer.io.out.ready := io.out.ready && stateReg === sWait

  val setupTreeFire = treeParser.io.cfg.fire
  val setupWriterFire = writer.io.cfg.fire
  val setupComplete =
    (!treeCfgPendingReg || setupTreeFire) &&
      (!writerCfgPendingReg || setupWriterFire)
  val childErrors = Seq(
    treeParser.io.error,
    entropyDecoder.io.error,
    writer.io.error
  )
  val childError = childErrors.map(_.valid).reduce(_ || _)

  io.error.valid := errorValidReg || childError
  io.error.bits := Mux(
    errorValidReg,
    errorStatusReg,
    MuxCase(StreamStatus.InternalError,
      childErrors.map(error => error.valid -> error.bits)))
  errorValidReg := false.B
  abortChildrenReg := false.B

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      treeCfgPendingReg := true.B
      writerCfgPendingReg := true.B
      byteCountReg := 0.U
      sideWordReg := 0.U
      sideByteIndexReg := 0.U
      sideValueValidReg := false.B
      stateReg := sSetup
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(stateReg === sSetup) {
    when(setupTreeFire) {
      treeCfgPendingReg := false.B
    }
    when(setupWriterFire) {
      writerCfgPendingReg := false.B
    }
    when(setupComplete) {
      stateReg := sTree
    }
  }

  when(io.in.fire) {
    when(globalMarkerMalformed) {
      abortChildrenReg := true.B
      treeCfgPendingReg := false.B
      writerCfgPendingReg := false.B
      sideValueValidReg := false.B
      byteCountReg := 0.U
      stateReg := sIdle
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      byteCountReg := byteCountReg + 1.U
      when(stateReg === sTree && treeSectionFinal) {
        stateReg := sEntropy
      }.elsewhen(stateReg === sEntropy && entropySectionFinal) {
        stateReg := Mux(headerReg.sideCount === 0.U, sWait, sSide)
      }.elsewhen(stateReg === sSide) {
        sideWordReg := completedSideWord
        when(finalSideByte) {
          sideValueReg := completedSideWord
          sideValueValidReg := true.B
          sideWordReg := 0.U
          sideByteIndexReg := 0.U
          when(finalPayloadByte) {
            stateReg := sWait
          }
        }.otherwise {
          sideByteIndexReg := sideByteIndexReg + 1.U
        }
      }
    }
  }

  when(io.out.fire) {
    stateReg := sIdle
  }

  when(childError) {
    abortChildrenReg := true.B
    treeCfgPendingReg := false.B
    writerCfgPendingReg := false.B
    sideValueValidReg := false.B
    byteCountReg := 0.U
    stateReg := sIdle
  }
}

object EmitPredictiveEscapeHuffmanPayloadSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanPayloadSerializer(
      16, signedData = false, 64, 64, 63),
    Array("--target-dir", "build/predictive_escape_huffman_payload_serializer_u16")
  )
}

object EmitPredictiveEscapeHuffmanPayloadParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanPayloadParser(
      16, signedData = false, 64, 64, 63),
    Array("--target-dir", "build/predictive_escape_huffman_payload_parser_u16")
  )
}
