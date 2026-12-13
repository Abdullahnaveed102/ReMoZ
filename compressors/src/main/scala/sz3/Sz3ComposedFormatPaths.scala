/*
 * ReMoZ | sz3 | Sz3ComposedFormatPaths
 *
 * Composes exact Huffman-tree serialization with staged-payload assembly.
 * - Definitions: Sz3PreZstdPayloadWriter, Sz3PreZstdPayloadReader, Sz3ExternalFileWriter.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Composes exact Huffman-tree serialization with staged-payload assembly.
  *
  * Entropy bytes remain an explicit input so this format controller can be
  * reused with the current bit-serial Huffman path or a later byte-oriented
  * implementation. Configuration and tree metadata are accepted atomically,
  * and their frame identity, symbol count, and derived tree length must agree.
  */
class Sz3PreZstdPayloadWriter(
    val maxSamples: Int,
    val maxCodeEntries: Int,
    val maxEntropyBytes: Int,
    val frameIdBits: Int = 16,
    val validateTreeRecord: Boolean = true
) extends Module {
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
  private val maxNodes = 2 * maxCodeEntries - 1
  private val maxTreeBytes = 13 + 7 * (2 * maxCodeEntries - 1)
  private val treeByteCountBits = log2Ceil(maxTreeBytes + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3StagedPayloadDescriptor(
      maxSamples,
      maxTreeBytes,
      maxEntropyBytes,
      frameIdBits
    )))
    val tree = Flipped(Decoupled(new Sz3HuffmanTreeMetadata(
      maxSamples,
      maxCodeEntries,
      frameIdBits
    )))
    val unpredictable = Flipped(Decoupled(new ByteBeat(1)))
    val entropy = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val serializer = Module(new Sz3HuffmanTreeSerializer(
    maxSamples,
    maxCodeEntries,
    frameIdBits,
    validateTreeRecord = validateTreeRecord
  ))
  val assembler = Module(new Sz3StagedPayloadAssembler(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    frameIdBits
  ))
  val stagedCfgReg = Reg(new Sz3StagedPayloadDescriptor(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    frameIdBits
  ))
  val stagedCfgPendingReg = RegInit(false.B)

  val derivedTreeBytes =
    13.U(treeByteCountBits.W) +
      7.U(treeByteCountBits.W) * io.tree.bits.nodeCount
  val descriptorInvalid =
    io.cfg.bits.sampleCount === 0.U ||
      io.cfg.bits.sampleCount > maxSamples.U ||
      io.cfg.bits.blockSize === 0.U ||
      io.cfg.bits.unpredictableCount > io.cfg.bits.sampleCount ||
      io.cfg.bits.treeByteCount === 0.U ||
      io.cfg.bits.treeByteCount > maxTreeBytes.U ||
      io.cfg.bits.entropyByteCount === 0.U ||
      io.cfg.bits.entropyByteCount > maxEntropyBytes.U
  val treeInvalid =
    io.tree.bits.symbolCount === 0.U ||
      io.tree.bits.nodeCount === 0.U ||
      io.tree.bits.nodeCount > maxNodes.U ||
      !io.tree.bits.nodeCount(0) ||
      io.tree.bits.halfStateNum === 0.U
  val identityInvalid =
    io.cfg.bits.frameId =/= io.tree.bits.frameId
  val pairInvalid =
    descriptorInvalid || treeInvalid || identityInvalid ||
      io.cfg.bits.sampleCount =/= io.tree.bits.symbolCount ||
      io.cfg.bits.treeByteCount =/= derivedTreeBytes
  val pairReady = !stagedCfgPendingReg && serializer.io.in.ready
  val pairFire =
    io.cfg.valid && io.tree.valid && pairReady

  io.cfg.ready := io.tree.valid && pairReady
  io.tree.ready := io.cfg.valid && pairReady
  assembler.io.cfg.valid := stagedCfgPendingReg
  assembler.io.cfg.bits := stagedCfgReg
  serializer.io.in.valid :=
    io.cfg.valid && io.tree.valid && !pairInvalid &&
      !stagedCfgPendingReg
  serializer.io.in.bits := io.tree.bits

  when(pairFire && !pairInvalid) {
    stagedCfgReg := io.cfg.bits
    stagedCfgPendingReg := true.B
  }
  when(serializer.io.error.valid || assembler.io.cfg.fire) {
    stagedCfgPendingReg := false.B
  }

  assembler.io.unpredictable <> io.unpredictable
  assembler.io.tree <> serializer.io.out
  assembler.io.entropy <> io.entropy
  io.out <> assembler.io.out

  io.error.valid :=
    (pairFire && pairInvalid) ||
      serializer.io.error.valid || assembler.io.error.valid
  io.error.bits := Mux(
    pairFire && pairInvalid,
    StreamStatus.ProtocolViolation,
    Mux(serializer.io.error.valid,
      serializer.io.error.bits, assembler.io.error.bits)
  )
}

/**
  * Composes staged splitting with exact SZ3 Huffman-tree parsing.
  *
  * The validated staged descriptor is delivered atomically to the caller and
  * the internal tree parser before any section replay begins. Unpredictable
  * and entropy bytes remain independently backpressured output sections.
  */
class Sz3PreZstdPayloadReader(
    val maxSamples: Int,
    val maxCodeEntries: Int,
    val maxEntropyBytes: Int,
    val maxStagedBytes: Int,
    val frameIdBits: Int = 16,
    val useRegisteredTreeByteHandoff: Boolean = false,
    val useSynchronousPayloadStorage: Boolean = false,
    val useIncrementalTreeValidation: Boolean = false,
    val useStreamingTreeParser: Boolean = false,
    val useRegisteredCollectionDecode: Boolean = false,
    val usePipelinedCollectionDecode: Boolean = false,
    val useRegisteredDescriptorHandoff: Boolean = false
) extends Module {
  require(maxCodeEntries >= 1 && maxCodeEntries <= 128)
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
    val tree = Decoupled(new Sz3HuffmanTreeMetadata(
      maxSamples,
      maxCodeEntries,
      frameIdBits
    ))
    val entropy = Decoupled(new ByteBeat(1))
    val treeInfo = Decoupled(new HuffmanTreeFrameInfo(
      maxSamples,
      maxNodes,
      frameIdBits
    ))
    val treeNode = Decoupled(new HuffmanDecodeNode(
      Sz3IntConstants.QuantIndexBits, maxNodes))
    val error = Valid(StreamStatus())
  })

  val splitter = Module(new Sz3StagedPayloadSplitter(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    maxStagedBytes,
    frameIdBits,
    useSynchronousPayloadStorage =
      useSynchronousPayloadStorage,
    useRegisteredCollectionDecode =
      useRegisteredCollectionDecode,
    usePipelinedCollectionDecode =
      usePipelinedCollectionDecode
  ))
  splitter.io.cfg <> io.cfg
  splitter.io.in <> io.in
  io.unpredictable <> splitter.io.unpredictable
  io.entropy <> splitter.io.entropy

  // A staged descriptor is one atomic native transaction shared by the
  // public descriptor output and the tree parser configuration. The optional
  // non-flowing queue preserves that contract while cutting the splitter's
  // wide descriptor-validation cone away from parser state updates.
  val descriptorValid = Wire(Bool())
  val descriptorBits = Wire(new Sz3StagedPayloadDescriptor(
    maxSamples,
    maxTreeBytes,
    maxEntropyBytes,
    frameIdBits
  ))
  val descriptorReady = Wire(Bool())
  if (useRegisteredDescriptorHandoff) {
    val descriptorHandoff = Module(new Queue(
      new Sz3StagedPayloadDescriptor(
        maxSamples,
        maxTreeBytes,
        maxEntropyBytes,
        frameIdBits
      ),
      entries = 1,
      pipe = false,
      flow = false
    ))
    descriptorHandoff.io.enq <> splitter.io.descriptor
    descriptorValid := descriptorHandoff.io.deq.valid
    descriptorBits := descriptorHandoff.io.deq.bits
    descriptorHandoff.io.deq.ready := descriptorReady
  } else {
    descriptorValid := splitter.io.descriptor.valid
    descriptorBits := splitter.io.descriptor.bits
    splitter.io.descriptor.ready := descriptorReady
  }

  if (useStreamingTreeParser) {
    val parser = Module(new Sz3StreamingHuffmanTreeParser(
      maxSamples,
      maxCodeEntries,
      frameIdBits,
      symbolBits = Sz3IntConstants.QuantIndexBits
    ))

    io.descriptor.valid :=
      descriptorValid && parser.io.cfg.ready
    io.descriptor.bits := descriptorBits
    parser.io.cfg.valid :=
      descriptorValid && io.descriptor.ready
    parser.io.cfg.bits.frameId :=
      descriptorBits.frameId
    parser.io.cfg.bits.symbolCount :=
      descriptorBits.sampleCount
    descriptorReady :=
      io.descriptor.ready && parser.io.cfg.ready

    if (useRegisteredTreeByteHandoff) {
      val treeByteHandoff = Module(new Queue(
        new ByteBeat(1),
        entries = 1,
        pipe = false,
        flow = false
      ))
      treeByteHandoff.io.enq <> splitter.io.tree
      parser.io.in <> treeByteHandoff.io.deq
    } else {
      parser.io.in <> splitter.io.tree
    }

    io.tree.valid := false.B
    io.tree.bits := 0.U.asTypeOf(io.tree.bits)
    io.treeInfo <> parser.io.info
    io.treeNode <> parser.io.node
    io.error.valid :=
      splitter.io.error.valid || parser.io.error.valid
    io.error.bits := Mux(
      splitter.io.error.valid,
      splitter.io.error.bits,
      parser.io.error.bits
    )
  } else {
    val parser = Module(new Sz3HuffmanTreeParser(
      maxSamples,
      maxCodeEntries,
      frameIdBits,
      useIncrementalValidation = useIncrementalTreeValidation,
      symbolBits = Sz3IntConstants.QuantIndexBits
    ))

    io.descriptor.valid :=
      descriptorValid && parser.io.cfg.ready
    io.descriptor.bits := descriptorBits
    parser.io.cfg.valid :=
      descriptorValid && io.descriptor.ready
    parser.io.cfg.bits.frameId :=
      descriptorBits.frameId
    parser.io.cfg.bits.symbolCount :=
      descriptorBits.sampleCount
    descriptorReady :=
      io.descriptor.ready && parser.io.cfg.ready

    /*
     * The optional non-flowing queue remains the baseline parser timing cut.
     * The streaming parser also supports it for controlled comparisons.
     */
    if (useRegisteredTreeByteHandoff) {
      val treeByteHandoff = Module(new Queue(
        new ByteBeat(1),
        entries = 1,
        pipe = false,
        flow = false
      ))
      treeByteHandoff.io.enq <> splitter.io.tree
      parser.io.in <> treeByteHandoff.io.deq
    } else {
      parser.io.in <> splitter.io.tree
    }

    io.tree <> parser.io.out
    io.treeInfo.valid := false.B
    io.treeInfo.bits := 0.U.asTypeOf(io.treeInfo.bits)
    io.treeNode.valid := false.B
    io.treeNode.bits := 0.U.asTypeOf(io.treeNode.bits)
    io.error.valid :=
      splitter.io.error.valid || parser.io.error.valid
    io.error.bits := Mux(
      splitter.io.error.valid,
      splitter.io.error.bits,
      parser.io.error.bits
    )
  }
}

/**
  * Builds an exact SZ3 file around an opaque externally produced Zstd frame.
  *
  * This controller derives both nested lengths, prefixes the staged byte count,
  * serializes the saved configuration, and writes the outer magic/version
  * envelope. It intentionally does not own Zstd compression.
  */
class Sz3ExternalFileWriter(
    val maxSamples: Int,
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16
) extends Module {
  private val sampleBits = log2Ceil(maxSamples + 1)
  private val maxConfigBytes = 32 + (sampleBits + 7) / 8
  private val maxPayloadBytes = maxCompressedBytes + 8
  private val configCountBits = log2Ceil(maxConfigBytes + 1)
  private val sampleBitWidthBits =
    math.max(1, log2Ceil(sampleBits + 1))

  val io = IO(new Bundle {
    val zstd = Flipped(Decoupled(new Sz3ExternalZstdDescriptor(
      maxStagedBytes,
      maxCompressedBytes,
      frameIdBits
    )))
    val savedConfig = Flipped(Decoupled(new Sz3SavedConfig1D(
      maxSamples,
      frameIdBits
    )))
    val compressed = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val wrapper = Module(new Sz3ExternalZstdWrapperWriter(
    maxStagedBytes,
    maxCompressedBytes,
    frameIdBits
  ))
  val configSerializer = Module(new Sz3SavedConfigSerializer(
    maxSamples,
    frameIdBits
  ))
  val envelope = Module(new Sz3FileEnvelopeWriter(
    maxPayloadBytes,
    maxConfigBytes,
    frameIdBits
  ))

  val sampleBitWidth =
    WireDefault(0.U(sampleBitWidthBits.W))
  for (bit <- 0 until sampleBits) {
    when(io.savedConfig.bits.sampleCount(bit)) {
      sampleBitWidth := (bit + 1).U
    }
  }
  val dimensionBytes = (sampleBitWidth +& 7.U) >> 3
  val configByteCount =
    32.U(configCountBits.W) + dimensionBytes
  val identityInvalid =
    io.zstd.bits.frameId =/= io.savedConfig.bits.frameId
  val zstdInvalid =
    io.zstd.bits.stagedByteCount === 0.U ||
      io.zstd.bits.stagedByteCount > maxStagedBytes.U ||
      io.zstd.bits.compressedByteCount === 0.U ||
      io.zstd.bits.compressedByteCount > maxCompressedBytes.U
  val savedConfigInvalid =
    io.savedConfig.bits.sampleCount === 0.U ||
      io.savedConfig.bits.sampleCount > maxSamples.U ||
      io.savedConfig.bits.compressionAlgorithm =/=
        Sz3LocalSavedConfigConstants.CompressionAlgorithmInterpolation.U ||
      io.savedConfig.bits.errorBoundMode =/=
        Sz3LocalSavedConfigConstants.ErrorBoundModeAbsolute.U ||
      io.savedConfig.bits.dataType =/=
        Sz3LocalSavedConfigConstants.DataTypeFloat.U ||
      io.savedConfig.bits.quantbinCount < 2.U ||
      io.savedConfig.bits.quantbinCount(0) ||
      io.savedConfig.bits.blockSize === 0.U ||
      io.savedConfig.bits.predictionDimension =/=
        Sz3LocalSavedConfigConstants.DimensionCount.U
  val pairInvalid =
    identityInvalid || zstdInvalid || savedConfigInvalid
  val pairReady =
    wrapper.io.cfg.ready &&
      configSerializer.io.in.ready &&
      envelope.io.cfg.ready
  val pairFire =
    io.zstd.valid && io.savedConfig.valid && pairReady
  val startValid =
    io.zstd.valid && io.savedConfig.valid && !pairInvalid

  io.zstd.ready := io.savedConfig.valid && pairReady
  io.savedConfig.ready := io.zstd.valid && pairReady

  wrapper.io.cfg.valid := startValid
  wrapper.io.cfg.bits := io.zstd.bits
  configSerializer.io.in.valid := startValid
  configSerializer.io.in.bits := io.savedConfig.bits
  envelope.io.cfg.valid := startValid
  envelope.io.cfg.bits.frameId := io.zstd.bits.frameId
  envelope.io.cfg.bits.payloadByteCount :=
    io.zstd.bits.compressedByteCount +& 8.U
  envelope.io.cfg.bits.configByteCount := configByteCount

  wrapper.io.compressed <> io.compressed
  envelope.io.payload <> wrapper.io.out
  envelope.io.savedConfig <> configSerializer.io.out
  io.out <> envelope.io.out

  io.error.valid :=
    (pairFire && pairInvalid) ||
      wrapper.io.error.valid ||
      configSerializer.io.error.valid ||
      envelope.io.error.valid
  io.error.bits := Mux(
    pairFire && pairInvalid,
    StreamStatus.ProtocolViolation,
    Mux(wrapper.io.error.valid,
      wrapper.io.error.bits,
      Mux(configSerializer.io.error.valid,
        configSerializer.io.error.bits, envelope.io.error.bits))
  )
}

/**
  * Splits an SZ3 file into an opaque Zstd frame and parsed saved configuration.
  *
  * The outer descriptor configures both inner parsers atomically. A caller can
  * pass the compressed bytes to a software or hardware Zstd decoder. Its
  * output length configures the reader for the uncompressed staged data.
  */
class Sz3ExternalFileReader(
    val maxSamples: Int,
    val maxStagedBytes: Int,
    val maxCompressedBytes: Int,
    val frameIdBits: Int = 16,
    val useRegisteredConfigValidation: Boolean = false
) extends Module {
  private val sampleBits = log2Ceil(maxSamples + 1)
  private val maxConfigBytes = 32 + (sampleBits + 7) / 8
  private val maxPayloadBytes = maxCompressedBytes + 8
  private val maxFileBytes =
    16 + maxPayloadBytes + maxConfigBytes

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3FileReadConfig(
      maxFileBytes,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val zstd = Decoupled(new Sz3ExternalZstdDescriptor(
      maxStagedBytes,
      maxCompressedBytes,
      frameIdBits
    ))
    val compressed = Decoupled(new ByteBeat(1))
    val savedConfig = Decoupled(new Sz3SavedConfig1D(
      maxSamples,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val envelope = Module(new Sz3FileEnvelopeReader(
    maxPayloadBytes,
    maxConfigBytes,
    frameIdBits
  ))
  val wrapper = Module(new Sz3ExternalZstdWrapperReader(
    maxStagedBytes,
    maxCompressedBytes,
    frameIdBits
  ))
  val configParser = Module(new Sz3SavedConfigParser(
    maxSamples,
    maxConfigBytes,
    frameIdBits,
    useRegisteredValidation = useRegisteredConfigValidation
  ))
  val drainingInvalidFrameReg = RegInit(false.B)
  val drainHasConfigReg = RegInit(false.B)

  envelope.io.cfg <> io.cfg
  envelope.io.in <> io.in

  val descriptorInvalid =
    envelope.io.descriptor.bits.payloadByteCount <= 8.U ||
      envelope.io.descriptor.bits.configByteCount < 33.U
  val descriptorReady =
    wrapper.io.cfg.ready && configParser.io.cfg.ready
  val descriptorFire =
    envelope.io.descriptor.valid &&
      Mux(descriptorInvalid, true.B, descriptorReady)

  envelope.io.descriptor.ready :=
    Mux(descriptorInvalid, true.B, descriptorReady)
  wrapper.io.cfg.valid :=
    envelope.io.descriptor.valid && !descriptorInvalid &&
      configParser.io.cfg.ready
  wrapper.io.cfg.bits.frameId :=
    envelope.io.descriptor.bits.frameId
  wrapper.io.cfg.bits.wrappedByteCount :=
    envelope.io.descriptor.bits.payloadByteCount
  configParser.io.cfg.valid :=
    envelope.io.descriptor.valid && !descriptorInvalid &&
      wrapper.io.cfg.ready
  configParser.io.cfg.bits.frameId :=
    envelope.io.descriptor.bits.frameId
  configParser.io.cfg.bits.configByteCount :=
    envelope.io.descriptor.bits.configByteCount

  wrapper.io.in.valid :=
    envelope.io.payload.valid && !drainingInvalidFrameReg
  wrapper.io.in.bits := envelope.io.payload.bits
  envelope.io.payload.ready :=
    Mux(drainingInvalidFrameReg, true.B, wrapper.io.in.ready)
  configParser.io.in.valid :=
    envelope.io.savedConfig.valid && !drainingInvalidFrameReg
  configParser.io.in.bits := envelope.io.savedConfig.bits
  envelope.io.savedConfig.ready :=
    Mux(drainingInvalidFrameReg, true.B, configParser.io.in.ready)
  io.zstd <> wrapper.io.descriptor
  io.compressed <> wrapper.io.compressed
  io.savedConfig <> configParser.io.out
  when(descriptorFire && descriptorInvalid) {
    drainingInvalidFrameReg := true.B
    drainHasConfigReg :=
      envelope.io.descriptor.bits.configByteCount =/= 0.U
  }
  when(drainingInvalidFrameReg && envelope.io.payload.fire &&
      envelope.io.payload.bits.frameEnd && !drainHasConfigReg) {
    drainingInvalidFrameReg := false.B
  }
  when(drainingInvalidFrameReg && envelope.io.savedConfig.fire &&
      envelope.io.savedConfig.bits.frameEnd) {
    drainingInvalidFrameReg := false.B
  }

  io.error.valid :=
    (descriptorFire && descriptorInvalid) ||
      envelope.io.error.valid ||
      wrapper.io.error.valid ||
      configParser.io.error.valid
  io.error.bits := Mux(
    descriptorFire && descriptorInvalid,
    StreamStatus.MalformedStream,
    Mux(envelope.io.error.valid,
      envelope.io.error.bits,
      Mux(wrapper.io.error.valid,
        wrapper.io.error.bits, configParser.io.error.bits))
  )
}

object EmitSz3ComposedFormatPaths extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3ExternalFileWriter(4096, 65536, 65536),
    Array("--target-dir", "build/sz3_external_file_writer")
  )
}
