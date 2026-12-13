/*
 * ReMoZ | lz4 | Lz4SimpleIntCompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ScalarFormatLittleEndian}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.lz4._
import modularhwcomp.families.lz.{LzCandidateLoad,LzCompareSchedule,LzGreedyTokenizer}
import modularhwcomp.protocol._

/**
  * Bounded reference-compatible `LZ4_simple_INT` compressor.
  *
  * Match search remains in the format-neutral greedy tokenizer. The reference
  * recipe exposes semantic sequences; the production recipe fuses sequence
  * formation with raw-block serialization and retains only the pending literal
  * run in addressed storage. The independent writer adds the exact local
  * `L4I1` wrapper.
  */
class Lz4SimpleIntCompressor(
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val tableEntries: Int = 256,
    val outBytes: Int = 4,
    val moduleId: Int = 520,
    val useBlockRamCandidateTable: Boolean = false,
    val useBlockRamCandidateMetadata: Boolean = false,
    val useRegisteredCompareBoundary: Boolean = false,
    val useBlockRamSourceStorage: Boolean = false,
    val useBlockRamContainerStorage: Boolean = false,
    val useDirectTokenBlockSerializer: Boolean = false,
    val useBlockRamFormatStorage: Boolean = false,
    val useRegisteredCandidateHashAddress: Boolean = true,
    val useCandidateResponseCaptureOverlap: Boolean = true,
    val sourceFormat: Option[ScalarFormat] = None,
    val compareSchedule:LzCompareSchedule=LzCompareSchedule.Serial,
    val chainMetadataMiss:Boolean=false,
    val candidateLoad:LzCandidateLoad=LzCandidateLoad.Original
) extends Module {
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,direct:Boolean,
           formatStore:Boolean,hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat],s:LzCompareSchedule,chain:Boolean)=
    this(n,l,t,o,id,table,meta,reg,src,container,direct,formatStore,hash,overlap,fmt,s,chain,LzCandidateLoad.Original)
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,direct:Boolean,
           formatStore:Boolean,hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat],s:LzCompareSchedule)=
    this(n,l,t,o,id,table,meta,reg,src,container,direct,formatStore,hash,overlap,fmt,s,false)
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,direct:Boolean,
           formatStore:Boolean,hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat])=
    this(n,l,t,o,id,table,meta,reg,src,container,direct,formatStore,hash,overlap,fmt,LzCompareSchedule.Serial)
  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes)
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  require(!useBlockRamFormatStorage || useDirectTokenBlockSerializer,
    "LZ4 block-RAM format storage requires the direct token serializer")

  // A bound scalar format is elaboration-time metadata. The raw-byte LZ4
  // datapath is unchanged, but its frame command must describe the same stored
  // width so the container header cannot silently claim another representation.
  private val sourceStorageBits =
    sourceFormat.map(ScalarFormatLittleEndian.requireSupported)

  private val maxPayloadBytes =
    maxFrameBytes + maxFrameBytes / 255 + 32

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(1)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  val tokenizer = withReset(childReset) {
    Module(new LzGreedyTokenizer(
      maxFrameBytes, tokenLiteralBytes, tableEntries,
      minMatchLength = 4,
      useBlockRamCandidateTable = useBlockRamCandidateTable,
      useBlockRamCandidateMetadata = useBlockRamCandidateMetadata,
      useRegisteredCompareBoundary = useRegisteredCompareBoundary,
      useBlockRamSourceStorage = useBlockRamSourceStorage,
      useRegisteredCandidateHashAddress =
        useRegisteredCandidateHashAddress,
      useCandidateResponseCaptureOverlap = useCandidateResponseCaptureOverlap,compareSchedule=compareSchedule,chainMetadataMiss=chainMetadataMiss,candidateLoad=candidateLoad
    ))
  }
  val sequenceAdapter = if (useDirectTokenBlockSerializer) None else
    Some(withReset(childReset) {
      Module(new Lz4TokenSequenceAdapter(tokenLiteralBytes, maxFrameBytes))
    })
  val blockSerializer = if (useDirectTokenBlockSerializer) None else
    Some(withReset(childReset) {
      Module(new Lz4BlockSerializer(maxFrameBytes))
    })
  val directSerializer = if (useDirectTokenBlockSerializer)
    Some(withReset(childReset) {
      Module(new Lz4TokenBlockSerializer(
        tokenLiteralBytes, maxFrameBytes, useBlockRamFormatStorage))
    })
  else None
  val containerWriter = withReset(childReset) {
    Module(new Lz4ContainerWriter(
      maxPayloadBytes, useBlockRamContainerStorage))
  }
  val bytePacker = withReset(childReset) { Module(new BytePacker(outBytes)) }

  if (useDirectTokenBlockSerializer) {
    directSerializer.get.io.in <> tokenizer.io.out
    containerWriter.io.in <> directSerializer.get.io.out
  } else {
    sequenceAdapter.get.io.in <> tokenizer.io.out
    blockSerializer.get.io.in <> sequenceAdapter.get.io.out
    containerWriter.io.in <> blockSerializer.get.io.out
  }
  bytePacker.io.in <> containerWriter.io.out
  io.out <> bytePacker.io.out

  val activeReg          = RegInit(false.B)
  val resultValidReg     = RegInit(false.B)
  val configReg          = Reg(new FrameCommand)
  val tokenizerCfgReg    = RegInit(false.B)
  val adapterCfgReg      = RegInit(false.B)
  val writerCfgReg       = RegInit(false.B)
  val expectedBytesReg   = RegInit(0.U(64.W))
  val inputBytesReg      = RegInit(0.U(64.W))
  val outputBytesReg     = RegInit(0.U(64.W))
  val sequenceCountReg   = RegInit(0.U(32.W))
  val resultReg          = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !tokenizerCfgReg && !adapterCfgReg && !writerCfgReg

  tokenizer.io.cfg.valid := tokenizerCfgReg
  tokenizer.io.cfg.bits.frameId := configReg.frameId
  tokenizer.io.cfg.bits.sourceBytes := configReg.sourceItemCount(31, 0)
  tokenizer.io.cfg.bits.maxOffset := 65535.U
  tokenizer.io.cfg.bits.searchLookaheadBytes := 12.U
  tokenizer.io.cfg.bits.reservedTailBytes := 5.U
  when(tokenizer.io.cfg.fire) {
    tokenizerCfgReg := false.B
  }

  val formatCfgFire = if (useDirectTokenBlockSerializer) {
    directSerializer.get.io.cfg.valid := adapterCfgReg
    directSerializer.get.io.cfg.bits := configReg
    directSerializer.get.io.cfg.bits.inputCountKnown := false.B
    directSerializer.get.io.cfg.bits.inputItemCount := 0.U
    directSerializer.get.io.cfg.bits.sourceCountKnown := true.B
    directSerializer.get.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
    directSerializer.get.io.cfg.bits.elementBits := 8.U
    directSerializer.get.io.cfg.bits.signedData := false.B
    directSerializer.get.io.cfg.bits.flags := 0.U
    directSerializer.get.io.cfg.fire
  } else {
    sequenceAdapter.get.io.cfg.valid := adapterCfgReg
    sequenceAdapter.get.io.cfg.bits.contractVersion := ProtocolVersion.current.U
    sequenceAdapter.get.io.cfg.bits.frameId := configReg.frameId
    sequenceAdapter.get.io.cfg.bits.inputCountKnown := false.B
    sequenceAdapter.get.io.cfg.bits.inputItemCount := 0.U
    sequenceAdapter.get.io.cfg.bits.sourceCountKnown := true.B
    sequenceAdapter.get.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
    sequenceAdapter.get.io.cfg.bits.elementBits := 8.U
    sequenceAdapter.get.io.cfg.bits.signedData := false.B
    sequenceAdapter.get.io.cfg.bits.flags := 0.U
    sequenceAdapter.get.io.cfg.fire
  }
  when(formatCfgFire) {
    adapterCfgReg := false.B
  }

  containerWriter.io.cfg.valid := writerCfgReg
  containerWriter.io.cfg.bits := configReg
  when(containerWriter.io.cfg.fire) {
    writerCfgReg := false.B
  }

  val configured = !tokenizerCfgReg && !adapterCfgReg && !writerCfgReg
  tokenizer.io.in.valid := activeReg && configured && io.in.valid
  tokenizer.io.in.bits  := io.in.bits
  io.in.ready           := activeReg && configured && tokenizer.io.in.ready

  tokenizer.io.result.ready := true.B

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val widthSupported = io.cfg.bits.elementBits === 8.U ||
      io.cfg.bits.elementBits === 16.U ||
      io.cfg.bits.elementBits === 32.U
    val sourceWidthMatches = sourceStorageBits match {
      case Some(bits) => io.cfg.bits.elementBits === bits.U
      case None       => true.B
    }
    val aligned = MuxLookup(io.cfg.bits.elementBits, false.B, Seq(
      8.U  -> true.B,
      16.U -> !io.cfg.bits.sourceItemCount(0),
      32.U -> !io.cfg.bits.sourceItemCount(1, 0).orR
    ))
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown && io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.sourceItemCount <= maxFrameBytes.U &&
      widthSupported && sourceWidthMatches &&
      !io.cfg.bits.signedData && aligned

    configReg        := io.cfg.bits
    expectedBytesReg := io.cfg.bits.sourceItemCount
    inputBytesReg    := 0.U
    outputBytesReg   := 0.U
    sequenceCountReg := 0.U

    when(supported) {
      activeReg       := true.B
      tokenizerCfgReg := true.B
      adapterCfgReg   := true.B
      writerCfgReg    := true.B
    }.otherwise {
      activeReg                := false.B
      resultReg.frameId        := io.cfg.bits.frameId
      resultReg.status         := StreamStatus.UnsupportedConfig
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount     := 0.U
      resultValidReg           := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + 1.U
    assert(io.in.bits.nBytes === 1.U,
      "Lz4SimpleIntCompressor requires one input byte per beat")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "Lz4SimpleIntCompressor frameStart must mark the first raw byte")
    assert(nextBytes <= expectedBytesReg,
      "Lz4SimpleIntCompressor input exceeds configured raw bytes")
    assert(io.in.bits.frameEnd === (nextBytes === expectedBytesReg),
      "Lz4SimpleIntCompressor frameEnd disagrees with raw byte count")
    inputBytesReg := nextBytes
  }

  if (useDirectTokenBlockSerializer) {
    when(directSerializer.get.io.sequenceStarted) {
      sequenceCountReg := sequenceCountReg + 1.U
    }
  } else {
    when(blockSerializer.get.io.in.fire) {
      sequenceCountReg := sequenceCountReg + 1.U
    }
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputBytesReg === expectedBytesReg,
        "Lz4SimpleIntCompressor ended before all raw input was accepted")
      activeReg                := false.B
      resultReg.frameId        := configReg.frameId
      resultReg.status         := StreamStatus.Success
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := inputBytesReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount     := sequenceCountReg
      resultValidReg           := true.B
    }
  }

  val adapterError = if (useDirectTokenBlockSerializer) false.B
    else sequenceAdapter.get.io.error.valid
  val serializerError = if (useDirectTokenBlockSerializer)
    directSerializer.get.io.error.valid
    else blockSerializer.get.io.error.valid
  val writerError = containerWriter.io.error.valid
  val tokenizerError = tokenizer.io.result.valid &&
    tokenizer.io.result.bits.status =/= StreamStatus.Success
  val anyError = adapterError || serializerError || writerError || tokenizerError
  val adapterErrorStatus = if (useDirectTokenBlockSerializer)
    StreamStatus.Success else sequenceAdapter.get.io.error.bits
  val serializerErrorStatus = if (useDirectTokenBlockSerializer)
    directSerializer.get.io.error.bits else blockSerializer.get.io.error.bits
  val errorStatus = Mux(adapterError, adapterErrorStatus,
    Mux(serializerError, serializerErrorStatus,
      Mux(writerError, containerWriter.io.error.bits,
        tokenizer.io.result.bits.status)))

  when(anyError && activeReg) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    tokenizerCfgReg           := false.B
    adapterCfgReg             := false.B
    writerCfgReg              := false.B
    resultReg.frameId         := configReg.frameId
    resultReg.status          := errorStatus
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputBytesReg
    resultReg.outputItems(0)  := outputBytesReg
    resultReg.outputBytes(0)  := outputBytesReg
    resultReg.blockCount      := sequenceCountReg
    resultValidReg            := true.B
  }
}

object EmitLz4SimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntCompressor(64, 8, 256, 4),
    Array("--target-dir", "build/lz4_simple_int_compressor")
  )
}

/** Production-scale forward path with every frame-sized retained store in RAM. */
object EmitLz4SimpleIntCompressorRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntCompressor(
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = true),
    Array("--target-dir", "build/lz4_simple_int_compressor_ram_storage_4096")
  )
}

/** Production-storage forward path with the direct-hash II=3 candidate table. */
object EmitLz4SimpleIntCompressorRamStorage4096Ii3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4SimpleIntCompressor(
      maxFrameBytes = 4096,
      tokenLiteralBytes = 8,
      tableEntries = 4096,
      outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = true,
      useRegisteredCandidateHashAddress = false),
    Array("--target-dir",
      "build/lz4_simple_int_compressor_ram_storage_4096_ii3")
  )
}
