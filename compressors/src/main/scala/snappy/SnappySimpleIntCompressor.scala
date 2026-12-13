/*
 * ReMoZ | snappy | SnappySimpleIntCompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, ScalarFormatLittleEndian}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.snappy._
import modularhwcomp.families.lz.{LzCandidateLoad,LzCompareSchedule,LzGreedyTokenizer}
import modularhwcomp.protocol._

/**
  * Bounded reference-compatible `snappy_simple_INT` compressor.
  *
  * Shared greedy match search produces format-neutral LZ tokens. Snappy policy,
  * raw-byte serialization, `SNI1` framing, and physical bus packing remain
  * independent stages so each can be replaced or characterized separately.
  */
class SnappySimpleIntCompressor(
    val maxFrameBytes: Int = 64,
    val tokenLiteralBytes: Int = 8,
    val tableEntries: Int = 256,
    val outBytes: Int = 4,
    val moduleId: Int = 530,
    val useBlockRamCandidateTable: Boolean = false,
    val useBlockRamCandidateMetadata: Boolean = false,
    val useRegisteredCompareBoundary: Boolean = false,
    val useBlockRamSourceStorage: Boolean = false,
    val useBlockRamContainerStorage: Boolean = false,
    val useRegisteredCandidateHashAddress: Boolean = true,
    val useCandidateResponseCaptureOverlap: Boolean = true,
    val sourceFormat: Option[ScalarFormat] = None,
    val compareSchedule:LzCompareSchedule=LzCompareSchedule.Serial,
    val chainMetadataMiss:Boolean=false,
    val candidateLoad:LzCandidateLoad=LzCandidateLoad.Original
) extends Module {
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,
           hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat],s:LzCompareSchedule,chain:Boolean)=
    this(n,l,t,o,id,table,meta,reg,src,container,hash,overlap,fmt,s,chain,LzCandidateLoad.Original)
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,
           hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat],s:LzCompareSchedule)=
    this(n,l,t,o,id,table,meta,reg,src,container,hash,overlap,fmt,s,false)
  def this(n:Int,l:Int,t:Int,o:Int,id:Int,table:Boolean,meta:Boolean,reg:Boolean,src:Boolean,container:Boolean,
           hash:Boolean,overlap:Boolean,fmt:Option[ScalarFormat])=
    this(n,l,t,o,id,table,meta,reg,src,container,hash,overlap,fmt,LzCompareSchedule.Serial)
  require(maxFrameBytes >= 4 && isPow2(maxFrameBytes))
  require(tokenLiteralBytes >= 1 && tokenLiteralBytes <= maxFrameBytes)
  require(tableEntries >= 2 && isPow2(tableEntries))
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))
  sourceFormat.foreach(ScalarFormatLittleEndian.requireSupported)

  private val maxPayloadBytes =
    maxFrameBytes + maxFrameBytes / 6 + 32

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
  val recordAdapter = withReset(childReset) {
    Module(new SnappyTokenRecordAdapter(
      tokenLiteralBytes, tokenLiteralBytes
    ))
  }
  val rawSerializer = withReset(childReset) {
    Module(new SnappyRawSerializer(tokenLiteralBytes))
  }
  val containerWriter = withReset(childReset) {
    Module(new SnappyContainerWriter(
      maxPayloadBytes, useBlockRamContainerStorage))
  }
  val bytePacker = withReset(childReset) { Module(new BytePacker(outBytes)) }

  recordAdapter.io.in <> tokenizer.io.out
  rawSerializer.io.in <> recordAdapter.io.out
  containerWriter.io.in <> rawSerializer.io.out
  bytePacker.io.in <> containerWriter.io.out
  io.out <> bytePacker.io.out

  val activeReg        = RegInit(false.B)
  val resultValidReg   = RegInit(false.B)
  val configReg        = Reg(new FrameCommand)
  val tokenizerCfgReg  = RegInit(false.B)
  val adapterCfgReg    = RegInit(false.B)
  val serializerCfgReg = RegInit(false.B)
  val writerCfgReg     = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val inputBytesReg    = RegInit(0.U(64.W))
  val outputBytesReg   = RegInit(0.U(64.W))
  val recordCountReg   = RegInit(0.U(32.W))
  val resultReg        = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !tokenizerCfgReg && !adapterCfgReg &&
    !serializerCfgReg && !writerCfgReg

  tokenizer.io.cfg.valid := tokenizerCfgReg
  tokenizer.io.cfg.bits.frameId := configReg.frameId
  tokenizer.io.cfg.bits.sourceBytes := configReg.sourceItemCount(31, 0)
  tokenizer.io.cfg.bits.maxOffset := "hffffffff".U
  tokenizer.io.cfg.bits.searchLookaheadBytes := 4.U
  tokenizer.io.cfg.bits.reservedTailBytes := 0.U
  when(tokenizer.io.cfg.fire) {
    tokenizerCfgReg := false.B
  }

  recordAdapter.io.cfg.valid := adapterCfgReg
  recordAdapter.io.cfg.bits.contractVersion := ProtocolVersion.current.U
  recordAdapter.io.cfg.bits.frameId := configReg.frameId
  recordAdapter.io.cfg.bits.inputCountKnown := false.B
  recordAdapter.io.cfg.bits.inputItemCount := 0.U
  recordAdapter.io.cfg.bits.sourceCountKnown := true.B
  recordAdapter.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
  recordAdapter.io.cfg.bits.elementBits := 8.U
  recordAdapter.io.cfg.bits.signedData := false.B
  recordAdapter.io.cfg.bits.flags := 0.U
  when(recordAdapter.io.cfg.fire) {
    adapterCfgReg := false.B
  }

  rawSerializer.io.cfg.valid := serializerCfgReg
  rawSerializer.io.cfg.bits.contractVersion := ProtocolVersion.current.U
  rawSerializer.io.cfg.bits.frameId := configReg.frameId
  rawSerializer.io.cfg.bits.inputCountKnown := false.B
  rawSerializer.io.cfg.bits.inputItemCount := 0.U
  rawSerializer.io.cfg.bits.sourceCountKnown := true.B
  rawSerializer.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
  rawSerializer.io.cfg.bits.elementBits := 8.U
  rawSerializer.io.cfg.bits.signedData := false.B
  rawSerializer.io.cfg.bits.flags := 0.U
  when(rawSerializer.io.cfg.fire) {
    serializerCfgReg := false.B
  }

  containerWriter.io.cfg.valid := writerCfgReg
  containerWriter.io.cfg.bits := configReg
  when(containerWriter.io.cfg.fire) {
    writerCfgReg := false.B
  }

  val configured = !tokenizerCfgReg && !adapterCfgReg &&
    !serializerCfgReg && !writerCfgReg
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
    val widthSupported = sourceFormat match {
      case Some(format) => io.cfg.bits.elementBits === format.storageBits.U
      case None => io.cfg.bits.elementBits === 8.U ||
        io.cfg.bits.elementBits === 16.U ||
        io.cfg.bits.elementBits === 32.U
    }
    val aligned = MuxLookup(io.cfg.bits.elementBits, false.B, Seq(
      8.U  -> true.B,
      16.U -> !io.cfg.bits.sourceItemCount(0),
      32.U -> !io.cfg.bits.sourceItemCount(1, 0).orR
    ))
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown && io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.sourceItemCount <= maxFrameBytes.U &&
      widthSupported && !io.cfg.bits.signedData && aligned

    configReg        := io.cfg.bits
    expectedBytesReg := io.cfg.bits.sourceItemCount
    inputBytesReg    := 0.U
    outputBytesReg   := 0.U
    recordCountReg   := 0.U

    when(supported) {
      activeReg        := true.B
      tokenizerCfgReg  := true.B
      adapterCfgReg    := true.B
      serializerCfgReg := true.B
      writerCfgReg     := true.B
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
      "SnappySimpleIntCompressor requires one input byte per beat")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "SnappySimpleIntCompressor frameStart must mark the first raw byte")
    assert(nextBytes <= expectedBytesReg,
      "SnappySimpleIntCompressor input exceeds configured raw bytes")
    assert(io.in.bits.frameEnd === (nextBytes === expectedBytesReg),
      "SnappySimpleIntCompressor frameEnd disagrees with raw byte count")
    inputBytesReg := nextBytes
  }

  when(rawSerializer.io.in.fire) {
    recordCountReg := recordCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputBytesReg === expectedBytesReg,
        "SnappySimpleIntCompressor ended before all raw input was accepted")
      activeReg                := false.B
      resultReg.frameId        := configReg.frameId
      resultReg.status         := StreamStatus.Success
      resultReg.sourceId       := moduleId.U
      resultReg.inputItems     := inputBytesReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount     := recordCountReg
      resultValidReg           := true.B
    }
  }

  val adapterError = recordAdapter.io.error.valid
  val serializerError = rawSerializer.io.error.valid
  val writerError = containerWriter.io.error.valid
  val tokenizerError = tokenizer.io.result.valid &&
    tokenizer.io.result.bits.status =/= StreamStatus.Success
  val anyError =
    adapterError || serializerError || writerError || tokenizerError
  val errorStatus = Mux(adapterError, recordAdapter.io.error.bits,
    Mux(serializerError, rawSerializer.io.error.bits,
      Mux(writerError, containerWriter.io.error.bits,
        tokenizer.io.result.bits.status)))

  when(anyError && activeReg) {
    pipelineResetReg           := true.B
    activeReg                  := false.B
    tokenizerCfgReg            := false.B
    adapterCfgReg              := false.B
    serializerCfgReg           := false.B
    writerCfgReg               := false.B
    resultReg.frameId          := configReg.frameId
    resultReg.status           := errorStatus
    resultReg.sourceId         := moduleId.U
    resultReg.inputItems       := inputBytesReg
    resultReg.outputItems(0)   := outputBytesReg
    resultReg.outputBytes(0)   := outputBytesReg
    resultReg.blockCount       := recordCountReg
    resultValidReg             := true.B
  }
}

object EmitSnappySimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntCompressor(64, 8, 256, 4),
    Array("--target-dir", "build/snappy_simple_int_compressor")
  )
}

/** Production-scale forward recipe with every frame-sized shared store in RAM. */
object EmitSnappySimpleIntCompressorRamStorage4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntCompressor(
      4096, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true
    ),
    Array("--target-dir",
      "build/snappy_simple_int_compressor_ram_storage_4096")
  )
}

/** Production-storage forward path with the direct-hash II=3 candidate table. */
object EmitSnappySimpleIntCompressorRamStorage4096Ii3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappySimpleIntCompressor(
      4096, 8, 4096, 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useRegisteredCandidateHashAddress = false
    ),
    Array("--target-dir",
      "build/snappy_simple_int_compressor_ram_storage_4096_ii3")
  )
}
