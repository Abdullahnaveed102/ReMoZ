/*
 * ReMoZ | zfp | ZfpSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{ByteStreamToLsbWord, ByteUnpacker}
import modularhwcomp.protocol._
import modularhwcomp.families.zfp._

/**
  * Complete validating inverse of [[ZfpSimpleIntCompressor]].
  *
  * Stored bytes are reconstructed into little-endian 64-bit words, the exact
  * header supplies the source count, and the shared-reservoir parser rebuilds
  * embedded blocks before coefficient and spatial inversion. Header identity,
  * word alignment, terminal padding, embedded grammar, and output length are
  * all checked before successful completion is reported.
  */
class ZfpSimpleIntDecompressor(
    val inBytes: Int = 4,
    val moduleId: Int = 501,
    val usePlaneParallelDecoder: Boolean = false
) extends Module {
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out    = Decoupled(new SampleBeat(1, 32))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpacker = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val byteToWord = withReset(childReset) {
    Module(new ByteStreamToLsbWord)
  }
  private val fileReader = withReset(childReset) {
    Module(new ZfpInt32FileReader)
  }
  private val embeddedIO = withReset(childReset) {
    if (usePlaneParallelDecoder)
      Module(new ZfpEmbeddedBitPlaneDecoderPlaneParallel).io
    else
      Module(new ZfpEmbeddedBitPlaneDecoder).io
  }
  private val prefix = withReset(childReset) {
    Module(new ZfpPrecisionPrefixDecoder)
  }
  private val strip = withReset(childReset) {
    Module(new ZfpPrecisionMetadataStripper)
  }
  private val unmapper = withReset(childReset) {
    Module(new ZfpNegabinaryUnmapper)
  }
  private val inverseLift = withReset(childReset) {
    Module(new ZfpInverseReversibleLorenzoTransform)
  }
  private val expander = withReset(childReset) {
    Module(new ZfpBlockExpander)
  }

  byteUnpacker.io.out <> byteToWord.io.in
  fileReader.io.in <> byteToWord.io.out
  embeddedIO.in <> fileReader.io.out
  prefix.io.in <> embeddedIO.out
  strip.io.in <> prefix.io.out
  unmapper.io.in <> strip.io.out
  inverseLift.io.in <> unmapper.io.out
  expander.io.in <> inverseLift.io.out
  io.out <> expander.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new FrameCommand)
  val readerCfgPendingReg = RegInit(false.B)
  val headerSeenReg = RegInit(false.B)
  val sourceItemCountReg = RegInit(0.U(64.W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg && !readerCfgPendingReg

  fileReader.io.cfg.valid := readerCfgPendingReg
  fileReader.io.cfg.bits.frameId := configReg.frameId
  when(fileReader.io.cfg.fire) {
    readerCfgPendingReg := false.B
  }

  byteUnpacker.io.in.valid := activeReg && io.in.valid
  byteUnpacker.io.in.bits := io.in.bits
  io.in.ready := activeReg && byteUnpacker.io.in.ready
  fileReader.io.header.ready := activeReg

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val knownInputValid = !io.cfg.bits.inputCountKnown ||
      (io.cfg.bits.inputItemCount >= 16.U &&
        io.cfg.bits.inputItemCount(2, 0) === 0.U)
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === 32.U &&
      io.cfg.bits.signedData &&
      knownInputValid &&
      (!io.cfg.bits.sourceCountKnown ||
        io.cfg.bits.sourceItemCount >= 1.U)

    configReg := io.cfg.bits
    inputBytesReg := 0.U
    outputItemsReg := 0.U
    blockCountReg := 0.U
    headerSeenReg := false.B
    sourceItemCountReg := 0.U

    when(supported) {
      activeReg := true.B
      readerCfgPendingReg := true.B
    }.otherwise {
      activeReg := false.B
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

  val nextInputBytes = inputBytesReg + io.in.bits.nBytes
  val inputLengthFailure = io.in.fire && configReg.inputCountKnown &&
    io.in.bits.frameEnd &&
    nextInputBytes =/= configReg.inputItemCount

  when(io.in.fire) {
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "ZfpSimpleIntDecompressor: invalid input byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "ZfpSimpleIntDecompressor: invalid input frameStart")
    inputBytesReg := nextInputBytes
  }

  val headerCountMismatch = fileReader.io.header.fire &&
    configReg.sourceCountKnown &&
    fileReader.io.header.bits.sourceItemCount =/=
      configReg.sourceItemCount

  when(fileReader.io.header.fire) {
    sourceItemCountReg := fileReader.io.header.bits.sourceItemCount
    headerSeenReg := true.B
  }

  when(fileReader.io.out.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val outputLengthFailure =
      !headerSeenReg ||
      nextItems > sourceItemCountReg ||
      (nextItems === sourceItemCountReg && !io.out.bits.frameEnd) ||
      (io.out.bits.frameEnd && nextItems =/= sourceItemCountReg)
    outputItemsReg := nextItems

    when(outputLengthFailure) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := configReg.frameId
      resultReg.status := StreamStatus.LengthMismatch
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg := false.B
      resultReg.frameId := configReg.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  val childError = byteToWord.io.error.valid ||
    fileReader.io.error.valid || embeddedIO.error.valid
  val childStatus = MuxCase(StreamStatus.MalformedStream, Seq(
    fileReader.io.error.valid -> fileReader.io.error.bits,
    byteToWord.io.error.valid -> byteToWord.io.error.bits,
    embeddedIO.error.valid -> embeddedIO.error.bits
  ))

  when(childError || headerCountMismatch || inputLengthFailure) {
    pipelineResetReg := true.B
    activeReg := false.B
    readerCfgPendingReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := Mux(
      headerCountMismatch || inputLengthFailure,
      StreamStatus.LengthMismatch,
      childStatus
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitZfpSimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpSimpleIntDecompressor(4),
    Array("--target-dir", "build/zfp_simple_int_decompressor")
  )
}

object EmitZfpSimpleIntDecompressorPlaneParallelCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpSimpleIntDecompressor(4, usePlaneParallelDecoder = true),
    Array("--target-dir", "build/zfp_simple_int_decompressor_plane_parallel_candidate")
  )
}
