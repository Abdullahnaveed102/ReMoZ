/*
 * ReMoZ | zfp | ZfpSimpleIntCompressor
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.zfp

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{BytePacker, LsbWordToByteStream}
import modularhwcomp.blocking.BlockScheduler
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import modularhwcomp.families.zfp._

/**
  * Complete zfp-compatible reversible 1D int32 sample-to-file compressor.
  *
  * Scalar samples are blocked in groups of four, padded exactly like the C
  * codec, lifted, negabinary mapped, precision coded, embedded, prefixed with
  * the exact 96-bit header, flushed to 64-bit storage words, and exposed on a
  * configurable byte bus. All arithmetic is lossless modulo 2^32.
  */
class ZfpSimpleIntCompressor(
    val outBytes: Int = 4,
    val moduleId: Int = 500,
    val useRegisteredLiftBoundary: Boolean = false
) extends Module {
  import ZfpInt32FileFormat.MaxHardwareItems

  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val scheduler = withReset(childReset) {
    Module(new BlockScheduler(32, 4))
  }
  private val collector = withReset(childReset) { Module(new ZfpBlockCollector) }
  private val lift = withReset(childReset) {
    Module(new ZfpReversibleLorenzoTransform)
  }
  private val mapper = withReset(childReset) { Module(new ZfpNegabinaryMapper) }
  private val precision = withReset(childReset) {
    Module(new ZfpReversiblePrecisionDetector)
  }
  private val prefix = withReset(childReset) {
    Module(new ZfpPrecisionPrefixEncoder)
  }
  private val embedded = withReset(childReset) {
    Module(new ZfpEmbeddedBitPlaneEncoder)
  }
  private val fileWriter = withReset(childReset) {
    Module(new ZfpInt32FileWriter)
  }
  private val wordToByte = withReset(childReset) {
    Module(new LsbWordToByteStream)
  }
  private val bytePacker = withReset(childReset) {
    Module(new BytePacker(outBytes))
  }

  collector.io.in <> scheduler.io.out
  lift.io.in <> collector.io.out
  if (useRegisteredLiftBoundary) {
    // The baseline composes six dependent lift operations directly with
    // negabinary mapping and precision detection. A non-flowing typed buffer
    // cuts that measured 20-level path without changing block semantics.
    val liftBoundary = withReset(childReset) {
      Module(new ElasticBuffer(new ZfpInt32LiftedBlock, entries = 1))
    }
    liftBoundary.io.in <> lift.io.out
    mapper.io.in <> liftBoundary.io.out
  } else {
    mapper.io.in <> lift.io.out
  }
  precision.io.in <> mapper.io.out
  prefix.io.in <> precision.io.out
  embedded.io.in <> prefix.io.out
  fileWriter.io.in <> embedded.io.out
  wordToByte.io.in <> fileWriter.io.out
  bytePacker.io.in <> wordToByte.io.out
  io.out <> bytePacker.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new FrameCommand)
  val schedulerCfgPendingReg = RegInit(false.B)
  val writerCfgPendingReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !schedulerCfgPendingReg && !writerCfgPendingReg

  scheduler.io.cfg.valid := schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frameId
  scheduler.io.cfg.bits.blockSize := 4.U
  when(scheduler.io.cfg.fire) {
    schedulerCfgPendingReg := false.B
  }

  fileWriter.io.cfg.valid := writerCfgPendingReg
  fileWriter.io.cfg.bits.frameId := configReg.frameId
  fileWriter.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
  when(fileWriter.io.cfg.fire) {
    writerCfgPendingReg := false.B
  }

  val configured = !schedulerCfgPendingReg && !writerCfgPendingReg
  scheduler.io.in.valid := activeReg && configured && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && configured && scheduler.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.sourceItemCount >= 1.U &&
      io.cfg.bits.sourceItemCount <= MaxHardwareItems.U &&
      io.cfg.bits.elementBits === 32.U &&
      io.cfg.bits.signedData

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      activeReg := true.B
      schedulerCfgPendingReg := true.B
      writerCfgPendingReg := true.B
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

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "ZfpSimpleIntCompressor: scalar input requires one sample")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "ZfpSimpleIntCompressor: invalid input frameStart")
    assert(nextItems <= expectedItemsReg,
      "ZfpSimpleIntCompressor: input exceeded configured source count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "ZfpSimpleIntCompressor: input frameEnd disagrees with source count")
    inputItemsReg := nextItems
  }

  when(fileWriter.io.in.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "ZfpSimpleIntCompressor: output ended before all samples arrived")
      activeReg := false.B
      resultReg.frameId := configReg.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  val childError = fileWriter.io.error.valid || wordToByte.io.error.valid
  val childStatus = Mux(
    fileWriter.io.error.valid,
    fileWriter.io.error.bits,
    wordToByte.io.error.bits
  )
  when(childError) {
    pipelineResetReg := true.B
    activeReg := false.B
    schedulerCfgPendingReg := false.B
    writerCfgPendingReg := false.B
    resultReg.frameId := configReg.frameId
    resultReg.status := childStatus
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputItemsReg
    resultReg.outputItems(0) := outputBytesReg
    resultReg.outputBytes(0) := outputBytesReg
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitZfpSimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpSimpleIntCompressor(4),
    Array("--target-dir", "build/zfp_simple_int_compressor")
  )
}
object EmitZfpSimpleIntCompressorRegisteredLiftCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZfpSimpleIntCompressor(
      outBytes = 4,
      useRegisteredLiftBoundary = true
    ),
    Array(
      "--target-dir",
      "build/zfp_simple_int_compressor_registered_lift_candidate"
    )
  )
}
