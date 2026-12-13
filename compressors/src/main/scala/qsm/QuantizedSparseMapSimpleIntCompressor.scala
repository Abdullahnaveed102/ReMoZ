/*
 * ReMoZ | qsm | QuantizedSparseMapSimpleIntCompressor
 *
 * - Inputs: cfg (QuantizedSparseMapCodecConfig), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.families.quantizedsparsemap.QuantizedSparseMapBlockEncoder
import modularhwcomp.formats.quantizedsparsemap.{QuantizedSparseMapBlockSerializer, QuantizedSparseMapHeaderSerializer}
import modularhwcomp.protocol._

/**
  * Complete unsigned QSM1 compressor assembled from reusable block modules.
  *
  * Scalar input is scheduled and collected into bounded blocks, quantized at a
  * zero anchor, evaluated as raw/dense/sparse candidates, serialized with the
  * exact QSM1 format, and repacked onto the physical byte bus. The top owns
  * only frame lifecycle and accounting; arithmetic and format semantics remain
  * independently testable below it.
  */
class QuantizedSparseMapSimpleIntCompressor(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val parallelLanes: Int = 8,
    val moduleId: Int = 700,
    val dividerQuotientBitsPerCycle: Int = 1,
    val dividerEnableEarlyExit: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(outBytes >= 1)
  require(parallelLanes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new QuantizedSparseMapCodecConfig(maxBlockSize)
    ))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val header = Module(new QuantizedSparseMapHeaderSerializer(
    sampleBits, maxBlockSize
  ))
  private val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize))
  private val collector = Module(new BlockCollector(sampleBits, maxBlockSize))
  private val encoder = Module(new QuantizedSparseMapBlockEncoder(
    sampleBits, maxBlockSize, parallelLanes, dividerQuotientBitsPerCycle,
    dividerEnableEarlyExit
  ))
  private val serializer = Module(new QuantizedSparseMapBlockSerializer(
    sampleBits, maxBlockSize
  ))
  private val bytePack = Module(new BytePacker(outBytes))

  collector.io.in <> scheduler.io.out
  encoder.io.in <> collector.io.out
  serializer.io.in <> encoder.io.out
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new QuantizedSparseMapCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val schedulerCfgPendingReg = RegInit(false.B)
  val encoderCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !schedulerCfgPendingReg && !encoderCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) { headerCfgPendingReg := false.B }

  scheduler.io.cfg.valid := schedulerCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) { schedulerCfgPendingReg := false.B }

  encoder.io.cfg.valid := encoderCfgPendingReg
  encoder.io.cfg.bits.frameId := configReg.frame.frameId
  encoder.io.cfg.bits.errorBound := configReg.errorBound
  when(encoder.io.cfg.fire) { encoderCfgPendingReg := false.B }

  val blocksConfigured = !schedulerCfgPendingReg && !encoderCfgPendingReg
  scheduler.io.in.valid := activeReg && blocksConfigured && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && blocksConfigured && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(
    headerPhaseReg, header.io.out.valid, serializer.io.out.valid
  )
  bytePack.io.in.bits := Mux(
    headerPhaseReg, header.io.out.bits, serializer.io.out.bits
  )
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) { resultValidReg := false.B }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown &&
      io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount ===
        io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.elementBits === sampleBits.U &&
      !io.cfg.bits.frame.signedData &&
      io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U &&
      io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      val nonempty = io.cfg.bits.frame.sourceItemCount =/= 0.U
      activeReg := true.B
      headerCfgPendingReg := true.B
      schedulerCfgPendingReg := nonempty
      encoderCfgPendingReg := nonempty
      headerPhaseReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frame.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(header.io.done) { headerPhaseReg := false.B }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "QSM1 compressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "QSM1 compressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "QSM1 compressor: input exceeds the configured source count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "QSM1 compressor: frameEnd disagrees with source count")
    inputItemsReg := nextItems
  }

  when(serializer.io.in.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "QSM1 compressor: output ended before all source samples arrived")
      activeReg := false.B
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }
}

object EmitQuantizedSparseMapSimpleIntCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntCompressor(16, 64, 4, 8),
    Array("--target-dir", "build/qsm_simple_int_compressor_uint16")
  )
}

/** Emits the exact radix-8 divider substitution without changing QSM1 bytes. */
object EmitQuantizedSparseMapSimpleIntCompressorUInt16Qpc3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapSimpleIntCompressor(
      16, 64, 4, 8, dividerQuotientBitsPerCycle = 3),
    Array("--target-dir", "build/qsm_simple_int_compressor_uint16_qpc3")
  )
}
