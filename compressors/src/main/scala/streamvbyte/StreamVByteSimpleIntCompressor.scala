/*
 * ReMoZ | streamvbyte | StreamVByteSimpleIntCompressor
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.formats.streamvbyte.{
  StreamVByteHeaderSerializer,
  StreamVByteLayoutWriter
}
import modularhwcomp.protocol._
import modularhwcomp.families.streamvbyte.{
  StreamVByteControlKeyPacker,
  StreamVByteDataGroupEmitter,
  StreamVByteWidthClassifier
}

/**
  * Reference-compatible bounded StreamVByte simple integer compressor.
  *
  * Four-value sample beats are classified and packed into encoded groups while
  * the exact SVBI header is emitted. The bounded layout writer retains at most
  * maxValuesPerFrame values, then emits all control keys before all data bytes.
  * The external byte width is handled only by the shared BytePacker adapter.
  */
class StreamVByteSimpleIntCompressor(
    val sampleBits: Int = 32,
    val maxValuesPerFrame: Int = 64,
    val outBytes: Int = 4,
    val moduleId: Int = 300,
    val useSynchronousGroupStorage: Boolean = false,
    val useExplicitBlockRamGroupStorage: Boolean = false
) extends Module {
  require(Seq(16, 32).contains(sampleBits),
    "StreamVByteSimpleIntCompressor supports unsigned 16- or 32-bit values")
  require(maxValuesPerFrame >= 1, "maxValuesPerFrame must be positive")
  require(outBytes >= 1, "outBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new SampleBeat(4, sampleBits)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val header = withReset(childReset) {
    Module(new StreamVByteHeaderSerializer)
  }
  private val classifier = withReset(childReset) {
    Module(new StreamVByteWidthClassifier(sampleBits))
  }
  private val keyPacker = withReset(childReset) {
    Module(new StreamVByteControlKeyPacker(sampleBits))
  }
  private val dataEmitter = withReset(childReset) {
    Module(new StreamVByteDataGroupEmitter(sampleBits))
  }
  private val layout = withReset(childReset) {
    Module(new StreamVByteLayoutWriter(
      maxValuesPerFrame,
      useSynchronousGroupStorage,
      useExplicitBlockRamGroupStorage
    ))
  }
  private val bytePacker = withReset(childReset) {
    Module(new BytePacker(outBytes))
  }

  keyPacker.io.in <> classifier.io.out
  dataEmitter.io.in <> keyPacker.io.out
  layout.io.in <> dataEmitter.io.out
  io.out <> bytePacker.io.out

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val configReg           = Reg(new FrameCommand)
  val headerCfgPendingReg = RegInit(false.B)
  val layoutCfgPendingReg = RegInit(false.B)
  val headerPhaseReg      = RegInit(false.B)
  val expectedItemsReg    = RegInit(0.U(64.W))
  val inputItemsReg       = RegInit(0.U(64.W))
  val outputBytesReg      = RegInit(0.U(64.W))
  val groupCountReg       = RegInit(0.U(32.W))
  val resultReg           = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !layoutCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits  := configReg
  when(header.io.cfg.fire) {
    headerCfgPendingReg := false.B
  }

  layout.io.cfg.valid := layoutCfgPendingReg
  layout.io.cfg.bits.sourceItemCount := configReg.sourceItemCount
  when(layout.io.cfg.fire) {
    layoutCfgPendingReg := false.B
  }

  val dataPathConfigured = !layoutCfgPendingReg &&
    expectedItemsReg =/= 0.U
  classifier.io.in.valid := activeReg && dataPathConfigured && io.in.valid
  classifier.io.in.bits  := io.in.bits
  io.in.ready := activeReg && dataPathConfigured && classifier.io.in.ready

  bytePacker.io.in.valid := Mux(
    headerPhaseReg, header.io.out.valid, layout.io.out.valid)
  bytePacker.io.in.bits := Mux(
    headerPhaseReg, header.io.out.bits, layout.io.out.bits)
  header.io.out.ready := headerPhaseReg && bytePacker.io.in.ready
  layout.io.out.ready := !headerPhaseReg && bytePacker.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val contractSupported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.elementBits === sampleBits.U &&
      !io.cfg.bits.signedData
    val capacitySupported =
      io.cfg.bits.sourceItemCount <= maxValuesPerFrame.U

    configReg        := io.cfg.bits
    expectedItemsReg := io.cfg.bits.sourceItemCount
    inputItemsReg    := 0.U
    outputBytesReg   := 0.U
    groupCountReg    := 0.U

    when(contractSupported && capacitySupported) {
      activeReg           := true.B
      headerCfgPendingReg := true.B
      layoutCfgPendingReg := io.cfg.bits.sourceItemCount =/= 0.U
      headerPhaseReg      := true.B
    }.otherwise {
      activeReg                 := false.B
      resultReg.frameId         := io.cfg.bits.frameId
      resultReg.status          := Mux(
        contractSupported,
        StreamStatus.CapacityExceeded,
        StreamStatus.UnsupportedConfig
      )
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := 0.U
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }
  }

  when(header.io.done) {
    headerPhaseReg := false.B
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + io.in.bits.nSamples
    assert(io.in.bits.nSamples >= 1.U && io.in.bits.nSamples <= 4.U,
      "StreamVByteSimpleIntCompressor: nSamples must be one through four")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "StreamVByteSimpleIntCompressor: frameStart must mark the first group")
    assert(nextItems <= expectedItemsReg,
      "StreamVByteSimpleIntCompressor: input exceeds the configured value count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "StreamVByteSimpleIntCompressor: frameEnd disagrees with configured count")
    assert(io.in.bits.nSamples === 4.U || io.in.bits.frameEnd,
      "StreamVByteSimpleIntCompressor: only the final group may be partial")
    inputItemsReg := nextItems
  }

  when(layout.io.in.fire) {
    groupCountReg := groupCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "StreamVByteSimpleIntCompressor: output ended before all input was accepted")
      activeReg                 := false.B
      resultReg.frameId         := configReg.frameId
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputItemsReg
      resultReg.outputItems(0)  := nextBytes
      resultReg.outputBytes(0)  := nextBytes
      resultReg.blockCount      := groupCountReg
      resultValidReg            := true.B
    }
  }

  when(layout.io.error.valid) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    headerCfgPendingReg       := false.B
    layoutCfgPendingReg       := false.B
    resultReg.frameId         := configReg.frameId
    resultReg.status          := layout.io.error.bits
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputItemsReg
    resultReg.outputItems(0)  := outputBytesReg
    resultReg.outputBytes(0)  := outputBytesReg
    resultReg.blockCount      := groupCountReg
    resultValidReg            := true.B
  }
}

/** Emits the bounded 32-bit StreamVByte compressor for RTL inspection. */
object EmitStreamVByteSimpleIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntCompressor(
      sampleBits = 32, maxValuesPerFrame = 64, outBytes = 4),
    Array("--target-dir", "build/streamvbyte_simple_int_compressor")
  )
}

/** Emits a production-depth compressor with retained groups in explicit BRAM. */
object EmitStreamVByteSimpleIntCompressorExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntCompressor(
      sampleBits = 32,
      maxValuesPerFrame = 4096,
      outBytes = 4,
      useSynchronousGroupStorage = true,
      useExplicitBlockRamGroupStorage = true
    ),
    Array("--target-dir", "build/streamvbyte_simple_int_compressor_bram_4096")
  )
}

/** Emits the production-depth UInt16 compressor used for dataset characterization. */
object EmitStreamVByteSimpleIntCompressorExplicitBlockRam4096UInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntCompressor(
      sampleBits = 16,
      maxValuesPerFrame = 4096,
      outBytes = 4,
      useSynchronousGroupStorage = true,
      useExplicitBlockRamGroupStorage = true
    ),
    Array(
      "--target-dir",
      "build/streamvbyte_simple_int_compressor_bram_4096_uint16"
    )
  )
}
