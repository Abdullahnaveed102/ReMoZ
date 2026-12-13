/*
 * ReMoZ | streamvbyte | StreamVByteSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.formats.streamvbyte.{
  StreamVByteHeaderParser,
  StreamVByteLayoutReader
}
import modularhwcomp.protocol._
import modularhwcomp.families.streamvbyte.{
  StreamVByteControlKeyParser,
  StreamVByteEncodedGroupSplitter,
  StreamVByteValueAssembler
}

/**
  * Reference-compatible bounded inverse of StreamVByteSimpleIntCompressor.
  *
  * The fixed header is validated first, then the layout reader buffers the
  * bounded key region and reconstructs encoded groups from the following data
  * bytes. A safe splitter feeds the existing key parser and value assembler.
  * Every malformed header, key, length, marker, or capacity condition terminates
  * the frame without manufacturing output samples.
  */
class StreamVByteSimpleIntDecompressor(
    val sampleBits: Int = 32,
    val maxValuesPerFrame: Int = 64,
    val inBytes: Int = 4,
    val moduleId: Int = 301,
    val useSynchronousKeyStorage: Boolean = false,
    val useExplicitBlockRamKeyStorage: Boolean = false
) extends Module {
  require(Seq(16, 32).contains(sampleBits),
    "StreamVByteSimpleIntDecompressor supports unsigned 16- or 32-bit values")
  require(maxValuesPerFrame >= 1, "maxValuesPerFrame must be positive")
  require(inBytes >= 1, "inBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out    = Decoupled(new SampleBeat(4, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpacker = withReset(childReset) {
    Module(new ByteUnpacker(inBytes))
  }
  private val header = withReset(childReset) {
    Module(new StreamVByteHeaderParser(sampleBits))
  }
  private val layout = withReset(childReset) {
    Module(new StreamVByteLayoutReader(
      sampleBits,
      maxValuesPerFrame,
      useSynchronousKeyStorage,
      useExplicitBlockRamKeyStorage
    ))
  }
  private val splitter = withReset(childReset) {
    Module(new StreamVByteEncodedGroupSplitter)
  }
  private val keyParser = withReset(childReset) {
    Module(new StreamVByteControlKeyParser(sampleBits))
  }
  private val assembler = withReset(childReset) {
    Module(new StreamVByteValueAssembler(sampleBits))
  }

  layout.io.out <> splitter.io.in
  splitter.io.key <> keyParser.io.in
  splitter.io.data <> assembler.io.data
  assembler.io.control <> keyParser.io.out
  io.out <> assembler.io.out

  val activeReg           = RegInit(false.B)
  val resultValidReg      = RegInit(false.B)
  val frameIdReg          = RegInit(0.U(16.W))
  val bodyPhaseReg        = RegInit(false.B)
  val layoutCfgPendingReg = RegInit(false.B)
  val inputCountKnownReg  = RegInit(false.B)
  val sourceCountKnownReg = RegInit(false.B)
  val expectedBytesReg    = RegInit(0.U(64.W))
  val commandSourceReg    = RegInit(0.U(64.W))
  val expectedItemsReg    = RegInit(0.U(64.W))
  val inputBytesReg       = RegInit(0.U(64.W))
  val outputItemsReg      = RegInit(0.U(64.W))
  val groupCountReg       = RegInit(0.U(32.W))
  val resultReg           = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg && !layoutCfgPendingReg

  byteUnpacker.io.in.valid := activeReg && io.in.valid
  byteUnpacker.io.in.bits  := io.in.bits
  io.in.ready := activeReg && byteUnpacker.io.in.ready

  header.io.in.valid := activeReg && !bodyPhaseReg && byteUnpacker.io.out.valid
  header.io.in.bits  := byteUnpacker.io.out.bits

  val bodyConfigured = !layoutCfgPendingReg
  layout.io.in.valid := activeReg && bodyPhaseReg && bodyConfigured &&
    byteUnpacker.io.out.valid
  layout.io.in.bits := byteUnpacker.io.out.bits
  byteUnpacker.io.out.ready := Mux(
    bodyPhaseReg,
    bodyConfigured && layout.io.in.ready,
    header.io.in.ready
  )

  header.io.out.ready := activeReg && !bodyPhaseReg
  layout.io.cfg.valid := layoutCfgPendingReg
  layout.io.cfg.bits.sourceItemCount := expectedItemsReg
  when(layout.io.cfg.fire) {
    layoutCfgPendingReg := false.B
  }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === sampleBits.U &&
      !io.cfg.bits.signedData &&
      (!io.cfg.bits.inputCountKnown ||
        io.cfg.bits.inputItemCount >= StreamVByteConstants.HeaderBytes.U)

    frameIdReg          := io.cfg.bits.frameId
    inputCountKnownReg  := io.cfg.bits.inputCountKnown
    sourceCountKnownReg := io.cfg.bits.sourceCountKnown
    expectedBytesReg    := io.cfg.bits.inputItemCount
    commandSourceReg    := io.cfg.bits.sourceItemCount
    expectedItemsReg    := 0.U
    inputBytesReg       := 0.U
    outputItemsReg      := 0.U
    groupCountReg       := 0.U
    bodyPhaseReg        := false.B
    layoutCfgPendingReg := false.B

    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg                 := false.B
      resultReg.frameId         := io.cfg.bits.frameId
      resultReg.status          := StreamStatus.UnsupportedConfig
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := 0.U
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "StreamVByteSimpleIntDecompressor: invalid physical input byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "StreamVByteSimpleIntDecompressor: frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "StreamVByteSimpleIntDecompressor: input exceeds declared compressed length")
      assert(io.in.bits.frameEnd === (nextBytes === expectedBytesReg),
        "StreamVByteSimpleIntDecompressor: frameEnd disagrees with declared length")
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    val sourceMismatch = sourceCountKnownReg &&
      commandSourceReg =/= header.io.out.bits.sourceItemCount
    val capacityFailure =
      header.io.out.bits.sourceItemCount > maxValuesPerFrame.U

    when(sourceMismatch || capacityFailure) {
      pipelineResetReg          := true.B
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := Mux(
        sourceMismatch,
        StreamStatus.LengthMismatch,
        StreamStatus.CapacityExceeded
      )
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }.otherwise {
      expectedItemsReg := header.io.out.bits.sourceItemCount
      when(header.io.out.bits.sourceItemCount === 0.U) {
        activeReg                 := false.B
        resultReg.frameId         := frameIdReg
        resultReg.status          := StreamStatus.Success
        resultReg.sourceId        := moduleId.U
        resultReg.inputItems      := inputBytesReg
        resultReg.outputItems(0)  := 0.U
        resultReg.outputBytes(0)  := 0.U
        resultReg.blockCount      := 0.U
        resultValidReg            := true.B
      }.otherwise {
        bodyPhaseReg        := true.B
        layoutCfgPendingReg := true.B
      }
    }
  }

  when(layout.io.out.fire) {
    groupCountReg := groupCountReg + 1.U
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + io.out.bits.nSamples
    val lengthFailure =
      nextItems > expectedItemsReg ||
      io.out.bits.frameStart =/= (outputItemsReg === 0.U) ||
      io.out.bits.frameEnd =/= (nextItems === expectedItemsReg)

    outputItemsReg := nextItems
    when(lengthFailure) {
      pipelineResetReg          := true.B
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.LengthMismatch
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := nextItems
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := groupCountReg
      resultValidReg            := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := nextItems
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := groupCountReg
      resultValidReg            := true.B
    }
  }

  val childErrorValid = header.io.error.valid || layout.io.error.valid ||
    keyParser.io.error.valid || assembler.io.error.valid
  val childErrorBits = Mux(header.io.error.valid, header.io.error.bits,
    Mux(layout.io.error.valid, layout.io.error.bits,
      Mux(keyParser.io.error.valid, keyParser.io.error.bits,
        assembler.io.error.bits)))

  when(childErrorValid) {
    pipelineResetReg          := true.B
    activeReg                 := false.B
    layoutCfgPendingReg       := false.B
    resultReg.frameId         := frameIdReg
    resultReg.status          := childErrorBits
    resultReg.sourceId        := moduleId.U
    resultReg.inputItems      := inputBytesReg
    resultReg.outputItems(0)  := outputItemsReg
    resultReg.outputBytes(0)  := 0.U
    resultReg.blockCount      := groupCountReg
    resultValidReg            := true.B
  }
}

/** Emits the bounded 32-bit StreamVByte inverse for RTL inspection. */
object EmitStreamVByteSimpleIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntDecompressor(
      sampleBits = 32, maxValuesPerFrame = 64, inBytes = 4),
    Array("--target-dir", "build/streamvbyte_simple_int_decompressor")
  )
}

/** Emits the production-depth inverse with 1,024 retained keys in BRAM. */
object EmitStreamVByteSimpleIntDecompressorExplicitBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntDecompressor(
      sampleBits = 32,
      maxValuesPerFrame = 4096,
      inBytes = 4,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
    ),
    Array(
      "--target-dir",
      "build/streamvbyte_simple_int_decompressor_bram_4096"
    )
  )
}

/** Emits the production-depth UInt16 inverse used for dataset characterization. */
object EmitStreamVByteSimpleIntDecompressorExplicitBlockRam4096UInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new StreamVByteSimpleIntDecompressor(
      sampleBits = 16,
      maxValuesPerFrame = 4096,
      inBytes = 4,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
    ),
    Array(
      "--target-dir",
      "build/streamvbyte_simple_int_decompressor_bram_4096_uint16"
    )
  )
}
