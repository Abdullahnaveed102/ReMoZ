/*
 * ReMoZ | shared / deltavarint | DeltaVarIntCompressor
 *
 * - Inputs: cfg (FrameCommand), in (SampleBeat).
 * - Outputs: out (ByteBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.coding.{Uleb128Encoder, ZigZagEncoder}
import modularhwcomp.prediction.DeltaEncoder
import modularhwcomp.protocol._

/**
  * First complete modular compressor assembled by this project.
  *
  * Signed samples pass through four reusable stages:
  *   1. first-order delta prediction,
  *   2. ZigZag signed-to-unsigned mapping,
  *   3. canonical unsigned LEB128 coding, and
  *   4. scalar-to-wide byte packing.
  *
  * The format is intentionally small and self-contained rather than claiming
  * compatibility with SZp or StreamVByte. It is a contract-validation pipeline
  * on which buffering, metadata, and alternative coding stages can be tested.
  */
class DeltaVarIntCompressor(
    val sampleBits: Int = 32,
    val outBytes: Int = 4,
    val moduleId: Int = 100
) extends Module {
  require(sampleBits >= 8 && sampleBits <= 64,
    "DeltaVarIntCompressor currently supports sample widths from 8 through 64 bits")
  require(outBytes >= 1, "DeltaVarIntCompressor outBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out    = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val delta  = Module(new DeltaEncoder(sampleBits))
  private val zigzag = Module(new ZigZagEncoder(sampleBits + 1))
  private val uleb   = Module(new Uleb128Encoder(sampleBits + 1))
  private val packer = Module(new BytePacker(outBytes))

  zigzag.io.in <> delta.io.out
  uleb.io.in <> zigzag.io.out
  packer.io.in <> uleb.io.out
  io.out <> packer.io.out

  val activeReg        = RegInit(false.B)
  val resultValidReg   = RegInit(false.B)
  val frameIdReg       = RegInit(0.U(16.W))
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg    = RegInit(0.U(64.W))
  val outputBytesReg   = RegInit(0.U(64.W))
  val resultReg        = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg

  delta.io.in.valid := activeReg && io.in.valid
  delta.io.in.bits  := io.in.bits
  io.in.ready       := activeReg && delta.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg

  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.inputCountKnown &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.inputItemCount === io.cfg.bits.sourceItemCount &&
      io.cfg.bits.elementBits === sampleBits.U &&
      io.cfg.bits.signedData

    frameIdReg       := io.cfg.bits.frameId
    expectedItemsReg := io.cfg.bits.inputItemCount
    inputItemsReg    := 0.U
    outputBytesReg   := 0.U

    when(!supported) {
      activeReg                  := false.B
      resultReg.frameId          := io.cfg.bits.frameId
      resultReg.status           := StreamStatus.UnsupportedConfig
      resultReg.sourceId         := moduleId.U
      resultReg.inputItems       := 0.U
      resultReg.outputItems(0)   := 0.U
      resultReg.outputBytes(0)   := 0.U
      resultReg.blockCount       := 0.U
      resultValidReg             := true.B
    }.elsewhen(io.cfg.bits.inputItemCount === 0.U) {
      activeReg                  := false.B
      resultReg.frameId          := io.cfg.bits.frameId
      resultReg.status           := StreamStatus.Success
      resultReg.sourceId         := moduleId.U
      resultReg.inputItems       := 0.U
      resultReg.outputItems(0)   := 0.U
      resultReg.outputBytes(0)   := 0.U
      resultReg.blockCount       := 0.U
      resultValidReg             := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U

    assert(io.in.bits.nSamples === 1.U,
      "DeltaVarIntCompressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "DeltaVarIntCompressor: frameStart must mark exactly the first sample")
    assert(nextItems <= expectedItemsReg,
      "DeltaVarIntCompressor: input exceeds the configured sample count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "DeltaVarIntCompressor: frameEnd disagrees with the configured sample count")

    inputItemsReg := nextItems
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes

    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "DeltaVarIntCompressor: output ended before all configured samples were consumed")

      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputItemsReg
      resultReg.outputItems(0)  := nextBytes
      resultReg.outputBytes(0)  := nextBytes
      resultReg.blockCount      := 1.U
      resultValidReg            := true.B
    }
  }
}

/** Emits the first complete compressor pipeline for RTL inspection. */
object EmitDeltaVarIntCompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DeltaVarIntCompressor(sampleBits = 32, outBytes = 4),
    Array("--target-dir", "build/delta_varint_compressor")
  )
}
