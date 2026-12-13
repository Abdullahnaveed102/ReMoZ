/*
 * ReMoZ | shared / deltavarint | DeltaVarIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.deltavarint

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.coding.{Uleb128Decoder, ZigZagDecoder}
import modularhwcomp.prediction.DeltaDecoder
import modularhwcomp.protocol._

/**
  * Exact inverse of DeltaVarIntCompressor.
  *
  * Wide bytes are serialized, decoded from ULEB128, mapped back to signed
  * deltas, and accumulated into the original samples. A malformed ULEB128
  * record terminates the frame with a status result and resets the child
  * pipeline before another command can be accepted.
  */
class DeltaVarIntDecompressor(
    val sampleBits: Int = 32,
    val inBytes: Int = 4,
    val moduleId: Int = 101
) extends Module {
  require(sampleBits >= 8 && sampleBits <= 64,
    "DeltaVarIntDecompressor currently supports sample widths from 8 through 64 bits")
  require(inBytes >= 1, "DeltaVarIntDecompressor inBytes must be positive")
  require(moduleId >= 0 && moduleId < (1 << 16), "moduleId must fit in 16 bits")

  val io = IO(new Bundle {
    val cfg    = Flipped(Decoupled(new FrameCommand))
    val in     = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out    = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  // A one-cycle local reset discards partially decoded state after a malformed
  // byte sequence while leaving the surrounding command/result controller live.
  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val unpacker = withReset(childReset) { Module(new ByteUnpacker(inBytes)) }
  private val uleb     = withReset(childReset) { Module(new Uleb128Decoder(sampleBits + 1)) }
  private val zigzag  = withReset(childReset) { Module(new ZigZagDecoder(sampleBits + 1)) }
  private val delta   = withReset(childReset) { Module(new DeltaDecoder(sampleBits)) }

  uleb.io.in <> unpacker.io.out
  zigzag.io.in <> uleb.io.out
  delta.io.in <> zigzag.io.out
  io.out <> delta.io.out

  val activeReg          = RegInit(false.B)
  val resultValidReg     = RegInit(false.B)
  val frameIdReg         = RegInit(0.U(16.W))
  val inputCountKnownReg = RegInit(false.B)
  val expectedBytesReg   = RegInit(0.U(64.W))
  val expectedItemsReg   = RegInit(0.U(64.W))
  val inputBytesReg      = RegInit(0.U(64.W))
  val outputItemsReg     = RegInit(0.U(64.W))
  val resultReg          = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg

  unpacker.io.in.valid := activeReg && io.in.valid
  unpacker.io.in.bits  := io.in.bits
  io.in.ready          := activeReg && unpacker.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits  := resultReg

  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val countCombinationSupported = Mux(
      io.cfg.bits.sourceItemCount === 0.U,
      !io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount === 0.U,
      !io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount =/= 0.U
    )
    val supported = io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.sourceCountKnown &&
      io.cfg.bits.elementBits === sampleBits.U &&
      io.cfg.bits.signedData &&
      countCombinationSupported

    frameIdReg         := io.cfg.bits.frameId
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    expectedBytesReg   := io.cfg.bits.inputItemCount
    expectedItemsReg   := io.cfg.bits.sourceItemCount
    inputBytesReg      := 0.U
    outputItemsReg     := 0.U

    when(!supported) {
      activeReg                 := false.B
      resultReg.frameId         := io.cfg.bits.frameId
      resultReg.status          := StreamStatus.UnsupportedConfig
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := 0.U
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }.elsewhen(io.cfg.bits.sourceItemCount === 0.U) {
      activeReg                 := false.B
      resultReg.frameId         := io.cfg.bits.frameId
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := 0.U
      resultReg.outputItems(0)  := 0.U
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 0.U
      resultValidReg            := true.B
    }.otherwise {
      activeReg := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes

    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "DeltaVarIntDecompressor: nBytes is outside the physical input width")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "DeltaVarIntDecompressor: frameStart must mark exactly the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "DeltaVarIntDecompressor: compressed input exceeds its declared length")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "DeltaVarIntDecompressor: final compressed length differs from the command")
      }
    }

    inputBytesReg := nextBytes
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    outputItemsReg := nextItems

    assert(nextItems <= expectedItemsReg,
      "DeltaVarIntDecompressor: decoded more samples than the source extent")
    when(io.out.bits.frameEnd) {
      assert(nextItems === expectedItemsReg,
        "DeltaVarIntDecompressor: decoded sample count differs from the source extent")

      activeReg                 := false.B
      resultReg.frameId         := frameIdReg
      resultReg.status          := StreamStatus.Success
      resultReg.sourceId        := moduleId.U
      resultReg.inputItems      := inputBytesReg
      resultReg.outputItems(0)  := nextItems
      resultReg.outputBytes(0)  := 0.U
      resultReg.blockCount      := 1.U
      resultValidReg            := true.B
    }
  }

  when(uleb.io.error.valid) {
    pipelineResetReg           := true.B
    activeReg                  := false.B
    resultReg.frameId          := frameIdReg
    resultReg.status           := uleb.io.error.bits
    resultReg.sourceId         := moduleId.U
    resultReg.inputItems       := inputBytesReg
    resultReg.outputItems(0)   := outputItemsReg
    resultReg.outputBytes(0)   := 0.U
    resultReg.blockCount       := 0.U
    resultValidReg             := true.B
  }
}

/** Emits the exact inverse pipeline for RTL inspection. */
object EmitDeltaVarIntDecompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new DeltaVarIntDecompressor(sampleBits = 32, inBytes = 4),
    Array("--target-dir", "build/delta_varint_decompressor")
  )
}
