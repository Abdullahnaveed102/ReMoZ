/*
 * ReMoZ | quantization | BlockStepQuantizer
 *
 * - Inputs: cfg (BlockStepConfig), in (MinMaxBlock).
 * - Output: out (OffsetBlock).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockStepConfig, MinMaxBlock, OffsetBlock}

/**
  * Converts an unsigned block into rounded indices relative to its minimum.
  *
  * For each valid lane, `q = (sample - min + step/2) / step`, matching the
  * `SZx_simple_INT` software reference. Configuration is accepted once per
  * frame and remains active through the block tagged `lastBlock`. Constant
  * source blocks use width zero; a nonconstant source block retains width one
  * even if a large step rounds every index to zero, preserving the format tag.
  */
class BlockStepQuantizer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 1 && sampleBits <= 32,
    "BlockStepQuantizer supports unsigned samples up to 32 bits")
  require(maxBlockSize >= 1, "BlockStepQuantizer maxBlockSize must be positive")

  private val arithmeticBits = math.max(sampleBits, 32) + 1
  private val widthBits      = log2Ceil(sampleBits + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockStepConfig))
    val in  = Flipped(Decoupled(new MinMaxBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  // One avoids a combinational divide-by-zero while the data port is disabled.
  val stepReg       = RegInit(1.U(32.W))

  io.cfg.ready := !configuredReg
  io.out.valid := configuredReg && io.in.valid
  io.in.ready  := configuredReg && io.out.ready

  io.out.bits.tag  := io.in.bits.tag
  io.out.bits.base := io.in.bits.min

  val quantized = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  val stepWide = stepReg.pad(arithmeticBits)
  val halfStepWide = (stepReg >> 1).pad(arithmeticBits)

  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val offset = io.in.bits.samples(index) - io.in.bits.min
    val numerator = offset.pad(arithmeticBits) + halfStepWide
    val quotient = numerator / stepWide
    quantized(index) := Mux(valid, quotient(sampleBits - 1, 0), 0.U)
    io.out.bits.offsets(index) := quantized(index)
  }

  val maximumCode = (1 until maxBlockSize).foldLeft(quantized(0)) { (maximum, index) =>
    Mux(index.U < io.in.bits.tag.itemCount && quantized(index) > maximum,
      quantized(index), maximum)
  }
  val sourceConstant = io.in.bits.min === io.in.bits.max
  val detectedWidth = WireDefault(1.U(widthBits.W))
  for (bit <- 0 until sampleBits) {
    when(maximumCode(bit)) {
      detectedWidth := (bit + 1).U
    }
  }
  io.out.bits.bitWidth := Mux(sourceConstant, 0.U, detectedWidth)

  when(io.cfg.fire) {
    assert(io.cfg.bits.quantStep =/= 0.U,
      "BlockStepQuantizer: quantStep must be nonzero")
    configuredReg := true.B
    frameIdReg    := io.cfg.bits.frameId
    stepReg       := io.cfg.bits.quantStep
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.frameId === frameIdReg,
      "BlockStepQuantizer: block frameId disagrees with configuration")
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockStepQuantizer: itemCount is outside the bounded block")
    assert(io.in.bits.min <= io.in.bits.max,
      "BlockStepQuantizer: unsigned minimum exceeds maximum")

    when(io.in.bits.tag.lastBlock) {
      configuredReg := false.B
      frameIdReg    := 0.U
      stepReg       := 1.U
    }
  }
}
