/*
 * ReMoZ | quantization | BlockStepDequantizer
 *
 * - Inputs: cfg (BlockStepConfig), in (OffsetBlock).
 * - Output: out (SampleBlock).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockStepConfig, OffsetBlock, SampleBlock}

/**
  * Reconstructs unsigned samples from base-relative rounded indices.
  *
  * Each valid lane computes `base + q*step` in a widened accumulator and
  * saturates to the selected sample format. The widening is essential for
  * adversarial encoded streams: a 32-bit base, code, and step can otherwise
  * overflow before the clamp. Configuration follows the same one-frame
  * lifetime as BlockStepQuantizer.
  */
class BlockStepDequantizer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64
) extends Module {
  require(sampleBits >= 1 && sampleBits <= 32,
    "BlockStepDequantizer supports unsigned samples up to 32 bits")
  require(maxBlockSize >= 1, "BlockStepDequantizer maxBlockSize must be positive")

  private val productBits = sampleBits + 32
  private val sumBits     = productBits + 1
  private val maxSample   = ((BigInt(1) << sampleBits) - 1).U(sumBits.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockStepConfig))
    val in  = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val configuredReg = RegInit(false.B)
  val frameIdReg    = RegInit(0.U(16.W))
  val stepReg       = RegInit(1.U(32.W))

  io.cfg.ready    := !configuredReg
  io.out.valid    := configuredReg && io.in.valid
  io.out.bits.tag := io.in.bits.tag
  io.in.ready     := configuredReg && io.out.ready

  for (index <- 0 until maxBlockSize) {
    val valid = index.U < io.in.bits.tag.itemCount
    val product = io.in.bits.offsets(index) * stepReg
    val reconstructed = io.in.bits.base.pad(sumBits) + product.pad(sumBits)
    val clamped = Mux(reconstructed > maxSample, maxSample, reconstructed)
    io.out.bits.samples(index) := Mux(valid, clamped(sampleBits - 1, 0), 0.U)
  }

  when(io.cfg.fire) {
    assert(io.cfg.bits.quantStep =/= 0.U,
      "BlockStepDequantizer: quantStep must be nonzero")
    configuredReg := true.B
    frameIdReg    := io.cfg.bits.frameId
    stepReg       := io.cfg.bits.quantStep
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.frameId === frameIdReg,
      "BlockStepDequantizer: block frameId disagrees with configuration")
    assert(io.in.bits.tag.itemCount >= 1.U && io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockStepDequantizer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "BlockStepDequantizer: bitWidth exceeds the code representation")

    for (index <- 0 until maxBlockSize) {
      when(index.U < io.in.bits.tag.itemCount && io.in.bits.bitWidth < sampleBits.U) {
        assert((io.in.bits.offsets(index) >> io.in.bits.bitWidth) === 0.U,
          "BlockStepDequantizer: code does not fit its declared bitWidth")
      }
    }

    when(io.in.bits.tag.lastBlock) {
      configuredReg := false.B
      frameIdReg    := 0.U
      stepReg       := 1.U
    }
  }
}
