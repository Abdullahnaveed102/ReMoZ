/*
 * ReMoZ | quantization | ZeroAnchorBlockDequantizer, ZeroAnchorBlockQuantizer
 *
 * Quantize unsigned samples with absolute error bound E.
 * - Assign each sample to the nearest multiple of 2E + 1.
 * - Clamp the reconstructed value to the largest representable sample.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{AbsoluteErrorConfig, OffsetBlock, SampleBlock}

/**
  * Reusable unsigned absolute-error quantizer anchored at zero.
  *
  * For an accepted frame configuration `E`, each valid sample becomes
  * `q = floor((x + E) / (2E + 1))`. The implementation deliberately reuses
  * [[ParallelIterativeBlockStepQuantizer]] with base zero and requests the
  * canonical bit width of the resulting codes, including width zero when all
  * codes are zero. This representation is useful beyond QSM1 whenever a lossy
  * transform must not carry a per-block minimum.
  */
class ZeroAnchorBlockQuantizer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8,
    val dividerQuotientBitsPerCycle: Int = 1,
    val dividerEnableEarlyExit: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AbsoluteErrorConfig))
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  private val quantizer = Module(new ParallelIterativeBlockStepQuantizer(
    sampleBits,
    maxBlockSize,
    parallelLanes,
    zeroWidthForAllZeroCodes = true,
    dividerQuotientBitsPerCycle = dividerQuotientBitsPerCycle,
    dividerEnableEarlyExit = dividerEnableEarlyExit
  ))

  quantizer.io.cfg.valid := io.cfg.valid
  quantizer.io.cfg.bits.frameId := io.cfg.bits.frameId
  quantizer.io.cfg.bits.quantStep := (io.cfg.bits.errorBound << 1) + 1.U
  io.cfg.ready := quantizer.io.cfg.ready

  val maximum = (1 until maxBlockSize).foldLeft(io.in.bits.samples(0)) {
    (current, index) =>
      Mux(index.U < io.in.bits.tag.itemCount &&
        io.in.bits.samples(index) > current,
        io.in.bits.samples(index), current)
  }

  quantizer.io.in.valid := io.in.valid
  quantizer.io.in.bits.tag := io.in.bits.tag
  quantizer.io.in.bits.samples := io.in.bits.samples
  quantizer.io.in.bits.min := 0.U
  quantizer.io.in.bits.max := maximum
  io.in.ready := quantizer.io.in.ready
  io.out <> quantizer.io.out

  when(io.cfg.fire) {
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "ZeroAnchorBlockQuantizer: error bound is outside the unsigned domain")
  }
}

/**
  * Exact inverse representative for [[ZeroAnchorBlockQuantizer]].
  *
  * Each code reconstructs as `min(q * (2E + 1), unsignedMaximum)`. The
  * widened, banked multiplier implementation is shared with other quantized
  * codecs; this wrapper fixes the base to zero and validates that callers have
  * not silently supplied a different predictor anchor.
  */
class ZeroAnchorBlockDequantizer(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AbsoluteErrorConfig))
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  private val dequantizer = Module(new BankedBlockStepDequantizer(
    sampleBits, maxBlockSize, parallelLanes
  ))

  dequantizer.io.cfg.valid := io.cfg.valid
  dequantizer.io.cfg.bits.frameId := io.cfg.bits.frameId
  dequantizer.io.cfg.bits.quantStep := (io.cfg.bits.errorBound << 1) + 1.U
  io.cfg.ready := dequantizer.io.cfg.ready
  dequantizer.io.in <> io.in
  io.out <> dequantizer.io.out

  when(io.cfg.fire) {
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "ZeroAnchorBlockDequantizer: error bound is outside the unsigned domain")
  }
  when(io.in.fire) {
    assert(io.in.bits.base === 0.U,
      "ZeroAnchorBlockDequantizer: zero-anchored codes require base zero")
  }
}

object EmitZeroAnchorBlockQuantizerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroAnchorBlockQuantizer(16, 64, 8),
    Array("--target-dir", "build/zero_anchor_block_quantizer_uint16")
  )
}

/** Emits the exact radix-8 service alternative used by the Step-3 study. */
object EmitZeroAnchorBlockQuantizerUInt16Qpc3 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroAnchorBlockQuantizer(16, 64, 8, dividerQuotientBitsPerCycle = 3),
    Array("--target-dir", "build/zero_anchor_block_quantizer_uint16_qpc3")
  )
}

object EmitZeroAnchorBlockDequantizerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ZeroAnchorBlockDequantizer(16, 64, 8),
    Array("--target-dir", "build/zero_anchor_block_dequantizer_uint16")
  )
}
