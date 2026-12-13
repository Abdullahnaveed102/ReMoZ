/*
 * ReMoZ | qsm | QuantizedSparseMapBlockDecoder
 *
 * - Inputs: cfg (AbsoluteErrorConfig), in (QuantizedSparseMapBlock).
 * - Output: out (SampleBlock).
 */

package modularhwcomp.families.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{SerialFixedWidthBlockUnpacker, ZeroBitmapJoiner}
import modularhwcomp.protocol._
import modularhwcomp.quantization.BankedBlockStepDequantizer

/**
  * Reconstructs one validated raw, dense, or sparse QSM1 block.
  *
  * Raw samples bypass the lossy path unchanged. Quantized payloads reuse the
  * generic fixed-width unpacker; sparse indices additionally pass through the
  * stable zero-bitmap joiner. The resulting zero-anchored codes are multiplied
  * by `2E+1` in the shared banked dequantizer with unsigned saturation.
  * Family configuration remains active even when the final record is raw; the
  * internal dequantizer is configured per quantized block to avoid coupling
  * its lifetime to the external mode sequence.
  */
class QuantizedSparseMapBlockDecoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  private val maximumValue = ((BigInt(1) << sampleBits) - 1).U(33.W)
  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  object State extends ChiselEnum {
    val idle, unpack, launchJoiner, waitJoiner, configureDequantizer,
      launchDequantizer, waitDequantizer = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AbsoluteErrorConfig))
    val in = Flipped(Decoupled(
      new QuantizedSparseMapBlock(maxBlockSize, sampleBits)
    ))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  private val unpacker = Module(new SerialFixedWidthBlockUnpacker(
    sampleBits, maxBlockSize
  ))
  private val joiner = Module(new ZeroBitmapJoiner(
    sampleBits, maxBlockSize
  ))
  private val dequantizer = Module(new BankedBlockStepDequantizer(
    sampleBits, maxBlockSize, parallelLanes
  ))

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val errorBoundReg = RegInit(1.U(32.W))
  val blockReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val compactedCodesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val dequantInputReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val outReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)

  io.cfg.ready := !configuredReg && stateReg === State.idle && !outValidReg
  io.in.ready := configuredReg && stateReg === State.idle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  unpacker.io.in.valid := stateReg === State.unpack
  unpacker.io.in.bits.tag := blockReg.tag
  unpacker.io.in.bits.tag.itemCount := blockReg.valueCount
  unpacker.io.in.bits.base := 0.U
  unpacker.io.in.bits.bitWidth := blockReg.bitWidth
  unpacker.io.in.bits.nBits := blockReg.valueCount * blockReg.bitWidth
  unpacker.io.in.bits.nBytes :=
    (unpacker.io.in.bits.nBits + 7.U) >> 3
  unpacker.io.in.bits.payload := blockReg.payload
  unpacker.io.out.ready := stateReg === State.unpack

  joiner.io.in.valid := stateReg === State.launchJoiner
  joiner.io.in.bits.tag := blockReg.tag
  joiner.io.in.bits.raw := false.B
  joiner.io.in.bits.bitmap := blockReg.bitmap
  joiner.io.in.bits.valueCount := blockReg.valueCount
  joiner.io.in.bits.values := compactedCodesReg
  joiner.io.out.ready := stateReg === State.waitJoiner

  dequantizer.io.cfg.valid := stateReg === State.configureDequantizer
  dequantizer.io.cfg.bits.frameId := frameIdReg
  dequantizer.io.cfg.bits.quantStep := (errorBoundReg << 1) + 1.U
  dequantizer.io.in.valid := stateReg === State.launchDequantizer
  dequantizer.io.in.bits := dequantInputReg
  // The child is intentionally configured for one quantized block at a time.
  // The original external marker is restored after reconstruction.
  dequantizer.io.in.bits.tag.lastBlock := true.B
  dequantizer.io.out.ready := stateReg === State.waitDequantizer

  when(io.cfg.fire) {
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "QSM1 block decoder: error bound is outside the unsigned domain")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    errorBoundReg := io.cfg.bits.errorBound
  }

  when(io.out.fire) {
    outValidReg := false.B
    when(outReg.tag.lastBlock) {
      configuredReg := false.B
      frameIdReg := 0.U
      errorBoundReg := 1.U
    }
  }

  when(io.in.fire) {
    val raw = io.in.bits.mode === QuantizedSparseMapMode.Raw.U
    val dense = io.in.bits.mode === QuantizedSparseMapMode.DenseQuantized.U
    val sparse = io.in.bits.mode === QuantizedSparseMapMode.SparseQuantized.U
    assert(raw || dense || sparse,
      "QSM1 block decoder: unknown mode")
    assert(io.in.bits.tag.frameId === frameIdReg,
      "QSM1 block decoder: block frame differs from configuration")
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "QSM1 block decoder: itemCount is outside the bounded block")

    blockReg := io.in.bits
    when(raw) {
      outReg.tag := io.in.bits.tag
      outReg.samples := io.in.bits.rawValues
      outValidReg := true.B
    }.otherwise {
      stateReg := State.unpack
    }
  }

  when(unpacker.io.out.fire) {
    when(blockReg.mode === QuantizedSparseMapMode.DenseQuantized.U) {
      dequantInputReg.tag := blockReg.tag
      dequantInputReg.base := 0.U
      dequantInputReg.bitWidth := blockReg.bitWidth
      dequantInputReg.offsets := unpacker.io.out.bits.offsets
      stateReg := State.configureDequantizer
    }.otherwise {
      compactedCodesReg := unpacker.io.out.bits.offsets
      stateReg := State.launchJoiner
    }
  }

  when(joiner.io.in.fire) {
    stateReg := State.waitJoiner
  }

  when(joiner.io.out.fire) {
    dequantInputReg.tag := blockReg.tag
    dequantInputReg.base := 0.U
    dequantInputReg.bitWidth := blockReg.bitWidth
    dequantInputReg.offsets := joiner.io.out.bits.samples
    stateReg := State.configureDequantizer
  }

  when(dequantizer.io.cfg.fire) {
    stateReg := State.launchDequantizer
  }

  when(dequantizer.io.in.fire) {
    val step = (errorBoundReg << 1) + 1.U
    val legalMaximumNumerator = maximumValue +& errorBoundReg
    for (index <- 0 until maxBlockSize) {
      when(index.U < dequantInputReg.tag.itemCount) {
        assert(dequantInputReg.offsets(index) * step <= legalMaximumNumerator,
          "QSM1 block decoder: code exceeds legal zero-anchor range")
      }
    }
    stateReg := State.waitDequantizer
  }

  when(dequantizer.io.out.fire) {
    outReg.tag := blockReg.tag
    outReg.samples := dequantizer.io.out.bits.samples
    outValidReg := true.B
    stateReg := State.idle
  }
}

object EmitQuantizedSparseMapBlockDecoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapBlockDecoder(16, 64, 8),
    Array("--target-dir", "build/qsm_block_decoder_uint16")
  )
}
