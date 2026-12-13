/*
 * ReMoZ | qsm | QuantizedDenseMapBlockCodec
 *
 * Dense-only QSM block encoder used by the controlled `QSD1` baseline.
 * - Definitions: QuantizedDenseMapBlockEncoder, QuantizedDenseMapBlockDecoder,
 *   EmitQuantizedDenseMapBlockEncoderUInt16.
 */

package modularhwcomp.families.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{SerialFixedWidthBlockPacker, SerialFixedWidthBlockUnpacker}
import modularhwcomp.protocol._
import modularhwcomp.quantization.{BankedBlockStepDequantizer, ZeroAnchorBlockQuantizer}

/**
  * Dense-only QSM block encoder used by the controlled `QSD1` baseline.
  *
  * The module deliberately reuses the production zero-anchor quantizer and
  * serial fixed-width packer, but it does not retain raw samples or construct a
  * bitmap/sparse candidate.  This isolates the area and cycle cost of QSM's
  * adaptive raw/dense/sparse selection without changing its error semantics.
  */
class QuantizedDenseMapBlockEncoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  object State extends ChiselEnum {
    val idle, waitQuantized, packDense = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AbsoluteErrorConfig))
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new PackedBlock(maxBlockSize, sampleBits))
  })

  private val quantizer = Module(new ZeroAnchorBlockQuantizer(
    sampleBits, maxBlockSize, parallelLanes
  ))
  private val packer = Module(new SerialFixedWidthBlockPacker(
    sampleBits, maxBlockSize
  ))

  val stateReg = RegInit(State.idle)
  val quantizedReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))

  quantizer.io.cfg.valid := io.cfg.valid && stateReg === State.idle
  quantizer.io.cfg.bits := io.cfg.bits
  io.cfg.ready := stateReg === State.idle && quantizer.io.cfg.ready

  quantizer.io.in.valid := stateReg === State.idle && io.in.valid
  quantizer.io.in.bits := io.in.bits
  io.in.ready := stateReg === State.idle && quantizer.io.in.ready
  quantizer.io.out.ready := stateReg === State.waitQuantized

  packer.io.in.valid := stateReg === State.packDense
  packer.io.in.bits := quantizedReg
  packer.io.out.ready := stateReg === State.packDense && io.out.ready
  io.out.valid := stateReg === State.packDense && packer.io.out.valid
  io.out.bits := packer.io.out.bits

  when(io.in.fire) {
    stateReg := State.waitQuantized
  }

  when(quantizer.io.out.fire) {
    assert(quantizer.io.out.bits.base === 0.U,
      "QSD1 encoder: zero-anchor quantizer produced a nonzero base")
    quantizedReg := quantizer.io.out.bits
    stateReg := State.packDense
  }

  when(packer.io.out.fire) {
    stateReg := State.idle
  }
}

/**
  * Dense-only inverse for [[QuantizedDenseMapBlockEncoder]].
  *
  * Packed indices pass directly from the reusable serial unpacker to the
  * shared banked step dequantizer.  Raw bypass and bitmap joining are absent,
  * making this a clean hardware attribution of the adaptive QSM branches.
  */
class QuantizedDenseMapBlockDecoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 4
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  private val maximumError =
    (((BigInt(1) << sampleBits) - 1) / 2).U(32.W)

  object State extends ChiselEnum {
    val idle, unpack, configureDequantizer, launchDequantizer,
      waitDequantizer = Value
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
  private val dequantizer = Module(new BankedBlockStepDequantizer(
    sampleBits, maxBlockSize, parallelLanes
  ))

  val stateReg = RegInit(State.idle)
  val configuredReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val errorBoundReg = RegInit(1.U(32.W))
  val blockReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val dequantInputReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val outReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)

  io.cfg.ready := !configuredReg && stateReg === State.idle && !outValidReg
  io.in.ready := configuredReg && stateReg === State.idle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg

  unpacker.io.in.valid := stateReg === State.unpack
  unpacker.io.in.bits.tag := blockReg.tag
  unpacker.io.in.bits.base := 0.U
  unpacker.io.in.bits.bitWidth := blockReg.bitWidth
  unpacker.io.in.bits.nBits := blockReg.tag.itemCount * blockReg.bitWidth
  unpacker.io.in.bits.nBytes := (unpacker.io.in.bits.nBits + 7.U) >> 3
  unpacker.io.in.bits.payload := blockReg.payload
  unpacker.io.out.ready := stateReg === State.unpack

  dequantizer.io.cfg.valid := stateReg === State.configureDequantizer
  dequantizer.io.cfg.bits.frameId := frameIdReg
  dequantizer.io.cfg.bits.quantStep := (errorBoundReg << 1) + 1.U
  dequantizer.io.in.valid := stateReg === State.launchDequantizer
  dequantizer.io.in.bits := dequantInputReg
  dequantizer.io.in.bits.tag.lastBlock := true.B
  dequantizer.io.out.ready := stateReg === State.waitDequantizer

  when(io.cfg.fire) {
    assert(io.cfg.bits.errorBound >= 1.U &&
      io.cfg.bits.errorBound <= maximumError,
      "QSD1 decoder: error bound is outside the unsigned domain")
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
    assert(io.in.bits.mode === QuantizedSparseMapMode.DenseQuantized.U,
      "QSD1 decoder: only dense quantized blocks are legal")
    assert(io.in.bits.tag.frameId === frameIdReg,
      "QSD1 decoder: block frame differs from configuration")
    assert(io.in.bits.valueCount === io.in.bits.tag.itemCount,
      "QSD1 decoder: dense value count differs from block length")
    blockReg := io.in.bits
    stateReg := State.unpack
  }

  when(unpacker.io.out.fire) {
    dequantInputReg.tag := blockReg.tag
    dequantInputReg.base := 0.U
    dequantInputReg.bitWidth := blockReg.bitWidth
    dequantInputReg.offsets := unpacker.io.out.bits.offsets
    stateReg := State.configureDequantizer
  }

  when(dequantizer.io.cfg.fire) {
    stateReg := State.launchDequantizer
  }

  when(dequantizer.io.in.fire) {
    stateReg := State.waitDequantizer
  }

  when(dequantizer.io.out.fire) {
    outReg.tag := blockReg.tag
    outReg.samples := dequantizer.io.out.bits.samples
    outValidReg := true.B
    stateReg := State.idle
  }
}

object EmitQuantizedDenseMapBlockEncoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapBlockEncoder(16, 64, 8),
    Array("--target-dir", "build/qsd_block_encoder_uint16")
  )
}

object EmitQuantizedDenseMapBlockDecoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedDenseMapBlockDecoder(16, 64, 4),
    Array("--target-dir", "build/qsd_block_decoder_uint16")
  )
}
