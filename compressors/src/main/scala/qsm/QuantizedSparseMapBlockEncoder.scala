/*
 * ReMoZ | qsm | QuantizedSparseMapBlockEncoder
 *
 * - Inputs: cfg (AbsoluteErrorConfig), in (SampleBlock).
 * - Output: out (QuantizedSparseMapBlock).
 */

package modularhwcomp.families.quantizedsparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.coding.{SerialFixedWidthBlockPacker, ZeroBitmapCompactor}
import modularhwcomp.protocol._
import modularhwcomp.quantization.ZeroAnchorBlockQuantizer

/**
  * Builds and selects the three exact QSM1 block candidates.
  *
  * The family-specific controller retains the original block for raw fallback,
  * invokes the reusable zero-anchor quantizer, packs all indices densely,
  * compacts nonzero indices through a stable bitmap, and packs that compacted
  * prefix. It then compares complete serialized byte costs. Raw wins ties,
  * followed by dense, exactly matching the independent software oracle.
  * Candidate stages are scheduled sequentially to keep only one retained block
  * live and to avoid replicating wide variable-shift hardware.
  */
class QuantizedSparseMapBlockEncoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8,
    val dividerQuotientBitsPerCycle: Int = 1,
    val dividerEnableEarlyExit: Boolean = false
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(parallelLanes >= 1)

  private val sampleBytes = sampleBits / 8

  object State extends ChiselEnum {
    val idle, waitQuantized, packDense, launchCompactor, waitCompactor,
      packSparse, select = Value
  }

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AbsoluteErrorConfig))
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  })

  private val quantizer = Module(new ZeroAnchorBlockQuantizer(
    sampleBits, maxBlockSize, parallelLanes, dividerQuotientBitsPerCycle,
    dividerEnableEarlyExit
  ))
  private val densePacker = Module(new SerialFixedWidthBlockPacker(
    sampleBits, maxBlockSize
  ))
  private val compactor = Module(new ZeroBitmapCompactor(
    sampleBits, maxBlockSize
  ))
  private val sparsePacker = Module(new SerialFixedWidthBlockPacker(
    sampleBits, maxBlockSize
  ))

  val stateReg = RegInit(State.idle)
  val originalReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val quantizedReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val denseReg = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val compactedReg = Reg(new ZeroCompactedBlock(maxBlockSize, sampleBits))
  val sparseReg = Reg(new PackedBlock(maxBlockSize, sampleBits))
  val outReg = Reg(new QuantizedSparseMapBlock(maxBlockSize, sampleBits))
  val outValidReg = RegInit(false.B)

  quantizer.io.cfg.valid := io.cfg.valid && stateReg === State.idle &&
    !outValidReg
  quantizer.io.cfg.bits := io.cfg.bits
  io.cfg.ready := stateReg === State.idle && !outValidReg &&
    quantizer.io.cfg.ready

  quantizer.io.in.valid := stateReg === State.idle && !outValidReg &&
    io.in.valid
  quantizer.io.in.bits := io.in.bits
  io.in.ready := stateReg === State.idle && !outValidReg &&
    quantizer.io.in.ready
  quantizer.io.out.ready := stateReg === State.waitQuantized

  densePacker.io.in.valid := stateReg === State.packDense
  densePacker.io.in.bits := quantizedReg
  densePacker.io.out.ready := stateReg === State.packDense

  compactor.io.in.valid := stateReg === State.launchCompactor
  compactor.io.in.bits.tag := quantizedReg.tag
  compactor.io.in.bits.samples := quantizedReg.offsets
  compactor.io.out.ready := stateReg === State.waitCompactor

  sparsePacker.io.in.valid := stateReg === State.packSparse
  sparsePacker.io.in.bits.tag := quantizedReg.tag
  sparsePacker.io.in.bits.tag.itemCount := compactedReg.valueCount
  sparsePacker.io.in.bits.base := 0.U
  sparsePacker.io.in.bits.bitWidth := quantizedReg.bitWidth
  sparsePacker.io.in.bits.offsets := compactedReg.values
  sparsePacker.io.out.ready := stateReg === State.packSparse

  io.out.valid := outValidReg
  io.out.bits := outReg

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    originalReg := io.in.bits
    stateReg := State.waitQuantized
  }

  when(quantizer.io.out.fire) {
    assert(quantizer.io.out.bits.tag === originalReg.tag,
      "QSM1 encoder: retained raw and quantized block tags disagree")
    assert(quantizer.io.out.bits.base === 0.U,
      "QSM1 encoder: zero-anchor quantizer produced a nonzero base")
    quantizedReg := quantizer.io.out.bits
    stateReg := State.packDense
  }

  when(densePacker.io.out.fire) {
    denseReg := densePacker.io.out.bits
    stateReg := State.launchCompactor
  }

  when(compactor.io.in.fire) {
    stateReg := State.waitCompactor
  }

  when(compactor.io.out.fire) {
    compactedReg := compactor.io.out.bits
    when(compactor.io.out.bits.valueCount === 0.U) {
      stateReg := State.select
    }.otherwise {
      stateReg := State.packSparse
    }
  }

  when(sparsePacker.io.out.fire) {
    sparseReg := sparsePacker.io.out.bits
    stateReg := State.select
  }

  val rawBytes = 2.U(16.W) +
    originalReg.tag.itemCount.pad(16) * sampleBytes.U
  val denseBytes = 3.U(16.W) + denseReg.nBytes.pad(16)
  val bitmapBytes = (originalReg.tag.itemCount + 7.U) >> 3
  val sparseBytes = 3.U(16.W) + bitmapBytes.pad(16) +
    sparseReg.nBytes.pad(16)
  val sparseValid = compactedReg.valueCount =/= 0.U
  val chooseRaw = rawBytes <= denseBytes &&
    (!sparseValid || rawBytes <= sparseBytes)
  val chooseDense = !chooseRaw &&
    (!sparseValid || denseBytes <= sparseBytes)

  when(stateReg === State.select) {
    outReg.tag := originalReg.tag
    outReg.mode := Mux(
      chooseRaw,
      QuantizedSparseMapMode.Raw.U,
      Mux(chooseDense,
        QuantizedSparseMapMode.DenseQuantized.U,
        QuantizedSparseMapMode.SparseQuantized.U)
    )
    outReg.bitWidth := Mux(chooseRaw, 0.U, quantizedReg.bitWidth)
    outReg.bitmap := Mux(
      !chooseRaw && !chooseDense, compactedReg.bitmap, 0.U
    )
    outReg.valueCount := Mux(
      chooseRaw || chooseDense,
      originalReg.tag.itemCount,
      compactedReg.valueCount
    )
    outReg.rawValues := Mux(
      chooseRaw,
      originalReg.samples,
      VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    )
    outReg.payload := Mux(
      chooseRaw,
      0.U,
      Mux(chooseDense, denseReg.payload, sparseReg.payload)
    )
    outValidReg := true.B
    stateReg := State.idle
  }
}

object EmitQuantizedSparseMapBlockEncoderUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new QuantizedSparseMapBlockEncoder(16, 64, 8),
    Array("--target-dir", "build/qsm_block_encoder_uint16")
  )
}
