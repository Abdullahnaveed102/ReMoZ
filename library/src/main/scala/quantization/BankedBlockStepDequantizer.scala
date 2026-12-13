/*
 * ReMoZ | quantization | BankedBlockStepDequantizer
 *
 * - Inputs: cfg (BlockStepConfig), in (OffsetBlock).
 * - Output: out (SampleBlock).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockStepConfig, OffsetBlock, SampleBlock}

/**
  * Area-oriented inverse quantizer using a bounded bank of multiplier lanes.
  *
  * It implements the exact [[BlockStepDequantizer]] contract, including the
  * widened `base + q*step` calculation and unsigned saturation. A block is
  * processed in `parallelLanes`-wide groups and retained until every sample is
  * complete. Registered codes feed route-friendly partial-product pipelines
  * instead of direct 32-by-32 DSP cascades.
  */
class BankedBlockStepDequantizer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8
) extends Module {
  require(sampleBits >= 1 && sampleBits <= 32,
    "BankedBlockStepDequantizer supports unsigned samples up to 32 bits")
  require(maxBlockSize >= 1,
    "BankedBlockStepDequantizer maxBlockSize must be positive")
  require(parallelLanes >= 1,
    "BankedBlockStepDequantizer parallelLanes must be positive")

  private val productBits = sampleBits + 32
  private val sumBits = productBits + 1
  private val maxSample = ((BigInt(1) << sampleBits) - 1).U(sumBits.W)
  private val laneCount = math.min(parallelLanes, maxBlockSize)
  private val groupBits = math.max(1, log2Ceil(maxBlockSize))
  private val sIdle :: sLoadCodes :: sMultiply :: sWaitMultiply :: sStore :: sFinalize :: Nil =
    Enum(6)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockStepConfig))
    val in  = Flipped(Decoupled(new OffsetBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val configuredReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val stateReg = RegInit(sIdle)
  val frameIdReg = RegInit(0.U(16.W))
  val stepReg = RegInit(1.U(32.W))
  val groupBaseReg = RegInit(0.U(groupBits.W))
  val inputReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))
  val codesReg = Reg(Vec(laneCount, UInt(sampleBits.W)))
  val productsReg = Reg(Vec(laneCount, UInt(productBits.W)))
  val samplesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val resultReg = Reg(new SampleBlock(maxBlockSize, sampleBits))


  private val multipliers = Seq.fill(laneCount)(
    Module(new PipelinedUnsignedMultiplier32)
  )
  for (lane <- 0 until laneCount) {
    multipliers(lane).io.in.valid := stateReg === sMultiply
    multipliers(lane).io.in.bits.operandA := codesReg(lane).pad(32)
    multipliers(lane).io.in.bits.operandB := stepReg
    multipliers(lane).io.out.ready := stateReg === sWaitMultiply
  }
  private val allMultipliersReady = multipliers.map(_.io.in.ready).reduce(_ && _)
  private val allProductsValid = multipliers.map(_.io.out.valid).reduce(_ && _)
  io.cfg.ready := !configuredReg && stateReg === sIdle && !resultValidReg
  io.in.ready := configuredReg && stateReg === sIdle && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.cfg.fire) {
    assert(io.cfg.bits.quantStep =/= 0.U,
      "BankedBlockStepDequantizer: quantStep must be nonzero")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    stepReg := io.cfg.bits.quantStep
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.frameId === frameIdReg,
      "BankedBlockStepDequantizer: block frameId disagrees with configuration")
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BankedBlockStepDequantizer: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= sampleBits.U,
      "BankedBlockStepDequantizer: bitWidth exceeds the code representation")

    inputReg := io.in.bits
    samplesReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    groupBaseReg := 0.U
    stateReg := sLoadCodes
  }

  when(stateReg === sLoadCodes) {
    for (lane <- 0 until laneCount) {
      val laneIndex = groupBaseReg + lane.U
      val inRange = laneIndex < maxBlockSize.U
      val code = Mux(inRange, inputReg.offsets(laneIndex), 0.U)
      when(laneIndex < inputReg.tag.itemCount &&
        inputReg.bitWidth < sampleBits.U) {
        assert((code >> inputReg.bitWidth) === 0.U,
          "BankedBlockStepDequantizer: code does not fit its declared bitWidth")
      }
      codesReg(lane) := code
    }
    stateReg := sMultiply
  }

  when(stateReg === sMultiply) {
    when(allMultipliersReady) {
      stateReg := sWaitMultiply
    }
  }

  when(stateReg === sWaitMultiply) {
    when(allProductsValid) {
      for (lane <- 0 until laneCount) {
        productsReg(lane) := multipliers(lane).io.out.bits(productBits - 1, 0)
      }
      stateReg := sStore
    }
  }

  when(stateReg === sStore) {
    for (lane <- 0 until laneCount) {
      val laneIndex = groupBaseReg + lane.U
      val reconstructed =
        inputReg.base.pad(sumBits) + productsReg(lane).pad(sumBits)
      val clamped = Mux(reconstructed > maxSample, maxSample, reconstructed)
      when(laneIndex < inputReg.tag.itemCount) {
        samplesReg(laneIndex) := clamped(sampleBits - 1, 0)
      }
    }

    when(groupBaseReg +& laneCount.U >= maxBlockSize.U) {
      stateReg := sFinalize
    }.otherwise {
      groupBaseReg := groupBaseReg + laneCount.U
      stateReg := sLoadCodes
    }
  }

  when(stateReg === sFinalize) {
    resultReg.tag := inputReg.tag
    resultReg.samples := samplesReg
    resultValidReg := true.B
    stateReg := sIdle
  }

  when(io.out.fire) {
    resultValidReg := false.B
    when(resultReg.tag.lastBlock) {
      configuredReg := false.B
      frameIdReg := 0.U
      stepReg := 1.U
    }
  }
}
