/*
 * ReMoZ | quantization | ParallelIterativeBlockStepQuantizer
 *
 * - Inputs: cfg (BlockStepConfig), in (MinMaxBlock).
 * - Output: out (OffsetBlock).
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{BlockStepConfig, MinMaxBlock, OffsetBlock}

/**
  * Timing-oriented block quantizer using a reusable bank of iterative dividers.
  *
  * The mathematical contract is identical to [[BlockStepQuantizer]]:
  * `q = (sample - min + step/2) / step`. Each bank lane uses a narrow
  * restoring divider, so the critical path is a compare/subtract rather than a
  * runtime combinational division. Larger blocks are processed in lane-sized
  * groups, trading bounded block latency for much lower resource use while
  * preserving exact codes, metadata, and arbitrary output backpressure.
  */
class ParallelIterativeBlockStepQuantizer(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val parallelLanes: Int = 8,
    val zeroWidthForAllZeroCodes: Boolean = false,
    val dividerQuotientBitsPerCycle: Int = 1,
    val dividerEnableEarlyExit: Boolean = false
) extends Module {
  require(sampleBits >= 1 && sampleBits <= 32,
    "ParallelIterativeBlockStepQuantizer supports unsigned samples up to 32 bits")
  require(maxBlockSize >= 1,
    "ParallelIterativeBlockStepQuantizer maxBlockSize must be positive")
  require(parallelLanes >= 1,
    "ParallelIterativeBlockStepQuantizer parallelLanes must be positive")

  private val arithmeticBits = math.max(sampleBits, 32) + 1
  require(dividerQuotientBitsPerCycle >= 1,
    "dividerQuotientBitsPerCycle must be positive")
  require(arithmeticBits % dividerQuotientBitsPerCycle == 0,
    "dividerQuotientBitsPerCycle must divide the widened dividend exactly")
  private val widthBits = log2Ceil(sampleBits + 1)
  private val laneCount = math.min(parallelLanes, maxBlockSize)
  private val groupBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockStepConfig))
    val in  = Flipped(Decoupled(new MinMaxBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, sampleBits))
  })

  private val dividers = Seq.fill(laneCount)(
    Module(new IterativeAsymmetricUnsignedDivider(
      arithmeticBits, 32, dividerQuotientBitsPerCycle, dividerEnableEarlyExit))
  )
  private val sIdle :: sLaunch :: sWait :: sScan :: Nil = Enum(4)

  val configuredReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val stateReg = RegInit(sIdle)
  val frameIdReg = RegInit(0.U(16.W))
  val stepReg = RegInit(1.U(32.W))
  val groupBaseReg = RegInit(0.U(groupBits.W))
  val scanIndexReg = RegInit(0.U(groupBits.W))
  val maximumCodeReg = RegInit(0.U(sampleBits.W))
  val inputReg = Reg(new MinMaxBlock(maxBlockSize, sampleBits))
  val offsetsReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val resultReg = Reg(new OffsetBlock(maxBlockSize, sampleBits))

  io.cfg.ready := !configuredReg && stateReg === sIdle && !resultValidReg
  io.in.ready := configuredReg && stateReg === sIdle && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(io.cfg.fire) {
    assert(io.cfg.bits.quantStep =/= 0.U,
      "ParallelIterativeBlockStepQuantizer: quantStep must be nonzero")
    configuredReg := true.B
    frameIdReg := io.cfg.bits.frameId
    stepReg := io.cfg.bits.quantStep
  }

  when(io.in.fire) {
    assert(io.in.bits.tag.frameId === frameIdReg,
      "ParallelIterativeBlockStepQuantizer: block frameId disagrees with configuration")
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "ParallelIterativeBlockStepQuantizer: itemCount is outside the bounded block")
    assert(io.in.bits.min <= io.in.bits.max,
      "ParallelIterativeBlockStepQuantizer: unsigned minimum exceeds maximum")
    inputReg := io.in.bits
    offsetsReg := VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))
    groupBaseReg := 0.U
    stateReg := sLaunch
  }

  val allInputsReady = dividers.map(_.io.in.ready).reduce(_ && _)
  val allResultsValid = dividers.map(_.io.out.valid).reduce(_ && _)
  val halfStepWide = (stepReg >> 1).pad(arithmeticBits)

  for ((divider, lane) <- dividers.zipWithIndex) {
    val laneIndex = groupBaseReg + lane.U
    val inRange = laneIndex < maxBlockSize.U
    val sample = Mux(inRange, inputReg.samples(laneIndex), inputReg.min)
    val offset = sample - inputReg.min

    divider.io.in.valid := stateReg === sLaunch
    divider.io.in.bits.dividend := offset.pad(arithmeticBits) + halfStepWide
    divider.io.in.bits.divisor := stepReg
    divider.io.out.ready := stateReg === sWait && allResultsValid
    assert(!divider.io.error.valid,
      "ParallelIterativeBlockStepQuantizer: configured nonzero divisor failed")
  }

  when(stateReg === sLaunch && allInputsReady) {
    stateReg := sWait
  }

  when(stateReg === sWait && allResultsValid) {
    for ((divider, lane) <- dividers.zipWithIndex) {
      val laneIndex = groupBaseReg + lane.U
      when(laneIndex < inputReg.tag.itemCount) {
        offsetsReg(laneIndex) :=
          divider.io.out.bits.quotient(sampleBits - 1, 0)
      }
    }

    when(groupBaseReg +& laneCount.U >= maxBlockSize.U) {
      scanIndexReg := 0.U
      maximumCodeReg := 0.U
      stateReg := sScan
    }.otherwise {
      groupBaseReg := groupBaseReg + laneCount.U
      stateReg := sLaunch
    }
  }

  val scannedCode = offsetsReg(scanIndexReg)
  val nextMaximumCode = Mux(
    scannedCode > maximumCodeReg,
    scannedCode,
    maximumCodeReg
  )
  val nextDetectedWidth = Mux(
    nextMaximumCode.orR,
    sampleBits.U(widthBits.W) - PriorityEncoder(Reverse(nextMaximumCode)),
    1.U(widthBits.W)
  )

  when(stateReg === sScan) {
    maximumCodeReg := nextMaximumCode
    when(scanIndexReg === inputReg.tag.itemCount - 1.U) {
      resultReg.tag := inputReg.tag
      resultReg.base := inputReg.min
      // SZx retains a one-bit format tag when a nonconstant source block
      // rounds entirely to code zero. Other formats, including QSM1, require
      // the canonical mathematical width of the codes themselves. The
      // elaboration-time option exposes both semantics without duplicating the
      // iterative divider or changing the established SZx default.
      resultReg.bitWidth := (if (zeroWidthForAllZeroCodes) {
        Mux(nextMaximumCode === 0.U, 0.U, nextDetectedWidth)
      } else {
        Mux(inputReg.min === inputReg.max, 0.U, nextDetectedWidth)
      })
      resultReg.offsets := offsetsReg
      resultValidReg := true.B
      stateReg := sIdle
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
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
