/*
 * ReMoZ | sz3 | Sz3InterpolationScheduler
 *
 * - Input: cfg (Sz3InterpolationConfig).
 * - Outputs: out (Sz3InterpolationVisit), error (StreamStatus).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Generates the exact anchor-free 1D visit order of the local SZ3 reference.
  *
  * The bounded subset fixes interpolation block size to 32 and supports
  * nonempty frames through 4,096 samples, where the software reference does not
  * force periodic anchors. Index zero is visited first with a zero prediction.
  * Remaining levels run from `ceil(log2(n))` down to one. Each level emits odd
  * grid points per 32-stride block, including the reference's copy-left and
  * linear-extrapolation rules at even-length block boundaries.
  *
  * This module schedules addresses only. Predictor arithmetic and storage are
  * deliberately separate boundaries.
  */
class Sz3InterpolationScheduler(val maxSamples: Int = 64) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096,
    "Sz3InterpolationScheduler supports bounded anchor-free frames of 2..4096 entries")

  private val countBits    = log2Ceil(maxSamples + 1)
  private val addressBits  = log2Ceil(maxSamples)
  private val maximumLevel = log2Ceil(maxSamples)
  private val levelBits    = math.max(1, log2Ceil(maximumLevel + 1))

  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new Sz3InterpolationConfig(maxSamples)))
    val out   = Decoupled(new Sz3InterpolationVisit(maxSamples))
    val error = Valid(StreamStatus())
  })

  val activeReg       = RegInit(false.B)
  val firstPendingReg = RegInit(false.B)
  val frameIdReg      = RegInit(0.U(16.W))
  val sampleCountReg  = RegInit(1.U(countBits.W))
  val visitOrdinalReg = RegInit(0.U(countBits.W))
  val levelReg        = RegInit(0.U(levelBits.W))
  val strideReg       = RegInit(1.U(countBits.W))
  val blockBeginReg   = RegInit(0.U(countBits.W))
  // Position among the at most 16 odd-grid visits in a 32-stride block.
  // This compact state replaces per-visit block-end alignment in both the
  // transition and two-point boundary decisions.
  val blockVisitReg   = RegInit(0.U(4.W))
  val currentIndexReg = RegInit(0.U(countBits.W))
  val errorValidReg   = RegInit(false.B)
  val errorStatusReg  = RegInit(StreamStatus.UnsupportedConfig)

  val requestedCount = io.cfg.bits.sampleCount
  val requestedMinusOne = requestedCount - 1.U
  val calculatedLevel = WireDefault(0.U(levelBits.W))
  for (bit <- 0 until countBits) {
    when(requestedMinusOne(bit)) {
      calculatedLevel := (bit + 1).U
    }
  }
  val initialShift = Mux(
    calculatedLevel === 0.U,
    0.U,
    calculatedLevel - 1.U
  )
  val initialStrideWide = 1.U(countBits.W) << initialShift
  val initialStride = initialStrideWide(countBits - 1, 0)

  val lastIndex = sampleCountReg - 1.U
  // A block spans 32 power-of-two strides. Keep the common arithmetic at the
  // bounded index width and detect the discarded high bits explicitly. The
  // former countBits+6 additions synthesized into 20-level carry chains at
  // the 4,096-sample configuration even though legal indexes are only 12 bits.
  // Saturating an overflowing span to lastIndex is equivalent to the previous
  // wide comparison and leaves the visit sequence unchanged.
  val blockSpanFull = strideReg << 5
  val blockSpanLow = blockSpanFull(countBits - 1, 0)
  val blockSpanExceedsIndex = blockSpanFull(countBits + 4, countBits).orR
  // A scheduled index is the trailing boundary exactly when its next aligned
  // neighbour would lie beyond the frame. This avoids reconstructing and
  // aligning the complete block end on every emitted visit.
  val rightNeighbourSum = currentIndexReg +& strideReg
  val boundaryVisit = rightNeighbourSum(countBits) ||
    rightNeighbourSum(countBits - 1, 0) > lastIndex
  val onlyTwoPoints = boundaryVisit && blockVisitReg === 0.U

  val firstNeighbour = WireDefault(0.U(addressBits.W))
  val secondNeighbour = WireDefault(0.U(addressBits.W))
  val interpolationKind = WireDefault(Sz3InterpolationKind.Zero)
  when(!firstPendingReg) {
    when(!boundaryVisit) {
      interpolationKind := Sz3InterpolationKind.Linear
      firstNeighbour := (currentIndexReg - strideReg)(addressBits - 1, 0)
      secondNeighbour := (currentIndexReg + strideReg)(addressBits - 1, 0)
    }.elsewhen(onlyTwoPoints) {
      interpolationKind := Sz3InterpolationKind.CopyLeft
      firstNeighbour := (currentIndexReg - strideReg)(addressBits - 1, 0)
    }.otherwise {
      interpolationKind := Sz3InterpolationKind.LinearExtrapolate
      firstNeighbour :=
        (currentIndexReg - ((strideReg << 1) + strideReg))(addressBits - 1, 0)
      secondNeighbour := (currentIndexReg - strideReg)(addressBits - 1, 0)
    }
  }

  io.cfg.ready := !activeReg && !errorValidReg
  io.out.valid := activeReg
  io.out.bits.frameId := frameIdReg
  io.out.bits.visitOrdinal := visitOrdinalReg
  io.out.bits.currentIndex := Mux(
    firstPendingReg,
    0.U,
    currentIndexReg(addressBits - 1, 0)
  )
  io.out.bits.firstIndex := firstNeighbour
  io.out.bits.secondIndex := secondNeighbour
  io.out.bits.kind := interpolationKind
  io.out.bits.level := Mux(firstPendingReg, 0.U, levelReg)
  io.out.bits.stride := Mux(firstPendingReg, 0.U, strideReg)
  io.out.bits.frameStart := visitOrdinalReg === 0.U
  io.out.bits.frameEnd := visitOrdinalReg === sampleCountReg - 1.U
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  errorValidReg := false.B

  when(io.cfg.fire) {
    val supported = requestedCount >= 1.U &&
      requestedCount <= maxSamples.U &&
      requestedCount <= 4096.U

    frameIdReg := io.cfg.bits.frameId
    sampleCountReg := Mux(supported, requestedCount, 1.U)
    visitOrdinalReg := 0.U
    levelReg := calculatedLevel
    strideReg := Mux(calculatedLevel === 0.U, 1.U, initialStride)
    blockBeginReg := 0.U
    blockVisitReg := 0.U
    currentIndexReg := Mux(calculatedLevel === 0.U, 0.U, initialStride)
    firstPendingReg := supported

    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.out.fire) {
    val nextOrdinal = visitOrdinalReg + 1.U
    visitOrdinalReg := nextOrdinal

    when(firstPendingReg) {
      firstPendingReg := false.B
      when(sampleCountReg === 1.U) {
        activeReg := false.B
      }
    }.otherwise {
      val doubleStrideFull = strideReg << 1
      val doubleStrideLow =
        doubleStrideFull(countBits - 1, 0)
      val doubleStrideExceedsIndex = doubleStrideFull(countBits)
      val nextCurrentSum = currentIndexReg +& doubleStrideLow
      val nextBlockBeginSum = blockBeginReg +& blockSpanLow
      val nextBlockBegin = nextBlockBeginSum(countBits - 1, 0)
      val nextBlockFirstSum = nextBlockBegin +& strideReg
      val nextBlockFits = !blockSpanExceedsIndex &&
        !nextBlockBeginSum(countBits) &&
        !nextBlockFirstSum(countBits) &&
        nextBlockFirstSum(countBits - 1, 0) <= lastIndex

      when(blockVisitReg =/= 15.U && !doubleStrideExceedsIndex &&
          !nextCurrentSum(countBits) &&
          nextCurrentSum(countBits - 1, 0) <= lastIndex) {
        currentIndexReg := nextCurrentSum(countBits - 1, 0)
        blockVisitReg := blockVisitReg + 1.U
      }.elsewhen(nextBlockFits) {
        blockBeginReg := nextBlockBegin
        blockVisitReg := 0.U
        currentIndexReg := nextBlockFirstSum(countBits - 1, 0)
      }.elsewhen(levelReg > 1.U) {
        val nextStride = strideReg >> 1
        levelReg := levelReg - 1.U
        strideReg := nextStride
        blockBeginReg := 0.U
        blockVisitReg := 0.U
        currentIndexReg := nextStride
      }.otherwise {
        activeReg := false.B
        firstPendingReg := false.B
        levelReg := 0.U
        strideReg := 1.U
        blockBeginReg := 0.U
        blockVisitReg := 0.U
        currentIndexReg := 0.U
      }
    }
  }
}

/** Emits a 64-sample anchor-free SZ3 traversal baseline. */
object EmitSz3InterpolationScheduler extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3InterpolationScheduler(64),
    Array("--target-dir", "build/sz3_interpolation_scheduler")
  )
}
