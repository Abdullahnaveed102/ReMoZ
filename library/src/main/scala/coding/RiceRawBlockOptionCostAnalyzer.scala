/*
 * ReMoZ | coding | RiceRawBlockOptionCostAnalyzer
 *
 * - Input: in (CodeBeat).
 * - Outputs: out (RiceRawBlockOptionCostResult), error (StreamStatus), busy (Bool).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Computes exact split-sample/Rice and raw costs for one bounded code block.
  *
  * The first framed code is an uncoded block reference.  Every later code is
  * an unsigned mapped residual.  For each configured k, the analyzer computes
  *
  *   optionIdBits + sampleBits + sum((mapped >> k) + 1 + k).
  *
  * Raw cost is `optionIdBits + sampleBits + mappedCount * sampleBits`.
  * Parameters are scanned in ascending order after the final input transfer;
  * strict-less replacement therefore gives the smallest k on split ties, and
  * raw is selected on equality with the best split cost.  The scan avoids a
  * wide final comparator tree while input accumulation remains one code/cycle.
  *
  * This module deliberately stores no reference or residual payload.  A parent
  * compressor must fork the mapped stream into a replayable artifact store
  * before using this decision to serialize the selected coding option.
  */
class RiceRawBlockOptionCostAnalyzer(
    val sampleBits: Int = 16,
    val maxBlockSamples: Int = 64,
    val maxSplitK: Int = 13,
    val optionIdBits: Int = 4
) extends Module {
  RiceRawBlockOptionCostWidths.requireParameters(
    sampleBits, maxBlockSamples, maxSplitK, optionIdBits)

  private val CountBits =
    RiceRawBlockOptionCostWidths.countBits(maxBlockSamples)
  private val SplitParameterBits =
    RiceRawBlockOptionCostWidths.splitParameterBits(maxSplitK)
  private val CostBits = RiceRawBlockOptionCostWidths.costBits(
    sampleBits, maxBlockSamples, optionIdBits)
  private val FixedCost = optionIdBits + sampleBits

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))
    val out = Decoupled(new RiceRawBlockOptionCostResult(
      sampleBits, maxBlockSamples, maxSplitK, optionIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val Seq(sAccept, sScanLoad, sScanCompare, sPublish, sOutput, sDrain) =
    Enum(6)
  private val stateReg = RegInit(sAccept)

  private val sampleCountReg = RegInit(0.U(CountBits.W))
  private val mappedCountReg = RegInit(0.U(CountBits.W))
  private val quotientSumsReg = RegInit(
    VecInit(Seq.fill(maxSplitK + 1)(0.U(CostBits.W))))

  private val scanKReg = RegInit(0.U(SplitParameterBits.W))
  private val linearBitsReg = RegInit(0.U(CostBits.W))
  private val rawBitsReg = RegInit(0.U(CostBits.W))
  private val bestSplitBitsReg = RegInit(0.U(CostBits.W))
  private val candidateCostReg = RegInit(0.U(CostBits.W))
  private val candidateKReg = RegInit(0.U(SplitParameterBits.W))
  private val bestKReg = RegInit(0.U(SplitParameterBits.W))

  private val resultReg = Reg(new RiceRawBlockOptionCostResult(
    sampleBits, maxBlockSamples, maxSplitK, optionIdBits))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.in.ready := stateReg === sAccept || stateReg === sDrain
  io.out.valid := stateReg === sOutput
  io.out.bits := resultReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= sAccept || sampleCountReg =/= 0.U
  errorValidReg := false.B

  private def clearBlock(): Unit = {
    sampleCountReg := 0.U
    mappedCountReg := 0.U
    scanKReg := 0.U
    linearBitsReg := 0.U
    quotientSumsReg.foreach(_ := 0.U)
  }

  private def reject(status: StreamStatus.Type, frameEnd: Bool): Unit = {
    clearBlock()
    errorValidReg := true.B
    errorStatusReg := status
    stateReg := Mux(frameEnd, sAccept, sDrain)
  }

  when(stateReg === sDrain && io.in.fire && io.in.bits.frameEnd) {
    stateReg := sAccept
  }

  private val firstCode = sampleCountReg === 0.U
  private val protocolMalformed =
    io.in.bits.nCodes =/= 1.U || io.in.bits.frameStart =/= firstCode
  private val reachesCapacityWithoutEnd =
    sampleCountReg === (maxBlockSamples - 1).U && !io.in.bits.frameEnd

  private val sampleCountNext = Wire(UInt(CountBits.W))
  private val mappedCountNext = Wire(UInt(CountBits.W))
  sampleCountNext := sampleCountReg + 1.U
  mappedCountNext := mappedCountReg + Mux(firstCode, 0.U, 1.U)

  when(stateReg === sAccept && io.in.fire) {
    when(protocolMalformed) {
      reject(StreamStatus.ProtocolViolation, io.in.bits.frameEnd)
    }.elsewhen(reachesCapacityWithoutEnd) {
      reject(StreamStatus.CapacityExceeded, io.in.bits.frameEnd)
    }.otherwise {
      sampleCountReg := sampleCountNext
      mappedCountReg := mappedCountNext

      when(firstCode) {
        quotientSumsReg.foreach(_ := 0.U)
      }.otherwise {
        for (k <- 0 to maxSplitK) {
          quotientSumsReg(k) := quotientSumsReg(k) +
            (io.in.bits.codes(0) >> k).pad(CostBits)
        }
      }

      when(io.in.bits.frameEnd) {
        val mappedWide = mappedCountNext.pad(CostBits)
        val mappedRawBits = mappedCountNext * sampleBits.U
        val rawCost = Wire(UInt(CostBits.W))
        rawCost := FixedCost.U(CostBits.W) +
          mappedRawBits.pad(CostBits)

        rawBitsReg := rawCost
        linearBitsReg := mappedWide
        scanKReg := 0.U
        resultReg.sampleCount := sampleCountNext
        resultReg.mappedCount := mappedCountNext
        stateReg := sScanLoad
      }
    }
  }

  private val splitCost = Wire(UInt(CostBits.W))
  splitCost := FixedCost.U(CostBits.W) +
    quotientSumsReg(scanKReg) + linearBitsReg

  // Register the dynamic Vec read plus cost addition before comparing.  The
  // selected UInt16 profile otherwise places select, carry chain, comparison,
  // and final-result muxing on one path.
  when(stateReg === sScanLoad) {
    candidateCostReg := splitCost
    candidateKReg := scanKReg
    stateReg := sScanCompare
  }

  when(stateReg === sScanCompare) {
    val improves = candidateKReg === 0.U ||
      candidateCostReg < bestSplitBitsReg

    when(improves) {
      bestSplitBitsReg := candidateCostReg
      bestKReg := candidateKReg
    }

    when(candidateKReg === maxSplitK.U) {
      stateReg := sPublish
    }.otherwise {
      scanKReg := candidateKReg + 1.U
      linearBitsReg := linearBitsReg + mappedCountReg.pad(CostBits)
      stateReg := sScanLoad
    }
  }

  // Raw equality selection is a separate registered phase from split-cost
  // comparison.  This preserves the exact tie policy without a second compare
  // and output mux behind the candidate scan's critical path.
  when(stateReg === sPublish) {
    val chooseRaw = rawBitsReg <= bestSplitBitsReg
    resultReg.rawBits := rawBitsReg
    resultReg.bestSplitBits := bestSplitBitsReg
    resultReg.selectedBits :=
      Mux(chooseRaw, rawBitsReg, bestSplitBitsReg)
    resultReg.selectedRaw := chooseRaw
    resultReg.selectedK := Mux(chooseRaw, 0.U, bestKReg)
    stateReg := sOutput
  }

  when(stateReg === sOutput && io.out.fire) {
    clearBlock()
    stateReg := sAccept
  }
}

/** Selected CCSDS 121 UInt16, 64-sample, k=0..13 physical profile. */
object EmitRiceRawBlockOptionCostAnalyzerUInt16B64K13 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RiceRawBlockOptionCostAnalyzer(
      sampleBits = 16,
      maxBlockSamples = 64,
      maxSplitK = 13,
      optionIdBits = 4
    ),
    Array(
      "--target-dir",
      "build/rice_raw_block_option_cost_analyzer_uint16_b64_k13"
    )
  )
}
