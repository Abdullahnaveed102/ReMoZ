/*
 * ReMoZ | alp | AlpFp32RowGroupSelector
 *
 * - Input: in (AlpFp32SelectionSample).
 * - Output: out (AlpFp32RowGroupSelection).
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.{Decoupled, Enum, PriorityEncoder, Reverse}

/** One active member of ALP's fixed 32-value row-group sample. */
final class AlpFp32SelectionSample extends Bundle {
  val storedBits = UInt(32.W)
  val frameStart = Bool()
  val frameEnd = Bool()
  val isValid = Bool()
}

/**
  * Selected state for one FP32 ALP row group.
  *
  * schemeRd=false selects decimal ALP and makes factor/exponent authoritative.
  * schemeRd=true selects ALP-RD and makes the cut widths and active dictionary
  * authoritative. Every inactive field is canonical zero.
  */
final class AlpFp32RowGroupSelection extends Bundle {
  val schemeRd = Bool()
  val factor = UInt(4.W)
  val exponent = UInt(4.W)
  val rightBitWidth = UInt(6.W)
  val leftBitWidth = UInt(2.W)
  val dictionarySize = UInt(4.W)
  val dictionary = Vec(8, UInt(16.W))
  val sampledValues = UInt(6.W)
  val isValid = Bool()
}

/**
  * Timing-oriented selector for the pinned upstream ALP FP32 row-group probe.
  *
  * The controller accepts exactly 32 framed stored-pattern samples. It checks
  * all 65 legal (exponent,factor) pairs in upstream order through the exact
  * [[AlpFp32DecimalEncoder]], including the 48-bit exception penalty and
  * signed-int32 frame-of-reference width. When the best decimal cost reaches
  * upstream's 22*32-bit threshold it evaluates all 16 ALP-RD cuts, builds
  * per-cut frequencies, and selects the eight most frequent left parts with
  * the project stream's deterministic value tie-break.
  *
  * Work is intentionally serialized: the selector is a once-per-row-group
  * control path, while the later selected data path can remain streaming. This
  * avoids a wide combinational candidate search and retains output state under
  * arbitrary backpressure.
  */
class AlpFp32RowGroupSelector(
    val usePipelinedArithmetic: Boolean = false,
    val usePipelinedAddSubtract: Boolean = false) extends Module {
  private val sampleCount = 32
  private val candidatePairs = (
    for {
      exponent <- 10 to 0 by -1
      factor <- math.min(exponent, 9) to 0 by -1
    } yield (exponent, factor)
  ).toVector
  require(candidatePairs.size == 65)

  private val states = Enum(16)
  private val collect = states(0)
  private val candidateInit = states(1)
  private val candidateRead = states(2)
  private val candidateSend = states(3)
  private val candidateWait = states(4)
  private val candidateCost = states(5)
  private val candidateChoose = states(6)
  private val candidateFinish = states(7)
  private val rdClear = states(8)
  private val rdSampleStart = states(9)
  private val rdScan = states(10)
  private val rdInsert = states(11)
  private val rdRankInit = states(12)
  private val rdRankScan = states(13)
  private val rdEvaluate = states(14)
  private val result = states(15)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new AlpFp32SelectionSample))
    val out = Decoupled(new AlpFp32RowGroupSelection)
  })

  private val decimal =
    Module(new AlpFp32DecimalEncoder(
      usePipelinedArithmetic,
      usePipelinedAddSubtract))
  private val samples = Reg(Vec(sampleCount, UInt(32.W)))
  private val stateReg = RegInit(collect)
  private val collectIndexReg = RegInit(0.U(5.W))
  private val sampleIndexReg = RegInit(0.U(5.W))
  private val candidateIndexReg = RegInit(0.U(7.W))
  private val candidateSampleReg = Reg(UInt(32.W))
  private val nonExceptionCountReg = RegInit(0.U(6.W))
  private val exceptionCountReg = RegInit(0.U(6.W))
  private val minimumReg = Reg(UInt(32.W))
  private val maximumReg = Reg(UInt(32.W))
  private val bestDecimalCostReg = RegInit(2560.U(12.W))
  private val bestFactorReg = RegInit(0.U(4.W))
  private val bestExponentReg = RegInit(0.U(4.W))
  private val evaluatedCostReg = Reg(UInt(12.W))
  private val evaluatedEligibleReg = RegInit(false.B)

  private val cutReg = RegInit(1.U(5.W))
  private val clearIndexReg = RegInit(0.U(5.W))
  private val scanIndexReg = RegInit(0.U(5.W))
  private val pendingKeyReg = Reg(UInt(16.W))
  private val uniqueCountReg = RegInit(0.U(6.W))
  private val uniqueKeysReg = Reg(Vec(sampleCount, UInt(16.W)))
  private val frequenciesReg = Reg(Vec(sampleCount, UInt(6.W)))
  private val selectedMaskReg = RegInit(0.U(sampleCount.W))
  private val rankIndexReg = RegInit(0.U(4.W))
  private val rankBestValidReg = RegInit(false.B)
  private val rankBestFrequencyReg = Reg(UInt(6.W))
  private val rankBestKeyReg = Reg(UInt(16.W))
  private val rankBestIndexReg = Reg(UInt(5.W))
  private val topFrequencySumReg = RegInit(0.U(6.W))
  private val currentDictionaryReg = Reg(Vec(8, UInt(16.W)))
  private val bestRdCostReg = RegInit(127.U(7.W))
  private val bestRightWidthReg = RegInit(0.U(6.W))
  private val bestLeftWidthReg = RegInit(0.U(2.W))
  private val bestDictionarySizeReg = RegInit(0.U(4.W))
  private val bestDictionaryReg = Reg(Vec(8, UInt(16.W)))
  private val resultReg = Reg(new AlpFp32RowGroupSelection)

  private val candidateFactors =
    VecInit(candidatePairs.map(_._2.U(4.W)))
  private val candidateExponents =
    VecInit(candidatePairs.map(_._1.U(4.W)))

  io.in.ready := stateReg === collect
  io.out.valid := stateReg === result
  io.out.bits := resultReg

  decimal.io.in.valid := stateReg === candidateSend
  decimal.io.in.bits.storedBits := candidateSampleReg
  decimal.io.in.bits.factor := candidateFactors(candidateIndexReg)
  decimal.io.in.bits.exponent := candidateExponents(candidateIndexReg)
  decimal.io.in.bits.isValid := true.B
  decimal.io.out.ready := stateReg === candidateWait

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.factor := 0.U
    resultReg.exponent := 0.U
    resultReg.rightBitWidth := 0.U
    resultReg.leftBitWidth := 0.U
    resultReg.dictionarySize := 0.U
    resultReg.sampledValues := 0.U
    resultReg.isValid := false.B
    for (index <- 0 until 8) {
      resultReg.dictionary(index) := 0.U
    }
  }

  private def publishDecimal(factor: UInt, exponent: UInt): Unit = {
    resultReg.schemeRd := false.B
    resultReg.factor := factor
    resultReg.exponent := exponent
    resultReg.rightBitWidth := 0.U
    resultReg.leftBitWidth := 0.U
    resultReg.dictionarySize := 0.U
    resultReg.sampledValues := sampleCount.U
    resultReg.isValid := true.B
    for (index <- 0 until 8) {
      resultReg.dictionary(index) := 0.U
    }
    stateReg := result
  }

  private def beginRdSearch(): Unit = {
    cutReg := 1.U
    clearIndexReg := 0.U
    uniqueCountReg := 0.U
    bestRdCostReg := 127.U
    bestRightWidthReg := 0.U
    bestLeftWidthReg := 0.U
    bestDictionarySizeReg := 0.U
    for (index <- 0 until 8) {
      bestDictionaryReg(index) := 0.U
    }
    stateReg := rdClear
  }

  private def advanceRdSample(): Unit = {
    when(sampleIndexReg === (sampleCount - 1).U) {
      rankIndexReg := 0.U
      selectedMaskReg := 0.U
      topFrequencySumReg := 0.U
      stateReg := rdRankInit
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
      stateReg := rdSampleStart
    }
  }

  when(io.in.fire) {
    val markerValid =
      io.in.bits.isValid &&
        io.in.bits.frameStart === (collectIndexReg === 0.U) &&
        io.in.bits.frameEnd === (collectIndexReg === (sampleCount - 1).U)
    when(!markerValid) {
      clearResult()
      collectIndexReg := 0.U
      stateReg := result
    }.otherwise {
      samples(collectIndexReg) := io.in.bits.storedBits
      when(collectIndexReg === (sampleCount - 1).U) {
        collectIndexReg := 0.U
        candidateIndexReg := 0.U
        bestDecimalCostReg := 2560.U
        bestFactorReg := 0.U
        bestExponentReg := 0.U
        stateReg := candidateInit
      }.otherwise {
        collectIndexReg := collectIndexReg + 1.U
      }
    }
  }

  when(stateReg === candidateInit) {
    sampleIndexReg := 0.U
    nonExceptionCountReg := 0.U
    exceptionCountReg := 0.U
    minimumReg := 0.U
    maximumReg := 0.U
    stateReg := candidateRead
  }
  when(stateReg === candidateRead) {
    // Register the dynamic sample-array read before the arithmetic service.
    // This prevents the sample index and 32:1 read mux from entering the
    // candidate-result accumulation path in the same physical cycle.
    candidateSampleReg := samples(sampleIndexReg)
    stateReg := candidateSend
  }
  when(stateReg === candidateSend && decimal.io.in.fire) {
    stateReg := candidateWait
  }
  when(stateReg === candidateWait && decimal.io.out.fire) {
    assert(decimal.io.out.bits.isValid,
      "legal ALP selector candidates must produce a valid arithmetic result")
    val nonException = !decimal.io.out.bits.isException
    val encoded = decimal.io.out.bits.encodedBits
    nonExceptionCountReg :=
      nonExceptionCountReg + nonException.asUInt
    exceptionCountReg :=
      exceptionCountReg + decimal.io.out.bits.isException.asUInt
    when(nonException) {
      minimumReg := Mux(
        nonExceptionCountReg === 0.U ||
          encoded.asSInt < minimumReg.asSInt,
        encoded,
        minimumReg)
      maximumReg := Mux(
        nonExceptionCountReg === 0.U ||
          encoded.asSInt > maximumReg.asSInt,
        encoded,
        maximumReg)
    }

    when(sampleIndexReg === (sampleCount - 1).U) {
      stateReg := candidateCost
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
      stateReg := candidateRead
    }
  }

  // Cost arithmetic is registered separately from both the floating service
  // and the pair-selection decision. This once-per-candidate latency removes
  // a measured 14-level cost/threshold/state path without changing the search.
  when(stateReg === candidateCost) {
    val range = (maximumReg - minimumReg)(31, 0)
    val width = Mux(
      range === 0.U,
      0.U(6.W),
      32.U(6.W) - PriorityEncoder(Reverse(range)))
    evaluatedCostReg :=
      (width << 5) + (exceptionCountReg * 48.U)
    evaluatedEligibleReg := nonExceptionCountReg >= 2.U
    stateReg := candidateChoose
  }

  when(stateReg === candidateChoose) {
    val wins =
      evaluatedEligibleReg &&
        evaluatedCostReg < bestDecimalCostReg
    when(wins) {
      bestDecimalCostReg := evaluatedCostReg
      bestFactorReg := candidateFactors(candidateIndexReg)
      bestExponentReg := candidateExponents(candidateIndexReg)
    }
    when(candidateIndexReg === (candidatePairs.size - 1).U) {
      stateReg := candidateFinish
    }.otherwise {
      candidateIndexReg := candidateIndexReg + 1.U
      stateReg := candidateInit
    }
  }

  when(stateReg === candidateFinish) {
    when(bestDecimalCostReg < (22 * sampleCount).U) {
      publishDecimal(bestFactorReg, bestExponentReg)
    }.otherwise {
      beginRdSearch()
    }
  }

  when(stateReg === rdClear) {
    uniqueKeysReg(clearIndexReg) := 0.U
    frequenciesReg(clearIndexReg) := 0.U
    when(clearIndexReg < 8.U) {
      currentDictionaryReg(clearIndexReg) := 0.U
    }
    when(clearIndexReg === (sampleCount - 1).U) {
      clearIndexReg := 0.U
      sampleIndexReg := 0.U
      uniqueCountReg := 0.U
      stateReg := rdSampleStart
    }.otherwise {
      clearIndexReg := clearIndexReg + 1.U
    }
  }

  when(stateReg === rdSampleStart) {
    val shifted = samples(sampleIndexReg) >> (32.U - cutReg)
    pendingKeyReg := shifted(15, 0)
    scanIndexReg := 0.U
    when(uniqueCountReg === 0.U) {
      stateReg := rdInsert
    }.otherwise {
      stateReg := rdScan
    }
  }

  when(stateReg === rdScan) {
    when(uniqueKeysReg(scanIndexReg) === pendingKeyReg) {
      frequenciesReg(scanIndexReg) :=
        frequenciesReg(scanIndexReg) + 1.U
      advanceRdSample()
    }.elsewhen(scanIndexReg +& 1.U === uniqueCountReg) {
      stateReg := rdInsert
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(stateReg === rdInsert) {
    assert(uniqueCountReg < sampleCount.U,
      "the 32-value ALP probe cannot exceed 32 unique left parts")
    uniqueKeysReg(uniqueCountReg) := pendingKeyReg
    frequenciesReg(uniqueCountReg) := 1.U
    uniqueCountReg := uniqueCountReg + 1.U
    advanceRdSample()
  }

  private val dictionarySize =
    Mux(uniqueCountReg > 8.U, 8.U(4.W), uniqueCountReg(3, 0))

  when(stateReg === rdRankInit) {
    when(rankIndexReg === dictionarySize) {
      stateReg := rdEvaluate
    }.otherwise {
      scanIndexReg := 0.U
      rankBestValidReg := false.B
      rankBestFrequencyReg := 0.U
      rankBestKeyReg := 0.U
      rankBestIndexReg := 0.U
      stateReg := rdRankScan
    }
  }

  when(stateReg === rdRankScan) {
    val active =
      scanIndexReg < uniqueCountReg && !selectedMaskReg(scanIndexReg)
    val frequency = frequenciesReg(scanIndexReg)
    val key = uniqueKeysReg(scanIndexReg)
    val wins =
      active && (
        !rankBestValidReg ||
          frequency > rankBestFrequencyReg ||
          (frequency === rankBestFrequencyReg && key < rankBestKeyReg)
      )
    val selectedValid = rankBestValidReg || wins
    val selectedFrequency =
      Mux(wins, frequency, rankBestFrequencyReg)
    val selectedKey = Mux(wins, key, rankBestKeyReg)
    val selectedIndex = Mux(wins, scanIndexReg, rankBestIndexReg)

    when(scanIndexReg === (sampleCount - 1).U) {
      assert(selectedValid,
        "each ALP-RD dictionary rank must select one active unique value")
      currentDictionaryReg(rankIndexReg) := selectedKey
      selectedMaskReg :=
        selectedMaskReg | (1.U(sampleCount.W) << selectedIndex)
      topFrequencySumReg :=
        topFrequencySumReg + selectedFrequency
      rankIndexReg := rankIndexReg + 1.U
      stateReg := rdRankInit
    }.otherwise {
      when(wins) {
        rankBestValidReg := true.B
        rankBestFrequencyReg := frequency
        rankBestKeyReg := key
        rankBestIndexReg := scanIndexReg
      }
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(stateReg === rdEvaluate) {
    val rightWidth = 32.U(6.W) - cutReg
    val leftWidth = Mux(
      dictionarySize <= 2.U,
      1.U(2.W),
      Mux(dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
    val exceptionCount = sampleCount.U(6.W) - topFrequencySumReg
    val cost = Wire(UInt(7.W))
    cost := rightWidth + leftWidth + exceptionCount
    val wins = cost < bestRdCostReg
    val selectedRight =
      Mux(wins, rightWidth, bestRightWidthReg)
    val selectedLeft =
      Mux(wins, leftWidth, bestLeftWidthReg)
    val selectedSize =
      Mux(wins, dictionarySize, bestDictionarySizeReg)

    when(wins) {
      bestRdCostReg := cost
      bestRightWidthReg := rightWidth
      bestLeftWidthReg := leftWidth
      bestDictionarySizeReg := dictionarySize
      for (index <- 0 until 8) {
        bestDictionaryReg(index) := currentDictionaryReg(index)
      }
    }

    when(cutReg === 16.U) {
      resultReg.schemeRd := true.B
      resultReg.factor := 0.U
      resultReg.exponent := 0.U
      resultReg.rightBitWidth := selectedRight
      resultReg.leftBitWidth := selectedLeft
      resultReg.dictionarySize := selectedSize
      resultReg.sampledValues := sampleCount.U
      resultReg.isValid := true.B
      for (index <- 0 until 8) {
        resultReg.dictionary(index) :=
          Mux(wins, currentDictionaryReg(index), bestDictionaryReg(index))
      }
      stateReg := result
    }.otherwise {
      cutReg := cutReg + 1.U
      clearIndexReg := 0.U
      selectedMaskReg := 0.U
      topFrequencySumReg := 0.U
      rankIndexReg := 0.U
      stateReg := rdClear
    }
  }

  when(stateReg === result && io.out.ready) {
    stateReg := collect
  }
}

object EmitAlpFp32RowGroupSelector extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32RowGroupSelector,
    Array("--target-dir", "build/alp_fp32_row_group_selector"))
}
