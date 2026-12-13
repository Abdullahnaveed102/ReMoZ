/*
 * ReMoZ | alp | AlpFp32SelectedValueCodec
 *
 * One scheme-normalized ALP value.
 * - Definitions: AlpFp32SelectedValue, AlpFp32RecoveredValue,
 *   AlpFp32SelectedValueEncoder.
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.{Decoupled, Enum, PriorityEncoder}
import modularhwcomp.adapters.{
  AlpRdStoredWordCutParameters,
  BoundedStoredWordCutJoiner,
  BoundedStoredWordCutSplitter
}
import modularhwcomp.coding.{
  AlpRdSmallDictionaryParameters,
  SmallDictionaryDecoder,
  SmallDictionaryEncoder
}

/**
  * One scheme-normalized ALP value.
  *
  * Decimal records carry encodedBits and, only for exceptions, the exact
  * original FP32 pattern in sideBits. ALP-RD records carry rightBits plus a
  * dictionary index and, only on a miss, the exact left part in sideBits.
  * The selected row-group configuration is frame-scoped and is not repeated.
  */
final class AlpFp32SelectedValue extends Bundle {
  val schemeRd = Bool()
  val encodedBits = UInt(32.W)
  val rightBits = UInt(31.W)
  val dictionaryIndex = UInt(3.W)
  val needsSide = Bool()
  val sideBits = UInt(32.W)
  val frameStart = Bool()
  val frameEnd = Bool()
  val isValid = Bool()
}

/** Exact stored-pattern result produced by the selected-value inverse. */
final class AlpFp32RecoveredValue extends Bundle {
  val storedBits = UInt(32.W)
  val frameStart = Bool()
  val frameEnd = Bool()
  val isValid = Bool()
}

/** Shared structural checks for a selector-produced row-group state. */
private[alp] object AlpFp32SelectionValidation {
  def apply(selection: AlpFp32RowGroupSelection): Bool = {
    val dictionaryActive = VecInit((0 until 8).map(
      index => index.U < selection.dictionarySize))
    val unusedZero = VecInit((0 until 8).map { index =>
      dictionaryActive(index) || selection.dictionary(index) === 0.U
    }).asUInt.andR
    val unique = VecInit((0 until 8).flatMap { left =>
      ((left + 1) until 8).map { right =>
        !dictionaryActive(left) ||
          !dictionaryActive(right) ||
          selection.dictionary(left) =/= selection.dictionary(right)
      }
    }).asUInt.andR
    val expectedLeftWidth = Mux(
      selection.dictionarySize <= 2.U,
      1.U(2.W),
      Mux(selection.dictionarySize <= 4.U, 2.U(2.W), 3.U(2.W)))
    val decimal =
      !selection.schemeRd &&
        selection.factor <= 9.U &&
        selection.exponent <= 10.U &&
        selection.factor <= selection.exponent &&
        selection.rightBitWidth === 0.U &&
        selection.leftBitWidth === 0.U &&
        selection.dictionarySize === 0.U &&
        selection.dictionary.asUInt === 0.U
    val rd =
      selection.schemeRd &&
        selection.factor === 0.U &&
        selection.exponent === 0.U &&
        selection.rightBitWidth >= 16.U &&
        selection.rightBitWidth <= 31.U &&
        selection.dictionarySize >= 1.U &&
        selection.dictionarySize <= 8.U &&
        selection.leftBitWidth === expectedLeftWidth &&
        unusedZero && unique &&
        VecInit((0 until 8).map { index =>
          !dictionaryActive(index) ||
            (selection.dictionary(index) >>
              (32.U - selection.rightBitWidth)) === 0.U
        }).asUInt.andR
    selection.isValid &&
      selection.sampledValues === 32.U &&
      (decimal || rd)
  }
}

/**
  * ALP scheme adapter for one configured row-group stream.
  *
  * Decimal inputs use the exact family arithmetic and expose raw-pattern
  * exceptions. ALP-RD inputs compose the generic bounded stored-word splitter
  * and small-dictionary encoder. This module does not choose parameters,
  * replace decimal exceptions, compute per-vector FOR metadata, or serialize
  * bytes; those are the responsibilities of the enclosing vector controller.
  */
class AlpFp32SelectedValueEncoder(
    val usePipelinedArithmetic: Boolean = false,
    val usePipelinedAddSubtract: Boolean = false,
    val useFusedRdBoundary: Boolean = false,
    val useStreamedRdBoundary: Boolean = false) extends Module {
  require(!(useFusedRdBoundary && useStreamedRdBoundary),
    "fused and streamed RD schedules are separate alternatives")
  private val states = Enum(6)
  private val idle = states(0)
  private val decimalSend = states(1)
  private val decimalWait = states(2)
  private val splitSend = states(3)
  private val splitWait = states(4)
  private val dictionaryWait = states(5)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32RowGroupSelection))
    val cfgError = Output(Bool())
    val in = Flipped(Decoupled(new AlpFp32SelectionSample))
    val out = Decoupled(new AlpFp32SelectedValue)
  })

  private val decimal =
    Module(new AlpFp32DecimalEncoder(
      usePipelinedArithmetic,
      usePipelinedAddSubtract))
  private val splitter = if (useFusedRdBoundary) None else Some(
    Module(new BoundedStoredWordCutSplitter(AlpRdStoredWordCutParameters.binary32)))
  private val dictionary = if (useFusedRdBoundary) None else Some(
    Module(new SmallDictionaryEncoder(AlpRdSmallDictionaryParameters.binary32)))

  private val stateReg = RegInit(idle)
  private val configuredReg = RegInit(false.B)
  private val expectStartReg = RegInit(true.B)
  private val clearConfigAfterResultReg = RegInit(false.B)
  private val configReg = Reg(new AlpFp32RowGroupSelection)
  private val inputReg = Reg(new AlpFp32SelectionSample)
  private val rightBitsReg = Reg(UInt(31.W))
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new AlpFp32SelectedValue)

  io.cfg.ready :=
    stateReg === idle && !configuredReg && !resultValidReg
  io.cfgError := false.B
  io.in.ready :=
    stateReg === idle && configuredReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  decimal.io.in.valid := stateReg === decimalSend
  decimal.io.in.bits.storedBits := inputReg.storedBits
  decimal.io.in.bits.factor := configReg.factor
  decimal.io.in.bits.exponent := configReg.exponent
  decimal.io.in.bits.isValid := true.B
  decimal.io.out.ready := stateReg === decimalWait

  if (!useFusedRdBoundary) {
    val split = splitter.get
    val dict = dictionary.get
    split.io.in.valid := stateReg === splitSend
    split.io.in.bits.storedBits := inputReg.storedBits
    split.io.in.bits.rightWidth := configReg.rightBitWidth
    split.io.in.bits.isValid := true.B
    dict.io.in.valid := stateReg === splitWait && split.io.out.valid
    dict.io.in.bits.key := split.io.out.bits.leftBits
    dict.io.in.bits.entryCount := configReg.dictionarySize
    dict.io.in.bits.isValid := split.io.out.bits.isValid
    for (index <- 0 until 8) {
      dict.io.in.bits.dictionary(index) := configReg.dictionary(index)
    }
    dict.io.out.ready := stateReg === dictionaryWait
    split.io.out.ready := stateReg === splitWait && dict.io.in.ready
  }

  private def clearResult(): Unit = {
    resultReg.schemeRd := false.B
    resultReg.encodedBits := 0.U
    resultReg.rightBits := 0.U
    resultReg.dictionaryIndex := 0.U
    resultReg.needsSide := false.B
    resultReg.sideBits := 0.U
    resultReg.frameStart := false.B
    resultReg.frameEnd := false.B
    resultReg.isValid := false.B
  }

  when(io.cfg.fire) {
    when(AlpFp32SelectionValidation(io.cfg.bits)) {
      configReg := io.cfg.bits
      configuredReg := true.B
      expectStartReg := true.B
    }.otherwise {
      configuredReg := false.B
      io.cfgError := true.B
    }
  }

  private val legacyInputFire = if (useStreamedRdBoundary)
    io.in.fire && !configReg.schemeRd else io.in.fire
  when(legacyInputFire) {
    val legal =
      io.in.bits.isValid &&
        io.in.bits.frameStart === expectStartReg
    inputReg := io.in.bits
    clearConfigAfterResultReg := io.in.bits.frameEnd || !legal
    when(legal) {
      expectStartReg := io.in.bits.frameEnd
      if (useFusedRdBoundary) {
        // A specialization of ONLY the stored-bit cut/dictionary boundary.
        // Configuration was validated once, so the dynamic cut and active
        // dictionary have the same domain as the reusable two-actor path.
        val left = (io.in.bits.storedBits >> configReg.rightBitWidth)(15, 0)
        val mask = ((1.U(33.W) << configReg.rightBitWidth) - 1.U)(31, 0)
        val matches = VecInit((0 until 8).map(index =>
          index.U < configReg.dictionarySize && configReg.dictionary(index) === left))
        val hit = matches.asUInt.orR
        when(configReg.schemeRd) {
          clearResult()
          resultReg.schemeRd := true.B
          resultReg.rightBits := (io.in.bits.storedBits & mask)(30, 0)
          resultReg.dictionaryIndex := Mux(hit, PriorityEncoder(matches.asUInt),
            configReg.dictionarySize(2, 0))
          resultReg.needsSide := !hit
          resultReg.sideBits := Mux(hit, 0.U, left)
          resultReg.frameStart := io.in.bits.frameStart
          resultReg.frameEnd := io.in.bits.frameEnd
          resultReg.isValid := true.B
          resultValidReg := true.B
          stateReg := idle
        }.otherwise {
          stateReg := decimalSend
        }
      } else {
        stateReg := Mux(configReg.schemeRd, splitSend, decimalSend)
      }
    }.otherwise {
      clearResult()
      configuredReg := false.B
      expectStartReg := true.B
      resultValidReg := true.B
    }
  }

  when(stateReg === decimalSend && decimal.io.in.fire) {
    stateReg := decimalWait
  }
  when(stateReg === decimalWait && decimal.io.out.fire) {
    clearResult()
    resultReg.schemeRd := false.B
    resultReg.encodedBits :=
      Mux(decimal.io.out.bits.isException, 0.U,
        decimal.io.out.bits.encodedBits)
    resultReg.needsSide := decimal.io.out.bits.isException
    resultReg.sideBits :=
      Mux(decimal.io.out.bits.isException,
        decimal.io.out.bits.originalBits, 0.U)
    resultReg.frameStart := inputReg.frameStart
    resultReg.frameEnd := inputReg.frameEnd
    resultReg.isValid := decimal.io.out.bits.isValid
    resultValidReg := true.B
    stateReg := idle
  }

  if (!useFusedRdBoundary) {
    val split = splitter.get
    val dict = dictionary.get
    when(stateReg === splitSend && split.io.in.fire) {
      stateReg := splitWait
    }
    when(stateReg === splitWait && split.io.out.fire) {
      rightBitsReg := split.io.out.bits.rightBits
      stateReg := dictionaryWait
    }
    when(stateReg === dictionaryWait && dict.io.out.fire) {
      clearResult()
      resultReg.schemeRd := true.B
      resultReg.rightBits := rightBitsReg
      resultReg.dictionaryIndex := dict.io.out.bits.dictionaryIndex
      resultReg.needsSide := dict.io.out.bits.isException
      resultReg.sideBits := Mux(dict.io.out.bits.isException,
        dict.io.out.bits.exceptionKey, 0.U)
      resultReg.frameStart := inputReg.frameStart
      resultReg.frameEnd := inputReg.frameEnd
      resultReg.isValid := dict.io.out.bits.isValid
      resultValidReg := true.B
      stateReg := idle
    }
  }

  private val legacyOutputFire = if (useStreamedRdBoundary)
    io.out.fire && !configReg.schemeRd else io.out.fire
  when(legacyOutputFire) {
    resultValidReg := false.B
    when(clearConfigAfterResultReg) {
      configuredReg := false.B
      expectStartReg := true.B
    }
  }

  if (useStreamedRdBoundary) {
    // Framing advances on exactly the same handshakes as its stored word.
    // Each public child keeps its existing elastic result register. A final
    // or invalid token closes input until that token has retired at the output.
    val split = splitter.get
    val dict = dictionary.get
    val closingReg = RegInit(false.B)
    val firstStart = Reg(Bool())
    val firstEnd = Reg(Bool())
    val firstTerminal = Reg(Bool())
    val secondStart = Reg(Bool())
    val secondEnd = Reg(Bool())
    val secondTerminal = Reg(Bool())
    val secondRight = Reg(UInt(31.W))
    val rdActive = configuredReg && configReg.schemeRd
    val legal = io.in.bits.isValid && io.in.bits.frameStart === expectStartReg

    when(io.cfg.fire) { closingReg := false.B }
    when(configReg.schemeRd) {
      io.in.ready := rdActive && !closingReg && split.io.in.ready
      split.io.in.valid := rdActive && !closingReg && io.in.valid
      split.io.in.bits.storedBits := Mux(legal, io.in.bits.storedBits, 0.U)
      split.io.in.bits.rightWidth := configReg.rightBitWidth
      split.io.in.bits.isValid := legal
      dict.io.in.valid := split.io.out.valid
      dict.io.in.bits.key := split.io.out.bits.leftBits
      dict.io.in.bits.entryCount := configReg.dictionarySize
      dict.io.in.bits.isValid := split.io.out.bits.isValid
      split.io.out.ready := dict.io.in.ready
      dict.io.out.ready := io.out.ready
      io.out.valid := dict.io.out.valid
      io.out.bits.schemeRd := dict.io.out.bits.isValid
      io.out.bits.encodedBits := 0.U
      io.out.bits.rightBits := Mux(dict.io.out.bits.isValid, secondRight, 0.U)
      io.out.bits.dictionaryIndex := dict.io.out.bits.dictionaryIndex
      io.out.bits.needsSide := dict.io.out.bits.isException
      io.out.bits.sideBits := dict.io.out.bits.exceptionKey
      io.out.bits.frameStart := secondStart && dict.io.out.bits.isValid
      io.out.bits.frameEnd := secondEnd && dict.io.out.bits.isValid
      io.out.bits.isValid := dict.io.out.bits.isValid
    }
    when(rdActive && io.in.fire) {
      firstStart := io.in.bits.frameStart
      firstEnd := io.in.bits.frameEnd
      firstTerminal := io.in.bits.frameEnd || !legal
      expectStartReg := io.in.bits.frameEnd
      when(io.in.bits.frameEnd || !legal) { closingReg := true.B }
    }
    when(rdActive && dict.io.in.fire) {
      secondStart := firstStart
      secondEnd := firstEnd
      secondTerminal := firstTerminal
      secondRight := split.io.out.bits.rightBits
    }
    when(rdActive && io.out.fire && secondTerminal) {
      configuredReg := false.B
      expectStartReg := true.B
      closingReg := false.B
    }
  }
}

/**
  * Exact inverse of [[AlpFp32SelectedValueEncoder]] for a selected row group.
  *
  * Decimal side records restore the original pattern directly; ordinary
  * decimal records use the exact reconstructor. ALP-RD records compose the
  * reciprocal small-dictionary decoder and stored-word joiner.
  */
class AlpFp32SelectedValueDecoder(
    val useFusedRdBoundary: Boolean = false,
    val useStreamedRdBoundary: Boolean = false) extends Module {
  require(!(useFusedRdBoundary && useStreamedRdBoundary),
    "fused and streamed RD schedules are separate alternatives")
  private val states = Enum(6)
  private val idle = states(0)
  private val reconstructSend = states(1)
  private val reconstructWait = states(2)
  private val dictionarySend = states(3)
  private val dictionaryWait = states(4)
  private val joinWait = states(5)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32RowGroupSelection))
    val cfgError = Output(Bool())
    val in = Flipped(Decoupled(new AlpFp32SelectedValue))
    val out = Decoupled(new AlpFp32RecoveredValue)
  })

  private val reconstruct = Module(new AlpFp32DecimalReconstructor)
  private val dictionary = if (useFusedRdBoundary) None else Some(
    Module(new SmallDictionaryDecoder(AlpRdSmallDictionaryParameters.binary32)))
  private val joiner = if (useFusedRdBoundary) None else Some(
    Module(new BoundedStoredWordCutJoiner(AlpRdStoredWordCutParameters.binary32)))

  private val stateReg = RegInit(idle)
  private val configuredReg = RegInit(false.B)
  private val expectStartReg = RegInit(true.B)
  private val clearConfigAfterResultReg = RegInit(false.B)
  private val configReg = Reg(new AlpFp32RowGroupSelection)
  private val inputReg = Reg(new AlpFp32SelectedValue)
  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new AlpFp32RecoveredValue)

  io.cfg.ready :=
    stateReg === idle && !configuredReg && !resultValidReg
  io.cfgError := false.B
  io.in.ready :=
    stateReg === idle && configuredReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  reconstruct.io.in.valid := stateReg === reconstructSend
  reconstruct.io.in.bits.encodedBits := inputReg.encodedBits
  reconstruct.io.in.bits.factor := configReg.factor
  reconstruct.io.in.bits.exponent := configReg.exponent
  reconstruct.io.in.bits.isValid := true.B
  reconstruct.io.out.ready := stateReg === reconstructWait

  if (!useFusedRdBoundary) {
    val dict = dictionary.get
    val join = joiner.get
    dict.io.in.valid := stateReg === dictionarySend
    dict.io.in.bits.dictionaryIndex := inputReg.dictionaryIndex
    dict.io.in.bits.isException := inputReg.needsSide
    dict.io.in.bits.exceptionKey := inputReg.sideBits(15, 0)
    dict.io.in.bits.entryCount := configReg.dictionarySize
    dict.io.in.bits.isValid := true.B
    for (index <- 0 until 8) {
      dict.io.in.bits.dictionary(index) := configReg.dictionary(index)
    }
    join.io.in.valid := stateReg === dictionaryWait && dict.io.out.valid
    join.io.in.bits.leftBits := dict.io.out.bits.key
    join.io.in.bits.rightBits := inputReg.rightBits
    join.io.in.bits.rightWidth := configReg.rightBitWidth
    join.io.in.bits.isValid := dict.io.out.bits.isValid
    join.io.out.ready := stateReg === joinWait
    dict.io.out.ready := stateReg === dictionaryWait && join.io.in.ready
  }

  private def clearResult(): Unit = {
    resultReg.storedBits := 0.U
    resultReg.frameStart := false.B
    resultReg.frameEnd := false.B
    resultReg.isValid := false.B
  }

  private val rightCanonical =
    (io.in.bits.rightBits >> configReg.rightBitWidth) === 0.U
  private val decimalRecordCanonical =
    !io.in.bits.schemeRd &&
      io.in.bits.rightBits === 0.U &&
      io.in.bits.dictionaryIndex === 0.U &&
      Mux(
        io.in.bits.needsSide,
        io.in.bits.encodedBits === 0.U,
        io.in.bits.sideBits === 0.U)
  private val rdRecordCanonical =
    io.in.bits.schemeRd &&
      io.in.bits.encodedBits === 0.U &&
      rightCanonical &&
      Mux(
        io.in.bits.needsSide,
        io.in.bits.sideBits(31, 16) === 0.U,
        io.in.bits.sideBits === 0.U)

  when(io.cfg.fire) {
    when(AlpFp32SelectionValidation(io.cfg.bits)) {
      configReg := io.cfg.bits
      configuredReg := true.B
      expectStartReg := true.B
    }.otherwise {
      configuredReg := false.B
      io.cfgError := true.B
    }
  }

  private val legacyInputFire = if (useStreamedRdBoundary)
    io.in.fire && !configReg.schemeRd else io.in.fire
  when(legacyInputFire) {
    val shapeCanonical = Mux(
      configReg.schemeRd, rdRecordCanonical, decimalRecordCanonical)
    val legal =
      io.in.bits.isValid &&
        io.in.bits.schemeRd === configReg.schemeRd &&
        io.in.bits.frameStart === expectStartReg &&
        shapeCanonical
    inputReg := io.in.bits
    clearConfigAfterResultReg := io.in.bits.frameEnd || !legal
    when(!legal) {
      clearResult()
      configuredReg := false.B
      expectStartReg := true.B
      resultValidReg := true.B
    }.otherwise {
      expectStartReg := io.in.bits.frameEnd
      when(!configReg.schemeRd && io.in.bits.needsSide) {
        resultReg.storedBits := io.in.bits.sideBits
        resultReg.frameStart := io.in.bits.frameStart
        resultReg.frameEnd := io.in.bits.frameEnd
        resultReg.isValid := true.B
        resultValidReg := true.B
      }.elsewhen(configReg.schemeRd) {
        if (useFusedRdBoundary) {
          val side = io.in.bits.sideBits(15, 0)
          val duplicates = VecInit((0 until 8).map(index =>
            index.U < configReg.dictionarySize && configReg.dictionary(index) === side))
          val hitValid = io.in.bits.dictionaryIndex < configReg.dictionarySize
          val missValid = io.in.bits.dictionaryIndex === configReg.dictionarySize(2, 0) &&
            !duplicates.asUInt.orR
          val key = Mux(io.in.bits.needsSide, side,
            configReg.dictionary(io.in.bits.dictionaryIndex))
          val keyCanonical = (key >> (32.U - configReg.rightBitWidth)) === 0.U
          val recordValid = Mux(io.in.bits.needsSide, missValid, hitValid) && keyCanonical
          clearResult()
          resultReg.storedBits := Mux(recordValid,
            ((key << configReg.rightBitWidth) | io.in.bits.rightBits)(31, 0), 0.U)
          resultReg.frameStart := io.in.bits.frameStart
          resultReg.frameEnd := io.in.bits.frameEnd
          resultReg.isValid := recordValid
          resultValidReg := true.B
          stateReg := idle
        } else {
          stateReg := dictionarySend
        }
      }.otherwise {
        stateReg := reconstructSend
      }
    }
  }

  when(stateReg === reconstructSend && reconstruct.io.in.fire) {
    stateReg := reconstructWait
  }
  when(stateReg === reconstructWait && reconstruct.io.out.fire) {
    clearResult()
    resultReg.storedBits := reconstruct.io.out.bits.storedBits
    resultReg.frameStart := inputReg.frameStart
    resultReg.frameEnd := inputReg.frameEnd
    resultReg.isValid := reconstruct.io.out.bits.isValid
    resultValidReg := true.B
    stateReg := idle
  }

  if (!useFusedRdBoundary) {
    val dict = dictionary.get
    val join = joiner.get
    when(stateReg === dictionarySend && dict.io.in.fire) {
      stateReg := dictionaryWait
    }
    when(stateReg === dictionaryWait && dict.io.out.fire) {
      stateReg := joinWait
    }
    when(stateReg === joinWait && join.io.out.fire) {
      clearResult()
      resultReg.storedBits := join.io.out.bits.storedBits
      resultReg.frameStart := inputReg.frameStart
      resultReg.frameEnd := inputReg.frameEnd
      resultReg.isValid := join.io.out.bits.isValid
      resultValidReg := true.B
      stateReg := idle
    }
  }

  private val legacyOutputFire = if (useStreamedRdBoundary)
    io.out.fire && !configReg.schemeRd else io.out.fire
  when(legacyOutputFire) {
    resultValidReg := false.B
    when(clearConfigAfterResultReg) {
      configuredReg := false.B
      expectStartReg := true.B
    }
  }

  if (useStreamedRdBoundary) {
    val dict = dictionary.get
    val join = joiner.get
    val closingReg = RegInit(false.B)
    val firstStart = Reg(Bool())
    val firstEnd = Reg(Bool())
    val firstLegal = Reg(Bool())
    val firstTerminal = Reg(Bool())
    val firstRight = Reg(UInt(31.W))
    val secondStart = Reg(Bool())
    val secondEnd = Reg(Bool())
    val secondLegal = Reg(Bool())
    val secondTerminal = Reg(Bool())
    val rdActive = configuredReg && configReg.schemeRd
    val legal = io.in.bits.isValid && io.in.bits.schemeRd &&
      io.in.bits.frameStart === expectStartReg && rdRecordCanonical

    when(io.cfg.fire) { closingReg := false.B }
    when(configReg.schemeRd) {
      io.in.ready := rdActive && !closingReg && dict.io.in.ready
      dict.io.in.valid := rdActive && !closingReg && io.in.valid
      dict.io.in.bits.dictionaryIndex := io.in.bits.dictionaryIndex
      dict.io.in.bits.isException := io.in.bits.needsSide
      dict.io.in.bits.exceptionKey := io.in.bits.sideBits(15, 0)
      dict.io.in.bits.entryCount := configReg.dictionarySize
      dict.io.in.bits.isValid := legal
      join.io.in.valid := dict.io.out.valid
      join.io.in.bits.leftBits := dict.io.out.bits.key
      join.io.in.bits.rightBits := firstRight
      join.io.in.bits.rightWidth := configReg.rightBitWidth
      join.io.in.bits.isValid := dict.io.out.bits.isValid
      dict.io.out.ready := join.io.in.ready
      join.io.out.ready := io.out.ready
      io.out.valid := join.io.out.valid
      io.out.bits.storedBits := join.io.out.bits.storedBits
      io.out.bits.frameStart := secondStart && secondLegal
      io.out.bits.frameEnd := secondEnd && secondLegal
      io.out.bits.isValid := join.io.out.bits.isValid
    }
    when(rdActive && io.in.fire) {
      firstStart := io.in.bits.frameStart
      firstEnd := io.in.bits.frameEnd
      firstLegal := legal
      firstTerminal := io.in.bits.frameEnd || !legal
      firstRight := io.in.bits.rightBits
      expectStartReg := io.in.bits.frameEnd
      when(io.in.bits.frameEnd || !legal) { closingReg := true.B }
    }
    when(rdActive && join.io.in.fire) {
      secondStart := firstStart
      secondEnd := firstEnd
      secondLegal := firstLegal
      secondTerminal := firstTerminal
    }
    when(rdActive && io.out.fire && secondTerminal) {
      configuredReg := false.B
      expectStartReg := true.B
      closingReg := false.B
    }
  }
}

/**
  * Direct reciprocal composition used by tests and physical characterization.
  *
  * Configuration is accepted atomically by both directions; the encoded
  * scheme-normalized record remains internal. This graph demonstrates that the
  * family wrapper and its generic cut/dictionary children need no ad-hoc shim.
  */
class AlpFp32SelectedValueRoundTrip extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32RowGroupSelection))
    val cfgError = Output(Bool())
    val in = Flipped(Decoupled(new AlpFp32SelectionSample))
    val out = Decoupled(new AlpFp32RecoveredValue)
  })

  private val encoder = Module(new AlpFp32SelectedValueEncoder)
  private val decoder = Module(new AlpFp32SelectedValueDecoder)

  io.cfg.ready := encoder.io.cfg.ready && decoder.io.cfg.ready
  encoder.io.cfg.valid := io.cfg.valid && decoder.io.cfg.ready
  decoder.io.cfg.valid := io.cfg.valid && encoder.io.cfg.ready
  encoder.io.cfg.bits := io.cfg.bits
  decoder.io.cfg.bits := io.cfg.bits
  io.cfgError := encoder.io.cfgError || decoder.io.cfgError

  encoder.io.in <> io.in
  decoder.io.in <> encoder.io.out
  io.out <> decoder.io.out
}

object EmitAlpFp32SelectedValueEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32SelectedValueEncoder,
    Array("--target-dir", "build/alp_fp32_selected_value_encoder"))
}

object EmitAlpFp32SelectedValueDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32SelectedValueDecoder,
    Array("--target-dir", "build/alp_fp32_selected_value_decoder"))
}

object EmitAlpFp32SelectedValueRoundTrip extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32SelectedValueRoundTrip,
    Array("--target-dir", "build/alp_fp32_selected_value_round_trip"))
}
