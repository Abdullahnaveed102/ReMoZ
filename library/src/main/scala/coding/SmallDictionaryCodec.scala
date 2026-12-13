/*
 * ReMoZ | coding | SmallDictionaryDecoder, SmallDictionaryEncoder
 *
 * Compile-time shape of a small exact dictionary-code pair.
 * - Definitions: SmallDictionaryCodecParameters, SmallDictionaryEncodeRequest,
 *   SmallDictionaryEncoded.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util.{Decoupled, PriorityEncoder, log2Ceil}

/** Compile-time shape of a small exact dictionary-code pair. */
final case class SmallDictionaryCodecParameters(
    keyWidth: Int,
    maximumEntries: Int
) {
  require(keyWidth > 0, "dictionary key width must be positive")
  require(maximumEntries >= 2,
    "small dictionary must admit at least two entries")
  val indexWidth: Int = math.max(1, log2Ceil(maximumEntries))
  val countWidth: Int = math.max(1, log2Ceil(maximumEntries + 1))
}

/** Original key and complete bounded dictionary for one atomic lookup. */
final class SmallDictionaryEncodeRequest(
    parameters: SmallDictionaryCodecParameters
) extends Bundle {
  val key = UInt(parameters.keyWidth.W)
  val dictionary = Vec(
    parameters.maximumEntries, UInt(parameters.keyWidth.W))
  val entryCount = UInt(parameters.countWidth.W)
  val isValid = Bool()
}

/**
  * Dictionary code plus explicit miss side value.
  *
  * The miss code is entryCount truncated to indexWidth bits. The explicit
  * isException flag makes full-dictionary wraparound unambiguous.
  */
final class SmallDictionaryEncoded(
    parameters: SmallDictionaryCodecParameters
) extends Bundle {
  val dictionaryIndex = UInt(parameters.indexWidth.W)
  val isException = Bool()
  val exceptionKey = UInt(parameters.keyWidth.W)
  val dictionary = Vec(
    parameters.maximumEntries, UInt(parameters.keyWidth.W))
  val entryCount = UInt(parameters.countWidth.W)
  val isValid = Bool()
}

/**
  * Generic exact small-dictionary encoder.
  *
  * Active dictionary entries must be unique and every unused slot must be
  * canonical zero. A hit produces its lowest matching index and no side value;
  * a miss produces the bounded sentinel plus the original key as an exception.
  * Invalid dictionaries or requests produce one all-zero invalid record.
  */
class SmallDictionaryEncoder(
    val parameters: SmallDictionaryCodecParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SmallDictionaryEncodeRequest(parameters)))
    val out = Decoupled(new SmallDictionaryEncoded(parameters))
  })

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new SmallDictionaryEncoded(parameters))
  private val advance = !resultValidReg || io.out.ready

  private val countLegal =
    io.in.bits.entryCount >= 1.U &&
      io.in.bits.entryCount <= parameters.maximumEntries.U
  private val active = VecInit((0 until parameters.maximumEntries).map(
    index => index.U < io.in.bits.entryCount))
  private val unusedZero = VecInit(
    (0 until parameters.maximumEntries).map { index =>
      active(index) || io.in.bits.dictionary(index) === 0.U
    }).asUInt.andR
  private val unique = VecInit(
    (0 until parameters.maximumEntries).flatMap { left =>
      ((left + 1) until parameters.maximumEntries).map { right =>
        !active(left) || !active(right) ||
          io.in.bits.dictionary(left) =/= io.in.bits.dictionary(right)
      }
    }).asUInt.andR
  private val configurationValid = countLegal && unusedZero && unique
  private val matches = VecInit(
    (0 until parameters.maximumEntries).map { index =>
      active(index) && io.in.bits.dictionary(index) === io.in.bits.key
    })
  private val hit = matches.asUInt.orR
  private val hitIndex = PriorityEncoder(matches.asUInt)
  private val missIndex =
    io.in.bits.entryCount(parameters.indexWidth - 1, 0)
  private val logicalValid = io.in.bits.isValid && configurationValid

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.dictionaryIndex := Mux(
        logicalValid, Mux(hit, hitIndex, missIndex), 0.U)
      resultReg.isException := logicalValid && !hit
      resultReg.exceptionKey := Mux(
        logicalValid && !hit, io.in.bits.key, 0.U)
      resultReg.entryCount := Mux(
        logicalValid, io.in.bits.entryCount, 0.U)
      resultReg.isValid := logicalValid
      for (index <- 0 until parameters.maximumEntries) {
        resultReg.dictionary(index) := Mux(
          logicalValid, io.in.bits.dictionary(index), 0.U)
      }
    }
  }
}

/**
  * Exact reciprocal decoder for SmallDictionaryEncoder.
  *
  * Hit records select the indexed active entry. Exception records require the
  * canonical truncated entry-count sentinel and a side key absent from every
  * active entry. Any malformed record becomes an all-zero invalid request.
  */
class SmallDictionaryDecoder(
    val parameters: SmallDictionaryCodecParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SmallDictionaryEncoded(parameters)))
    val out = Decoupled(new SmallDictionaryEncodeRequest(parameters))
  })

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new SmallDictionaryEncodeRequest(parameters))
  private val advance = !resultValidReg || io.out.ready

  private val countLegal =
    io.in.bits.entryCount >= 1.U &&
      io.in.bits.entryCount <= parameters.maximumEntries.U
  private val active = VecInit((0 until parameters.maximumEntries).map(
    index => index.U < io.in.bits.entryCount))
  private val unusedZero = VecInit(
    (0 until parameters.maximumEntries).map { index =>
      active(index) || io.in.bits.dictionary(index) === 0.U
    }).asUInt.andR
  private val unique = VecInit(
    (0 until parameters.maximumEntries).flatMap { left =>
      ((left + 1) until parameters.maximumEntries).map { right =>
        !active(left) || !active(right) ||
          io.in.bits.dictionary(left) =/= io.in.bits.dictionary(right)
      }
    }).asUInt.andR
  private val exceptionDuplicatesEntry = VecInit(
    (0 until parameters.maximumEntries).map { index =>
      active(index) &&
        io.in.bits.dictionary(index) === io.in.bits.exceptionKey
    }).asUInt.orR
  private val missIndex =
    io.in.bits.entryCount(parameters.indexWidth - 1, 0)
  private val hitRecordValid =
    !io.in.bits.isException &&
      io.in.bits.dictionaryIndex < io.in.bits.entryCount &&
      io.in.bits.exceptionKey === 0.U
  private val exceptionRecordValid =
    io.in.bits.isException &&
      io.in.bits.dictionaryIndex === missIndex &&
      !exceptionDuplicatesEntry
  private val recordValid =
    io.in.bits.isValid && countLegal && unusedZero && unique &&
      (hitRecordValid || exceptionRecordValid)
  private val decodedKey = Mux(
    io.in.bits.isException,
    io.in.bits.exceptionKey,
    io.in.bits.dictionary(io.in.bits.dictionaryIndex))

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.key := Mux(recordValid, decodedKey, 0.U)
      resultReg.entryCount := Mux(
        recordValid, io.in.bits.entryCount, 0.U)
      resultReg.isValid := recordValid
      for (index <- 0 until parameters.maximumEntries) {
        resultReg.dictionary(index) := Mux(
          recordValid, io.in.bits.dictionary(index), 0.U)
      }
    }
  }
}

/** ALP-RD uses sixteen-bit left parts and at most eight entries. */
object AlpRdSmallDictionaryParameters {
  val binary32: SmallDictionaryCodecParameters =
    SmallDictionaryCodecParameters(keyWidth = 16, maximumEntries = 8)
}

object EmitAlpRdSmallDictionaryEncoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SmallDictionaryEncoder(AlpRdSmallDictionaryParameters.binary32),
    Array("--target-dir", "build/alp_rd_small_dictionary_encoder"))
}

object EmitAlpRdSmallDictionaryDecoder extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SmallDictionaryDecoder(AlpRdSmallDictionaryParameters.binary32),
    Array("--target-dir", "build/alp_rd_small_dictionary_decoder"))
}
