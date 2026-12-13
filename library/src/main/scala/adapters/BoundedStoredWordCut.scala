/*
 * ReMoZ | adapters | BoundedStoredWordCutJoiner, BoundedStoredWordCutSplitter
 *
 * Elaboration-time bounds for a runtime-selected stored-word cut.
 * - Definitions: BoundedStoredWordCutParameters, BoundedStoredWordCutWord,
 *   BoundedStoredWordCutParts.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}

/**
  * Elaboration-time bounds for a runtime-selected stored-word cut.
  *
  * A legal cut leaves at least one bit on each side. Narrower configured
  * ranges reduce both the public parts record and the dynamic-shifter cost.
  */
final case class BoundedStoredWordCutParameters(
    wordWidth: Int,
    minimumRightWidth: Int,
    maximumRightWidth: Int
) {
  require(wordWidth >= 2, "stored-word width must be at least two")
  require(minimumRightWidth >= 1,
    "minimum right-part width must be positive")
  require(maximumRightWidth < wordWidth,
    "maximum right-part width must leave a nonempty left part")
  require(minimumRightWidth <= maximumRightWidth,
    "stored-word cut range cannot be empty")

  val rightWidthBits: Int = math.max(1, log2Ceil(wordWidth + 1))
  val maximumLeftWidth: Int = wordWidth - minimumRightWidth
  val maximumStoredRightWidth: Int = maximumRightWidth
}

/**
  * Exact word plus its runtime cut and validity.
  *
  * An invalid record is canonical only when all other fields are zero.
  */
final class BoundedStoredWordCutWord(
    parameters: BoundedStoredWordCutParameters
) extends Bundle {
  val storedBits = UInt(parameters.wordWidth.W)
  val rightWidth = UInt(parameters.rightWidthBits.W)
  val isValid = Bool()
}

/**
  * Left/right parts of one exact stored word.
  *
  * Bits above the selected logical widths are canonical zero. Carrying the
  * selected width with the data makes the record self-describing and lets a
  * downstream dictionary or bit-packer remain independently stallable.
  */
final class BoundedStoredWordCutParts(
    parameters: BoundedStoredWordCutParameters
) extends Bundle {
  val leftBits = UInt(parameters.maximumLeftWidth.W)
  val rightBits = UInt(parameters.maximumStoredRightWidth.W)
  val rightWidth = UInt(parameters.rightWidthBits.W)
  val isValid = Bool()
}

/**
  * Generic elastic splitter for a runtime-selected exact stored-bit cut.
  *
  * This module performs no numeric conversion: floating NaNs, signed zeros,
  * integers, and opaque words are all treated as stored patterns. A legal
  * valid request is split into the upper left part and low rightWidth bits.
  * Illegal widths and noncanonical invalid inputs produce the all-zero invalid
  * record. One result register provides ready/valid stability under stalls.
  */
class BoundedStoredWordCutSplitter(
    val parameters: BoundedStoredWordCutParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BoundedStoredWordCutWord(parameters)))
    val out = Decoupled(new BoundedStoredWordCutParts(parameters))
  })

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new BoundedStoredWordCutParts(parameters))
  private val advance = !resultValidReg || io.out.ready

  private val widthLegal =
    io.in.bits.rightWidth >= parameters.minimumRightWidth.U &&
      io.in.bits.rightWidth <= parameters.maximumRightWidth.U
  private val invalidCanonical =
    io.in.bits.storedBits === 0.U && io.in.bits.rightWidth === 0.U
  private val requestAccepted =
    widthLegal && io.in.bits.isValid ||
      !io.in.bits.isValid && invalidCanonical
  private val logicalValid =
    io.in.bits.isValid && widthLegal && requestAccepted
  private val extendedOne = 1.U((parameters.wordWidth + 1).W)
  private val rightMask =
    ((extendedOne << io.in.bits.rightWidth) - 1.U)(
      parameters.wordWidth - 1, 0)
  private val splitRight =
    (io.in.bits.storedBits & rightMask)(
      parameters.maximumStoredRightWidth - 1, 0)
  private val splitLeft =
    (io.in.bits.storedBits >> io.in.bits.rightWidth)(
      parameters.maximumLeftWidth - 1, 0)

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.leftBits := Mux(logicalValid, splitLeft, 0.U)
      resultReg.rightBits := Mux(logicalValid, splitRight, 0.U)
      resultReg.rightWidth := Mux(
        logicalValid, io.in.bits.rightWidth, 0.U)
      resultReg.isValid := logicalValid
    }
  }
}

/**
  * Exact reciprocal joiner for BoundedStoredWordCutSplitter.
  *
  * Accepted part records have a legal cut and canonical-zero bits above both
  * selected logical widths. Malformed or explicitly invalid records become the
  * all-zero invalid word. For every valid splitter output, the joiner restores
  * all source bits exactly.
  */
class BoundedStoredWordCutJoiner(
    val parameters: BoundedStoredWordCutParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new BoundedStoredWordCutParts(parameters)))
    val out = Decoupled(new BoundedStoredWordCutWord(parameters))
  })

  private val resultValidReg = RegInit(false.B)
  private val resultReg = Reg(new BoundedStoredWordCutWord(parameters))
  private val advance = !resultValidReg || io.out.ready

  private val widthLegal =
    io.in.bits.rightWidth >= parameters.minimumRightWidth.U &&
      io.in.bits.rightWidth <= parameters.maximumRightWidth.U
  private val selectedLeftWidth =
    parameters.wordWidth.U - io.in.bits.rightWidth
  private val leftCanonical =
    (io.in.bits.leftBits >> selectedLeftWidth) === 0.U
  private val rightCanonical =
    (io.in.bits.rightBits >> io.in.bits.rightWidth) === 0.U
  private val invalidCanonical =
    io.in.bits.leftBits === 0.U &&
      io.in.bits.rightBits === 0.U &&
      io.in.bits.rightWidth === 0.U
  private val requestAccepted =
    widthLegal && leftCanonical && rightCanonical && io.in.bits.isValid ||
      !io.in.bits.isValid && invalidCanonical
  private val logicalValid =
    io.in.bits.isValid && widthLegal && leftCanonical &&
      rightCanonical && requestAccepted
  private val joined =
    ((io.in.bits.leftBits << io.in.bits.rightWidth) |
      io.in.bits.rightBits)(parameters.wordWidth - 1, 0)

  io.in.ready := advance
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  when(advance) {
    resultValidReg := io.in.valid
    when(io.in.valid) {
      resultReg.storedBits := Mux(logicalValid, joined, 0.U)
      resultReg.rightWidth := Mux(
        logicalValid, io.in.bits.rightWidth, 0.U)
      resultReg.isValid := logicalValid
    }
  }
}

/** ALP-RD's audited binary32 cut range: 16 through 31 right bits. */
object AlpRdStoredWordCutParameters {
  val binary32: BoundedStoredWordCutParameters =
    BoundedStoredWordCutParameters(
      wordWidth = 32,
      minimumRightWidth = 16,
      maximumRightWidth = 31
    )
}

object EmitAlpRdStoredWordCutSplitter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedStoredWordCutSplitter(AlpRdStoredWordCutParameters.binary32),
    Array("--target-dir", "build/alp_rd_stored_word_cut_splitter")
  )
}

object EmitAlpRdStoredWordCutJoiner extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedStoredWordCutJoiner(AlpRdStoredWordCutParameters.binary32),
    Array("--target-dir", "build/alp_rd_stored_word_cut_joiner")
  )
}
