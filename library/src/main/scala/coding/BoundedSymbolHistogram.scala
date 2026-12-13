/*
 * ReMoZ | coding | BoundedSymbolHistogram
 *
 * - Inputs: cfg (SymbolHistogramConfig), in (EntropySymbolBeat).
 * - Outputs: out (SymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Counts one bounded frame over a contiguous unsigned symbol alphabet.
  *
  * The configured symbol count makes frame completion and input markers
  * explicit. Symbols outside `[alphabetOffset, alphabetOffset + alphabetSize)`
  * are rejected. The completed record zeroes every inactive frequency lane so
  * downstream codebook builders receive one canonical representation.
  *
  * This register-vector implementation is a functional baseline. A banked RAM
  * or conflict-aware multi-lane counter can later implement the same record
  * contract without changing entropy-family consumers.
  */
class BoundedSymbolHistogram(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxAlphabetSize: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxAlphabetSize >= 1)
  require(maxAlphabetSize <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val alphabetCountBits = log2Ceil(maxAlphabetSize + 1)
  private val alphabetIndexBits = math.max(1, log2Ceil(maxAlphabetSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SymbolHistogramConfig(
      symbolBits,
      maxFrameSymbols,
      maxAlphabetSize,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new SymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxAlphabetSize,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val activeReg         = RegInit(false.B)
  val outValidReg       = RegInit(false.B)
  val frameIdReg        = Reg(UInt(frameIdBits.W))
  val symbolCountReg    = Reg(UInt(symbolCountBits.W))
  val alphabetOffsetReg = Reg(UInt(symbolBits.W))
  val alphabetSizeReg   = Reg(UInt(alphabetCountBits.W))
  val seenReg           = RegInit(0.U(symbolCountBits.W))
  val frequencyReg = RegInit(VecInit(
    Seq.fill(maxAlphabetSize)(0.U(symbolCountBits.W))
  ))

  val cfgAlphabetEnd =
    Cat(0.U(1.W), io.cfg.bits.alphabetOffset) +
      io.cfg.bits.alphabetSize
  val cfgInvalid =
    io.cfg.bits.symbolCount === 0.U ||
      io.cfg.bits.symbolCount > maxFrameSymbols.U ||
      io.cfg.bits.alphabetSize === 0.U ||
      io.cfg.bits.alphabetSize > maxAlphabetSize.U ||
      cfgAlphabetEnd > (BigInt(1) << symbolBits).U((symbolBits + 1).W)

  io.cfg.ready := !activeReg && !outValidReg
  val cfgError = io.cfg.fire && cfgInvalid

  val symbolExtended = Cat(0.U(1.W), io.in.bits.symbol)
  val alphabetOffsetExtended = Cat(0.U(1.W), alphabetOffsetReg)
  val alphabetEndExtended =
    alphabetOffsetExtended + alphabetSizeReg
  val symbolInRange =
    symbolExtended >= alphabetOffsetExtended &&
      symbolExtended < alphabetEndExtended
  val symbolIndex =
    (symbolExtended - alphabetOffsetExtended)(alphabetIndexBits - 1, 0)

  val seenNext = seenReg + 1.U
  val expectedStart = seenReg === 0.U
  val expectedEnd = seenNext === symbolCountReg
  val markerError =
    io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd
  val inputError =
    io.in.fire && (!symbolInRange || markerError)

  io.in.ready := activeReg && seenReg < symbolCountReg

  io.error.valid := cfgError || inputError
  io.error.bits := Mux(
    cfgError,
    StreamStatus.UnsupportedConfig,
    StreamStatus.ProtocolViolation
  )

  io.out.valid                := outValidReg
  io.out.bits.frameId         := frameIdReg
  io.out.bits.symbolCount     := symbolCountReg
  io.out.bits.alphabetOffset  := alphabetOffsetReg
  io.out.bits.alphabetSize    := alphabetSizeReg
  for (i <- 0 until maxAlphabetSize) {
    io.out.bits.frequencies(i) :=
      Mux(i.U < alphabetSizeReg, frequencyReg(i), 0.U)
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.cfg.fire) {
    seenReg := 0.U
    for (i <- 0 until maxAlphabetSize) {
      frequencyReg(i) := 0.U
    }
    when(cfgInvalid) {
      activeReg := false.B
    }.otherwise {
      activeReg         := true.B
      frameIdReg        := io.cfg.bits.frameId
      symbolCountReg    := io.cfg.bits.symbolCount
      alphabetOffsetReg := io.cfg.bits.alphabetOffset
      alphabetSizeReg   := io.cfg.bits.alphabetSize
    }
  }

  when(io.in.fire) {
    when(inputError) {
      activeReg := false.B
      seenReg   := 0.U
    }.otherwise {
      frequencyReg(symbolIndex) := frequencyReg(symbolIndex) + 1.U
      seenReg := seenNext
      when(expectedEnd) {
        activeReg   := false.B
        outValidReg := true.B
      }
    }
  }
}

/** Emits the generic bounded histogram correctness baseline. */
object EmitBoundedSymbolHistogram extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSymbolHistogram(16, 64, 16),
    Array("--target-dir", "build/bounded_symbol_histogram")
  )
}
