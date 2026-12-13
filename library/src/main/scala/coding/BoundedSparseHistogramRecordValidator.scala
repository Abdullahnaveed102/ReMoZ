/*
 * ReMoZ | coding | BoundedSparseHistogramRecordValidator
 *
 * - Input: in (SparseSymbolHistogramRecord).
 * - Outputs: out (SparseSymbolHistogramRecord), error (StreamStatus).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Iteratively validates one canonical sparse histogram record.
  *
  * The validator captures the complete record, checks one entry per cycle, and
  * publishes the unchanged record only after header, ordering, active-lane,
  * inactive-lane, and frequency-sum checks succeed. Invalid records produce a
  * delayed one-cycle status pulse and never reach the downstream consumer.
  *
  * This timing-oriented boundary intentionally trades `maxCodeEntries` check
  * cycles for a short registered path. It is useful between a registered
  * histogram producer and a builder that would otherwise duplicate all checks
  * combinationally while initializing a large tree record.
  */
class BoundedSparseHistogramRecordValidator(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val frameIdBits: Int = 16
) extends Module {
  require(symbolBits >= 1)
  require(maxFrameSymbols >= 1)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSymbols)
  require(maxCodeEntries <= (BigInt(1) << symbolBits))
  require(frameIdBits >= 1)

  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)
  private val entryIndexBits = math.max(1, log2Ceil(maxCodeEntries))
  private val frequencySumBits =
    symbolCountBits + log2Ceil(maxCodeEntries + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SparseSymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    )))
    val out = Decoupled(new SparseSymbolHistogramRecord(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      frameIdBits
    ))
    val error = Valid(StreamStatus())
  })

  val sIdle :: sValidate :: Nil = Enum(2)
  val stateReg = RegInit(sIdle)
  val recordReg = Reg(new SparseSymbolHistogramRecord(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    frameIdBits
  ))
  val entryIndexReg = RegInit(0.U(entryIndexBits.W))
  val previousSymbolReg = RegInit(0.U(symbolBits.W))
  val frequencySumReg = RegInit(0.U(frequencySumBits.W))
  val invalidReg = RegInit(false.B)
  val headerInvalidReg = RegInit(false.B)
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.in.ready := stateReg === sIdle && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := recordReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream

  // Status is a pulse; an accepted output remains stable until consumed.
  errorValidReg := false.B
  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    recordReg := io.in.bits
    entryIndexReg := 0.U
    previousSymbolReg := 0.U
    frequencySumReg := 0.U
    invalidReg := false.B
    headerInvalidReg :=
      io.in.bits.symbolCount === 0.U ||
        io.in.bits.symbolCount > maxFrameSymbols.U ||
        io.in.bits.entryCount === 0.U ||
        io.in.bits.entryCount > maxCodeEntries.U
    stateReg := sValidate
  }

  when(stateReg === sValidate) {
    val entry = recordReg.entries(entryIndexReg)
    val active = entryIndexReg < recordReg.entryCount
    val ordered =
      entryIndexReg === 0.U || previousSymbolReg < entry.symbol
    val laneInvalid = Mux(
      active,
      entry.frequency === 0.U || !ordered,
      entry.symbol =/= 0.U || entry.frequency =/= 0.U
    )
    val frequencySumNext = frequencySumReg + entry.frequency
    val invalidNext = invalidReg || laneInvalid

    frequencySumReg := frequencySumNext
    invalidReg := invalidNext
    when(active) {
      previousSymbolReg := entry.symbol
    }

    when(entryIndexReg === (maxCodeEntries - 1).U) {
      val finalInvalid =
        headerInvalidReg || invalidNext ||
          frequencySumNext =/= recordReg.symbolCount
      when(finalInvalid) {
        errorValidReg := true.B
      }.otherwise {
        outValidReg := true.B
      }
      stateReg := sIdle
    }.otherwise {
      entryIndexReg := entryIndexReg + 1.U
    }
  }
}

/** Emits the iterative sparse histogram-record validation boundary. */
object EmitBoundedSparseHistogramRecordValidator extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new BoundedSparseHistogramRecordValidator(16, 64, 16),
    Array(
      "--target-dir",
      "build/bounded_sparse_histogram_record_validator"
    )
  )
}
