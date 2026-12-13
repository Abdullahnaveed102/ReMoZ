/*
 * ReMoZ | sz3 | Sz3EntropyAdapters
 *
 * Maps the SZ3 quantization-index domain onto a generic entropy symbol.
 * - Definitions: Sz3QuantIndexToEntropySymbol, Sz3EntropySymbolToQuantIndex,
 *   EmitSz3QuantIndexToEntropySymbol.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Maps the SZ3 quantization-index domain onto a generic entropy symbol.
  *
  * This adapter intentionally performs no remapping or histogram work: the
  * complete unsigned 16-bit index and both frame markers pass unchanged. It
  * makes the family-to-generic boundary visible to manifests and tests.
  */
class Sz3QuantIndexToEntropySymbol extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new Sz3QuantizationIndex))
    val out = Decoupled(
      new EntropySymbolBeat(Sz3IntConstants.QuantIndexBits)
    )
  })

  io.out.valid           := io.in.valid
  io.out.bits.symbol     := io.in.bits.quantIndex
  io.out.bits.frameStart := io.in.bits.frameStart
  io.out.bits.frameEnd   := io.in.bits.frameEnd
  io.in.ready            := io.out.ready
}

/**
  * Restores the SZ3 quantization-index domain after generic entropy decoding.
  *
  * Keeping this inverse separate prevents an arbitrary 16-bit symbol stream
  * from being connected to the SZ3 recovery path without an explicit family
  * boundary.
  */
class Sz3EntropySymbolToQuantIndex extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new EntropySymbolBeat(Sz3IntConstants.QuantIndexBits)
    ))
    val out = Decoupled(new Sz3QuantizationIndex)
  })

  io.out.valid               := io.in.valid
  io.out.bits.quantIndex     := io.in.bits.symbol
  io.out.bits.frameStart     := io.in.bits.frameStart
  io.out.bits.frameEnd       := io.in.bits.frameEnd
  io.in.ready                := io.out.ready
}

/** Emits the SZ3-index-to-generic-entropy adapter. */
object EmitSz3QuantIndexToEntropySymbol extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3QuantIndexToEntropySymbol,
    Array("--target-dir", "build/sz3_quant_index_to_entropy_symbol")
  )
}

/** Emits the generic-entropy-to-SZ3-index inverse adapter. */
object EmitSz3EntropySymbolToQuantIndex extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3EntropySymbolToQuantIndex,
    Array("--target-dir", "build/sz3_entropy_symbol_to_quant_index")
  )
}
