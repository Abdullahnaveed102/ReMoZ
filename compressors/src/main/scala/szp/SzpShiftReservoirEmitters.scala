/*
 * ReMoZ | szp | SzpShiftReservoirEmitters
 *
 * Emits the route-friendly exact SZp inverse candidate.
 * - RTL emitters: EmitSzpSimpleIntDecompressorShiftReservoirCandidate,
 *   EmitSzpSimpleIntDecompressorFourBitDividerCandidate,
 *   EmitSzpSimpleIntDecompressorTwoBitDividerCandidate.
 */

package modularhwcomp.pipelines.szp

/** Emits the route-friendly exact SZp inverse candidate. */
object EmitSzpSimpleIntDecompressorShiftReservoirCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      32,
      64,
      4,
      useIterativeRationalDequantizer = true,
      useShiftReservoirMagnitudeUnpacker = true,
      useShiftSignMagnitudeExpander = true,
      useSequentialSignUnpacker = true
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_decompressor_shift_reservoir_candidate"
    )
  )
}

/**
  * Emits the route-friendly inverse with a four-bit exact divider step.
  *
  * This preserves the selected inverse storage/control architecture so the
  * timing and cycle comparison isolates only the rational arithmetic schedule.
  */
object EmitSzpSimpleIntDecompressorFourBitDividerCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      32,
      64,
      4,
      useIterativeRationalDequantizer = true,
      useShiftReservoirMagnitudeUnpacker = true,
      useShiftSignMagnitudeExpander = true,
      useSequentialSignUnpacker = true,
      rationalDividerQuotientBitsPerCycle = 4
    ),
    Array("--target-dir", "build/szp_simple_int_decompressor_four_bit_divider_candidate")
  )
}

/** Emits the selected SZp inverse with a two-bit exact divider step. */
object EmitSzpSimpleIntDecompressorTwoBitDividerCandidate extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      32,
      64,
      4,
      useIterativeRationalDequantizer = true,
      useShiftReservoirMagnitudeUnpacker = true,
      useShiftSignMagnitudeExpander = true,
      useSequentialSignUnpacker = true,
      rationalDividerQuotientBitsPerCycle = 2
    ),
    Array(
      "--target-dir",
      "build/szp_simple_int_decompressor_two_bit_divider_candidate"
    )
  )
}
/** Emits the selected radix-4 SZp inverse for the native UInt16 dataset contract. */
object EmitSzpSimpleIntDecompressorTwoBitDividerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpSimpleIntDecompressor(
      16,
      64,
      4,
      useIterativeRationalDequantizer = true,
      useShiftReservoirMagnitudeUnpacker = true,
      useShiftSignMagnitudeExpander = true,
      useSequentialSignUnpacker = true,
      rationalDividerQuotientBitsPerCycle = 2
    ),
    Array(
      "--target-dir", "build/szp_simple_int_decompressor_two_bit_divider_uint16"
    )
  )
}
