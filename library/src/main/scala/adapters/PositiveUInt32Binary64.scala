/*
 * ReMoZ | adapters | PositiveBinary64ToUInt32, PositiveUInt32ToBinary64
 *
 * Convert a positive UInt32 to binary64 and back without rounding.
 * - Zero is invalid in both directions.
 * - The inverse accepts only values that re-encode to the original bits.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util.Cat

/**
  * Converts a positive UInt32 to its exact IEEE-754 binary64 bit pattern.
  *
  * Every UInt32 integer is exactly representable in binary64. Zero is marked
  * invalid because the bounded SZ3 arithmetic contract requires a strictly
  * positive absolute-error bound.
  */
class PositiveUInt32ToBinary64 extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(32.W))
    val out = Output(UInt(64.W))
    val valid = Output(Bool())
  })

  val highestSetBit = WireDefault(0.U(5.W))
  for (bit <- 0 until 32) {
    when(io.in(bit)) {
      highestSetBit := bit.U
    }
  }

  val normalizationShift = 52.U(6.W) - highestSetBit
  val normalized =
    (io.in.pad(53) << normalizationShift)(52, 0)
  val exponent =
    highestSetBit.pad(11) + 1023.U(11.W)

  io.out := Cat(0.U(1.W), exponent(10, 0), normalized(51, 0))
  io.valid := io.in =/= 0.U
}

/**
  * Accepts only positive, integral binary64 values representable as UInt32.
  *
  * The decoded candidate is re-encoded and compared bit-for-bit. This rejects
  * negative values, zero, fractions, infinities, NaNs, noncanonical encodings,
  * and positive integers above the UInt32 range without floating arithmetic.
  */
class PositiveBinary64ToUInt32 extends Module {
  val io = IO(new Bundle {
    val in = Input(UInt(64.W))
    val out = Output(UInt(32.W))
    val valid = Output(Bool())
  })

  val exponent = io.in(62, 52)
  val exponentInRange =
    exponent >= 1023.U && exponent <= 1054.U
  val highestSetBit = (exponent - 1023.U)(4, 0)
  val denormalizationShift = 52.U(6.W) - highestSetBit
  val significand = Cat(1.U(1.W), io.in(51, 0))
  val shifted = significand >> denormalizationShift
  val candidate = shifted(31, 0)

  val encoder = Module(new PositiveUInt32ToBinary64)
  encoder.io.in := candidate

  io.out := candidate
  io.valid :=
    !io.in(63) && exponentInRange &&
      encoder.io.valid && encoder.io.out === io.in
}

object EmitPositiveUInt32ToBinary64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositiveUInt32ToBinary64,
    Array("--target-dir", "build/positive_uint32_to_binary64")
  )
}

object EmitPositiveBinary64ToUInt32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PositiveBinary64ToUInt32,
    Array("--target-dir", "build/positive_binary64_to_uint32")
  )
}
