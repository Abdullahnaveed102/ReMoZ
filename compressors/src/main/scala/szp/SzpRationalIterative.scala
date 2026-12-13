/*
 * ReMoZ | szp | SzpRationalIterative
 *
 * Exact SZp rational quantizer using a reusable 64-by-32 divider.
 * - Definitions: SzpRationalQuantizerIterative, SzpRationalDequantizerIterative,
 *   SzpRationalQuantizeStage.
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._
import modularhwcomp.quantization.{IterativeAsymmetricUnsignedDivider, PipelinedUnsignedMultiplier32}

/**
  * Exact SZp rational quantizer using a reusable 64-by-32 divider.
  *
  * One input is reserved at a time. A staged exact multiplier feeds a
  * compile-time-selected restoring divider that may advance multiple quotient
  * bits per cycle without changing the exact arithmetic or stream contract.
  * Output metadata and the quotient remain stable under arbitrary backpressure.
  */
class SzpRationalQuantizerIterative(
    val sampleBits: Int = 32,
    val dividerQuotientBitsPerCycle: Int = 1
) extends Module {
  require(
    Seq(16, 32).contains(sampleBits),
    "SzpRationalQuantizerIterative supports unsigned 16- or 32-bit samples"
  )

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpRationalConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val numerReg = RegInit(1.U(32.W))
  val denomReg = RegInit(1.U(32.W))
  val frameStartReg = RegInit(false.B)
  val frameEndReg = RegInit(false.B)
  val divider = Module(
    new IterativeAsymmetricUnsignedDivider(64, 32, dividerQuotientBitsPerCycle)
  )
  val multiplier = Module(new PipelinedUnsignedMultiplier32)

  multiplier.io.in.valid :=
    configuredReg && divider.io.in.ready && io.in.valid
  multiplier.io.in.bits.operandA := io.in.bits.samples(0).pad(32)
  multiplier.io.in.bits.operandB := denomReg
  io.in.ready :=
    configuredReg && divider.io.in.ready && multiplier.io.in.ready

  divider.io.in.valid := multiplier.io.out.valid
  divider.io.in.bits.dividend := multiplier.io.out.bits
  divider.io.in.bits.divisor := numerReg
  multiplier.io.out.ready := divider.io.in.ready

  val overflow =
    divider.io.out.bits.quotient > ((BigInt(1) << 31) - 1).U
  io.out.valid := divider.io.out.valid && !overflow
  io.out.bits.codes(0) := divider.io.out.bits.quotient(31, 0)
  io.out.bits.nCodes := 1.U
  io.out.bits.frameStart := frameStartReg
  io.out.bits.frameEnd := frameEndReg
  divider.io.out.ready := Mux(overflow, true.B, io.out.ready)

  io.error.valid :=
    divider.io.error.valid || (divider.io.out.valid && overflow)
  io.error.bits := Mux(
    divider.io.error.valid,
    divider.io.error.bits,
    StreamStatus.ArithmeticOverflow
  )

  io.cfg.ready := !configuredReg && !divider.io.out.valid
  when(io.cfg.fire) {
    assert(
      io.cfg.bits.errNumer =/= 0.U && io.cfg.bits.errDenom =/= 0.U,
      "SzpRationalQuantizerIterative: rational error fields must be nonzero"
    )
    configuredReg := true.B
    frameOpenReg := false.B
    numerReg := io.cfg.bits.errNumer
    denomReg := io.cfg.bits.errDenom
  }

  when(io.in.fire) {
    assert(
      io.in.bits.nSamples === 1.U,
      "SzpRationalQuantizerIterative: exactly one sample is required per beat"
    )
    assert(
      io.in.bits.frameStart === !frameOpenReg,
      "SzpRationalQuantizerIterative: frameStart must mark exactly the first sample"
    )
    frameStartReg := io.in.bits.frameStart
    frameEndReg := io.in.bits.frameEnd
  }

  when(divider.io.out.fire) {
    when(overflow || frameEndReg) {
      configuredReg := false.B
      frameOpenReg := false.B
      numerReg := 1.U
      denomReg := 1.U
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/**
  * Exact inverse-side rational reconstruction using the same iterative divider.
  *
  * The module consumes one quantized code, computes floor(code*numer/denom),
  * checks the selected sample width, and holds the response until accepted.
  */
class SzpRationalDequantizerIterative(
    val sampleBits: Int = 32,
    val dividerQuotientBitsPerCycle: Int = 1
) extends Module {
  require(
    Seq(16, 32).contains(sampleBits),
    "SzpRationalDequantizerIterative supports unsigned 16- or 32-bit samples"
  )

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpRationalConfig))
    val in =
      Flipped(Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  val configuredReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val numerReg = RegInit(1.U(32.W))
  val denomReg = RegInit(1.U(32.W))
  val frameStartReg = RegInit(false.B)
  val frameEndReg = RegInit(false.B)
  val divider = Module(
    new IterativeAsymmetricUnsignedDivider(64, 32, dividerQuotientBitsPerCycle)
  )
  val multiplier = Module(new PipelinedUnsignedMultiplier32)

  multiplier.io.in.valid :=
    configuredReg && divider.io.in.ready && io.in.valid
  multiplier.io.in.bits.operandA := io.in.bits.codes(0)
  multiplier.io.in.bits.operandB := numerReg
  io.in.ready :=
    configuredReg && divider.io.in.ready && multiplier.io.in.ready

  divider.io.in.valid := multiplier.io.out.valid
  divider.io.in.bits.dividend := multiplier.io.out.bits
  divider.io.in.bits.divisor := denomReg
  multiplier.io.out.ready := divider.io.in.ready

  val maxSample = ((BigInt(1) << sampleBits) - 1).U
  val overflow = divider.io.out.bits.quotient > maxSample
  io.out.valid := divider.io.out.valid && !overflow
  io.out.bits.samples(0) :=
    divider.io.out.bits.quotient(sampleBits - 1, 0)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := frameStartReg
  io.out.bits.frameEnd := frameEndReg
  divider.io.out.ready := Mux(overflow, true.B, io.out.ready)

  io.error.valid :=
    divider.io.error.valid || (divider.io.out.valid && overflow)
  io.error.bits := Mux(
    divider.io.error.valid,
    divider.io.error.bits,
    StreamStatus.ArithmeticOverflow
  )

  io.cfg.ready := !configuredReg && !divider.io.out.valid
  when(io.cfg.fire) {
    assert(
      io.cfg.bits.errNumer =/= 0.U && io.cfg.bits.errDenom =/= 0.U,
      "SzpRationalDequantizerIterative: rational error fields must be nonzero"
    )
    configuredReg := true.B
    frameOpenReg := false.B
    numerReg := io.cfg.bits.errNumer
    denomReg := io.cfg.bits.errDenom
  }

  when(io.in.fire) {
    assert(
      io.in.bits.nCodes === 1.U,
      "SzpRationalDequantizerIterative: exactly one code is required per beat"
    )
    assert(
      io.in.bits.frameStart === !frameOpenReg,
      "SzpRationalDequantizerIterative: frameStart must mark exactly the first code"
    )
    frameStartReg := io.in.bits.frameStart
    frameEndReg := io.in.bits.frameEnd
  }

  when(divider.io.out.fire) {
    when(overflow || frameEndReg) {
      configuredReg := false.B
      frameOpenReg := false.B
      numerReg := 1.U
      denomReg := 1.U
    }.otherwise {
      frameOpenReg := true.B
    }
  }
}

/** Compile-time baseline/iterative selector with an unchanged quantizer port. */
class SzpRationalQuantizeStage(
    val sampleBits: Int = 32,
    val useIterative: Boolean = false,
    val dividerQuotientBitsPerCycle: Int = 1
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpRationalConfig))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits))
    val error = Valid(StreamStatus())
  })

  if (useIterative) {
    val impl = Module(
      new SzpRationalQuantizerIterative(
        sampleBits, dividerQuotientBitsPerCycle
      ))
    impl.io.cfg <> io.cfg
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  } else {
    val impl = Module(new SzpRationalQuantizer(sampleBits))
    impl.io.cfg <> io.cfg
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  }
}

/** Compile-time baseline/iterative selector with an unchanged inverse port. */
class SzpRationalDequantizeStage(
    val sampleBits: Int = 32,
    val useIterative: Boolean = false,
    val dividerQuotientBitsPerCycle: Int = 1
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzpRationalConfig))
    val in =
      Flipped(Decoupled(new CodeBeat(1, SzpConstants.QuantizedBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  if (useIterative) {
    val impl = Module(
      new SzpRationalDequantizerIterative(
        sampleBits, dividerQuotientBitsPerCycle
      ))
    impl.io.cfg <> io.cfg
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  } else {
    val impl = Module(new SzpRationalDequantizer(sampleBits))
    impl.io.cfg <> io.cfg
    impl.io.in <> io.in
    io.out <> impl.io.out
    io.error := impl.io.error
  }
}

object EmitSzpRationalQuantizerIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalQuantizerIterative(32),
    Array("--target-dir", "build/szp_rational_quantizer_iterative")
  )
}

object EmitSzpRationalDequantizerIterative extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalDequantizerIterative(32),
    Array("--target-dir", "build/szp_rational_dequantizer_iterative")
  )
}

object EmitSzpRationalQuantizerIterativeFourBitsPerCycle extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalQuantizerIterative(32, 4),
    Array("--target-dir", "build/szp_rational_quantizer_iterative_four_bits")
  )
}

object EmitSzpRationalDequantizerIterativeFourBitsPerCycle extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalDequantizerIterative(32, 4),
    Array(
      "--target-dir",
      "build/szp_rational_dequantizer_iterative_four_bits"
    )
  )
}

object EmitSzpRationalQuantizerIterativeTwoBitsPerCycle extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalQuantizerIterative(32, 2),
    Array("--target-dir", "build/szp_rational_quantizer_iterative_two_bits")
  )
}

object EmitSzpRationalDequantizerIterativeTwoBitsPerCycle extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzpRationalDequantizerIterative(32, 2),
    Array(
      "--target-dir",
      "build/szp_rational_dequantizer_iterative_two_bits"
    )
  )
}
