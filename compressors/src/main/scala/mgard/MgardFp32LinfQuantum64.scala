/*
 * ReMoZ | mgard | MgardFp32LinfQuantum64
 *
 * - Input: in (MgardFp32LinfQuantum64Request).
 * - Output: out (MgardFp32LinfQuantum64Result).
 */

package modularhwcomp.families.mgard

import chisel3._
import chisel3.util.{Decoupled, Enum}
import modularhwcomp.quantization.{Binary32DivRne, Binary32MulRne}

/** Runtime absolute L-infinity tolerance for the selected MGARD profile. */
final class MgardFp32LinfQuantum64Request extends Bundle {
  val toleranceBits = UInt(32.W)
}

/** Checked MGARD linear-quantizer quantum and IEEE arithmetic status. */
final class MgardFp32LinfQuantum64Result extends Bundle {
  val quantumBits = UInt(32.W)
  val isValid = Bool()
  val exceptionFlags = UInt(5.W)
}

/** Exact constants and semantics pinned by MGARD 1.6.0 for this profile. */
object MgardFp32LinfProfile64 {
  val SampleCount: Int = 64
  val Dimension: Int = 1
  val HierarchyLevels: Int = 7

  // MGARD's s=infinity formula is
  //   quantum = (2 * tolerance) / ((L + 1) * (1 + 3^d)).
  // Upstream evaluates 2*tolerance in Real (FP32), then divides by the exact
  // double-valued denominator 7*(1+3^1)=28 before converting back to FP32.
  // The selected hardware preserves the observable FP32 operation boundary.
  val NumeratorScaleBits: BigInt = BigInt("40000000", 16) // 2.0F
  val DenominatorBits: BigInt = BigInt("41e00000", 16) // 28.0F
}

/**
  * Derives the runtime linear-quantization quantum for
  * MGARD-FP32-1D-64-LINF.
  *
  * This wrapper contributes only MGARD's profile rule; the arithmetic is the
  * reusable correctly-rounded multiply and divide services. Positive, finite,
  * nonzero tolerances are accepted. An intermediate overflow or a result that
  * rounds to zero is rejected because it cannot satisfy the downstream
  * positive-quantum contract.
  * Completed records are retained unchanged under arbitrary backpressure.
  */
class MgardFp32LinfQuantum64 extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new MgardFp32LinfQuantum64Request))
    val out = Decoupled(new MgardFp32LinfQuantum64Result)
  })

  private val idle :: multiply :: divide :: output :: Nil = Enum(4)
  private val stateReg = RegInit(idle)
  private val multiplier = Module(new Binary32MulRne)
  private val divider = Module(new Binary32DivRne)
  private val multiplyFlagsReg = RegInit(0.U(5.W))
  private val resultReg = Reg(new MgardFp32LinfQuantum64Result)

  private val exponent = io.in.bits.toleranceBits(30, 23)
  private val toleranceAccepted = !io.in.bits.toleranceBits(31) &&
    exponent =/= 255.U && io.in.bits.toleranceBits(30, 0).orR

  private val dividerResultFinite =
    divider.io.out.bits.storedBits(30, 23) =/= 255.U
  private val dividerResultPositiveNonzero =
    !divider.io.out.bits.storedBits(31) &&
      divider.io.out.bits.storedBits(30, 0).orR && dividerResultFinite

  io.in.ready := stateReg === idle &&
    Mux(toleranceAccepted, multiplier.io.in.ready, true.B)
  io.out.valid := stateReg === output
  io.out.bits := resultReg

  multiplier.io.in.valid := stateReg === idle && io.in.valid &&
    toleranceAccepted
  multiplier.io.in.bits.lhsBits := io.in.bits.toleranceBits
  multiplier.io.in.bits.rhsBits :=
    MgardFp32LinfProfile64.NumeratorScaleBits.U(32.W)
  multiplier.io.out.ready := stateReg === multiply && divider.io.in.ready

  divider.io.in.valid := stateReg === multiply && multiplier.io.out.valid
  divider.io.in.bits.numeratorBits := multiplier.io.out.bits.storedBits
  divider.io.in.bits.denominatorBits :=
    MgardFp32LinfProfile64.DenominatorBits.U(32.W)
  divider.io.out.ready := stateReg === divide

  when(stateReg === idle && io.in.fire) {
    when(toleranceAccepted) {
      stateReg := multiply
    }.otherwise {
      resultReg.quantumBits := 0.U
      resultReg.isValid := false.B
      resultReg.exceptionFlags := 0.U
      stateReg := output
    }
  }
  when(stateReg === multiply && divider.io.in.fire) {
    multiplyFlagsReg := multiplier.io.out.bits.exceptionFlags
    stateReg := divide
  }
  when(stateReg === divide && divider.io.out.fire) {
    val allFlags = multiplyFlagsReg | divider.io.out.bits.exceptionFlags
    val resultValid = dividerResultPositiveNonzero && !allFlags(4, 2).orR
    resultReg.quantumBits := Mux(
      resultValid, divider.io.out.bits.storedBits, 0.U)
    resultReg.isValid := resultValid
    resultReg.exceptionFlags := allFlags
    stateReg := output
  }
  when(stateReg === output && io.out.fire) {
    stateReg := idle
  }
}

object EmitMgardFp32LinfQuantum64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MgardFp32LinfQuantum64,
    Array("--target-dir", "build/mgard_fp32_linf_quantum64"))
}
