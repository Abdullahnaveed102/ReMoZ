/*
 * ReMoZ | szx | SzxFp32PrecisionSelector
 *
 * - Inputs: cfg (SzxFp32ErrorBoundConfig), in (SzxFp32MedianSummary).
 * - Outputs: cfgError (StreamStatus), out (SzxFp32PrecisionSummary).
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{
  BlockTag,
  StreamStatus,
  SzxFp32ErrorBoundConfig,
  SzxFp32MedianSummary,
  SzxFp32PrecisionSummary
}
import modularhwcomp.quantization.Binary32ExactAbsoluteErrorChecker

/**
  * Upstream-aligned SZx binary32 constant/nonconstant and precision selector.
  *
  * The frame configuration is accepted once and retained through the last
  * block. For each block this stage reproduces the upstream decisions:
  * radius <= errorBound selects a constant block; otherwise
  * requiredBits=max(9,10+exp32(radius)-exp64(errorBound)), capped at 32.
  * When the uncapped length exceeds 32, SZx stores a +0 median. Binary32
  * subnormal error bounds use their true exponent after exact binary64
  * promotion. Output is compact and held under backpressure.
  */
class SzxFp32PrecisionSelector(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1,
    "SZx FP32 precision-selector block capacity must be positive")

  private object State extends ChiselEnum {
    val Idle, LaunchMinimumProof, WaitMinimumProof,
        LaunchMaximumProof, WaitMaximumProof, Result = Value
  }
  import State._
  import SzxFp32StatisticsChecks._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SzxFp32ErrorBoundConfig))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(new SzxFp32MedianSummary))
    val out = Decoupled(new SzxFp32PrecisionSummary)
  })

  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val configReg = Reg(new SzxFp32ErrorBoundConfig)
  private val inputReg = Reg(new SzxFp32MedianSummary)
  private val resultReg = Reg(new SzxFp32PrecisionSummary)
  private val proof = Module(new Binary32ExactAbsoluteErrorChecker)

  private def positiveFinite(word: UInt): Bool =
    !word(31) && word(30, 23) =/= 255.U && word(30, 0).orR

  io.cfg.ready := !configuredReg && stateReg === Idle
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success
  io.in.ready := configuredReg && stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  proof.io.in.valid := false.B
  proof.io.in.bits.originalBits := 0.U
  proof.io.in.bits.reconstructedBits := 0.U
  proof.io.in.bits.errorBoundBits := configReg.errorBoundBits
  proof.io.out.ready := false.B

  when(io.cfg.fire) {
    when(positiveFinite(io.cfg.bits.errorBoundBits)) {
      configReg := io.cfg.bits
      configuredReg := true.B
    }.otherwise {
      io.cfgError.valid := true.B
      io.cfgError.bits := StreamStatus.UnsupportedConfig
    }
  }

  private def reject(status: StreamStatus.Type, tag: BlockTag): Unit = {
    resultReg := 0.U.asTypeOf(new SzxFp32PrecisionSummary)
    // A terminal block failure still owns the accepted block identity.  The
    // parent uses this tag to release durable raw storage before accepting the
    // next frame; erasing it can turn a clean numeric rejection into a stale-
    // artifact deadlock.
    resultReg.tag := tag
    resultReg.status := status
    stateReg := Result
  }

  when(io.in.fire) {
    val malformed =
      !io.in.bits.isValid ||
        io.in.bits.status =/= StreamStatus.Success ||
        io.in.bits.tag.frameId =/= configReg.frameId ||
        io.in.bits.tag.itemCount < 1.U ||
        io.in.bits.tag.itemCount > maxBlockSize.U ||
        !finite(io.in.bits.minBits) ||
        !finite(io.in.bits.maxBits) ||
        !finite(io.in.bits.radiusBits) ||
        !finite(io.in.bits.medianBits) ||
        io.in.bits.radiusBits(31)

    when(malformed) {
      reject(StreamStatus.ProtocolViolation, io.in.bits.tag)
    }.otherwise {
      val constant = io.in.bits.radiusBits <= configReg.errorBoundBits
      val radiusExponent =
        Cat(0.U(1.W), io.in.bits.radiusBits(30, 23)).asSInt -
          127.S(12.W)
      val boundExponentField = configReg.errorBoundBits(30, 23)
      val boundLeadingZeros =
        PriorityEncoder(Reverse(configReg.errorBoundBits(22, 0)))
      val boundExponent = Mux(
        boundExponentField === 0.U,
        (-127).S(12.W) - boundLeadingZeros.asSInt,
        Cat(0.U(1.W), boundExponentField).asSInt - 127.S(12.W)
      )
      val uncappedRequired =
        10.S(12.W) + radiusExponent - boundExponent
      val required = Mux(
        uncappedRequired < 9.S,
        9.U,
        Mux(uncappedRequired > 32.S, 32.U, uncappedRequired.asUInt)
      )
      val discardMedian = !constant && uncappedRequired > 32.S

      resultReg.tag := io.in.bits.tag
      resultReg.constantBlock := constant
      resultReg.requiredBits := Mux(constant, 0.U, required)
      resultReg.storedMedianBits :=
        Mux(discardMedian, 0.U, io.in.bits.medianBits)
      resultReg.arithmeticExceptionFlags :=
        io.in.bits.arithmeticExceptionFlags
      resultReg.isValid := true.B
      resultReg.status := StreamStatus.Success
      inputReg := io.in.bits
      // The upstream radius comparison alone is insufficient at the extreme
      // edge of gradual underflow: rounding the range/radius/median can hide
      // one 2^-149 unit.  Constant blocks therefore prove both extrema against
      // the final stored median before the decision is allowed downstream.
      stateReg := Mux(constant, LaunchMinimumProof, Result)
    }
  }

  when(stateReg === LaunchMinimumProof) {
    proof.io.in.valid := true.B
    proof.io.in.bits.originalBits := inputReg.minBits
    proof.io.in.bits.reconstructedBits := inputReg.medianBits
    when(proof.io.in.fire) {
      stateReg := WaitMinimumProof
    }
  }
  when(stateReg === WaitMinimumProof) {
    proof.io.out.ready := true.B
    when(proof.io.out.fire) {
      when(proof.io.out.bits.proofValid && proof.io.out.bits.pass) {
        stateReg := LaunchMaximumProof
      }.otherwise {
        reject(Mux(
          proof.io.out.bits.proofValid,
          StreamStatus.ErrorBoundViolation,
          proof.io.out.bits.status), inputReg.tag)
      }
    }
  }
  when(stateReg === LaunchMaximumProof) {
    proof.io.in.valid := true.B
    proof.io.in.bits.originalBits := inputReg.maxBits
    proof.io.in.bits.reconstructedBits := inputReg.medianBits
    when(proof.io.in.fire) {
      stateReg := WaitMaximumProof
    }
  }
  when(stateReg === WaitMaximumProof) {
    proof.io.out.ready := true.B
    when(proof.io.out.fire) {
      when(proof.io.out.bits.proofValid && proof.io.out.bits.pass) {
        stateReg := Result
      }.otherwise {
        reject(Mux(
          proof.io.out.bits.proofValid,
          StreamStatus.ErrorBoundViolation,
          proof.io.out.bits.status), inputReg.tag)
      }
    }
  }

  when(io.out.fire) {
    when(!resultReg.isValid || resultReg.tag.lastBlock) {
      configuredReg := false.B
    }
    stateReg := Idle
  }
}

object EmitSzxFp32PrecisionSelector128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32PrecisionSelector(128),
    Array("--target-dir", "build/szx_fp32_precision_selector_128")
  )
}
