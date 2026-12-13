/*
 * ReMoZ | szx | SzxFp32ResidualEncoder
 *
 * - Inputs: abort (Bool), cfg (SzxFp32ResidualBlockConfig), in
 *   (RawBlockArtifactReadResponse).
 * - Outputs: cfgError (StreamStatus), out (SzxFp32ResidualSymbol).
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{
  RawBlockArtifactReadResponse,
  StreamStatus,
  SzxFp32ResidualBlockConfig,
  SzxFp32ResidualSymbol
}
import modularhwcomp.quantization.Binary32AddSubRneIterative

/**
  * Upstream-aligned per-sample SZx binary32 residual encoder.
  *
  * A parent scheduler configures one nonconstant block and issues exact samples
  * from RawBlockArtifactStoreAddressed in increasing position order. This stage
  * evaluates delta=RNE(sample-storedMedian), truncates the configured low bits,
  * and derives the upstream two-bit leading-byte reuse count relative to the
  * prior truncated word. It emits a compact symbol; map and residual section
  * storage and byte serialization remain separate responsibilities.
  */
class SzxFp32ResidualEncoder(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx FP32 residual capacity must be in [1, 4096]")

  private object State extends ChiselEnum {
    val Idle, LaunchDelta, WaitDelta, AbortDrain, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    /** Parent-owned cancellation of the retained block transaction. */
    val abort = Input(Bool())
    val cfg = Flipped(Decoupled(
      new SzxFp32ResidualBlockConfig(maxBlockSize)))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize)))
    val out = Decoupled(new SzxFp32ResidualSymbol(maxBlockSize))
  })

  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val configReg =
    Reg(new SzxFp32ResidualBlockConfig(maxBlockSize))
  private val inputReg =
    Reg(new RawBlockArtifactReadResponse(32, maxBlockSize))
  private val previousReg = RegInit(0.U(32.W))
  private val expectedPositionReg =
    RegInit(0.U(math.max(1, log2Ceil(maxBlockSize)).W))
  private val resultReg = Reg(new SzxFp32ResidualSymbol(maxBlockSize))
  private val clearAfterResultReg = RegInit(false.B)

  private val addSub = Module(new Binary32AddSubRneIterative)
  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := true.B
  addSub.io.out.ready := false.B

  private def finite(word: UInt): Bool = word(30, 23) =/= 255.U
  private def tagsMatch(
      left: modularhwcomp.protocol.BlockTag,
      right: modularhwcomp.protocol.BlockTag
  ): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  io.cfg.ready := !configuredReg && stateReg === Idle
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success
  io.in.ready := configuredReg && stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  when(io.cfg.fire) {
    val malformed =
      io.cfg.bits.tag.itemCount < 1.U ||
        io.cfg.bits.tag.itemCount > maxBlockSize.U ||
        io.cfg.bits.requiredBits < 9.U ||
        io.cfg.bits.requiredBits > 32.U ||
        !finite(io.cfg.bits.storedMedianBits)
    when(malformed) {
      io.cfgError.valid := true.B
      io.cfgError.bits := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.cfg.bits
      configuredReg := true.B
      previousReg := 0.U
      expectedPositionReg := 0.U
    }
  }

  private def reject(status: StreamStatus.Type): Unit = {
    resultReg := 0.U.asTypeOf(new SzxFp32ResidualSymbol(maxBlockSize))
    resultReg.status := status
    clearAfterResultReg := true.B
    stateReg := Result
  }

  when(io.in.fire) {
    val malformed =
      !tagsMatch(io.in.bits.tag, configReg.tag) ||
        io.in.bits.position =/= expectedPositionReg ||
        io.in.bits.position.pad(32) >= configReg.tag.itemCount ||
        !finite(io.in.bits.storedBits)
    when(malformed) {
      reject(StreamStatus.ProtocolViolation)
    }.otherwise {
      inputReg := io.in.bits
      clearAfterResultReg := false.B
      stateReg := LaunchDelta
    }
  }

  when(stateReg === LaunchDelta) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := inputReg.storedBits
    addSub.io.in.bits.rhsBits := configReg.storedMedianBits
    addSub.io.in.bits.subtract := true.B
    when(addSub.io.in.fire) {
      stateReg := WaitDelta
    }
  }

  when(stateReg === WaitDelta) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      when(!finite(addSub.io.out.bits.storedBits)) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        val remainder = configReg.requiredBits(2, 0)
        val rightShift = Mux(
          remainder === 0.U, 0.U, 8.U - remainder)
        val truncated = addSub.io.out.bits.storedBits >> rightShift
        val changed = truncated ^ previousReg
        val leading = Mux(
          changed(31, 8) === 0.U, 3.U,
          Mux(
            changed(31, 16) === 0.U, 2.U,
            Mux(changed(31, 24) === 0.U, 1.U, 0.U)
          )
        )
        val requiredBytes =
          ((configReg.requiredBits + 7.U) >> 3)(2, 0)
        val reused = Mux(leading > requiredBytes, requiredBytes, leading)

        resultReg.tag := configReg.tag
        resultReg.position := inputReg.position
        resultReg.requiredBytes := requiredBytes
        resultReg.leadingBytes := leading
        resultReg.transmittedBytes := requiredBytes - reused
        resultReg.deltaBits := addSub.io.out.bits.storedBits
        resultReg.truncatedWord := truncated
        resultReg.arithmeticExceptionFlags :=
          addSub.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        previousReg := truncated
        stateReg := Result
      }
    }
  }

  // The iterative arithmetic child has no cancellation input.  If a parent
  // abort arrives after its request was accepted, consume and discard exactly
  // that response before advertising cfg.ready for a new transaction.
  when(stateReg === AbortDrain) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      stateReg := Idle
    }
  }

  when(io.out.fire) {
    val last =
      resultReg.position.pad(32) + 1.U >= configReg.tag.itemCount
    when(clearAfterResultReg || last) {
      configuredReg := false.B
      expectedPositionReg := 0.U
      previousReg := 0.U
    }.otherwise {
      expectedPositionReg := expectedPositionReg + 1.U
    }
    clearAfterResultReg := false.B
    stateReg := Idle
  }

  // Cancellation has final priority over launches and output retirement. It
  // carries no data result; the frame-owning parent publishes the terminal
  // status and must not reuse any partially produced block symbols.
  when(io.abort) {
    configuredReg := false.B
    previousReg := 0.U
    expectedPositionReg := 0.U
    clearAfterResultReg := false.B
    stateReg := Mux(
      stateReg === WaitDelta ||
        (stateReg === LaunchDelta && addSub.io.in.fire),
      AbortDrain,
      Idle)
  }
}

object EmitSzxFp32ResidualEncoder128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32ResidualEncoder(128),
    Array("--target-dir", "build/szx_fp32_residual_encoder_128")
  )
}
