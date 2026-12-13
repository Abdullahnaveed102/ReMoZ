/*
 * ReMoZ | szx | SzxFp32ResidualDecoder
 *
 * - Inputs: cfg (SzxFp32ResidualBlockConfig), in (SzxFp32ResidualFragment).
 * - Outputs: cfgError (StreamStatus), out (SzxFp32ReconstructedSample).
 */

package modularhwcomp.families.szx

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{
  StreamStatus,
  SzxFp32ReconstructedSample,
  SzxFp32ResidualBlockConfig,
  SzxFp32ResidualFragment
}
import modularhwcomp.quantization.Binary32AddSubRneIterative

/**
  * Reciprocal per-sample decoder for the upstream SZx residual representation.
  *
  * Parsed residual bytes occupy successive low byte lanes. The decoder restores
  * omitted leading bytes from the preceding truncated word, restores the low
  * zero padding implied by requiredBits, and evaluates
  * reconstructed=RNE(delta+storedMedian). Malformed map/count/order records
  * produce one canonical invalid output and terminate the block transaction.
  */
class SzxFp32ResidualDecoder(
    val maxBlockSize: Int = 128
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 4096,
    "SZx FP32 residual decoder capacity must be in [1, 4096]")

  private object State extends ChiselEnum {
    val Idle, LaunchAdd, WaitAdd, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new SzxFp32ResidualBlockConfig(maxBlockSize)))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(
      new SzxFp32ResidualFragment(maxBlockSize)))
    val out = Decoupled(
      new SzxFp32ReconstructedSample(maxBlockSize))
  })

  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))
  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val configReg =
    Reg(new SzxFp32ResidualBlockConfig(maxBlockSize))
  private val inputReg = Reg(new SzxFp32ResidualFragment(maxBlockSize))
  private val currentReg = Reg(UInt(32.W))
  private val previousReg = RegInit(0.U(32.W))
  private val expectedPositionReg = RegInit(0.U(AddressBits.W))
  private val resultReg =
    Reg(new SzxFp32ReconstructedSample(maxBlockSize))
  private val clearAfterResultReg = RegInit(false.B)

  private val addSub = Module(new Binary32AddSubRneIterative)
  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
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
      expectedPositionReg := 0.U
      previousReg := 0.U
    }
  }

  val expectedRequiredBytes =
    ((configReg.requiredBits + 7.U) >> 3)(2, 0)
  val reusedBytes = Mux(
    io.in.bits.leadingBytes > expectedRequiredBytes,
    expectedRequiredBytes,
    io.in.bits.leadingBytes
  )
  val expectedTransmittedBytes = expectedRequiredBytes - reusedBytes
  val startByte = 4.U(3.W) - expectedRequiredBytes

  val currentBytes = Wire(Vec(4, UInt(8.W)))
  for (byte <- 0 until 4) {
    val byteIndex = byte.U(3.W)
    val inPayload =
      byteIndex >= startByte &&
        byteIndex < startByte + expectedTransmittedBytes
    val payloadIndex = byteIndex - startByte
    val incoming = MuxLookup(payloadIndex, 0.U, Seq(
      0.U -> io.in.bits.residualBytes(7, 0),
      1.U -> io.in.bits.residualBytes(15, 8),
      2.U -> io.in.bits.residualBytes(23, 16),
      3.U -> io.in.bits.residualBytes(31, 24)
    ))
    currentBytes(byte) := Mux(
      byteIndex < startByte,
      0.U,
      Mux(inPayload, incoming, previousReg(8 * byte + 7, 8 * byte))
    )
  }
  val currentWord = Cat(currentBytes.reverse)
  val remainder = configReg.requiredBits(2, 0)
  val rightShift = Mux(remainder === 0.U, 0.U, 8.U - remainder)
  val deltaBits = (currentWord << rightShift)(31, 0)
  val usedResidualBits = io.in.bits.transmittedBytes << 3
  val dirtyUnusedResidual =
    (io.in.bits.residualBytes >> usedResidualBits).orR

  private def reject(status: StreamStatus.Type): Unit = {
    resultReg := 0.U.asTypeOf(
      new SzxFp32ReconstructedSample(maxBlockSize))
    resultReg.status := status
    clearAfterResultReg := true.B
    stateReg := Result
  }

  when(io.in.fire) {
    val malformed =
      !tagsMatch(io.in.bits.tag, configReg.tag) ||
        io.in.bits.position =/= expectedPositionReg ||
        io.in.bits.position.pad(32) >= configReg.tag.itemCount ||
        io.in.bits.requiredBytes =/= expectedRequiredBytes ||
        io.in.bits.transmittedBytes =/= expectedTransmittedBytes ||
        dirtyUnusedResidual ||
        !finite(deltaBits)
    when(malformed) {
      reject(StreamStatus.MalformedStream)
    }.otherwise {
      inputReg := io.in.bits
      currentReg := currentWord
      clearAfterResultReg := false.B
      stateReg := LaunchAdd
    }
  }

  when(stateReg === LaunchAdd) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits :=
      (currentReg << rightShift)(31, 0)
    addSub.io.in.bits.rhsBits := configReg.storedMedianBits
    addSub.io.in.bits.subtract := false.B
    when(addSub.io.in.fire) {
      stateReg := WaitAdd
    }
  }

  when(stateReg === WaitAdd) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      when(!finite(addSub.io.out.bits.storedBits)) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        resultReg.tag := configReg.tag
        resultReg.position := inputReg.position
        resultReg.storedBits := addSub.io.out.bits.storedBits
        resultReg.arithmeticExceptionFlags :=
          addSub.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        previousReg := currentReg
        stateReg := Result
      }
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
}

object EmitSzxFp32ResidualDecoder128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SzxFp32ResidualDecoder(128),
    Array("--target-dir", "build/szx_fp32_residual_decoder_128")
  )
}
