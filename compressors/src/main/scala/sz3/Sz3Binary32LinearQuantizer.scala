/*
 * ReMoZ | sz3 | Sz3Binary32LinearQuantizer
 *
 * - Inputs: cfg (Sz3Binary32QuantizerConfig), in (Sz3Binary32PredictionResult).
 * - Outputs: cfgError (StreamStatus), out (Sz3Binary32QuantizedSample).
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  Binary32RneClassification,
  PositiveBinary32ErrorBoundDecoder,
  Signed64DyadicToBinary32Rne
}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.quantization.{
  Binary32AddSubRneIterative,
  Binary32DivRne,
  Binary32ExactAbsoluteErrorChecker,
  Binary32MulRneIterative,
  Binary32NonnegativeFloor
}

final class Sz3Binary32QuantizerConfig extends Bundle {
  val frameId = UInt(16.W)
  val errorBoundBits = UInt(32.W)
}

final class Sz3Binary32QuantizedSample extends Bundle {
  val quantIndex = UInt(16.W)
  val reconstructedBits = UInt(32.W)
  val unpredictable = Bool()
  val unpredictableBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Proof-gated SZ3 IEEE-binary32 linear quantizer.
  *
  * This family stage composes reusable add/subtract, divide, checked floor,
  * exact signed-dyadic conversion, multiply, and exact error-proof services.
  * The frozen sz3_fp32_linear_1d_v1 order is diff=RNE(x-p), quotient=
  * RNE(abs(diff)/E), rawIndex=floor(quotient)+1, displacement=
  * RNE(binary32(2*signedHalfIndex)*E), candidate=RNE(p+displacement).
  *
  * A candidate is emitted only when its 16-bit index is representable and the
  * exact final predicate proves abs(candidate-original)<=E. Every other numeric
  * case uses canonical index zero and preserves the original stored word exactly
  * in the unpredictable side stream. One request is active at a time and the
  * registered result remains stable under arbitrary output backpressure.
  */
class Sz3Binary32LinearQuantizer(val requireExactDisplacement: Boolean = false) extends Module {
  def this() = this(false)
  private object State extends ChiselEnum {
    val Idle, LaunchDifference, WaitDifference, LaunchDivide, WaitDivide,
        LaunchFloor, WaitFloor, LaunchIndexConvert, WaitIndexConvert,
        LaunchDisplacementMultiply, WaitDisplacementMultiply,
        LaunchCandidateAdd, WaitCandidateAdd, LaunchProof, WaitProof,
        PublishRaw, PublishInvalid, Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3Binary32QuantizerConfig))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(new Sz3Binary32PredictionResult))
    val out = Decoupled(new Sz3Binary32QuantizedSample)
  })

  private val errorDecoder = Module(new PositiveBinary32ErrorBoundDecoder)
  private val addSub = Module(new Binary32AddSubRneIterative)
  private val divide = Module(new Binary32DivRne)
  private val floor = Module(new Binary32NonnegativeFloor(outputBits = 17))
  private val indexConvert = Module(new Signed64DyadicToBinary32Rne)
  private val multiply = Module(new Binary32MulRneIterative)
  private val proof = Module(new Binary32ExactAbsoluteErrorChecker)

  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val errorBoundReg = RegInit(0.U(32.W))
  private val requestReg = Reg(new Sz3Binary32PredictionResult)
  private val arithmeticReg = Reg(UInt(32.W))
  private val candidateReg = Reg(UInt(32.W))
  private val differenceNegativeReg = RegInit(false.B)
  private val quantIndexReg = Reg(UInt(16.W))
  private val signedDoubleHalfReg = Reg(SInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val invalidStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val resultReg = Reg(new Sz3Binary32QuantizedSample)

  errorDecoder.io.in.valid := io.cfg.valid && !configuredReg &&
    stateReg === Idle
  errorDecoder.io.in.bits := io.cfg.bits.errorBoundBits
  errorDecoder.io.out.ready := true.B
  io.cfg.ready := !configuredReg && stateReg === Idle &&
    errorDecoder.io.in.ready
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success

  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
  addSub.io.out.ready := false.B
  divide.io.in.valid := false.B
  divide.io.in.bits.numeratorBits := 0.U
  divide.io.in.bits.denominatorBits := 0.U
  divide.io.out.ready := false.B
  floor.io.in.valid := false.B
  floor.io.in.bits.valueBits := 0.U
  floor.io.out.ready := false.B
  indexConvert.io.in.valid := false.B
  indexConvert.io.in.bits.coefficient := 0.S
  indexConvert.io.in.bits.scale := 0.S
  indexConvert.io.out.ready := false.B
  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B
  proof.io.in.valid := false.B
  proof.io.in.bits.originalBits := 0.U
  proof.io.in.bits.reconstructedBits := 0.U
  proof.io.in.bits.errorBoundBits := 0.U
  proof.io.out.ready := false.B

  io.in.ready := configuredReg && stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite(word: UInt): Bool = word(30, 23) =/= "hff".U

  private def publishRaw(): Unit = {
    resultReg.quantIndex := 0.U
    resultReg.reconstructedBits := requestReg.originalBits
    resultReg.unpredictable := true.B
    resultReg.unpredictableBits := requestReg.originalBits
    resultReg.arithmeticExceptionFlags := flagsReg
    resultReg.isValid := true.B
    resultReg.status := StreamStatus.Success
    resultReg.frameStart := requestReg.frameStart
    resultReg.frameEnd := requestReg.frameEnd
    stateReg := Result
  }

  private def publishInvalid(): Unit = {
    resultReg.quantIndex := 0.U
    resultReg.reconstructedBits := 0.U
    resultReg.unpredictable := false.B
    resultReg.unpredictableBits := 0.U
    resultReg.arithmeticExceptionFlags := 0.U
    resultReg.isValid := false.B
    resultReg.status := invalidStatusReg
    resultReg.frameStart := false.B
    resultReg.frameEnd := false.B
    stateReg := Result
  }

  when(io.cfg.fire) {
    assert(errorDecoder.io.out.valid)
    when(errorDecoder.io.out.bits.isValid) {
      configuredReg := true.B
      frameOpenReg := false.B
      frameIdReg := io.cfg.bits.frameId
      errorBoundReg := io.cfg.bits.errorBoundBits
    }.otherwise {
      io.cfgError.valid := true.B
      io.cfgError.bits := StreamStatus.UnsupportedConfig
    }
  }

  when(io.in.fire) {
    requestReg := io.in.bits
    flagsReg := io.in.bits.arithmeticExceptionFlags
    val markersValid = io.in.bits.frameStart === !frameOpenReg
    val requestValid = io.in.bits.isValid &&
      io.in.bits.status === StreamStatus.Success
    when(!markersValid || !requestValid) {
      invalidStatusReg := Mux(
        !markersValid,
        StreamStatus.ProtocolViolation,
        Mux(
          io.in.bits.status =/= StreamStatus.Success,
          io.in.bits.status,
          StreamStatus.MalformedStream
        )
      )
      configuredReg := false.B
      frameOpenReg := false.B
      frameIdReg := 0.U
      errorBoundReg := 0.U
      stateReg := PublishInvalid
    }.otherwise {
      when(io.in.bits.frameEnd) {
        configuredReg := false.B
        frameOpenReg := false.B
        frameIdReg := 0.U
      }.otherwise {
        frameOpenReg := true.B
      }
      when(!finite(io.in.bits.originalBits) ||
          !finite(io.in.bits.predictedBits)) {
        stateReg := PublishRaw
      }.otherwise {
        stateReg := LaunchDifference
      }
    }
  }

  when(stateReg === LaunchDifference) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := requestReg.originalBits
    addSub.io.in.bits.rhsBits := requestReg.predictedBits
    addSub.io.in.bits.subtract := true.B
    when(addSub.io.in.fire) { stateReg := WaitDifference }
  }
  when(stateReg === WaitDifference) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      arithmeticReg := addSub.io.out.bits.storedBits
      flagsReg := flagsReg | addSub.io.out.bits.exceptionFlags
      differenceNegativeReg := addSub.io.out.bits.storedBits(31)
      stateReg := Mux(
        finite(addSub.io.out.bits.storedBits),
        LaunchDivide,
        PublishRaw
      )
    }
  }

  when(stateReg === LaunchDivide) {
    divide.io.in.valid := true.B
    divide.io.in.bits.numeratorBits := Cat(0.U(1.W), arithmeticReg(30, 0))
    divide.io.in.bits.denominatorBits := errorBoundReg
    when(divide.io.in.fire) { stateReg := WaitDivide }
  }
  when(stateReg === WaitDivide) {
    divide.io.out.ready := true.B
    when(divide.io.out.fire) {
      arithmeticReg := divide.io.out.bits.storedBits
      flagsReg := flagsReg | divide.io.out.bits.exceptionFlags
      stateReg := Mux(
        finite(divide.io.out.bits.storedBits),
        LaunchFloor,
        PublishRaw
      )
    }
  }

  when(stateReg === LaunchFloor) {
    floor.io.in.valid := true.B
    floor.io.in.bits.valueBits := arithmeticReg
    when(floor.io.in.fire) { stateReg := WaitFloor }
  }
  when(stateReg === WaitFloor) {
    floor.io.out.ready := true.B
    when(floor.io.out.fire) {
      val rawIndex = floor.io.out.bits.value +& 1.U
      val inRange = floor.io.out.bits.isValid && rawIndex < 65536.U
      val halfIndex = rawIndex >> 1
      val negative = differenceNegativeReg
      val halfExtended = Cat(0.U(46.W), halfIndex).asSInt
      val signedHalf = Mux(negative, -halfExtended, halfExtended)
      when(!inRange) {
        stateReg := PublishRaw
      }.otherwise {
        quantIndexReg := Mux(
          negative,
          32768.U(17.W) - halfIndex,
          32768.U(17.W) + halfIndex
        )(15, 0)
        signedDoubleHalfReg := signedHalf << 1
        stateReg := LaunchIndexConvert
      }
    }
  }

  when(stateReg === LaunchIndexConvert) {
    indexConvert.io.in.valid := true.B
    indexConvert.io.in.bits.coefficient := signedDoubleHalfReg
    indexConvert.io.in.bits.scale := 0.S
    when(indexConvert.io.in.fire) { stateReg := WaitIndexConvert }
  }
  when(stateReg === WaitIndexConvert) {
    indexConvert.io.out.ready := true.B
    when(indexConvert.io.out.fire) {
      arithmeticReg := indexConvert.io.out.bits.storedBits
      stateReg := Mux(
        indexConvert.io.out.bits.classification ===
          Binary32RneClassification.Infinity,
        PublishRaw,
        LaunchDisplacementMultiply
      )
    }
  }

  when(stateReg === LaunchDisplacementMultiply) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := arithmeticReg
    multiply.io.in.bits.rhsBits := errorBoundReg
    when(multiply.io.in.fire) { stateReg := WaitDisplacementMultiply }
  }
  when(stateReg === WaitDisplacementMultiply) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      arithmeticReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      stateReg := Mux(
        finite(multiply.io.out.bits.storedBits) &&
          (if (requireExactDisplacement) !multiply.io.out.bits.exceptionFlags.orR else true.B),
        LaunchCandidateAdd,
        PublishRaw
      )
    }
  }

  when(stateReg === LaunchCandidateAdd) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := requestReg.predictedBits
    addSub.io.in.bits.rhsBits := arithmeticReg
    when(addSub.io.in.fire) { stateReg := WaitCandidateAdd }
  }
  when(stateReg === WaitCandidateAdd) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      candidateReg := addSub.io.out.bits.storedBits
      flagsReg := flagsReg | addSub.io.out.bits.exceptionFlags
      stateReg := Mux(
        finite(addSub.io.out.bits.storedBits),
        LaunchProof,
        PublishRaw
      )
    }
  }

  when(stateReg === LaunchProof) {
    proof.io.in.valid := true.B
    proof.io.in.bits.originalBits := requestReg.originalBits
    proof.io.in.bits.reconstructedBits := candidateReg
    proof.io.in.bits.errorBoundBits := errorBoundReg
    when(proof.io.in.fire) { stateReg := WaitProof }
  }
  when(stateReg === WaitProof) {
    proof.io.out.ready := true.B
    when(proof.io.out.fire) {
      when(proof.io.out.bits.proofValid && proof.io.out.bits.pass) {
        resultReg.quantIndex := quantIndexReg
        resultReg.reconstructedBits := candidateReg
        resultReg.unpredictable := false.B
        resultReg.unpredictableBits := 0.U
        resultReg.arithmeticExceptionFlags := flagsReg
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        resultReg.frameStart := requestReg.frameStart
        resultReg.frameEnd := requestReg.frameEnd
        stateReg := Result
      }.otherwise {
        stateReg := PublishRaw
      }
    }
  }

  when(stateReg === PublishRaw) { publishRaw() }
  when(stateReg === PublishInvalid) { publishInvalid() }
  when(io.out.fire) { stateReg := Idle }
}

object EmitSz3Binary32LinearQuantizer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32LinearQuantizer,
    Array("--target-dir", "build/sz3_binary32_linear_quantizer")
  )
}
