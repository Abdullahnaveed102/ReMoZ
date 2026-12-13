/*
 * ReMoZ | sz3 | Sz3Binary32LinearReconstructor
 *
 * - Inputs: cfg (Sz3Binary32QuantizerConfig), in (Sz3Binary32RecoverySample).
 * - Outputs: cfgError (StreamStatus), out (Sz3Binary32ReconstructedSample), error
 *   (StreamStatus).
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
  Binary32MulRneIterative
}

/** Static hardware choice: all three schedules implement the same RNE operations. */
sealed abstract class Sz3DisplacementSchedule(val fastProduct:Boolean,val fastCenter:Boolean)
object Sz3DisplacementSchedule {
  case object Serial extends Sz3DisplacementSchedule(false,false)
  case object ExactScale extends Sz3DisplacementSchedule(true,false)
  case object ExactScaleAndCenter extends Sz3DisplacementSchedule(true,true)
}

/** One decoder-side quantization record after prediction has been regenerated. */
final class Sz3Binary32RecoverySample extends Bundle {
  val quantIndex = UInt(16.W)
  val predictedBits = UInt(32.W)
  val unpredictableBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** One retained reconstructed binary32 stored pattern. */
final class Sz3Binary32ReconstructedSample extends Bundle {
  val reconstructedBits = UInt(32.W)
  val arithmeticExceptionFlags = UInt(5.W)
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Decoder-side inverse of the SZ3 binary32 linear quantization rule.
  *
  * Index zero is the exact unpredictable escape and returns all 32 stored bits,
  * including NaNs, infinities, signed zeros, and subnormals. A nonzero index
  * reconstructs RNE(prediction + RNE(binary32(2*(index-32768))*E)); the integer
  * coefficient conversion is exact for every legal UInt16 index. Predictable
  * records require canonical-zero side data, a finite prediction, and a finite
  * arithmetic result; violations produce a canonical invalid result rather than
  * silently changing the serialized meaning.
  *
  * One record is active at a time. The output is registered and remains stable
  * under arbitrary backpressure, matching the family traversal's ordered stream.
  */
class Sz3Binary32LinearReconstructor(val schedule:Sz3DisplacementSchedule) extends Module {
  def this()=this(Sz3DisplacementSchedule.Serial)
  private object State extends ChiselEnum {
    val Idle, LaunchIndexConvert, WaitIndexConvert, LaunchMultiply,
        WaitMultiply, LaunchAdd, WaitAdd, PublishRaw, PublishInvalid,
        Result = Value
  }
  import State._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3Binary32QuantizerConfig))
    val cfgError = Valid(StreamStatus())
    val in = Flipped(Decoupled(new Sz3Binary32RecoverySample))
    val out = Decoupled(new Sz3Binary32ReconstructedSample)
    val error = Valid(StreamStatus())
  })

  private val errorDecoder = Module(new PositiveBinary32ErrorBoundDecoder)
  private val indexConvert = Module(new Signed64DyadicToBinary32Rne)
  private val multiply = Module(new Binary32MulRneIterative(schedule.fastProduct))
  private val addSub = Module(new Binary32AddSubRneIterative)

  private val stateReg = RegInit(Idle)
  private val configuredReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val frameIdReg = RegInit(0.U(16.W))
  private val errorBoundReg = RegInit(0.U(32.W))
  private val requestReg = Reg(new Sz3Binary32RecoverySample)
  private val arithmeticReg = Reg(UInt(32.W))
  private val coefficientReg = Reg(SInt(64.W))
  private val flagsReg = RegInit(0.U(5.W))
  private val invalidStatusReg = RegInit(StreamStatus.ProtocolViolation)
  private val resultReg = Reg(new Sz3Binary32ReconstructedSample)

  errorDecoder.io.in.valid := io.cfg.valid && !configuredReg &&
    stateReg === Idle
  errorDecoder.io.in.bits := io.cfg.bits.errorBoundBits
  errorDecoder.io.out.ready := true.B
  io.cfg.ready := !configuredReg && stateReg === Idle &&
    errorDecoder.io.in.ready
  io.cfgError.valid := false.B
  io.cfgError.bits := StreamStatus.Success
  io.error.valid := false.B
  io.error.bits := StreamStatus.Success

  indexConvert.io.in.valid := false.B
  indexConvert.io.in.bits.coefficient := 0.S
  indexConvert.io.in.bits.scale := 0.S
  indexConvert.io.out.ready := false.B
  multiply.io.in.valid := false.B
  multiply.io.in.bits.lhsBits := 0.U
  multiply.io.in.bits.rhsBits := 0.U
  multiply.io.out.ready := false.B
  addSub.io.in.valid := false.B
  addSub.io.in.bits.lhsBits := 0.U
  addSub.io.in.bits.rhsBits := 0.U
  addSub.io.in.bits.subtract := false.B
  addSub.io.out.ready := false.B

  io.in.ready := configuredReg && stateReg === Idle
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  private def finite(word: UInt): Bool = word(30, 23) =/= "hff".U

  private def publishInvalid(status: StreamStatus.Type): Unit = {
    resultReg.reconstructedBits := 0.U
    resultReg.arithmeticExceptionFlags := 0.U
    resultReg.isValid := false.B
    resultReg.status := status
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
    val raw = io.in.bits.quantIndex === 0.U
    val representationValid = raw ||
      (io.in.bits.unpredictableBits === 0.U && finite(io.in.bits.predictedBits))

    when(!markersValid || !requestValid || !representationValid) {
      invalidStatusReg := Mux(
        !markersValid,
        StreamStatus.ProtocolViolation,
        Mux(
          !requestValid && io.in.bits.status =/= StreamStatus.Success,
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
      when(raw) {
        stateReg := PublishRaw
      }.elsewhen(schedule.fastCenter.B && io.in.bits.quantIndex === 32768.U) {
        // The coefficient is +0 and E is finite and strictly positive.
        // For a finite p, RNE(p + +0) is p, except -0 becomes +0.
        // No arithmetic exception is raised; prior predictor flags still propagate.
        val p=io.in.bits.predictedBits
        resultReg.reconstructedBits:=Mux(p(30,0).orR,p,0.U)
        resultReg.arithmeticExceptionFlags:=io.in.bits.arithmeticExceptionFlags
        resultReg.isValid:=true.B;resultReg.status:=StreamStatus.Success
        resultReg.frameStart:=io.in.bits.frameStart;resultReg.frameEnd:=io.in.bits.frameEnd
        stateReg:=Result
      }.otherwise {
        val belowRadius = io.in.bits.quantIndex < 32768.U
        val magnitude = Mux(
          belowRadius,
          32768.U(17.W) - io.in.bits.quantIndex,
          io.in.bits.quantIndex - 32768.U(17.W)
        )
        val magnitude64 = Cat(0.U(47.W), magnitude).asSInt
        val signedMagnitude = Mux(
          belowRadius,
          -magnitude64,
          magnitude64
        )
        coefficientReg := signedMagnitude << 1
        stateReg := LaunchIndexConvert
      }
    }
  }

  when(stateReg === LaunchIndexConvert) {
    indexConvert.io.in.valid := true.B
    indexConvert.io.in.bits.coefficient := coefficientReg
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
        PublishInvalid,
        LaunchMultiply
      )
      when(indexConvert.io.out.bits.classification ===
          Binary32RneClassification.Infinity) {
        invalidStatusReg := StreamStatus.ArithmeticOverflow
      }
    }
  }

  when(stateReg === LaunchMultiply) {
    multiply.io.in.valid := true.B
    multiply.io.in.bits.lhsBits := arithmeticReg
    multiply.io.in.bits.rhsBits := errorBoundReg
    when(multiply.io.in.fire) { stateReg := WaitMultiply }
  }
  when(stateReg === WaitMultiply) {
    multiply.io.out.ready := true.B
    when(multiply.io.out.fire) {
      arithmeticReg := multiply.io.out.bits.storedBits
      flagsReg := flagsReg | multiply.io.out.bits.exceptionFlags
      when(finite(multiply.io.out.bits.storedBits)) {
        stateReg := LaunchAdd
      }.otherwise {
        invalidStatusReg := StreamStatus.ArithmeticOverflow
        stateReg := PublishInvalid
      }
    }
  }

  when(stateReg === LaunchAdd) {
    addSub.io.in.valid := true.B
    addSub.io.in.bits.lhsBits := requestReg.predictedBits
    addSub.io.in.bits.rhsBits := arithmeticReg
    when(addSub.io.in.fire) { stateReg := WaitAdd }
  }
  when(stateReg === WaitAdd) {
    addSub.io.out.ready := true.B
    when(addSub.io.out.fire) {
      when(finite(addSub.io.out.bits.storedBits)) {
        resultReg.reconstructedBits := addSub.io.out.bits.storedBits
        resultReg.arithmeticExceptionFlags :=
          flagsReg | addSub.io.out.bits.exceptionFlags
        resultReg.isValid := true.B
        resultReg.status := StreamStatus.Success
        resultReg.frameStart := requestReg.frameStart
        resultReg.frameEnd := requestReg.frameEnd
        stateReg := Result
      }.otherwise {
        invalidStatusReg := StreamStatus.ArithmeticOverflow
        stateReg := PublishInvalid
      }
    }
  }

  when(stateReg === PublishRaw) {
    resultReg.reconstructedBits := requestReg.unpredictableBits
    resultReg.arithmeticExceptionFlags := flagsReg
    resultReg.isValid := true.B
    resultReg.status := StreamStatus.Success
    resultReg.frameStart := requestReg.frameStart
    resultReg.frameEnd := requestReg.frameEnd
    stateReg := Result
  }
  when(stateReg === PublishInvalid) {
    io.error.valid := true.B
    io.error.bits := invalidStatusReg
    publishInvalid(invalidStatusReg)
  }
  when(io.out.fire) { stateReg := Idle }
}

object EmitSz3Binary32LinearReconstructor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32LinearReconstructor,
    Array("--target-dir", "build/sz3_binary32_linear_reconstructor")
  )
}
