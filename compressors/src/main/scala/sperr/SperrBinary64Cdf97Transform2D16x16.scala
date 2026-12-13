/*
 * ReMoZ | sperr | SperrBinary64Cdf97Transform2D16x16
 *
 * - Input: in (SampleBeat).
 * - Outputs: out (SampleBeat), error (StreamStatus).
 */

package modularhwcomp.families.sperr

import chisel3._
import chisel3.util._

import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/**
  * Exact one-level SPERR CDF9/7 transform over one 16x16 binary64 tile.
  *
  * A single reciprocal 16-point engine is time-shared across all rows and
  * columns. Forward order is rows then columns; inverse order is columns then
  * rows, exactly matching SPERR v0.8.5. Tile values live in a synchronous
  * memory, keeping the architecture suitable for later block-RAM mapping
  * instead of materializing a 256-word register crossbar.
  */
class SperrBinary64Cdf97Transform2D16x16(val inverse: Boolean = false)
    extends Module {
  private object State extends ChiselEnum {
    val Load, IssueVectorRead, CaptureVectorRead, SendVectorSample,
        ReceiveVectorSample, IssueOutputRead, CaptureOutputRead,
        PublishOutput = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, 64)))
    val out = Decoupled(new SampleBeat(1, 64))
    val error = Valid(StreamStatus())
  })

  private val transform = Module(
    new SperrBinary64Cdf97Transform16(inverse = inverse))
  private val memory = Module(new ExplicitBlockRam1R1W(256, 64))
  memory.io.clock := clock
  private val stateReg = RegInit(Load)
  private val inputIndexReg = RegInit(0.U(8.W))
  private val passReg = RegInit(false.B)
  private val vectorIndexReg = RegInit(0.U(4.W))
  private val vectorInputIndexReg = RegInit(0.U(4.W))
  private val vectorOutputIndexReg = RegInit(0.U(4.W))
  private val outputIndexReg = RegInit(0.U(8.W))
  private val readValueReg = Reg(UInt(64.W))
  private val outputValueReg = Reg(UInt(64.W))

  private val columnPass = if (inverse) !passReg else passReg
  private val vectorReadAddress = Mux(
    columnPass,
    Cat(vectorInputIndexReg, vectorIndexReg),
    Cat(vectorIndexReg, vectorInputIndexReg))
  private val vectorWriteAddress = Mux(
    columnPass,
    Cat(vectorOutputIndexReg, vectorIndexReg),
    Cat(vectorIndexReg, vectorOutputIndexReg))
  private val memoryReadEnable =
    stateReg === IssueVectorRead || stateReg === IssueOutputRead
  private val memoryReadAddress = Mux(
    stateReg === IssueOutputRead, outputIndexReg, vectorReadAddress)
  memory.io.readEnable := memoryReadEnable
  memory.io.readAddress := memoryReadAddress
  private val memoryRead = memory.io.readData

  private val expectedFrameStart = inputIndexReg === 0.U
  private val expectedFrameEnd = inputIndexReg === 255.U
  private val inputShapeValid =
    io.in.bits.nSamples === 1.U &&
      io.in.bits.frameStart === expectedFrameStart &&
      io.in.bits.frameEnd === expectedFrameEnd &&
      io.in.bits.samples(0)(62, 52) =/= 2047.U

  io.in.ready := stateReg === Load
  io.error.valid := stateReg === Load && io.in.valid &&
    io.in.ready && !inputShapeValid
  io.error.bits := StreamStatus.ProtocolViolation

  transform.io.in.valid := stateReg === SendVectorSample
  transform.io.in.bits.samples(0) := readValueReg
  transform.io.in.bits.nSamples := 1.U
  transform.io.in.bits.frameStart := vectorInputIndexReg === 0.U
  transform.io.in.bits.frameEnd := vectorInputIndexReg === 15.U
  transform.io.out.ready := stateReg === ReceiveVectorSample

  // The load and transform-result writes occur in disjoint scheduler states.
  // Express them as one physical write port so FPGA tools can infer a true
  // 1R1W block RAM instead of conservatively building a 2W1R register file.
  private val loadMemoryWrite = io.in.fire && inputShapeValid
  private val transformMemoryWrite = transform.io.out.fire
  memory.io.writeEnable := loadMemoryWrite || transformMemoryWrite
  memory.io.writeAddress := Mux(loadMemoryWrite, inputIndexReg, vectorWriteAddress)
  memory.io.writeData := Mux(loadMemoryWrite, io.in.bits.samples(0),
    transform.io.out.bits.samples(0))
  assert(!transform.io.error.valid,
    "validated SPERR 2-D scheduler emitted an invalid 1-D child request")

  io.out.valid := stateReg === PublishOutput
  io.out.bits.samples(0) := outputValueReg
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := outputIndexReg === 0.U
  io.out.bits.frameEnd := outputIndexReg === 255.U

  when(io.in.fire) {
    when(!inputShapeValid) {
      inputIndexReg := 0.U
      passReg := false.B
      stateReg := Load
    }.otherwise {
      when(inputIndexReg === 255.U) {
        passReg := false.B
        vectorIndexReg := 0.U
        vectorInputIndexReg := 0.U
        stateReg := IssueVectorRead
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
      }
    }
  }

  when(stateReg === IssueVectorRead) {
    stateReg := CaptureVectorRead
  }
  when(stateReg === CaptureVectorRead) {
    readValueReg := memoryRead
    stateReg := SendVectorSample
  }
  when(stateReg === SendVectorSample && transform.io.in.ready) {
    when(vectorInputIndexReg === 15.U) {
      vectorOutputIndexReg := 0.U
      stateReg := ReceiveVectorSample
    }.otherwise {
      vectorInputIndexReg := vectorInputIndexReg + 1.U
      stateReg := IssueVectorRead
    }
  }

  when(stateReg === ReceiveVectorSample && transform.io.out.valid) {
    when(vectorOutputIndexReg === 15.U) {
      when(vectorIndexReg === 15.U) {
        when(!passReg) {
          passReg := true.B
          vectorIndexReg := 0.U
          vectorInputIndexReg := 0.U
          stateReg := IssueVectorRead
        }.otherwise {
          outputIndexReg := 0.U
          stateReg := IssueOutputRead
        }
      }.otherwise {
        vectorIndexReg := vectorIndexReg + 1.U
        vectorInputIndexReg := 0.U
        stateReg := IssueVectorRead
      }
    }.otherwise {
      vectorOutputIndexReg := vectorOutputIndexReg + 1.U
    }
  }

  when(stateReg === IssueOutputRead) {
    stateReg := CaptureOutputRead
  }
  when(stateReg === CaptureOutputRead) {
    outputValueReg := memoryRead
    stateReg := PublishOutput
  }
  when(io.out.fire) {
    when(outputIndexReg === 255.U) {
      inputIndexReg := 0.U
      passReg := false.B
      stateReg := Load
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
      stateReg := IssueOutputRead
    }
  }
}

object EmitSperrBinary64Cdf97Forward2D16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64Cdf97Transform2D16x16(inverse = false),
    Array("--target-dir", "build/sperr_binary64_cdf97_forward2d16x16"))
}

object EmitSperrBinary64Cdf97Inverse2D16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SperrBinary64Cdf97Transform2D16x16(inverse = true),
    Array("--target-dir", "build/sperr_binary64_cdf97_inverse2d16x16"))
}
