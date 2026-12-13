/*
 * ReMoZ | alp | AlpFp32VectorArtifactStoreAddressed
 *
 * - Inputs: cfg, in, read, release.
 * - Outputs: descriptor, readOut, error, busy.
 */

package modularhwcomp.families.alp

import chisel3._
import chisel3.util.{Decoupled, Enum, Valid}
import modularhwcomp.protocol.StreamStatus

/** Command that assigns one selected ALP vector to an addressed artifact. */
final class AlpFp32VectorArtifactConfig extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val selection = new AlpFp32RowGroupSelection
}

/** Stable identity and encoding metadata for one retained ALP vector. */
final class AlpFp32VectorArtifactDescriptor extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val metadata = new AlpFp32VectorDescriptor
  val artifactAvailable = Bool()
}

/** Tagged random-read command for the retained selected-value records. */
final class AlpFp32VectorArtifactReadRequest extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
  val position = UInt(10.W)
}

/** One stable addressed selected-value response. */
final class AlpFp32VectorArtifactReadResponse extends Bundle {
  val position = UInt(10.W)
  val value = new AlpFp32SelectedValue
}

/** Exact-identity release command for one retained vector. */
final class AlpFp32VectorArtifactRelease extends Bundle {
  val frameId = UInt(16.W)
  val vectorIndex = UInt(16.W)
}

/**
  * Durable owner for one 1,024-value ALP selected-value vector.
  *
  * Accepted records are written sequentially into a synchronous memory while
  * [[AlpFp32VectorAnalyzer]] derives the vector descriptor. Nothing is exposed
  * until the analyzer has accepted the complete, canonically framed vector.
  * The descriptor is transferred before addressed reads become legal, and the
  * artifact remains live until an exact frame/vector release.
  *
  * This family-specific owner is the replay boundary needed by both decimal
  * exception substitution/FOR packing and ALP-RD right/index packing. It does
  * not duplicate those codecs: it retains their common selected-value record
  * and publishes the already-tested analyzer metadata.
  */
class AlpFp32VectorArtifactStoreAddressed extends Module {
  private val states = Enum(5)
  private val idle = states(0)
  private val capture = states(1)
  private val waitDescriptor = states(2)
  private val publish = states(3)
  private val live = states(4)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32VectorArtifactConfig))
    val in = Flipped(Decoupled(new AlpFp32SelectedValue))
    val descriptor = Decoupled(new AlpFp32VectorArtifactDescriptor)
    val read = Flipped(Decoupled(new AlpFp32VectorArtifactReadRequest))
    val readOut = Decoupled(new AlpFp32VectorArtifactReadResponse)
    val release = Flipped(Decoupled(new AlpFp32VectorArtifactRelease))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val analyzer = Module(new AlpFp32VectorAnalyzer)
  private val memory =
    SyncReadMem(1024, UInt((new AlpFp32SelectedValue).getWidth.W))

  private val stateReg = RegInit(idle)
  private val frameIdReg = Reg(UInt(16.W))
  private val vectorIndexReg = Reg(UInt(16.W))
  private val capturePositionReg = RegInit(0.U(10.W))
  private val descriptorReg = Reg(new AlpFp32VectorArtifactDescriptor)
  private val descriptorValidReg = RegInit(false.B)

  private val readPendingReg = RegInit(false.B)
  private val readPendingPositionReg = Reg(UInt(10.W))
  private val readResponseReg =
    Reg(new AlpFp32VectorArtifactReadResponse)
  private val readResponseValidReg = RegInit(false.B)

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  private def readIdentityMatches(
      request: AlpFp32VectorArtifactReadRequest): Bool =
    request.frameId === frameIdReg &&
      request.vectorIndex === vectorIndexReg

  private def releaseIdentityMatches(
      request: AlpFp32VectorArtifactRelease): Bool =
    request.frameId === frameIdReg &&
      request.vectorIndex === vectorIndexReg

  io.busy := stateReg =/= idle || descriptorValidReg ||
    readPendingReg || readResponseValidReg

  analyzer.io.cfg.valid := stateReg === idle && io.cfg.valid
  analyzer.io.cfg.bits := io.cfg.bits.selection
  io.cfg.ready := stateReg === idle && !descriptorValidReg &&
    !readPendingReg && !readResponseValidReg && analyzer.io.cfg.ready

  analyzer.io.in.valid := stateReg === capture && io.in.valid
  analyzer.io.in.bits := io.in.bits
  io.in.ready := stateReg === capture && analyzer.io.in.ready
  analyzer.io.out.ready :=
    stateReg === waitDescriptor && !descriptorValidReg

  io.descriptor.valid := descriptorValidReg
  io.descriptor.bits := descriptorReg

  private val readCanAccept =
    stateReg === live && !readPendingReg && !readResponseValidReg
  io.read.ready := readCanAccept
  private val readRequestValid =
    readIdentityMatches(io.read.bits) && io.read.bits.position < 1024.U
  private val readMemoryEnable = io.read.fire && readRequestValid
  private val readMemoryData =
    memory.read(io.read.bits.position, readMemoryEnable)

  io.readOut.valid := readResponseValidReg
  io.readOut.bits := readResponseReg

  io.release.ready := stateReg === live &&
    !readPendingReg && !readResponseValidReg && !io.read.valid

  when(io.cfg.fire) {
    frameIdReg := io.cfg.bits.frameId
    vectorIndexReg := io.cfg.bits.vectorIndex
    capturePositionReg := 0.U
    stateReg := Mux(
      AlpFp32SelectionValidation(io.cfg.bits.selection),
      capture,
      waitDescriptor)
  }

  when(io.in.fire) {
    memory.write(capturePositionReg, io.in.bits.asUInt)
    when(capturePositionReg === 1023.U) {
      stateReg := waitDescriptor
    }.otherwise {
      capturePositionReg := capturePositionReg + 1.U
    }
  }

  // A malformed record makes the analyzer terminate before position 1,023.
  // Move to its descriptor handshake instead of waiting for more input.
  when(stateReg === capture && analyzer.io.out.valid) {
    stateReg := waitDescriptor
  }

  when(analyzer.io.out.fire) {
    descriptorReg.frameId := frameIdReg
    descriptorReg.vectorIndex := vectorIndexReg
    descriptorReg.metadata := analyzer.io.out.bits
    descriptorReg.artifactAvailable := analyzer.io.out.bits.isValid
    descriptorValidReg := true.B
    stateReg := publish
    when(!analyzer.io.out.bits.isValid) {
      report(StreamStatus.ProtocolViolation)
    }
  }

  when(io.descriptor.fire) {
    descriptorValidReg := false.B
    stateReg := Mux(
      descriptorReg.artifactAvailable, live, idle)
  }

  when(io.read.fire) {
    when(readRequestValid) {
      readPendingReg := true.B
      readPendingPositionReg := io.read.bits.position
    }.otherwise {
      report(StreamStatus.ProtocolViolation)
    }
  }

  when(readPendingReg) {
    readResponseReg.position := readPendingPositionReg
    readResponseReg.value := readMemoryData.asTypeOf(
      new AlpFp32SelectedValue)
    readResponseValidReg := true.B
    readPendingReg := false.B
  }

  when(io.readOut.fire) {
    readResponseValidReg := false.B
  }

  when(io.release.fire) {
    when(releaseIdentityMatches(io.release.bits)) {
      stateReg := idle
      capturePositionReg := 0.U
    }.otherwise {
      report(StreamStatus.ProtocolViolation)
    }
  }
}

object EmitAlpFp32VectorArtifactStoreAddressed extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AlpFp32VectorArtifactStoreAddressed,
    Array(
      "--target-dir",
      "build/alp_fp32_vector_artifact_store_addressed"))
}
