/*
 * ReMoZ | storage | FramedAddressedScratchpad
 *
 * - Inputs: cfg, load, readRequest, write, release.
 * - Outputs: readResponse (UInt), error (StreamStatus), active (Bool).
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W
import modularhwcomp.protocol.{SampleBeat, StreamStatus}

/** One in-place addressed scratchpad write. */
final class AddressedScratchpadWrite(
    val capacity: Int,
    val dataWidth: Int) extends Bundle {
  val address = UInt(math.max(1, log2Ceil(capacity)).W)
  val data = UInt(dataWidth.W)
}

/**
  * Reusable fixed-extent framed scratchpad for dependency-driven transforms.
  *
  * After a frame-id command, exactly `capacity` scalar beats preload one frame
  * in natural address order. The live frame then supports ordered single-read
  * requests and in-place scalar writes until an exact frame-id release. Reads
  * have priority over writes; no write is accepted while a read or retained
  * read response is outstanding, giving deterministic read-before-write usage
  * across inferred memory implementations.
  *
  * This module owns storage only. It interprets neither floating-point nor
  * integer values and is reusable by interpolation, stencil, lifting, and
  * neighborhood transforms. Invalid addresses return canonical zero and pulse
  * ProtocolViolation so a connected sequencer cannot deadlock.
  */
class FramedAddressedScratchpad(
    val capacity: Int,
    val dataWidth: Int,
    val useExplicitBlockRam: Boolean = false) extends Module {
  require(capacity >= 2 && capacity <= 4096)
  require(dataWidth >= 1)

  private object State extends ChiselEnum {
    val Idle, Load, Active = Value
  }
  import State._
  private val addressBits = math.max(1, log2Ceil(capacity))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(UInt(16.W)))
    val load = Flipped(Decoupled(new SampleBeat(1, dataWidth)))
    val readRequest = Flipped(Decoupled(UInt(addressBits.W)))
    val readResponse = Decoupled(UInt(dataWidth.W))
    val write = Flipped(Decoupled(
      new AddressedScratchpadWrite(capacity, dataWidth)))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
    val active = Output(Bool())
  })

  private val inferredMemory =
    if (useExplicitBlockRam) None
    else Some(SyncReadMem(capacity, UInt(dataWidth.W)))
  private val explicitMemory =
    if (useExplicitBlockRam)
      Some(Module(new ExplicitBlockRam1R1W(capacity, dataWidth)))
    else None
  explicitMemory.foreach(_.io.clock := clock)
  private val stateReg = RegInit(Idle)
  private val frameIdReg = Reg(UInt(16.W))
  private val loadIndexReg = RegInit(0.U(addressBits.W))
  private val loadMalformedReg = RegInit(false.B)
  private val readPendingReg = RegInit(false.B)
  private val readAddressValidReg = RegInit(false.B)
  private val responseValidReg = RegInit(false.B)
  private val responseDataReg = Reg(UInt(dataWidth.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  errorValidReg := false.B
  io.cfg.ready := stateReg === Idle
  io.load.ready := stateReg === Load
  io.active := stateReg === Active
  io.readResponse.valid := responseValidReg
  io.readResponse.bits := responseDataReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg

  private val readPortFree = !readPendingReg &&
    (!responseValidReg || io.readResponse.ready)
  io.readRequest.ready := stateReg === Active &&
    readPortFree && !io.write.valid
  private val addressValid = io.readRequest.bits < capacity.U
  private val readEnable = io.readRequest.fire && addressValid
  private val readData = Wire(UInt(dataWidth.W))
  readData := 0.U
  inferredMemory.foreach { memory =>
    readData := memory.read(io.readRequest.bits, readEnable)
  }
  explicitMemory.foreach { memory =>
    memory.io.readEnable := readEnable
    memory.io.readAddress := io.readRequest.bits
    readData := memory.io.readData
  }

  io.write.ready := stateReg === Active &&
    !io.readRequest.valid && !readPendingReg && !responseValidReg
  private val writeAddressValid = io.write.bits.address < capacity.U
  private val updateWriteEnable = io.write.fire && writeAddressValid
  private val loadWriteEnable = io.load.fire
  private val memoryWriteEnable = loadWriteEnable || updateWriteEnable
  private val memoryWriteAddress = Mux(
    loadWriteEnable, loadIndexReg, io.write.bits.address)
  private val memoryWriteData = Mux(
    loadWriteEnable, io.load.bits.samples(0), io.write.bits.data)
  inferredMemory.foreach { memory =>
    when(memoryWriteEnable) {
      memory.write(memoryWriteAddress, memoryWriteData)
    }
  }
  explicitMemory.foreach { memory =>
    memory.io.writeEnable := memoryWriteEnable
    memory.io.writeAddress := memoryWriteAddress
    memory.io.writeData := memoryWriteData
  }

  private val releaseSafe = stateReg === Active &&
    !io.readRequest.valid && !io.write.valid &&
    !readPendingReg && !responseValidReg
  io.release.ready := releaseSafe

  when(io.cfg.fire) {
    frameIdReg := io.cfg.bits
    loadIndexReg := 0.U
    loadMalformedReg := false.B
    readPendingReg := false.B
    responseValidReg := false.B
    stateReg := Load
  }

  when(io.load.fire) {
    val first = loadIndexReg === 0.U
    val last = loadIndexReg === (capacity - 1).U
    val malformed = io.load.bits.nSamples =/= 1.U ||
      io.load.bits.frameStart =/= first ||
      io.load.bits.frameEnd =/= last
    loadMalformedReg := loadMalformedReg || malformed
    when(last) {
      when(loadMalformedReg || malformed) {
        errorValidReg := true.B
        errorStatusReg := StreamStatus.ProtocolViolation
        stateReg := Idle
      }.otherwise {
        stateReg := Active
      }
    }.otherwise {
      loadIndexReg := loadIndexReg + 1.U
    }
  }

  when(io.readRequest.fire) {
    readPendingReg := true.B
    readAddressValidReg := addressValid
    when(!addressValid) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }
  when(readPendingReg) {
    readPendingReg := false.B
    responseValidReg := true.B
    responseDataReg := Mux(readAddressValidReg, readData, 0.U)
  }
  when(io.readResponse.fire) {
    responseValidReg := false.B
  }

  when(io.write.fire && !writeAddressValid) {
    errorValidReg := true.B
    errorStatusReg := StreamStatus.ProtocolViolation
  }
  when(io.release.fire) {
    when(io.release.bits === frameIdReg) {
      stateReg := Idle
      loadIndexReg := 0.U
      loadMalformedReg := false.B
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }
  }
}

object EmitFramedAddressedScratchpad256x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedAddressedScratchpad(capacity = 256, dataWidth = 32),
    Array("--target-dir", "build/framed_addressed_scratchpad256x32"))
}

object EmitFramedAddressedScratchpad256x32BlockRam extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedAddressedScratchpad(
      capacity = 256, dataWidth = 32, useExplicitBlockRam = true),
    Array(
      "--target-dir",
      "build/framed_addressed_scratchpad256x32_blockram"))
}
