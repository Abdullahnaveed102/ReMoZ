/*
 * ReMoZ | storage | AddressedStencilContextGatherer
 *
 * - Inputs: in (StencilContextGatherRequest), readResponse (UInt).
 * - Outputs: readRequest (UInt), out (StencilContextGatherResult).
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util.{Decoupled, log2Ceil}
import modularhwcomp.protocol.StreamStatus

/** One scheduler visit plus the choice to fetch its destination value. */
final class StencilContextGatherRequest(
    val scheduleLength: Int,
    val addressSpaceSize: Int,
    val levelCount: Int,
    val maxOperands: Int,
    val kernelTagBits: Int) extends Bundle {
  private val positionBits = math.max(1, log2Ceil(scheduleLength))
  private val addressBits = math.max(1, log2Ceil(addressSpaceSize))
  private val levelBits = math.max(1, log2Ceil(levelCount))
  private val operandCountBits = math.max(1, log2Ceil(maxOperands + 1))

  val frameId = UInt(16.W)
  val schedulePosition = UInt(positionBits.W)
  val address = UInt(addressBits.W)
  val level = UInt(levelBits.W)
  val kernelTag = UInt(kernelTagBits.W)
  val operandCount = UInt(operandCountBits.W)
  val operandAddresses = Vec(maxOperands, UInt(addressBits.W))
  val includeDestination = Bool()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** A visit joined with its ordered source values from an addressed store. */
final class StencilContextGatherResult(
    val scheduleLength: Int,
    val addressSpaceSize: Int,
    val levelCount: Int,
    val maxOperands: Int,
    val kernelTagBits: Int,
    val dataWidth: Int) extends Bundle {
  private val positionBits = math.max(1, log2Ceil(scheduleLength))
  private val addressBits = math.max(1, log2Ceil(addressSpaceSize))
  private val levelBits = math.max(1, log2Ceil(levelCount))
  private val operandCountBits = math.max(1, log2Ceil(maxOperands + 1))

  val frameId = UInt(16.W)
  val schedulePosition = UInt(positionBits.W)
  val address = UInt(addressBits.W)
  val level = UInt(levelBits.W)
  val kernelTag = UInt(kernelTagBits.W)
  val operandCount = UInt(operandCountBits.W)
  val destinationValid = Bool()
  val destinationBits = UInt(dataWidth.W)
  val operandBits = Vec(maxOperands, UInt(dataWidth.W))
  val isValid = Bool()
  val status = StreamStatus()
  val frameStart = Bool()
  val frameEnd = Bool()
}

/**
  * Reusable single-outstanding-read stencil context gatherer.
  *
  * The module accepts one fixed-schedule visit, optionally reads the destination
  * value, then reads the active ordered operand-address prefix. It owns neither
  * the schedule nor storage: its explicit ready/valid read request and response
  * ports can attach to a register file, BRAM wrapper, cache, or external memory.
  * This separation lets interpolation, lifting, filtering, and neighborhood
  * transforms share the same address sequencer.
  *
  * Inactive input addresses and output operand lanes are canonical zero. A
  * malformed operand count or nonzero inactive address produces one durable
  * invalid result without issuing a memory read. At most one read is outstanding,
  * and the complete result remains stable under arbitrary output backpressure.
  */
class AddressedStencilContextGatherer(
    val scheduleLength: Int,
    val addressSpaceSize: Int,
    val levelCount: Int,
    val maxOperands: Int,
    val kernelTagBits: Int,
    val dataWidth: Int) extends Module {
  require(scheduleLength >= 2)
  require(addressSpaceSize >= 2)
  require(levelCount >= 1)
  require(maxOperands >= 1)
  require(kernelTagBits >= 1)
  require(dataWidth >= 1)

  private object State extends ChiselEnum {
    val Idle, IssueRead, WaitRead, Result = Value
  }
  import State._

  private val operandIndexBits = math.max(1, log2Ceil(maxOperands))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new StencilContextGatherRequest(
      scheduleLength, addressSpaceSize, levelCount, maxOperands, kernelTagBits)))
    val readRequest = Decoupled(UInt(
      math.max(1, log2Ceil(addressSpaceSize)).W))
    val readResponse = Flipped(Decoupled(UInt(dataWidth.W)))
    val out = Decoupled(new StencilContextGatherResult(
      scheduleLength, addressSpaceSize, levelCount, maxOperands,
      kernelTagBits, dataWidth))
  })

  private val stateReg = RegInit(Idle)
  private val requestReg = Reg(new StencilContextGatherRequest(
    scheduleLength, addressSpaceSize, levelCount, maxOperands, kernelTagBits))
  private val resultReg = Reg(new StencilContextGatherResult(
    scheduleLength, addressSpaceSize, levelCount, maxOperands,
    kernelTagBits, dataWidth))
  private val readingDestinationReg = RegInit(false.B)
  private val operandIndexReg = RegInit(0.U(operandIndexBits.W))

  private val inactiveCanonical = VecInit((0 until maxOperands).map { index =>
    index.U < io.in.bits.operandCount ||
      io.in.bits.operandAddresses(index) === 0.U
  }).asUInt.andR
  private val requestValid = io.in.bits.operandCount >= 1.U &&
    io.in.bits.operandCount <= maxOperands.U && inactiveCanonical

  io.in.ready := stateReg === Idle
  io.readRequest.valid := stateReg === IssueRead
  io.readRequest.bits := Mux(
    readingDestinationReg,
    requestReg.address,
    requestReg.operandAddresses(operandIndexReg))
  io.readResponse.ready := stateReg === WaitRead
  io.out.valid := stateReg === Result
  io.out.bits := resultReg

  when(io.in.fire) {
    requestReg := io.in.bits
    resultReg := 0.U.asTypeOf(resultReg)
    when(requestValid) {
      resultReg.frameId := io.in.bits.frameId
      resultReg.schedulePosition := io.in.bits.schedulePosition
      resultReg.address := io.in.bits.address
      resultReg.level := io.in.bits.level
      resultReg.kernelTag := io.in.bits.kernelTag
      resultReg.operandCount := io.in.bits.operandCount
      resultReg.destinationValid := false.B
      resultReg.isValid := true.B
      resultReg.status := StreamStatus.Success
      resultReg.frameStart := io.in.bits.frameStart
      resultReg.frameEnd := io.in.bits.frameEnd
      readingDestinationReg := io.in.bits.includeDestination
      operandIndexReg := 0.U
      stateReg := IssueRead
    }.otherwise {
      resultReg.isValid := false.B
      resultReg.status := StreamStatus.ProtocolViolation
      readingDestinationReg := false.B
      operandIndexReg := 0.U
      stateReg := Result
    }
  }

  when(io.readRequest.fire) {
    stateReg := WaitRead
  }

  when(io.readResponse.fire) {
    when(readingDestinationReg) {
      resultReg.destinationBits := io.readResponse.bits
      resultReg.destinationValid := true.B
      readingDestinationReg := false.B
      stateReg := IssueRead
    }.otherwise {
      resultReg.operandBits(operandIndexReg) := io.readResponse.bits
      when(operandIndexReg + 1.U === requestReg.operandCount) {
        stateReg := Result
      }.otherwise {
        operandIndexReg := operandIndexReg + 1.U
        stateReg := IssueRead
      }
    }
  }

  when(io.out.fire) {
    stateReg := Idle
  }
}

/** HPEZ-sized publication emitter for the reusable gather service. */
object EmitAddressedStencilContextGatherer256x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AddressedStencilContextGatherer(
      scheduleLength = 255,
      addressSpaceSize = 256,
      levelCount = 5,
      maxOperands = 6,
      kernelTagBits = 4,
      dataWidth = 32),
    Array("--target-dir", "build/addressed_stencil_context_gatherer256x32"))
}

object EmitAddressedStencilContextGatherer64x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new AddressedStencilContextGatherer(
      scheduleLength = 63,
      addressSpaceSize = 64,
      levelCount = 4,
      maxOperands = 6,
      kernelTagBits = 4,
      dataWidth = 32),
    Array("--target-dir", "build/addressed_stencil_context_gatherer64x32"))
}
