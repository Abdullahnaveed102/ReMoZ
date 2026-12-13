/*
 * ReMoZ | storage | SynchronousScalarFifo
 *
 * Buffer fixed-width values in synchronous memory.
 * - Input: enq reserves a slot for each accepted word.
 * - Outputs: deq returns words in order; count includes prefetched words.
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._

/**
  * Reusable memory-backed FIFO for fixed-width scalar values.
  *
  * The FIFO retains the normal Decoupled contract while placing the frame-sized
  * payload in a synchronous addressed memory. A small elastic response queue
  * hides the memory read latency and reserves capacity before each read, so a
  * ready consumer can receive one value per cycle after the initial latency.
  * Occupancy includes values already prefetched into the response queue; this
  * prevents their memory addresses from being overwritten until consumption.
  *
  * `useExplicitBlockRam` selects the project-wide 1R1W block-memory primitive.
  * The inferred and explicit implementations intentionally share this exact
  * interface so family pipelines can compare physical mappings without format
  * or scheduling changes.
  */
class SynchronousScalarFifo(
    val entries: Int,
    val dataBits: Int,
    val responseDepth: Int = 3,
    val useExplicitBlockRam: Boolean = false
) extends Module {
  require(entries >= 2)
  require(dataBits >= 1)
  require(responseDepth >= 2)

  private val addressBits = log2Ceil(entries)
  private val countBits = log2Ceil(entries + 1)

  val io = IO(new Bundle {
    val enq = Flipped(Decoupled(UInt(dataBits.W)))
    val deq = Decoupled(UInt(dataBits.W))
    val count = Output(UInt(countBits.W))
  })

  private val responses = Module(new Queue(
    UInt(dataBits.W),
    entries = responseDepth,
    pipe = true,
    flow = false
  ))
  private val writePointerReg = RegInit(0.U(addressBits.W))
  private val readPointerReg = RegInit(0.U(addressBits.W))
  private val occupancyReg = RegInit(0.U(countBits.W))
  private val unissuedReg = RegInit(0.U(countBits.W))
  private val readPendingReg = RegInit(false.B)

  private def increment(pointer: UInt): UInt =
    Mux(pointer === (entries - 1).U, 0.U, pointer + 1.U)

  // The RAM cannot stall a read once issued. Count the pending word now,
  // or a downstream stall could leave it without a slot on the next cycle.
  private val reservedResponses =
    responses.io.count + readPendingReg.asUInt
  private val readIssue =
    unissuedReg =/= 0.U && reservedResponses < responseDepth.U

  private val inferredReadData = WireDefault(0.U(dataBits.W))
  private val explicitReadData = WireDefault(0.U(dataBits.W))

  if (useExplicitBlockRam) {
    val memory = Module(new ExplicitBlockRam1R1W(entries, dataBits))
    memory.io.clock := clock
    memory.io.readEnable := readIssue
    memory.io.readAddress := readPointerReg
    explicitReadData := memory.io.readData
    memory.io.writeEnable := io.enq.fire
    memory.io.writeAddress := writePointerReg
    memory.io.writeData := io.enq.bits
  } else {
    val memory = SyncReadMem(entries, UInt(dataBits.W))
    when(io.enq.fire) {
      memory.write(writePointerReg, io.enq.bits)
    }
    inferredReadData := memory.read(readPointerReg, readIssue)
  }

  private val memoryReadData =
    Mux(useExplicitBlockRam.B, explicitReadData, inferredReadData)

  responses.io.enq.valid := readPendingReg
  responses.io.enq.bits := memoryReadData
  when(readPendingReg) {
    assert(responses.io.enq.ready,
      "synchronous scalar FIFO must retain an accepted read response")
  }

  io.deq <> responses.io.deq
  io.enq.ready := occupancyReg < entries.U
  io.count := occupancyReg

  val enqueueFire = io.enq.fire
  val dequeueFire = io.deq.fire

  when(enqueueFire) {
    writePointerReg := increment(writePointerReg)
  }
  when(readIssue) {
    readPointerReg := increment(readPointerReg)
  }
  readPendingReg := readIssue

  when(enqueueFire && !dequeueFire) {
    occupancyReg := occupancyReg + 1.U
  }.elsewhen(!enqueueFire && dequeueFire) {
    occupancyReg := occupancyReg - 1.U
  }

  when(enqueueFire && !readIssue) {
    unissuedReg := unissuedReg + 1.U
  }.elsewhen(!enqueueFire && readIssue) {
    unissuedReg := unissuedReg - 1.U
  }

  assert(occupancyReg <= entries.U,
    "synchronous scalar FIFO occupancy cannot exceed its capacity")
  assert(unissuedReg <= occupancyReg,
    "unissued FIFO values must be included in total occupancy")
}

/** Emits a representative frame-depth 64 x 32-bit explicit-memory FIFO. */
object EmitSynchronousScalarFifo64x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SynchronousScalarFifo(64, 32, 3, useExplicitBlockRam = true),
    Array("--target-dir", "build/synchronous_scalar_fifo_64x32")
  )
}

/** Emits the same FIFO at the project's production-planning frame depth. */
object EmitSynchronousScalarFifo4096x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SynchronousScalarFifo(4096, 32, 3, useExplicitBlockRam = true),
    Array("--target-dir", "build/synchronous_scalar_fifo_4096x32")
  )
}
