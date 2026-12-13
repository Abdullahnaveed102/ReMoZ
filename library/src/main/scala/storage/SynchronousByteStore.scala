/*
 * ReMoZ | storage | SynchronousByteStore
 *
 * - Inputs: write (AddressedByteWrite), read (TaggedByteRead).
 * - Output: out (TaggedByteResponse).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._

/** Addressed scalar-byte write accepted by [[SynchronousByteStore]]. */
class AddressedByteWrite(val maxBytes: Int) extends Bundle {
  require(maxBytes >= 2)

  val address = UInt(log2Ceil(maxBytes).W)
  val data = UInt(8.W)
}

/** Tagged addressed read accepted by [[SynchronousByteStore]]. */
class TaggedByteRead(val maxBytes: Int, val tagBits: Int) extends Bundle {
  require(maxBytes >= 2)
  require(tagBits >= 1)

  val address = UInt(log2Ceil(maxBytes).W)
  val tag = UInt(tagBits.W)
}

/** Byte and unchanged request tag returned by [[SynchronousByteStore]]. */
class TaggedByteResponse(val tagBits: Int) extends Bundle {
  require(tagBits >= 1)

  val data = UInt(8.W)
  val tag = UInt(tagBits.W)
}

/**
  * Reusable addressed byte store with a synchronous FPGA-memory read contract.
  *
  * Writes and read requests use independent Decoupled ports, with writes taking
  * priority if both are presented. A request tag crosses the one-cycle memory
  * latency beside the byte and is retained in a small response queue. Credits
  * reserve queue capacity at request acceptance, so reads can issue every cycle
  * until downstream backpressure consumes the bounded response capacity.
  *
  * The controller intentionally prevents writes while read responses remain
  * outstanding. This single-frame phase discipline makes one physical memory
  * sufficient and maps naturally to the collect-then-replay format controllers
  * used by several compressor families.
  */
class SynchronousByteStore(
    val maxBytes: Int = 8192,
    val tagBits: Int = 2,
    val responseDepth: Int = 3
) extends Module {
  require(maxBytes >= 2)
  require(tagBits >= 1)
  require(responseDepth >= 2)

  private val reservedBits = log2Ceil(responseDepth + 1)

  val io = IO(new Bundle {
    val write = Flipped(Decoupled(new AddressedByteWrite(maxBytes)))
    val read = Flipped(Decoupled(new TaggedByteRead(maxBytes, tagBits)))
    val out = Decoupled(new TaggedByteResponse(tagBits))
  })

  private val storage = SyncReadMem(maxBytes, UInt(8.W))
  private val responses = Module(new Queue(
    new TaggedByteResponse(tagBits),
    entries = responseDepth,
    pipe = true,
    flow = false
  ))

  private val readPendingReg = RegInit(false.B)
  private val pendingTagReg = Reg(UInt(tagBits.W))
  private val reservedReg = RegInit(0.U(reservedBits.W))

  // A write begins only after every earlier read response has drained. Read
  // issue gives priority to an asserted writer, avoiding a two-valid deadlock.
  io.write.ready := !readPendingReg && reservedReg === 0.U
  io.read.ready :=
    !io.write.valid && reservedReg < responseDepth.U

  when(io.write.fire) {
    storage.write(io.write.bits.address, io.write.bits.data)
  }

  val readFire = io.read.fire
  val readData = storage.read(io.read.bits.address, readFire)
  readPendingReg := readFire
  when(readFire) {
    pendingTagReg := io.read.bits.tag
  }

  responses.io.enq.valid := readPendingReg
  responses.io.enq.bits.data := readData
  responses.io.enq.bits.tag := pendingTagReg
  when(readPendingReg) {
    assert(responses.io.enq.ready,
      "accepted synchronous byte read must retain response capacity")
  }

  io.out <> responses.io.deq

  when(readFire && !io.out.fire) {
    reservedReg := reservedReg + 1.U
  }.elsewhen(!readFire && io.out.fire) {
    reservedReg := reservedReg - 1.U
  }

  assert(reservedReg <= responseDepth.U,
    "synchronous byte-store reservations cannot exceed response depth")
}

/** Emits the 8 KiB tagged synchronous byte store for characterization. */
object EmitSynchronousByteStore8192 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SynchronousByteStore(8192, 2, 3),
    Array("--target-dir", "build/synchronous_byte_store_8192")
  )
}
