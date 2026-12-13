/*
 * ReMoZ | infrastructure | RegisteredFrameWritePort
 *
 * - Inputs: cancel (Bool), write (ProvisionalFrameWrite), sealValid (Bool).
 * - Outputs: toStore (ProvisionalFrameWrite), toStoreSealValid (Bool).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util.Decoupled

/** An optional one-beat registered write boundary for AtomicFrameStore.
  * Writes have priority over a simultaneous seal, as on the direct interface.
  * A seal cannot overtake the final registered write. No word is accepted
  * outside the store's fill phase; cancellation discards the pending write.
  */
class RegisteredFrameWritePort extends Module {
  val io = IO(new Bundle {
    val cancel = Input(Bool())
    val write = Flipped(Decoupled(new ProvisionalFrameWrite))
    val toStore = Decoupled(new ProvisionalFrameWrite)
    val sealValid = Input(Bool()); val sealReady = Output(Bool())
    val toStoreSealValid = Output(Bool()); val toStoreSealReady = Input(Bool())
  })
  private val pending = RegInit(false.B)
  private val saved = Reg(new ProvisionalFrameWrite)
  private val live = !reset.asBool && !io.cancel
  io.write.ready := live && io.toStore.ready
  io.toStore.valid := live && pending
  io.toStore.bits := saved
  private val allowSeal = live && !pending && !io.write.valid
  io.toStoreSealValid := allowSeal && io.sealValid
  io.sealReady := allowSeal && io.toStoreSealReady
  when(io.cancel) { pending := false.B }
    .elsewhen(io.write.fire) { saved := io.write.bits; pending := true.B }
    .elsewhen(io.toStore.fire) { pending := false.B }
}

/** Typed composition; the original AtomicFrameStore remains the default. */
class RegisteredWriteAtomicFrameStore(files: AtomicStoreFiles) extends Module {
  val io = IO(new AtomicFrameStoreIO)
  private val store = Module(new AtomicFrameStore(files))
  private val pipe = Module(new RegisteredFrameWritePort)
  pipe.io.cancel := io.cancel; store.io.cancel := io.cancel
  store.io.command <> io.command
  pipe.io.write <> io.write; store.io.write <> pipe.io.toStore
  pipe.io.sealValid := io.sealValid; io.sealReady := pipe.io.sealReady
  store.io.sealValid := pipe.io.toStoreSealValid; pipe.io.toStoreSealReady := store.io.sealReady
  io.output <> store.io.output; io.status <> store.io.status
}
