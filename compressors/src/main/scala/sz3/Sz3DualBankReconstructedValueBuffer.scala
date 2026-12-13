/*
 * ReMoZ | sz3 | Sz3DualBankReconstructedValueBuffer
 *
 * Two-bank reconstructed-value store for overlapped inverse traversal.
 * - RTL emitters: EmitSz3DualBankReconstructedValueBuffer,
 *   EmitSz3DualBankReconstructedValueBufferExplicitBlockRam4096.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Two-bank reconstructed-value store for overlapped inverse traversal.
  *
  * Exactly one bank owns the active feedback computation while the other bank
  * may drain a previously reconstructed frame in sample-index order. Each bank
  * retains the verified synchronous-memory, epoch-validity, explicit-BRAM, and
  * three-credit prefetch behavior. A two-entry bank-order queue keeps output
  * frames in computation-completion order even when downstream output stalls.
  *
  * abortCurrent clears only the feedback bank. It deliberately leaves an older
  * draining bank and its order entry intact so a later frame failure cannot
  * corrupt an already completed frame.
  */
class Sz3DualBankReconstructedValueBuffer(
    val maxSamples: Int = 64,
    val useEpochValidity: Boolean = false,
    val validityEpochBits: Int = 8,
    val useBlockRamHint: Boolean = false,
    val useExplicitBlockRamValues: Boolean = false
) extends Module {
  require(maxSamples >= 2 && maxSamples <= 4096,
    "Sz3DualBankReconstructedValueBuffer supports 2..4096 entries")
  require(validityEpochBits >= 2 && validityEpochBits <= 16)
  require(!useBlockRamHint || useEpochValidity,
    "block-RAM hint requires epoch-tag validity storage")
  require(!useExplicitBlockRamValues || useEpochValidity,
    "explicit block RAM requires epoch-tag validity storage")
  require(!(useBlockRamHint && useExplicitBlockRamValues),
    "block-RAM hint and explicit value memory are separate candidates")

  val io = IO(new Sz3ReconstructedValueBufferIO(maxSamples))
  val abortCurrent = IO(Input(Bool()))

  val computeActiveReg = RegInit(false.B)
  val computeBankReg = RegInit(false.B)
  val bankBusyReg = RegInit(VecInit(Seq.fill(2)(false.B)))

  val bank0Reset =
    reset.asBool || (abortCurrent && computeActiveReg && !computeBankReg)
  val bank1Reset =
    reset.asBool || (abortCurrent && computeActiveReg && computeBankReg)

  private def makeBank(localReset: Bool) = withReset(localReset) {
    Module(new Sz3ReconstructedValueBufferSyncMem(
      maxSamples,
      useEpochValidity = useEpochValidity,
      validityEpochBits = validityEpochBits,
      useBlockRamHint = useBlockRamHint,
      useExplicitBlockRamValues = useExplicitBlockRamValues,
      enableOrderedDrain = true,
      enableOrderedDrainPrefetch = true
    ))
  }

  val bank0 = makeBank(bank0Reset)
  val bank1 = makeBank(bank1Reset)
  val drainOrder = Module(new Queue(UInt(1.W), 2))


  val bank0Available = !bankBusyReg(0) && bank0.io.cfg.ready
  val bank1Available = !bankBusyReg(1) && bank1.io.cfg.ready
  val selectedConfigBank = Mux(bank0Available, 0.U, 1.U)

  io.cfg.ready :=
    !computeActiveReg && (bank0Available || bank1Available)
  bank0.io.cfg.valid :=
    io.cfg.valid && io.cfg.ready && selectedConfigBank === 0.U
  bank1.io.cfg.valid :=
    io.cfg.valid && io.cfg.ready && selectedConfigBank === 1.U
  bank0.io.cfg.bits := io.cfg.bits
  bank1.io.cfg.bits := io.cfg.bits

  when(io.cfg.fire) {
    computeActiveReg := true.B
    computeBankReg := selectedConfigBank.asBool
    bankBusyReg(selectedConfigBank) := true.B
  }

  bank0.io.load.valid :=
    computeActiveReg && !computeBankReg && io.load.valid
  bank1.io.load.valid :=
    computeActiveReg && computeBankReg && io.load.valid
  bank0.io.load.bits := io.load.bits
  bank1.io.load.bits := io.load.bits
  io.load.ready := computeActiveReg &&
    Mux(computeBankReg, bank1.io.load.ready, bank0.io.load.ready)

  bank0.io.visit.valid :=
    computeActiveReg && !computeBankReg && io.visit.valid
  bank1.io.visit.valid :=
    computeActiveReg && computeBankReg && io.visit.valid
  bank0.io.visit.bits := io.visit.bits
  bank1.io.visit.bits := io.visit.bits
  io.visit.ready := computeActiveReg &&
    Mux(computeBankReg, bank1.io.visit.ready, bank0.io.visit.ready)

  io.operands.valid := computeActiveReg &&
    Mux(computeBankReg, bank1.io.operands.valid, bank0.io.operands.valid)
  io.operands.bits :=
    Mux(computeBankReg, bank1.io.operands.bits, bank0.io.operands.bits)
  bank0.io.operands.ready :=
    computeActiveReg && !computeBankReg && io.operands.ready
  bank1.io.operands.ready :=
    computeActiveReg && computeBankReg && io.operands.ready

  val selectedWriteReady =
    Mux(computeBankReg, bank1.io.write.ready, bank0.io.write.ready)
  val finalWriteIntent = io.write.valid && io.write.bits.frameEnd
  val writeMayProceed = !finalWriteIntent || drainOrder.io.enq.ready

  bank0.io.write.valid :=
    computeActiveReg && !computeBankReg &&
      io.write.valid && writeMayProceed
  bank1.io.write.valid :=
    computeActiveReg && computeBankReg &&
      io.write.valid && writeMayProceed
  bank0.io.write.bits := io.write.bits
  bank1.io.write.bits := io.write.bits
  io.write.ready :=
    computeActiveReg && selectedWriteReady && writeMayProceed

  val finalWrite = io.write.fire && io.write.bits.frameEnd
  drainOrder.io.enq.valid := finalWrite
  drainOrder.io.enq.bits := computeBankReg.asUInt

  when(finalWrite) {
    assert(drainOrder.io.enq.ready,
      "final feedback commit requires a reserved drain-order entry")
    computeActiveReg := false.B
  }

  val drainingBank = drainOrder.io.deq.bits(0)
  val selectedOutputValid =
    Mux(drainingBank, bank1.io.orderedOut.valid, bank0.io.orderedOut.valid)
  val selectedOutputBits =
    Mux(drainingBank, bank1.io.orderedOut.bits, bank0.io.orderedOut.bits)

  io.orderedOut.valid := drainOrder.io.deq.valid && selectedOutputValid
  io.orderedOut.bits := selectedOutputBits
  bank0.io.orderedOut.ready :=
    drainOrder.io.deq.valid && !drainingBank && io.orderedOut.ready
  bank1.io.orderedOut.ready :=
    drainOrder.io.deq.valid && drainingBank && io.orderedOut.ready
  drainOrder.io.deq.ready :=
    io.orderedOut.fire && io.orderedOut.bits.frameEnd

  when(drainOrder.io.deq.valid) {
    assert(bankBusyReg(drainingBank),
      "drain-order entries must reference an owned bank")
  }
  when(computeActiveReg) {
    assert(bankBusyReg(computeBankReg.asUInt),
      "the feedback bank must remain owned while computation is active")
    when(drainOrder.io.deq.valid) {
      assert(computeBankReg =/= drainingBank,
        "feedback and ordered drain must use different banks")
    }
  }
  when(drainOrder.io.deq.fire) {
    assert(io.orderedOut.bits.frameEnd,
      "a bank may be released only by its final ordered sample")
    bankBusyReg(drainingBank) := false.B
  }

  val computeErrorValid = computeActiveReg && Mux(
    computeBankReg, bank1.io.error.valid, bank0.io.error.valid)
  io.error.valid := computeErrorValid
  io.error.bits :=
    Mux(computeBankReg, bank1.io.error.bits, bank0.io.error.bits)

  when(computeActiveReg && (abortCurrent || computeErrorValid)) {
    bankBusyReg(computeBankReg.asUInt) := false.B
    computeActiveReg := false.B
  }
}

/** Emits the standalone two-bank, prefetched 64-entry inverse store. */
object EmitSz3DualBankReconstructedValueBuffer extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DualBankReconstructedValueBuffer(64),
    Array(
      "--target-dir",
      "build/sz3_dual_bank_reconstructed_value_buffer"
    )
  )
}

/**
  * Emits the selected ping-pong inverse store at the 4,096-sample planning
  * bound. Each bank uses epoch validity plus an explicit value block RAM, so
  * this measures the actual compute/drain architecture rather than
  * extrapolating from the previously qualified single-bank primitive.
  */
object EmitSz3DualBankReconstructedValueBufferExplicitBlockRam4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3DualBankReconstructedValueBuffer(
      maxSamples = 4096,
      useEpochValidity = true,
      useExplicitBlockRamValues = true
    ),
    Array(
      "--target-dir",
      "build/sz3_dual_bank_reconstructed_value_buffer_explicit_bram_4096"
    )
  )
}
