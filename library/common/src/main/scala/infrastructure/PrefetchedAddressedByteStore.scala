/*
 * ReMoZ | infrastructure | PrefetchedAddressedByteStore
 *
 * - Inputs: writeEnable, writeAddress, writeData, lookupValid, lookupAddress, consume.
 * - Outputs: dataValid (Bool), data (UInt).
 */

package modularhwcomp.infrastructure

import chisel3._
import chisel3.util._
import modularhwcomp.manifest.StorageContracts
import modularhwcomp.manifest.schema.PortDirection
import modularhwcomp.manifest.registry.ContractBoundModule

/**
  * Retained byte store with a small latency-insensitive sequential read cache.
  *
  * A client presents the exact address it currently needs and holds that
  * address until `dataValid`.  `consume` retires the visible byte.  With block
  * RAM storage, the module keeps two tagged cache entries and speculatively
  * fetches address + 1 while the current byte is available.  Discontinuous
  * parser seeks remain correct because every cache entry and response carries
  * its physical address; a stale prefetched byte can delay, but never satisfy,
  * an unrelated lookup.
  *
  * The register-backed configuration remains a same-cycle addressed lookup,
  * matching [[AddressedByteStore]]. Writes and reads occupy separate
  * retain/replay phases.  A later retain phase may overwrite an address from
  * an earlier frame without resetting this module: the RAM-backed cache
  * invalidates that address and suppresses any older in-flight response so a
  * subsequent replay can only observe the newly committed byte.
  */
class PrefetchedAddressedByteStore(
    val depth: Int,
    val useBlockRam: Boolean = false,
    val enableSequentialPrefetch: Boolean = true,
    val forwardRamResponse: Boolean = false
) extends Module with ContractBoundModule {
  require(depth >= 2)

  override val nativeModuleContract =
    StorageContracts.prefetchedAddressedByteStore(
      depth, useBlockRam, enableSequentialPrefetch, forwardRamResponse)

  /** Complete physical realization of the three scalar/pulse endpoints. */
  override val nativePhysicalFieldPaths = Map(
    (PortDirection.Input, "write") ->
      Vector("writeEnable", "writeAddress", "writeData"),
    (PortDirection.Input, "lookup") ->
      Vector("lookupValid", "lookupAddress", "consume"),
    (PortDirection.Output, "data") ->
      Vector("dataValid", "data"))

  val addressBits: Int = math.max(1, log2Ceil(depth))

  val io = IO(new Bundle {
    val writeEnable  = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData    = Input(UInt(8.W))

    val lookupValid   = Input(Bool())
    val lookupAddress = Input(UInt(addressBits.W))
    val consume       = Input(Bool())
    val dataValid     = Output(Bool())
    val data          = Output(UInt(8.W))
  })

  val store = Module(new AddressedByteStore(depth, useBlockRam))
  store.io.writeEnable  := io.writeEnable
  store.io.writeAddress := io.writeAddress
  store.io.writeData    := io.writeData

  // The public lifecycle is phase separated.  Make an accidental overlap a
  // local protocol failure instead of inheriting implementation-dependent RAM
  // read-during-write behavior.
  assert(!(io.writeEnable && io.lookupValid),
    "PrefetchedAddressedByteStore requires separate retain and replay phases")

  if (!useBlockRam) {
    store.io.readEnable  := io.lookupValid
    store.io.readAddress := io.lookupAddress
    io.dataValid := io.lookupValid && store.io.readValid
    io.data := store.io.readData

    when(io.consume) {
      assert(io.dataValid,
        "PrefetchedAddressedByteStore consumed an unavailable register byte")
    }
  } else if (forwardRamResponse) {
    // An arriving, tagged synchronous RAM response can satisfy the demand
    // directly. Capture it only when the consumer stalls; never rely on
    // readData remaining meaningful after readValid deasserts.
    val responseAddress = Reg(UInt(addressBits.W))
    val heldValid = RegInit(false.B)
    val heldAddress = Reg(UInt(addressBits.W))
    val heldData = Reg(UInt(8.W))
    val arriving = io.lookupValid && store.io.readValid &&
      responseAddress === io.lookupAddress
    val held = io.lookupValid && heldValid && heldAddress === io.lookupAddress
    io.dataValid := arriving || held
    io.data := Mux(arriving, store.io.readData, heldData)

    // Retire/refill in one cycle. Never speculate across the last element,
    // or across a write phase. Discontinuous lookups pay a demand miss.
    val next = io.lookupAddress +& 1.U
    val demand = io.lookupValid && !io.dataValid
    val lookahead = enableSequentialPrefetch.B && io.consume &&
      io.dataValid && next < depth.U
    store.io.readEnable := demand || lookahead
    store.io.readAddress := Mux(demand, io.lookupAddress, next(addressBits - 1, 0))
    when(store.io.readEnable) { responseAddress := store.io.readAddress }
    when(arriving && !io.consume) {
      heldValid := true.B
      heldAddress := responseAddress
      heldData := store.io.readData
    }
    when((held && io.consume) || (io.writeEnable && heldAddress === io.writeAddress)) {
      heldValid := false.B
    }
    when(io.consume) { assert(io.dataValid, "cannot consume an unavailable response") }
  } else {
    val cacheValidReg = RegInit(VecInit(Seq.fill(2)(false.B)))
    val cacheAddressReg = Reg(Vec(2, UInt(addressBits.W)))
    val cacheDataReg = Reg(Vec(2, UInt(8.W)))
    val pendingReg = RegInit(false.B)
    val pendingAddressReg = Reg(UInt(addressBits.W))
    val pendingSlotReg = Reg(UInt(1.W))
    val pendingStaleReg = RegInit(false.B)

    val hit0 = cacheValidReg(0) &&
      cacheAddressReg(0) === io.lookupAddress
    val hit1 = cacheValidReg(1) &&
      cacheAddressReg(1) === io.lookupAddress
    val lookupHit = io.lookupValid && (hit0 || hit1)
    val hitSlot = Mux(hit1, 1.U, 0.U)

    io.dataValid := lookupHit
    io.data := Mux(hit1, cacheDataReg(1), cacheDataReg(0))

    val extendedNextAddress = io.lookupAddress +& 1.U
    val nextAddressInRange = extendedNextAddress < depth.U
    val nextAddress = extendedNextAddress(addressBits - 1, 0)
    val nextCached = cacheValidReg.zip(cacheAddressReg).map {
      case (valid, address) => valid && address === nextAddress
    }.reduce(_ || _)
    val pendingMatchesLookup = pendingReg &&
      pendingAddressReg === io.lookupAddress
    val pendingMatchesNext = pendingReg &&
      pendingAddressReg === nextAddress

    val needLookup = io.lookupValid && !lookupHit &&
      !pendingMatchesLookup
    val needPrefetch = enableSequentialPrefetch.B &&
      io.lookupValid && lookupHit &&
      nextAddressInRange && !nextCached && !pendingMatchesNext
    val issueRead = !pendingReg && (needLookup || needPrefetch)
    val issueAddress = Mux(needLookup, io.lookupAddress, nextAddress)

    // Prefer an invalid slot. If both are occupied, preserve the current hit
    // during prefetch and evict any other (possibly stale) entry.
    val replacementSlot = Mux(!cacheValidReg(0), 0.U,
      Mux(!cacheValidReg(1), 1.U,
        Mux(lookupHit && hit0, 1.U, 0.U)))

    store.io.readEnable := issueRead
    store.io.readAddress := issueAddress

    when(io.consume) {
      assert(io.dataValid,
        "PrefetchedAddressedByteStore consumed an unavailable cached byte")
      cacheValidReg(hitSlot) := false.B
    }

    // A write begins a new value epoch for exactly one address.  Invalidate a
    // resident line immediately.  If an older synchronous response for the
    // same address is still outstanding, remember that it must be discarded;
    // otherwise it could resurrect the pre-write byte after this cycle.
    when(io.writeEnable) {
      for (slot <- 0 until 2) {
        when(cacheValidReg(slot) &&
            cacheAddressReg(slot) === io.writeAddress) {
          cacheValidReg(slot) := false.B
        }
      }
      when(pendingReg && pendingAddressReg === io.writeAddress) {
        pendingStaleReg := true.B
      }
    }

    when(issueRead) {
      pendingReg := true.B
      pendingAddressReg := issueAddress
      pendingSlotReg := replacementSlot
      pendingStaleReg := false.B
      cacheValidReg(replacementSlot) := false.B
    }

    when(store.io.readValid) {
      assert(pendingReg,
        "PrefetchedAddressedByteStore received a read response without a request")
      val responseOverwrittenNow = io.writeEnable &&
        pendingAddressReg === io.writeAddress
      when(!pendingStaleReg && !responseOverwrittenNow) {
        cacheDataReg(pendingSlotReg) := store.io.readData
        cacheAddressReg(pendingSlotReg) := pendingAddressReg
        cacheValidReg(pendingSlotReg) := true.B
      }
      pendingReg := false.B
      pendingStaleReg := false.B
    }
  }

  // Preserve the constructor used by clients compiled before the opt-in alternative.
  def this(n: Int, ram: Boolean, prefetch: Boolean) = this(n, ram, prefetch, false)
}

object EmitPrefetchedAddressedByteStore4144 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PrefetchedAddressedByteStore(
      4144, useBlockRam = true, enableSequentialPrefetch = true),
    Array("--target-dir", "build/prefetched_addressed_byte_store_4144")
  )
}

object EmitPrefetchedAddressedByteStore4144NoPrefetch extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PrefetchedAddressedByteStore(
      4144, useBlockRam = true, enableSequentialPrefetch = false),
    Array("--target-dir",
      "build/prefetched_addressed_byte_store_4144_no_prefetch")
  )
}
