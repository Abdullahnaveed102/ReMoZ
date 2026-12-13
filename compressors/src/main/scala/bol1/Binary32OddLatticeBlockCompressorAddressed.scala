/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCompressorAddressed
 *
 * - Inputs: command (Binary32OddLatticeBlockCompressionCommand), in (SampleBeat).
 * - Outputs: out, completion, error, busy.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  FramedBinary32ToCanonicalDyadic,
  FramedCanonicalDyadicToScaledInt64,
  FramedFloatingDomainSplitter
}
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.binary32oddlattice.{
  Binary32OddLatticeBlockCostCalculator,
  Binary32OddLatticeBlockScheduledSerializerAddressed,
  Binary32OddLatticeBlockStrictSelector
}
import modularhwcomp.protocol._
import modularhwcomp.storage.RawBlockArtifactStoreAddressed
import modularhwcomp.manifest.{Bol1PhysicalComposition, Binary32OddLatticeBlockCompressorAddressedInstanceGraphs}
import modularhwcomp.manifest.registry.ContractBoundModule
import modularhwcomp.manifest.schema.PortDirection

/**
  * Connected forward service for one independently tagged BOL1 block.
  *
  * Every accepted source beat is atomically forked into a durable raw owner and
  * the reusable binary32 representation/scaling path.  The latter constructs
  * and proves an odd-lattice candidate against addressed reads of the retained
  * original.  A second durable owner derives candidate width and bypass count;
  * exact cost and strict selection then choose candidate only when its complete
  * canonical byte record is strictly smaller than raw.  The scheduled
  * serializer retains both owners until the selected final byte transfers and
  * releases them independently before publishing completion.
  *
  * Candidate construction failure is intentionally not a block failure: the
  * exact raw owner remains the authoritative fallback.  The durable completion
  * token, rather than the diagnostic error pulse, is the block commit result.
  * This module emits no frame header and is therefore a block service, not a
  * complete compressor.
  */
class Binary32OddLatticeBlockCompressorAddressed(
    val maxBlockSize: Int = 64,
    val checkPhysicalConnections: Boolean = true
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 addressed block compressor capacity must be in [1, 64]"
  )

  val io = IO(new Bundle {
    val command = Flipped(Decoupled(
      new Binary32OddLatticeBlockCompressionCommand(maxBlockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new ByteBeat(1))
    val completion = Decoupled(new Binary32OddLatticeBlockCommitResult)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val wiring = new Bol1PhysicalComposition.Wiring(
    Binary32OddLatticeBlockCompressorAddressedInstanceGraphs.implementation64Identity,
    Bol1PhysicalComposition.forwardEntries(maxBlockSize), maxBlockSize,
    checkPhysicalConnections)
  private val rawStore = Module(new RawBlockArtifactStoreAddressed(
    ScalarFormat.binary32, maxBlockSize) with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("rawstore64").contract
    override def desiredName: String = "RawBlockArtifactStoreAddressed"
  })
  private val splitter = Module(new FramedFloatingDomainSplitter(
    ScalarFormat.binary32, lanes = 1) with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("splitter1").contract
    override def desiredName: String = "FramedFloatingDomainSplitter"
  })
  private val dyadic = Module(new FramedBinary32ToCanonicalDyadic(lanes = 1)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("dyadic1").contract
    override def desiredName: String = "FramedBinary32ToCanonicalDyadic"
  })
  private val scaler = Module(
    new FramedCanonicalDyadicToScaledInt64(maxBlockSize) with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("scaler64").contract
    override def desiredName: String = "FramedCanonicalDyadicToScaledInt64"
  })
  private val proof = Module(new Binary32OddLatticeProofBlock(maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("proof64").contract
    override def desiredName: String = "Binary32OddLatticeProofBlock"
  })
  private val candidateStore = Module(
    new Binary32OddLatticeCandidateArtifactStoreAddressed(maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("candidatestore64").contract
    override def desiredName: String = "Binary32OddLatticeCandidateArtifactStoreAddressed"
  })
  private val cost = Module(
    new Binary32OddLatticeBlockCostCalculator(maxBlockSize) with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("cost64").contract
    override def desiredName: String = "Binary32OddLatticeBlockCostCalculator"
  })
  private val selector = Module(
    new Binary32OddLatticeBlockStrictSelector(maxBlockSize) with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("selector64").contract
    override def desiredName: String = "Binary32OddLatticeBlockStrictSelector"
  })
  private val scheduled = Module(
    new Binary32OddLatticeBlockScheduledSerializerAddressed(maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = wiring.instance("scheduled64").contract
    override def desiredName: String = "Binary32OddLatticeBlockScheduledSerializerAddressed"
  })

  private val activeReg = RegInit(false.B)
  private val commandReg = Reg(
    new Binary32OddLatticeBlockCompressionCommand(maxBlockSize))
  private val rawConfigPendingReg = RegInit(false.B)
  private val scaleConfigPendingReg = RegInit(false.B)
  private val rawDescriptorSeenReg = RegInit(false.B)
  private val rawDescriptorAvailableReg = RegInit(false.B)
  private val errorReportedReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)

  errorValidReg := false.B

  io.command.ready := !activeReg
  when(io.command.fire) {
    commandReg := io.command.bits
    activeReg := true.B
    rawConfigPendingReg := true.B
    scaleConfigPendingReg := true.B
    rawDescriptorSeenReg := false.B
    rawDescriptorAvailableReg := false.B
    errorReportedReg := false.B
  }

  rawStore.io.cfg.valid := activeReg && rawConfigPendingReg
  rawStore.io.cfg.bits := commandReg.tag
  scaler.io.cfg.valid := activeReg && scaleConfigPendingReg
  scaler.io.cfg.bits := commandReg.tag
  when(rawStore.io.cfg.fire) {
    rawConfigPendingReg := false.B
  }
  when(scaler.io.cfg.fire) {
    scaleConfigPendingReg := false.B
  }

  wiring.connect(splitter, splitter.io.out, "splitter1", "out",
    dyadic, dyadic.io.in, "dyadic1", "in")
  wiring.connect(dyadic, dyadic.io.out, "dyadic1", "out",
    scaler, scaler.io.in, "scaler64", "in")

  // Atomic two-consumer fork. Neither child can observe a source position
  // unless both accept that same position on the same edge.
  private val captureEnabled =
    activeReg && !rawConfigPendingReg && !scaleConfigPendingReg
  io.in.ready := captureEnabled &&
    rawStore.io.in.ready && splitter.io.in.ready
  rawStore.io.in.valid :=
    captureEnabled && io.in.valid && splitter.io.in.ready
  rawStore.io.in.bits := io.in.bits
  splitter.io.in.valid :=
    captureEnabled && io.in.valid && rawStore.io.in.ready
  splitter.io.in.bits := io.in.bits

  // The raw descriptor is normally accepted well before the scaler finishes
  // its block scan. Make that ownership dependency explicit so a future
  // lower-latency scaler cannot launch proof reads before the fallback owner
  // has published its outcome.
  proof.io.command.valid :=
    scaler.io.decision.valid && rawDescriptorSeenReg
  proof.io.command.bits.scaleDecision := scaler.io.decision.bits
  proof.io.command.bits.errorBoundBits := commandReg.errorBoundBits
  scaler.io.decision.ready :=
    proof.io.command.ready && rawDescriptorSeenReg
  wiring.connect(scaler, scaler.io.out, "scaler64", "out",
    proof, proof.io.scaledIn, "proof64", "scaled_in")

  wiring.connect(proof, proof.io.decision, "proof64", "decision",
    candidateStore, candidateStore.io.decision, "candidatestore64", "decision")
  wiring.connect(proof, proof.io.candidate, "proof64", "candidate",
    candidateStore, candidateStore.io.candidateIn, "candidatestore64", "candidate_in")
  wiring.connect(candidateStore, candidateStore.io.descriptor, "candidatestore64", "descriptor",
    cost, cost.io.descriptor, "cost64", "descriptor")
  wiring.connect(rawStore, rawStore.io.descriptor, "rawstore64", "descriptor",
    selector, selector.io.rawDescriptor, "selector64", "raw_descriptor")
  when(rawStore.io.descriptor.fire) {
    rawDescriptorSeenReg := true.B
    rawDescriptorAvailableReg :=
      rawStore.io.descriptor.bits.artifactAvailable
  }
  when(scaler.io.decision.valid && rawDescriptorSeenReg) {
    assert(
      !scaler.io.decision.bits.candidateAvailable ||
        rawDescriptorAvailableReg,
      "an available BOL1 candidate requires a live exact raw owner"
    )
  }
  wiring.connect(cost, cost.io.cost, "cost64", "cost",
    selector, selector.io.cost, "selector64", "cost")
  wiring.connect(selector, selector.io.decision, "selector64", "decision",
    scheduled, scheduled.io.decision, "scheduled64", "decision")
  scheduled.io.errorBoundBits := commandReg.errorBoundBits

  // The proof engine and serializer share the one-port raw owner at disjoint
  // dataflow phases. Retain the accepted request owner explicitly so a
  // synchronous, arbitrarily backpressured response cannot be misrouted after
  // the request valid signal drops.
  private val rawResponseOwnerValidReg = RegInit(false.B)
  private val rawResponseOwnerProofReg = RegInit(false.B)
  private val chooseProofRead = proof.io.rawRead.valid
  private val chooseSerializerRead =
    !chooseProofRead && scheduled.io.rawRead.valid

  when(activeReg) {
    assert(
      !(proof.io.rawRead.valid && scheduled.io.rawRead.valid),
      "BOL1 proof and serialization raw-read phases must be disjoint"
    )
  }

  rawStore.io.read.valid :=
    !rawResponseOwnerValidReg &&
      (chooseProofRead || chooseSerializerRead)
  rawStore.io.read.bits.tag := Mux(
    chooseProofRead,
    proof.io.rawRead.bits.tag,
    scheduled.io.rawRead.bits.tag)
  rawStore.io.read.bits.position := Mux(
    chooseProofRead,
    proof.io.rawRead.bits.position,
    scheduled.io.rawRead.bits.position)
  proof.io.rawRead.ready :=
    !rawResponseOwnerValidReg && chooseProofRead && rawStore.io.read.ready
  scheduled.io.rawRead.ready :=
    !rawResponseOwnerValidReg && chooseSerializerRead &&
      rawStore.io.read.ready

  when(rawStore.io.read.fire) {
    rawResponseOwnerValidReg := true.B
    rawResponseOwnerProofReg := chooseProofRead
  }

  proof.io.rawResponse.valid :=
    rawStore.io.readOut.valid && rawResponseOwnerValidReg &&
      rawResponseOwnerProofReg
  proof.io.rawResponse.bits.tag := rawStore.io.readOut.bits.tag
  proof.io.rawResponse.bits.position := rawStore.io.readOut.bits.position
  proof.io.rawResponse.bits.storedBits :=
    rawStore.io.readOut.bits.storedBits

  scheduled.io.rawReadOut.valid :=
    rawStore.io.readOut.valid && rawResponseOwnerValidReg &&
      !rawResponseOwnerProofReg
  scheduled.io.rawReadOut.bits := rawStore.io.readOut.bits
  rawStore.io.readOut.ready := Mux(
    rawResponseOwnerProofReg,
    proof.io.rawResponse.ready,
    scheduled.io.rawReadOut.ready)
  when(rawStore.io.readOut.fire) {
    rawResponseOwnerValidReg := false.B
  }

  wiring.connect(scheduled, scheduled.io.candidateRead, "scheduled64", "candidate_read",
    candidateStore, candidateStore.io.read, "candidatestore64", "read")
  wiring.connect(candidateStore, candidateStore.io.readOut, "candidatestore64", "read_out",
    scheduled, scheduled.io.candidateReadOut, "scheduled64", "candidate_read_out")
  wiring.connect(scheduled, scheduled.io.rawRelease, "scheduled64", "raw_release",
    rawStore, rawStore.io.release, "rawstore64", "release")
  wiring.connect(scheduled, scheduled.io.candidateRelease, "scheduled64", "candidate_release",
    candidateStore, candidateStore.io.release, "candidatestore64", "release")

  // These ports are verified physically but remain controller obligations:
  // the checker does not prove atomic fanout, arbitration or owner lifetimes.
  wiring.parentIn(rawStore, rawStore.io.cfg, "rawstore64", "cfg", "command tag fanout")
  wiring.parentIn(rawStore, rawStore.io.in, "rawstore64", "in", "atomic source/raw fork")
  wiring.parentIn(splitter, splitter.io.in, "splitter1", "in", "atomic source/raw fork")
  wiring.parentIn(scaler, scaler.io.cfg, "scaler64", "cfg", "command tag fanout")
  wiring.parentOut(scaler, scaler.io.decision, "scaler64", "decision", "proof-command construction after raw ownership")
  wiring.parentIn(proof, proof.io.command, "proof64", "command", "scale decision plus configured bound")
  wiring.parentOut(proof, proof.io.rawRead, "proof64", "raw_read", "phase-exclusive addressed read arbitration")
  wiring.parentIn(proof, proof.io.rawResponse, "proof64", "raw_response", "retained request-owner response routing")
  wiring.parentIn(rawStore, rawStore.io.read, "rawstore64", "read", "phase-exclusive addressed read arbitration")
  wiring.parentOut(rawStore, rawStore.io.readOut, "rawstore64", "read_out", "retained request-owner response routing")
  wiring.parentOut(scheduled, scheduled.io.rawRead, "scheduled64", "raw_read", "phase-exclusive addressed read arbitration")
  wiring.parentIn(scheduled, scheduled.io.rawReadOut, "scheduled64", "raw_read_out", "retained request-owner response routing")
  wiring.externalOut(scheduled, scheduled.io.out, "scheduled64", "out", "selected block bytes exposed unchanged")
  wiring.externalOut(scheduled, scheduled.io.completion, "scheduled64", "completion", "quiescent commit result exposed unchanged")
  wiring.account("scheduled64", PortDirection.Input, "error_bound_bits", "retained frame bound")
  Vector("rawstore64", "candidatestore64", "selector64", "scheduled64").foreach { key =>
    wiring.account(key, PortDirection.Output, "error", "parent priority diagnostic reduction")
    wiring.account(key, PortDirection.Output, "busy", "parent busy reduction")
  }
  wiring.account("cost64", PortDirection.Output, "error", "parent priority diagnostic reduction")
  private[modularhwcomp] val checkedPhysicalComposition = wiring.seal()

  io.out <> scheduled.io.out
  io.completion <> scheduled.io.completion
  when(io.completion.fire) {
    activeReg := false.B
    rawConfigPendingReg := false.B
    scaleConfigPendingReg := false.B
    rawDescriptorSeenReg := false.B
    rawDescriptorAvailableReg := false.B
    rawResponseOwnerValidReg := false.B
  }

  private val childErrorValid =
    rawStore.io.error.valid || candidateStore.io.error.valid ||
      cost.io.error.valid || selector.io.error.valid ||
      scheduled.io.error.valid
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    Seq(
      scheduled.io.error.valid -> scheduled.io.error.bits,
      selector.io.error.valid -> selector.io.error.bits,
      rawStore.io.error.valid -> rawStore.io.error.bits,
      candidateStore.io.error.valid -> candidateStore.io.error.bits,
      cost.io.error.valid -> cost.io.error.bits
    ))
  when(activeReg && childErrorValid && !errorReportedReg) {
    errorValidReg := true.B
    errorStatusReg := childErrorStatus
    errorReportedReg := true.B
  }

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || rawConfigPendingReg || scaleConfigPendingReg ||
    rawResponseOwnerValidReg || rawStore.io.busy ||
    candidateStore.io.busy || selector.io.busy || scheduled.io.busy
}

/** Emits the connected block-64 BOL1 forward service. */
object EmitBinary32OddLatticeBlockCompressorAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockCompressorAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_compressor_addressed64"
    )
  )
}
