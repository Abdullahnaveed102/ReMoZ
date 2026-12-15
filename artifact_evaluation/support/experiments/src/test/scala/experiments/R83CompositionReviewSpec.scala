/*
 * ReMoZ | experiments | R83CompositionReviewSpec
 *
 * - Publish the actual rejected format diagnostic and corrected production connection.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.api.ScalarFormat
import modularhwcomp.formats.binary32oddlattice.{Binary32OddLatticeBlockFormat, Binary32OddLatticeBlockScheduledSerializerAddressed}
import modularhwcomp.manifest.{Binary32OddLatticeBlockScheduledSerializerAddressedContracts, BytePackingContracts, RawBlockArtifactStoreContracts, SparseMapNativeContracts, SzpFp32CodecContracts}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.sparsemap.SparseMapSimpleIntCompressor
import modularhwcomp.protocol._
import modularhwcomp.storage.RawBlockArtifactStoreAddressed
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Test-only composition mutations. No production datapath is modified. */
object R83CompositionReview {
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)

  // BEGIN VERIFIED API EXAMPLE
  class CheckedSpmPacker(wrongFormat: Boolean) extends Module {
    val codecContract = SparseMapNativeContracts.compressor(ScalarFormat.UInt(16), 16, 1)
    val actualFormat = codecContract.outputs.find(_.name == "out").get.payload
      .asInstanceOf[PayloadType.Bytes].formatIdentity
    val packContract = BytePackingContracts.packer(4,
      if (wrongFormat) Some(SzpFp32CodecContracts.streamFormatIdentity) else actualFormat)
    val compressor = Module(new SparseMapSimpleIntCompressor(16, 16, 1) with ContractBoundModule {
      override val nativeModuleContract = codecContract
    })
    val packer = Module(new BytePacker(4) with ContractBoundModule {
      override val nativeModuleContract = packContract
    })
    val producer = entry("compressor", codecContract)
    val consumer = entry("packer", packContract)
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r83.spm-packer"),
      Vector(producer, consumer), requireVerifiedPayloadShapes = true)
    ledger.connect(ledger.bindOutput(compressor, compressor.io.out, producer, "out"),
      ledger.bindInput(packer, packer.io.in, consumer, "in"))
    codecContract.inputs.foreach(p => ledger.parentOwned(producer, p.direction, p.name,
      "test caller supplies frame configuration and samples"))
    ledger.parentOwned(producer, PortDirection.Output, "result", "caller drains terminal status")
    ledger.externallyExposed(consumer, PortDirection.Output, "out", "packed output")
    val checkedGraph = ledger.seal()
    val io = IO(new Bundle {
      val cfg = Flipped(Decoupled(new SparseMapCodecConfig(16)))
      val in = Flipped(Decoupled(new SampleBeat(1, 16)))
      val result = Decoupled(new FrameResult(1))
      val out = Decoupled(new ByteBeat(4))
    })
    compressor.io.cfg <> io.cfg
    compressor.io.in <> io.in
    io.result <> compressor.io.result
    io.out <> packer.io.out
  }
  // END VERIFIED API EXAMPLE

  /**
    * Real BOL1 scheduled serializer (which contains the production commit
    * scheduler and payload serializer) connected to the real generic raw
    * artifact owner. The only changed wire is parent-owned raw release.
    *
    * A buggy parent releases the whole artifact after consuming the first
    * addressed response instead of waiting for byte-stream commit. The store
    * correctly fences outstanding reads, but cannot predict the serializer's
    * future reads. This deliberately tests a system obligation, not a module
    * defect or a claim that static compatibility proves runtime correctness.
    */
  class RawLifetimeComposition(prematureRelease: Boolean) extends Module {
    val io = IO(new Bundle {
      val cfg = Flipped(Decoupled(new BlockTag))
      val in = Flipped(Decoupled(new SampleBeat(1, 32)))
      val descriptor = Decoupled(new RawBlockArtifactDescriptor(4))
      val decision = Flipped(Decoupled(new Binary32OddLatticeBlockSelectionResult(4)))
      val out = Decoupled(new ByteBeat(1))
      val completion = Decoupled(new Binary32OddLatticeBlockCommitResult)
      val rawReleaseFire = Output(Bool())
      val rawReadFire = Output(Bool())
      val rawReadPending = Output(Bool())
      val storeError = Output(Bool())
      val serializerError = Output(Bool())
      val rawOwnerLive = Output(Bool())
    })
    val owner = Module(new RawBlockArtifactStoreAddressed(ScalarFormat.binary32, 4))
    val serializer = Module(new Binary32OddLatticeBlockScheduledSerializerAddressed(4))
    owner.io.cfg <> io.cfg
    owner.io.in <> io.in
    io.descriptor <> owner.io.descriptor
    serializer.io.decision <> io.decision
    serializer.io.errorBoundBits := "h3f800000".U
    owner.io.read <> serializer.io.rawRead
    serializer.io.rawReadOut <> owner.io.readOut
    io.out <> serializer.io.out
    io.completion <> serializer.io.completion
    serializer.io.candidateRead.ready := true.B
    serializer.io.candidateReadOut.valid := false.B
    serializer.io.candidateReadOut.bits := 0.U.asTypeOf(serializer.io.candidateReadOut.bits)
    serializer.io.candidateRelease.ready := true.B

    val tag = Reg(new BlockTag)
    val firstResponseSeen = RegInit(false.B)
    val injected = RegInit(false.B)
    when(io.cfg.fire) {
      tag := io.cfg.bits
      firstResponseSeen := false.B
      injected := false.B
    }
    when(owner.io.readOut.fire) { firstResponseSeen := true.B }
    val forceRelease = prematureRelease.B && firstResponseSeen && !injected
    owner.io.release.valid := Mux(forceRelease, true.B, serializer.io.rawRelease.valid)
    owner.io.release.bits.tag := Mux(forceRelease, tag, serializer.io.rawRelease.bits.tag)
    serializer.io.rawRelease.ready := owner.io.release.ready && !forceRelease
    when(forceRelease && owner.io.release.fire) { injected := true.B }
    io.rawReleaseFire := owner.io.release.fire
    io.rawReadFire := owner.io.read.fire
    io.rawReadPending := serializer.io.rawRead.valid && !serializer.io.rawRead.ready
    io.storeError := owner.io.error.valid
    io.serializerError := serializer.io.error.valid
    io.rawOwnerLive := owner.io.busy
  }
}

class R83CompositionReviewSpec extends AnyFlatSpec with ChiselScalatestTester {
  import R83CompositionReview._
  behavior of "R83 source-bound composition review"

  it should "publish the actual rejected format diagnostic and corrected production connection" in {
    val failure = intercept[Exception] {
      (new chisel3.stage.ChiselStage).emitChirrtl(new CheckedSpmPacker(true))
    }
    val chain = Iterator.iterate[Throwable](failure)(_.getCause).takeWhile(_ != null)
      .map(e => Option(e.getMessage).getOrElse("")).toVector
    val diagnostic = chain.find(_.contains("encoded format mismatch")).get
    assert(diagnostic.contains("compressor.out -> packer.in"))
    var corrected: CheckedSpmPacker = null
    val rtl = (new chisel3.stage.ChiselStage).emitChirrtl({
      corrected = new CheckedSpmPacker(false)
      corrected
    })
    assert(rtl.contains("circuit"))
    assert(corrected.checkedGraph.graph.edgeCount == 1)
    assert(corrected.checkedGraph.physicallyShapeVerifiedEndpointCount == 2)
    println("R83_API|bad=rejected|corrected=accepted|direct_edges=1|shape_verified=2|diagnostic=" +
      diagnostic.replace('\n', ' ').replace('|', '/'))
  }

  private def tag(target: BlockTag): Unit = {
    target.frameId.poke(83.U)
    target.blockIndex.poke(0.U)
    target.itemCount.poke(4.U)
    target.lastBlock.poke(true.B)
  }

  private def rawDecision(target: Binary32OddLatticeBlockSelectionResult): Unit = {
    tag(target.rawTag)
    tag(target.candidateTag)
    target.rawOwnerLive.poke(true.B)
    target.candidateOwnerLive.poke(false.B)
    target.serializeAvailable.poke(true.B)
    target.selectionStatus.poke(StreamStatus.Success)
    target.candidateStatus.poke(StreamStatus.ErrorBoundViolation)
    target.selectedMode.poke(Binary32OddLatticeBlockFormat.RawMode.U)
    target.scale.poke(0.S)
    target.base.poke(0.S)
    target.step.poke(0.U)
    target.bitWidth.poke(0.U)
    target.bypassCount.poke(0.U)
    target.numericCount.poke(0.U)
    target.bitmapByteCount.poke(0.U)
    target.codeBitCount.poke(0.U)
    target.codeByteCount.poke(0.U)
    target.bypassByteCount.poke(0.U)
    target.rawBlockByteCount.poke(18.U)
    target.candidateBlockByteCount.poke(0.U)
    target.selectedBlockByteCount.poke(18.U)
  }

  // This is a bounded-observation failure test, not an unbounded liveness proof.
  for (stalled <- Seq(false, true); mutation <- Seq(false, true)) {
    it should s"${if (mutation) "detect premature owner release" else "preserve owner until commit"} with stalled=$stalled" in {
      val scheduled = Binary32OddLatticeBlockScheduledSerializerAddressedContracts.serializer(4)
      val store = RawBlockArtifactStoreContracts.store(ScalarFormat.binary32, 4)
      assert(TypeCompatibility.ports(scheduled.outputs.find(_.name == "raw_release").get,
        store.inputs.find(_.name == "release").get) == TypeCompatibility.Direct)
      val words = Vector("3f800000", "c0200000", "7fc01234", "80000000")
        .map(BigInt(_, 16))
      val expected = Vector(Binary32OddLatticeBlockFormat.RawMode, 4) ++ words.flatMap(w =>
        Vector.tabulate(4)(b => ((w >> (8 * b)) & 255).toInt))
      test(new RawLifetimeComposition(mutation)) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.descriptor.ready.poke(false.B)
        dut.io.decision.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.completion.ready.poke(false.B)
        tag(dut.io.cfg.bits)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        words.zipWithIndex.foreach { case (w, i) =>
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.samples(0).poke(w.U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((i == 0).B)
          dut.io.in.bits.frameEnd.poke((i == words.size - 1).B)
          dut.io.in.ready.expect(true.B)
          dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)
        dut.io.descriptor.valid.expect(true.B)
        dut.io.descriptor.bits.artifactAvailable.expect(true.B)
        dut.io.descriptor.bits.selectionStatus.expect(StreamStatus.Success)
        dut.clock.step(if (stalled) 4 else 1)
        dut.io.descriptor.ready.poke(true.B)
        dut.clock.step()
        dut.io.descriptor.ready.poke(false.B)
        rawDecision(dut.io.decision.bits)
        dut.io.decision.valid.poke(true.B)
        dut.io.decision.ready.expect(true.B)
        dut.clock.step()
        dut.io.decision.valid.poke(false.B)

        val observed = ArrayBuffer.empty[Int]
        var releaseAt = -1
        var finalAt = -1
        var completeAt = -1
        var releaseBeforeCommit = false
        var readCount = 0
        var blockedReadCycles = 0
        var previousStalled: Option[(BigInt, Boolean)] = None
        for (cycle <- 0 until 240) {
          val ready = !stalled || (cycle % 7 >= 3 && !(cycle >= 10 && cycle < 25))
          dut.io.out.ready.poke(ready.B)
          dut.io.completion.ready.poke((cycle % 5 == 4).B)
          val valid = dut.io.out.valid.peek().litToBoolean
          val payload = (dut.io.out.bits.data.peek().litValue, dut.io.out.bits.frameEnd.peek().litToBoolean)
          previousStalled.foreach { held => assert(valid && held == payload,
            "serialized payload changed while stalled") }
          previousStalled = if (valid && !ready) Some(payload) else None
          if (valid && ready) {
            observed += payload._1.toInt
            if (payload._2) finalAt = cycle
          }
          if (dut.io.rawReadFire.peek().litToBoolean) readCount += 1
          if (dut.io.rawReadPending.peek().litToBoolean) blockedReadCycles += 1
          if (dut.io.rawReleaseFire.peek().litToBoolean) {
            releaseAt = cycle
            if (observed.size != expected.size) releaseBeforeCommit = true
          }
          if (dut.io.completion.valid.peek().litToBoolean) {
            if (completeAt < 0) completeAt = cycle
            dut.io.completion.bits.status.expect(StreamStatus.Success)
            dut.io.completion.bits.serialized.expect(true.B)
            dut.io.completion.bits.committedByteCount.expect(18.U)
          }
          dut.io.storeError.expect(false.B)
          dut.io.serializerError.expect(false.B)
          dut.clock.step()
        }
        if (mutation) {
          assert(releaseBeforeCommit && releaseAt >= 0)
          assert(observed.toVector == expected.take(6))
          assert(readCount == 1 && blockedReadCycles > 100)
          assert(completeAt == -1 && finalAt == -1)
          dut.io.rawOwnerLive.expect(false.B)
        } else {
          assert(observed.toVector == expected)
          assert(readCount == 4 && !releaseBeforeCommit)
          assert(finalAt >= 0 && releaseAt > finalAt && completeAt > releaseAt)
          dut.io.rawOwnerLive.expect(false.B)
        }
        println(s"R83_LIFETIME|mutation=$mutation|stalled=$stalled|static_compatible=true|expected_bytes=${expected.size}|observed_bytes=${observed.size}|reads=$readCount|blocked_read_cycles=$blockedReadCycles|release_cycle=$releaseAt|final_byte_cycle=$finalAt|completion_cycle=$completeAt|early_release_detected=$releaseBeforeCommit|observation_cycles=240")
      }
    }
  }
}
