/*
 * ReMoZ | experiments | NativeCompleteCodecCompositionsSpec
 *
 * - Cover empty/raw/sparse/tied/partial multiblock frames under contiguous and
 *   adversarial schedules.
 * - Preserve pinned upstream bytes and numeric reconstruction across bounds, full/partial
 *   blocks and frame reuse.
 */

package modularhwcomp.experiments.nativecodec

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol._
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import scala.collection.mutable.ArrayBuffer

/**
  * Independent complete-codec checks: SPM bytes are computed from a standalone
  * mathematical model; SZp bytes are pinned software fixtures and inverse
  * words are also recomputed by Java's FP32/FP64 arithmetic. No oracle calls
  * the connected hardware decoder or copies its output as expected values.
  */
class NativeCompleteCodecCompositionsSpec extends AnyFlatSpec with ChiselScalatestTester {
  private val frameRows = ArrayBuffer.empty[String]
  private def configure(command: FrameCommand, count: Int, bytes: Int,
      bits: Int, frameId: Int, forward: Boolean): Unit = {
    command.contractVersion.poke(1.U)
    command.frameId.poke(frameId.U)
    command.inputCountKnown.poke(true.B)
    command.inputItemCount.poke((if (forward) count else bytes).U)
    command.sourceCountKnown.poke(true.B)
    command.sourceItemCount.poke(count.U)
    command.elementBits.poke(bits.U)
    command.signedData.poke(false.B)
    command.flags.poke(0.U)
  }

  private def init[C <: Data](io: NativeCodecCompositionIO[C], clock: Clock): Unit = {
    io.forwardCfg.valid.poke(false.B)
    io.inverseCfg.valid.poke(false.B)
    io.in.valid.poke(false.B)
    io.out.ready.poke(false.B)
    io.forwardResult.ready.poke(false.B)
    io.inverseResult.ready.poke(false.B)
    clock.step()
  }

  private def command[C <: Data](io: NativeCodecCompositionIO[C], clock: Clock): Unit = {
    io.forwardCfg.valid.poke(true.B)
    io.inverseCfg.valid.poke(true.B)
    var f = false
    var i = false
    var cycles = 0
    while ((!f || !i) && cycles < 100) {
      val fireF = !f && io.forwardCfg.ready.peek().litToBoolean
      val fireI = !i && io.inverseCfg.ready.peek().litToBoolean
      clock.step()
      f ||= fireF
      i ||= fireI
      io.forwardCfg.valid.poke((!f).B)
      io.inverseCfg.valid.poke((!i).B)
      cycles += 1
    }
    assert(f && i, "both independent parent-owned commands must commit")
  }

  private case class SampleSnapshot(value: BigInt, count: BigInt,
      start: Boolean, end: Boolean)
  private def snapshot(beat: SampleBeat): SampleSnapshot = SampleSnapshot(
    beat.samples(0).peek().litValue, beat.nSamples.peek().litValue,
    beat.frameStart.peek().litToBoolean, beat.frameEnd.peek().litToBoolean)

  private case class ResultSnapshot(frame: BigInt, status: BigInt, sourceId: BigInt,
      input: BigInt, items: BigInt, bytes: BigInt, blocks: BigInt)
  private def result(beat: FrameResult): ResultSnapshot = ResultSnapshot(
    beat.frameId.peek().litValue, beat.status.peek().litValue, beat.sourceId.peek().litValue,
    beat.inputItems.peek().litValue, beat.outputItems(0).peek().litValue,
    beat.outputBytes(0).peek().litValue, beat.blockCount.peek().litValue)

  /**
    * Legal persistent producer requests, periodic gaps and long sink stalls;
    * monitors all accepted scalar bytes plus packed low-byte lane order.
    * Retained result/out payloads must remain stable during backpressure.
    */
  private def runFrame[C <: Data](io: NativeCodecCompositionIO[C], clock: Clock,
      source: Vector[BigInt], encoded: Vector[Int], reconstructed: Vector[BigInt],
      frameId: Int, sampleBits: Int, expectedBlocks: Int, schedule: Int,
      profileMode: String = "checked"): Int = {
    command(io, clock)
    val observedBytes = ArrayBuffer.empty[Int]
    val observedPacked = ArrayBuffer.empty[Int]
    val observedSamples = ArrayBuffer.empty[BigInt]
    var inputIndex = 0
    var presenting = false
    var cycles = 0
    var heldSample = Option.empty[SampleSnapshot]
    var heldForward = Option.empty[ResultSnapshot]
    var heldInverse = Option.empty[ResultSnapshot]
    val inputEdges = ArrayBuffer.empty[Int]
    val encodedEdges = ArrayBuffer.empty[Int]
    val packedEdges = ArrayBuffer.empty[Int]
    val outputEdges = ArrayBuffer.empty[Int]
    var sourceBlocked = 0
    var sinkBlocked = 0
    while ((observedSamples.size < reconstructed.size ||
        !io.forwardResult.valid.peek().litToBoolean ||
        !io.inverseResult.valid.peek().litToBoolean) && cycles < 70000) {
      if (!presenting && inputIndex < source.size &&
          (schedule == 0 || (cycles % 7 != 1 && cycles % 11 != 4))) presenting = true
      io.in.valid.poke(presenting.B)
      if (inputIndex < source.size) {
        io.in.bits.samples(0).poke(source(inputIndex).U)
        io.in.bits.nSamples.poke(1.U)
        io.in.bits.frameStart.poke((inputIndex == 0).B)
        io.in.bits.frameEnd.poke((inputIndex + 1 == source.size).B)
      }
      val ready = schedule == 0 ||
        (cycles % 13 >= 5 && !(cycles >= 100 && cycles < 211))
      io.out.ready.poke(ready.B)
      if (io.encoded.valid.peek().litToBoolean) {
        encodedEdges += cycles
        io.encoded.bits.nBytes.expect(1.U)
        io.encoded.bits.frameStart.expect(observedBytes.isEmpty.B)
        io.encoded.bits.frameEnd.expect((observedBytes.size + 1 == encoded.size).B)
        observedBytes += io.encoded.bits.data.peek().litValue.toInt
      }
      if (io.packed.valid.peek().litToBoolean) {
        packedEdges += cycles
        val count = io.packed.bits.nBytes.peek().litValue.toInt
        assert(count >= 1 && count <= 4)
        io.packed.bits.frameStart.expect(observedPacked.isEmpty.B)
        io.packed.bits.frameEnd.expect((observedPacked.size + count == encoded.size).B)
        val data = io.packed.bits.data.peek().litValue
        assert((data >> (8 * count)) == 0,
          "unused packed high lanes must be canonical zero")
        (0 until count).foreach(lane => observedPacked += ((data >> (8 * lane)) & 255).toInt)
      }
      val outValid = io.out.valid.peek().litToBoolean
      if (heldSample.nonEmpty) {
        assert(outValid, "sample valid was withdrawn during a sink stall")
        assert(snapshot(io.out.bits) == heldSample.get,
          "sample payload changed during backpressure")
      }
      if (outValid && ready) {
        outputEdges += cycles
        io.out.bits.nSamples.expect(1.U)
        io.out.bits.frameStart.expect(observedSamples.isEmpty.B)
        io.out.bits.frameEnd.expect((observedSamples.size + 1 == reconstructed.size).B)
        observedSamples += io.out.bits.samples(0).peek().litValue
      }
      heldSample = if (outValid && !ready) Some(snapshot(io.out.bits)) else None
      if (heldForward.nonEmpty) {
        assert(io.forwardResult.valid.peek().litToBoolean)
        assert(result(io.forwardResult.bits) == heldForward.get)
      }
      if (heldInverse.nonEmpty) {
        assert(io.inverseResult.valid.peek().litToBoolean)
        assert(result(io.inverseResult.bits) == heldInverse.get)
      }
      if (io.forwardResult.valid.peek().litToBoolean) heldForward = Some(result(io.forwardResult.bits))
      if (io.inverseResult.valid.peek().litToBoolean) heldInverse = Some(result(io.inverseResult.bits))
      val inFire = presenting && io.in.ready.peek().litToBoolean
      if (inFire) inputEdges += cycles
      if (presenting && !io.in.ready.peek().litToBoolean) sourceBlocked += 1
      if (outValid && !ready) sinkBlocked += 1
      clock.step()
      if (inFire) { inputIndex += 1; presenting = false }
      cycles += 1
    }
    io.in.valid.poke(false.B)
    assert(cycles < 70000, s"complete codec timed out at frame=$frameId, input=$inputIndex, output=${observedSamples.size}")
    assert(inputIndex == source.size)
    assert(observedBytes.toVector == encoded, "complete compressor bytes differ from independent oracle")
    assert(observedPacked.toVector == encoded, "generic width conversion changed encoded byte order")
    assert(observedSamples.toVector == reconstructed, "complete inverse differs from independent oracle")
    io.forwardResult.bits.status.expect(StreamStatus.Success)
    io.forwardResult.bits.frameId.expect(frameId.U)
    io.forwardResult.bits.inputItems.expect(source.size.U)
    io.forwardResult.bits.outputItems(0).expect(encoded.size.U)
    io.forwardResult.bits.outputBytes(0).expect(encoded.size.U)
    io.forwardResult.bits.blockCount.expect(expectedBlocks.U)
    io.forwardResult.bits.sourceId.expect((if (sampleBits == 16) 600 else 0x5350).U)
    io.inverseResult.bits.status.expect(StreamStatus.Success)
    io.inverseResult.bits.frameId.expect(frameId.U)
    io.inverseResult.bits.inputItems.expect(encoded.size.U)
    io.inverseResult.bits.outputItems(0).expect(source.size.U)
    // Existing codec results count sample-domain output items, not an emitted
    // byte transport. Raw byte extent is derived separately from sampleBits.
    io.inverseResult.bits.outputBytes(0).expect(0.U)
    io.inverseResult.bits.blockCount.expect(expectedBlocks.U)
    io.inverseResult.bits.sourceId.expect((if (sampleBits == 16) 601 else 0x5351).U)
    val fResult = result(io.forwardResult.bits)
    val iResult = result(io.inverseResult.bits)
    def quietSteps(n: Int, expectForward: Boolean, expectInverse: Boolean): Unit = {
      for (_ <- 0 until n) {
        io.out.valid.expect(false.B)
        io.encoded.valid.expect(false.B)
        io.packed.valid.expect(false.B)
        io.forwardResult.valid.expect(expectForward.B)
        io.inverseResult.valid.expect(expectInverse.B)
        if (expectForward) assert(result(io.forwardResult.bits) == fResult)
        if (expectInverse) assert(result(io.inverseResult.bits) == iResult)
        clock.step()
      }
    }
    quietSteps(19, true, true)
    io.forwardResult.ready.poke(true.B)
    quietSteps(1, true, true)
    io.forwardResult.ready.poke(false.B)
    quietSteps(7, false, true)
    io.inverseResult.ready.poke(true.B)
    quietSteps(1, false, true)
    io.inverseResult.ready.poke(false.B)
    quietSteps(3, false, false)
    val codec = if (sampleBits == 16) "spm_u16" else "szp_fp32"
    val row = s"""{"codec":"$codec","profile_id":"${codec}_$profileMode","schedule":$schedule,"frame_id":$frameId,"source_samples":${source.size},"raw_storage_bytes":${source.size * (sampleBits / 8)},"encoded_bytes":${encoded.size},"active_cycles_after_config_commit":$cycles,"source_blocked_cycles":$sourceBlocked,"sink_blocked_cycles":$sinkBlocked,"input_transfer_edges":[${inputEdges.mkString(",")}],"encoded_transfer_edges":[${encodedEdges.mkString(",")}],"packed_transfer_edges":[${packedEdges.mkString(",")}],"output_transfer_edges":[${outputEdges.mkString(",")}],"encoded_byte_exact":true,"inverse_oracle_exact":true,"quiet_window_cycles":31}"""
    frameRows += row
    Files.createDirectories(NativeCodecCampaign.root)
    val report = s"""{"schema_version":1,"scope":"finite complete-wrapper traffic; edges counted from after both independent configuration handshakes; no standalone-core timing or board throughput claim","frames":[${frameRows.mkString(",")}]}\n"""
    Files.write(NativeCodecCampaign.root.resolve("frame_measurements.json"),
      report.getBytes(StandardCharsets.UTF_8))
    cycles
  }

  behavior of "strict native complete-codec SPM UInt16 composition"

  it should "cover empty/raw/sparse/tied/partial multiblock frames under contiguous and adversarial schedules" in {
    test(new NativeSpmUInt16Composition).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0) // explicit bounded per-frame loop below owns liveness
      init(dut.io, dut.clock)
      val frames = Vector(
        Vector.empty[BigInt], Vector(BigInt(0)), Vector(BigInt(65535)),
        Vector.tabulate(16)(i => BigInt(i + 1)),
        Vector.tabulate(16)(i => if (i == 11) BigInt(17) else BigInt(0)),
        Vector.tabulate(9)(i => BigInt(i)), // bitmap2+nonzero16 == raw18
        Vector.tabulate(37)(i => if (i % 9 == 0) BigInt(65535 - i) else BigInt(0)))
      for (schedule <- 0 to 1; (values, index) <- frames.zipWithIndex) {
        val id = 30 + schedule * 10 + index
        val bytes = SparseMapGolden.compress(values, 16, 16).toVector
        if (index == 5) assert(bytes(16) == 0,
          "independent raw/sparse length tie must select the raw block")
        configure(dut.io.forwardCfg.bits.frame, values.size, bytes.size, 16, id, true)
        dut.io.forwardCfg.bits.blockSize.poke(16.U)
        configure(dut.io.inverseCfg.bits, values.size, bytes.size, 16, id, false)
        runFrame(dut.io, dut.clock, values, bytes, values, id, 16,
          (values.size + 15) / 16, schedule)
      }
      val graph = dut.checkedGraph.get
      assert(graph.graph.nodeCount == 6 && graph.graph.edgeCount == 5)
      assert(graph.physicallyShapeVerifiedEndpointCount == 10)
      assert(graph.physicalShapeUnavailableEndpointCount == 0)
      assert(graph.parentOwnedEndpointCount == 4 && graph.externallyExposedEndpointCount == 2)
      val evidence = dut.checkedEvidence.get
      assert(evidence.boundEndpointCount == 16 && evidence.shapeVerifiedEndpointCount == 16)
      assert(evidence.strictParentExternalEndpointCount == 6 && evidence.shapeUnavailableEndpointCount == 0)
    }
  }

  private case class SzpFixture(source: Vector[BigInt], bound: BigInt, bytes: Vector[Int])
  // Independently materialized upstream LP64 prefix: binary32 bound in network
  // order, zero thread offset (8 bytes), and signed q0=2 in little endian.
  // One source sample has no delta block at all.
  private val singleton = SzpFixture(Vector(BigInt("3f000000", 16)),
    BigInt("3e800000", 16),
    "3e800000000000000000000002000000"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector)
  private val short = SzpFixture(
    Vector("00000000", "3dcccccd", "bfa00000", "40600000", "42c80000",
      "c2c80000", "3727c5ac", "40000000").map(BigInt(_, 16)),
    BigInt("3a83126f", 16),
    "3a83126f000000000000000000000000124818005101a3043d5e4fc3a761f301c0bc"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector)
  private val multiblock = SzpFixture(
    Vector.tabulate(66)(i => BigInt(java.lang.Float.floatToRawIntBits(
      ((i % 17) - 8).toFloat * 0.0625f) & 0xffffffffL)),
    BigInt("3c23d70a", 16),
    "3c23d70a0000000000000000ceffffff0700008000400020000e183060e183060c183070c18307c81c3060c1c3060c183060e183060f903860c183860c183060c1c3060c1f2070c183070c183060c183860300c0"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector)

  private def szpInverse(source: Vector[BigInt], bound: BigInt): Vector[BigInt] = {
    val eb = java.lang.Float.intBitsToFloat(bound.toInt)
    // Upstream rounds the reciprocal to FP32 before widening to FP64.
    val reciprocal = (1.0f / eb).toDouble
    source.map { word =>
      val value = java.lang.Float.intBitsToFloat(word.toInt)
      val q = (value.toDouble * reciprocal).toInt // int32 toward zero
      val reconstructed = q.toFloat * eb // FP32 conversion and multiplication
      BigInt(java.lang.Float.floatToRawIntBits(reconstructed) & 0xffffffffL)
    }
  }

  behavior of "strict native complete-codec SZp FP32 composition"

  // Independently generated by the pinned upstream C++ codec; old FP64-only
  // reciprocal arithmetic differs on these exact +/-E and +/-2E inputs.
  private val reciprocalBoundary70 = SzpFixture(
    Vector.tabulate(70)(i => Vector("3a83126f", "3b03126f", "ba83126f", "bb03126f")
      .map(BigInt(_, 16))(i % 4)),
    BigInt("3a83126f", 16),
    "3a83126f000000000000000000000000016666666666666666ffffffffffffffff0160f8"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector)

  it should "preserve pinned upstream bytes and numeric reconstruction across bounds, full/partial blocks and frame reuse" in {
    test(new NativeSzpFp32Composition).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0) // explicit bounded per-frame loop below owns liveness
      init(dut.io, dut.clock)
      for (schedule <- 0 to 1; (fixture, index) <-
          Vector(singleton, short, multiblock, reciprocalBoundary70, short).zipWithIndex) {
        val id = 80 + schedule * 10 + index
        configure(dut.io.forwardCfg.bits.frame, fixture.source.size, fixture.bytes.size, 32, id, true)
        dut.io.forwardCfg.bits.errorBoundBits.poke(fixture.bound.U)
        configure(dut.io.inverseCfg.bits, fixture.source.size, fixture.bytes.size, 32, id, false)
        val reconstructed = szpInverse(fixture.source, fixture.bound)
        runFrame(dut.io, dut.clock, fixture.source, fixture.bytes, reconstructed,
          id, 32, (fixture.source.size - 1 + 63) / 64, schedule)
        val eb = java.lang.Float.intBitsToFloat(fixture.bound.toInt).toDouble
        fixture.source.zip(reconstructed).foreach { case (src, dst) =>
          val error = math.abs(java.lang.Float.intBitsToFloat(src.toInt).toDouble -
            java.lang.Float.intBitsToFloat(dst.toInt).toDouble)
          assert(error <= eb, s"selected finite fixture error $error exceeds bound $eb")
        }
      }
      val graph = dut.checkedGraph.get
      assert(graph.graph.nodeCount == 6 && graph.graph.edgeCount == 5)
      assert(graph.physicallyShapeVerifiedEndpointCount == 10)
      assert(graph.physicalShapeUnavailableEndpointCount == 0)
      val evidence = dut.checkedEvidence.get
      assert(evidence.boundEndpointCount == 16 && evidence.shapeVerifiedEndpointCount == 16)
      assert(evidence.strictParentExternalEndpointCount == 6 && evidence.shapeUnavailableEndpointCount == 0)
    }
  }

  for (checked <- Seq(true, false)) {
    val mode = if (checked) "checked" else "plain"
    it should s"recover the $mode SZp wrapper after a rejected prefix only through an explicit whole-wrapper reset" in {
      test(new NativeSzpFp32Composition(checked)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        init(dut.io, dut.clock)
        val rejected = Vector(BigInt(0), BigInt(0), BigInt("3be56042", 16))
        val frameId = if (checked) 200 else 201
        // The forward frame never completes: the third word (0.007f) cannot
        // meet the exact E=0.001f bound with the upstream reconstruction.
        configure(dut.io.forwardCfg.bits.frame, rejected.size, 17, 32, frameId, true)
        dut.io.forwardCfg.bits.errorBoundBits.poke(BigInt("3a83126f", 16).U)
        configure(dut.io.inverseCfg.bits, rejected.size, 17, 32, frameId, false)
        command(dut.io, dut.clock)
        var input = 0
        var cycles = 0
        var prefixBytes = 0
        var held = Option.empty[SampleSnapshot]
        while (!dut.io.forwardResult.valid.peek().litToBoolean && cycles < 20000) {
          dut.io.in.valid.poke((input < rejected.size).B)
          if (input < rejected.size) {
            dut.io.in.bits.samples(0).poke(rejected(input).U)
            dut.io.in.bits.nSamples.poke(1.U)
            dut.io.in.bits.frameStart.poke((input == 0).B)
            dut.io.in.bits.frameEnd.poke((input + 1 == rejected.size).B)
          }
          val ready = cycles % 17 >= 11
          dut.io.out.ready.poke(ready.B)
          val valid = dut.io.out.valid.peek().litToBoolean
          held.foreach { prior =>
            assert(valid, "wrapper sample valid withdrawn under a stall")
            assert(snapshot(dut.io.out.bits) == prior)
          }
          if (valid) dut.io.out.bits.frameEnd.expect(false.B)
          held = if (valid && !ready) Some(snapshot(dut.io.out.bits)) else None
          if (dut.io.encoded.valid.peek().litToBoolean) prefixBytes += 1
          val fire = input < rejected.size && dut.io.in.ready.peek().litToBoolean
          dut.clock.step()
          if (fire) input += 1
          cycles += 1
        }
        dut.io.in.valid.poke(false.B)
        assert(cycles < 20000 && input == rejected.size)
        assert(prefixBytes > 0, "exercise a rejected frame after encoded prefix traffic")
        dut.io.forwardResult.bits.status.expect(StreamStatus.ErrorBoundViolation)
        dut.io.forwardResult.bits.frameId.expect(frameId.U)
        val terminal = result(dut.io.forwardResult.bits)
        for (_ <- 0 until 9) {
          dut.io.forwardResult.valid.expect(true.B)
          assert(result(dut.io.forwardResult.bits) == terminal)
          dut.io.inverseResult.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.forwardResult.ready.poke(true.B)
        dut.clock.step()
        dut.io.forwardResult.ready.poke(false.B)
        // The wrapper promises no cross-child cancellation. Discard every
        // escaped prefix and reset both cores and all intervening buffers.
        dut.reset.poke(true.B)
        dut.clock.step(5)
        dut.reset.poke(false.B)
        init(dut.io, dut.clock)
        for (_ <- 0 until 5) {
          dut.io.out.valid.expect(false.B)
          dut.io.encoded.valid.expect(false.B)
          dut.io.packed.valid.expect(false.B)
          dut.io.forwardResult.valid.expect(false.B)
          dut.io.inverseResult.valid.expect(false.B)
          dut.clock.step()
        }
        configure(dut.io.forwardCfg.bits.frame, singleton.source.size, singleton.bytes.size,
          32, frameId + 10, true)
        dut.io.forwardCfg.bits.errorBoundBits.poke(singleton.bound.U)
        configure(dut.io.inverseCfg.bits, singleton.source.size, singleton.bytes.size,
          32, frameId + 10, false)
        runFrame(dut.io, dut.clock, singleton.source, singleton.bytes,
          szpInverse(singleton.source, singleton.bound), frameId + 10, 32, 0, 1, mode)
      }
    }
  }
}
