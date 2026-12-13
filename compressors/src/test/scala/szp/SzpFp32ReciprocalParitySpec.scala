/*
 * ReMoZ | szp | SzpFp32ReciprocalParitySpec
 *
 * - Retain the independently captured source, payload, and inverse fixture hashes.
 * - Reconstruct the pinned inverse words under seeded input and output stalls.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Whole-codec byte parity where binary32 and binary64 reciprocals disagree.
  *
  * Independently obtained from the pinned upstream C library through
  * checked_szp_upstream in evaluation/tests/test_szp_fp32_reference_profile.py.
  * Its checked allocation preflight runs before the native entry point.
  * Upstream commit: 5d15dc3794e94ab2657cd14ef675bff6d44af1ed.
  * Library SHA256: 3ab2abf6f0e91178c896ccbb4bef878d2d036c763c99c67c3fe90b40c4a31bb3.
  * Evidence: evaluation/results/r81_szp_fp32_alignment_20261005/software_alignment_evidence.json.
  *
  * Source words repeat [E, 2E, -E, -2E], E=0x3a83126f, for 70 samples.
  * The upstream indices repeat [0, 1, 0, -1], so every exact reconstruction
  * error equals E. The 69 deltas span one full block and one partial block.
  * A binary64 reciprocal would change these indices and the complete payload.
  */
class SzpFp32ReciprocalParitySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val SampleCount = 70
  private val Bound = BigInt("3a83126f", 16)
  private val SourceCycle = Vector("3a83126f", "3b03126f", "ba83126f", "bb03126f")
    .map(BigInt(_, 16))
  private val Samples = Vector.tabulate(SampleCount)(i => SourceCycle(i % 4))
  private val Payload =
    "3a83126f000000000000000000000000016666666666666666ffffffffffffffff0160f8"
      .grouped(2).map(Integer.parseInt(_, 16)).toVector
  private val ReconstructedCycle = Vector("00000000", "3a83126f", "00000000", "ba83126f")
    .map(BigInt(_, 16))
  private val Reconstructed = Vector.tabulate(SampleCount)(i => ReconstructedCycle(i % 4))

  private def littleEndianWords(words: Vector[BigInt]): Array[Byte] =
    words.flatMap(word => (0 until 4).map(i => ((word >> (8 * i)) & 255).toByte)).toArray

  private def sha256(bytes: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(bytes)
      .map(byte => f"${byte & 255}%02x").mkString

  behavior of "upstream SZp FP32 reciprocal-sensitive whole-codec parity"

  it should "retain the independently captured source, payload, and inverse fixture hashes" in {
    assert(Payload.length == 36)
    assert(sha256(littleEndianWords(Samples)) ==
      "6f344d8cdc410f30448da4429263aa3830922a054aa15f9bbf2dd250559cd88e")
    assert(sha256(Payload.map(_.toByte).toArray) ==
      "e7cb3d836358f918472e294ea219a2cfb7483a1f75b313d5600f6007f64599cc")
    assert(sha256(littleEndianWords(Reconstructed)) ==
      "b9add49b2b79c6c52e20a7b4998d02b1e750b79f7d3689df71cfa8bc42088c78")
  }

  for (singleStage <- Seq(false, true)) {
    it should s"emit all 36 upstream bytes under seeded bidirectional stalls (singleStage=$singleStage)" in {
      test(new SzpFp32Compressor(maxFrameSamples = 128, outBytes = 4,
        useSingleStageQuantizerConverter = singleStage))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.result.ready.poke(false.B)
        dut.clock.step()
        dut.io.cfg.bits.frame.contractVersion.poke(1.U)
        dut.io.cfg.bits.frame.frameId.poke(8101.U)
        dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
        dut.io.cfg.bits.frame.inputItemCount.poke(SampleCount.U)
        dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
        dut.io.cfg.bits.frame.sourceItemCount.poke(SampleCount.U)
        dut.io.cfg.bits.frame.elementBits.poke(32.U)
        dut.io.cfg.bits.frame.signedData.poke(false.B)
        dut.io.cfg.bits.frame.flags.poke(0.U)
        dut.io.cfg.bits.errorBoundBits.poke(Bound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val random = new Random(if (singleStage) 8102L else 8101L)
        val observed = ArrayBuffer.empty[Int]
        var inputPending = false
        var sent = 0
        var ends = 0
        var cycles = 0
        var held: Option[(BigInt, BigInt, Boolean, Boolean)] = None
        while (!dut.io.result.valid.peek().litToBoolean && cycles < 100000) {
          if (!inputPending && sent < Samples.length && random.nextInt(4) != 0)
            inputPending = true
          dut.io.in.valid.poke(inputPending.B)
          if (inputPending) {
            dut.io.in.bits.samples(0).poke(Samples(sent).U)
            dut.io.in.bits.nSamples.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent + 1 == Samples.length).B)
          }
          val ready = cycles % 37 >= 13 && random.nextInt(5) != 0
          dut.io.out.ready.poke(ready.B)
          val valid = dut.io.out.valid.peek().litToBoolean
          val offered = (
            dut.io.out.bits.data.peek().litValue,
            dut.io.out.bits.nBytes.peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean)
          held.foreach { previous =>
            assert(valid, "compressor withdrew a stalled output beat")
            assert(previous == offered, "compressor changed a stalled output beat")
          }
          held = if (valid && !ready) Some(offered) else None
          if (valid && ready) {
            val count = offered._2.toInt
            assert(count >= 1 && count <= 4)
            assert(offered._3 == observed.isEmpty)
            for (lane <- 0 until count)
              observed += ((offered._1 >> (lane * 8)) & 255).toInt
            assert(offered._4 == (observed.length == Payload.length))
            if (offered._4) ends += 1
          }
          if (inputPending && dut.io.in.ready.peek().litToBoolean) {
            sent += 1
            inputPending = false
          }
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100000, "reciprocal-sensitive compressor frame timed out")
        assert(sent == Samples.length)
        assert(ends == 1)
        assert(observed.toVector == Payload,
          "complete compressor payload differs from the pinned upstream C fixture")
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        for (_ <- 0 until 5) {
          dut.io.result.valid.expect(true.B)
          dut.io.result.bits.frameId.expect(8101.U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(SampleCount.U)
          dut.io.result.bits.outputItems(0).expect(Payload.length.U)
          dut.io.result.bits.outputBytes(0).expect(Payload.length.U)
          dut.io.result.bits.blockCount.expect(2.U)
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
        }
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
      }
    }
  }

  it should "reconstruct the pinned inverse words under seeded input and output stalls" in {
    test(new SzpFp32Decompressor(maxFrameSamples = 128, inBytes = 4))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.bits.contractVersion.poke(1.U)
      dut.io.cfg.bits.frameId.poke(8103.U)
      dut.io.cfg.bits.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.inputItemCount.poke(Payload.length.U)
      dut.io.cfg.bits.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.sourceItemCount.poke(SampleCount.U)
      dut.io.cfg.bits.elementBits.poke(32.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.flags.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(8103L)
      val observed = ArrayBuffer.empty[BigInt]
      var inputPending = false
      var sent = 0
      var ends = 0
      var cycles = 0
      var held: Option[(BigInt, BigInt, Boolean, Boolean)] = None
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 100000) {
        if (!inputPending && sent < Payload.length && random.nextInt(4) != 0)
          inputPending = true
        val chunk = Payload.slice(sent, sent + 4)
        dut.io.in.valid.poke(inputPending.B)
        if (inputPending) {
          val packed = chunk.zipWithIndex.foldLeft(BigInt(0)) {
            case (word, (byte, lane)) => word | (BigInt(byte) << (lane * 8))
          }
          dut.io.in.bits.data.poke(packed.U)
          dut.io.in.bits.nBytes.poke(chunk.length.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent + chunk.length == Payload.length).B)
        }
        val ready = cycles % 31 >= 11 && random.nextInt(5) != 0
        dut.io.out.ready.poke(ready.B)
        val valid = dut.io.out.valid.peek().litToBoolean
        val offered = (
          dut.io.out.bits.samples(0).peek().litValue,
          dut.io.out.bits.nSamples.peek().litValue,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        held.foreach { previous =>
          assert(valid, "inverse withdrew a stalled sample")
          assert(previous == offered, "inverse changed a stalled sample")
        }
        held = if (valid && !ready) Some(offered) else None
        if (valid && ready) {
          assert(offered._2 == 1)
          assert(offered._3 == observed.isEmpty)
          observed += offered._1
          assert(offered._4 == (observed.length == SampleCount))
          if (offered._4) ends += 1
        }
        if (inputPending && dut.io.in.ready.peek().litToBoolean) {
          sent += chunk.length
          inputPending = false
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100000, "reciprocal-sensitive inverse frame timed out")
      assert(sent == Payload.length)
      assert(ends == 1)
      assert(observed.toVector == Reconstructed)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      for (_ <- 0 until 5) {
        dut.io.result.valid.expect(true.B)
        dut.io.result.bits.frameId.expect(8103.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(Payload.length.U)
        dut.io.result.bits.outputItems(0).expect(SampleCount.U)
        dut.io.result.bits.blockCount.expect(2.U)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
