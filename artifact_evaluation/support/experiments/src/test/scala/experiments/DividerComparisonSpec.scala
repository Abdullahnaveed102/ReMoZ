/*
 * ReMoZ | experiments | DividerComparisonSpec
 *
 * Compare scalar and radix-8 division in two UInt16 encoders.
 * - Generate 4,096-value controls; check every byte against the codec reference.
 * - Count cycles from configuration acceptance through result availability.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.pipelines.quantizedsparsemap.QuantizedSparseMapSimpleIntCompressor
import modularhwcomp.pipelines.szx.SzxSimpleIntCompressor
import modularhwcomp.protocol.{ByteBeat, FrameResult, SampleBeat, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, pokeSzxConfig}
import modularhwcomp.testutil.{QuantizedSparseMapGolden, SzxSimpleIntGolden}
import org.scalatest.flatspec.AnyFlatSpec

import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer

/** Four-way comparison: quotient schedule x identical generic early exits. */
class DividerComparisonSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the QSM and ZXI1 divider schedules"

  private case class Architecture(qpc: Int, early: Boolean) {
    val id: String = s"qpc$qpc-${if (early) "early" else "fixed"}"
  }
  private val architectures = for (early <- Seq(false, true); qpc <- Seq(1, 3))
    yield Architecture(qpc, early)
  private case class Workload(name: String, samples: Vector[BigInt])
  private def frame(name: String)(sample: Int => Int): Workload =
    Workload(name, Vector.tabulate(4096)(i => BigInt(sample(i))))

  // The binary pattern exercises both shortcuts. The other two sequences
  // are the low-activity and high-dynamic-range controls in Section 6.5.
  private val workloads = Seq(
    frame("binary")(i => if (i % 31 == 0) 1 else 0),
    frame("low_activity")(i => if (i % 8 == 0) (i / 64) % 17 else 0),
    frame("high_dynamic")(i => ((i * 7919) ^ (i << 5) ^ ((i / 64) * 101)) & 0xffff)
  )

  // The caller has just accepted one configuration. Zero corresponds to its
  // acceptance edge, matching the retained Step-3 config-to-result convention.
  private def transfer(clock: Clock, input: DecoupledIO[SampleBeat],
      out: DecoupledIO[ByteBeat], result: DecoupledIO[FrameResult],
      codec: String, arch: Architecture, workload: Workload, control: Int,
      expected: Seq[Int], stalled: Boolean): Unit = {
    val observed = ArrayBuffer.empty[Int]
    var sent, elapsed = 0
    var pendingInput = false
    var resultCycle = -1
    var held: Option[(BigInt, BigInt, Boolean, Boolean)] = None
    while (resultCycle < 0 && elapsed < 1000000) {
      val cycle = elapsed + 1
      val offer = sent < workload.samples.size &&
        (pendingInput || !stalled || cycle % 7 != 0)
      val ready = !stalled || cycle % 5 < 3
      input.valid.poke(offer.B)
      if (offer) pokeSampleBeat(input.bits, workload.samples(sent),
        start = sent == 0, end = sent == workload.samples.size - 1)
      out.ready.poke(ready.B)
      val inputFire = offer && input.ready.peek().litToBoolean
      val valid = out.valid.peek().litToBoolean
      val payload = (out.bits.data.peek().litValue, out.bits.nBytes.peek().litValue,
        out.bits.frameStart.peek().litToBoolean, out.bits.frameEnd.peek().litToBoolean)
      held.foreach(previous => assert(valid && payload == previous,
        s"$codec ${arch.id} changed a stalled output"))
      held = if (valid && !ready) Some(payload) else None
      if (valid && ready) {
        assert(payload._2 > 0 && payload._2 <= 4)
        assert(payload._3 == observed.isEmpty)
        assert(payload._4 == (observed.size + payload._2 == expected.size))
        for (lane <- 0 until payload._2.toInt)
          observed += ((payload._1 >> (8 * lane)) & 255).toInt
      }
      if (result.valid.peek().litToBoolean) {
        result.bits.status.expect(StreamStatus.Success)
        result.bits.outputBytes(0).expect(expected.size.U)
        resultCycle = cycle
      }
      clock.step()
      pendingInput = offer && !inputFire
      if (inputFire) sent += 1
      elapsed += 1
    }
    input.valid.poke(false.B)
    out.ready.poke(true.B)
    assert(resultCycle > 0 && sent == workload.samples.size, "complete frame timed out")
    assert(observed.toVector == expected,
      s"$codec ${arch.id} ${workload.name} control=$control byte mismatch")
    val hash = MessageDigest.getInstance("SHA-256").digest(observed.map(_.toByte).toArray)
      .map(b => f"$b%02x").mkString
    println(s"DIVIDER|codec=$codec|variant=${arch.id}|workload=${workload.name}|" +
      s"control=$control|stalls=$stalled|cycles=$resultCycle|bytes=${observed.size}|sha256=$hash")
  }

  private def cases: Seq[(Workload, Int, Boolean)] =
    workloads.map(w => (w, 1, false)) ++
      Seq((workloads.last, 7, false), (workloads.head, 1, true))

  architectures.foreach { arch =>
    it should s"check reference ZXI1 bytes with ${arch.id}" in {
      test(new SzxSimpleIntCompressor(16, 64, 4,
        dividerQuotientBitsPerCycle = arch.qpc, dividerEnableEarlyExit = arch.early))
        .withAnnotations(Seq(VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.result.ready.poke(true.B)
        cases.zipWithIndex.foreach { case ((workload, control, stalled), index) =>
          val expected = SzxSimpleIntGolden.compress(workload.samples, 16, 64, control)
          pokeSzxConfig(dut.io.cfg.bits, 830 + index, 4096, 16, 64, control)
          dut.io.cfg.ready.expect(true.B)
          dut.io.cfg.valid.poke(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
          transfer(dut.clock, dut.io.in, dut.io.out, dut.io.result,
            "zxi1", arch, workload, control, expected, stalled)
        }
      }
    }

    it should s"check reference QSM bytes with ${arch.id}" in {
      test(new QuantizedSparseMapSimpleIntCompressor(16, 64, 4, 8,
        dividerQuotientBitsPerCycle = arch.qpc, dividerEnableEarlyExit = arch.early))
        .withAnnotations(Seq(VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.io.result.ready.poke(true.B)
        cases.zipWithIndex.foreach { case ((workload, control, stalled), index) =>
          val expected = QuantizedSparseMapGolden.compressWithStatistics(
            workload.samples, 16, 64, control).bytes
          pokeCommand(dut.io.cfg.bits.frame, 840 + index, 4096, 4096,
            elementBits = 16, signed = false)
          dut.io.cfg.bits.blockSize.poke(64.U)
          dut.io.cfg.bits.errorBound.poke(control.U)
          dut.io.cfg.ready.expect(true.B)
          dut.io.cfg.valid.poke(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
          transfer(dut.clock, dut.io.in, dut.io.out, dut.io.result,
            "qsm", arch, workload, control, expected, stalled)
        }
      }
    }
  }
}
