/*
 * ReMoZ | mgard | MgardFp32Transform64Spec
 *
 * - Match every upstream multilevel coefficient bit.
 * - Match every upstream reconstructed sample bit.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** Full 64-word conformance against the pinned upstream MGARD oracle. */
class MgardFp32Transform64Spec extends AnyFlatSpec
    with ChiselScalatestTester {

  private def words(fileName: String): IndexedSeq[BigInt] = {
    val payload = Mgard64Reference.bytes(fileName)
    require(payload.length == 256, s"$fileName must contain 64 FP32 words")
    val bytes = ByteBuffer.wrap(payload).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def shuffled(natural: IndexedSeq[BigInt]): IndexedSeq[BigInt] =
    MgardFp32HierarchyProfile64.AddressOrder.map(natural).toIndexedSeq

  private def send(
      in: chisel3.util.DecoupledIO[modularhwcomp.protocol.SampleBeat],
      clock: Clock,
      samples: IndexedSeq[BigInt]): Unit = {
    in.valid.poke(false.B)
    samples.zipWithIndex.foreach { case (sample, index) =>
      while (!in.ready.peek().litToBoolean) clock.step()
      in.bits.samples(0).poke(sample.U)
      in.bits.nSamples.poke(1.U)
      in.bits.frameStart.poke((index == 0).B)
      in.bits.frameEnd.poke((index == 63).B)
      in.valid.poke(true.B)
      clock.step()
      in.valid.poke(false.B)
    }
  }

  private def receive(
      out: chisel3.util.DecoupledIO[modularhwcomp.protocol.SampleBeat],
      clock: Clock,
      expected: IndexedSeq[BigInt]): Unit = {
    var index = 0
    var cycles = 0
    while (index < 64 && cycles < 200000) {
      val ready = cycles % 11 != 4
      out.ready.poke(ready.B)
      if (out.valid.peek().litToBoolean) {
        out.bits.samples(0).expect(expected(index).U)
        out.bits.nSamples.expect(1.U)
        out.bits.frameStart.expect((index == 0).B)
        out.bits.frameEnd.expect((index == 63).B)
        if (ready) index += 1
      }
      clock.step()
      cycles += 1
    }
    assert(index == 64, s"received only $index complete MGARD words")
  }

  behavior of "MgardFp32Decompose64"

  it should "match every upstream multilevel coefficient bit" in {
    val input = shuffled(words("input_fp32.bin"))
    val expected = words("multilevel_coefficients_fp32.bin")
    test(new MgardFp32Decompose64)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.io.out.ready.poke(true.B)
        send(dut.io.in, dut.clock, input)
        receive(dut.io.out, dut.clock, expected)
      }
  }

  behavior of "MgardFp32Recompose64"

  it should "match every upstream reconstructed sample bit" in {
    val input = words("dequantized_coefficients_fp32.bin")
    val expected = shuffled(words("reconstructed_fp32.bin"))
    test(new MgardFp32Recompose64)
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        dut.io.out.ready.poke(true.B)
        send(dut.io.in, dut.clock, input)
        receive(dut.io.out, dut.clock, expected)
      }
  }
}
