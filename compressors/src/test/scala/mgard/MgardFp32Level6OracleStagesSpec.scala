/*
 * ReMoZ | mgard | MgardFp32Level6OracleStagesSpec
 *
 * - Match the independent prolongation checkpoint.
 * - Match the independent mass-restriction checkpoint.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

/** Stage-by-stage fine-level proof against the independent MGARD model. */
class MgardFp32Level6OracleStagesSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private def words(fileName: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(Mgard64Reference.bytes(fileName)).
      order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def send(
      in: chisel3.util.DecoupledIO[modularhwcomp.protocol.SampleBeat],
      clock: Clock,
      samples: IndexedSeq[BigInt]): Unit = {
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
    out.ready.poke(true.B)
    var index = 0
    var cycles = 0
    while (index < 64 && cycles < 100000) {
      if (out.valid.peek().litToBoolean) {
        out.bits.samples(0).expect(expected(index).U)
        index += 1
      }
      clock.step()
      cycles += 1
    }
    assert(index == 64, s"oracle stage emitted only $index words")
  }

  private def configure(
      cfg: chisel3.util.DecoupledIO[MgardFp32LevelCommand64],
      clock: Clock): Unit = {
    clock.setTimeout(0)
    cfg.valid.poke(false.B)
    while (!cfg.ready.peek().litToBoolean) clock.step()
    cfg.bits.level.poke(6.U)
    cfg.valid.poke(true.B)
    clock.step()
    cfg.valid.poke(false.B)
  }

  behavior of "MGARD fine-level hardware stages"

  it should "match the independent prolongation checkpoint" in {
    val natural = words("input_fp32.bin")
    val shuffled = MgardFp32HierarchyProfile64.AddressOrder.map(natural).
      toIndexedSeq
    val input = shuffled.indices.map(index =>
      if (index < 33) shuffled(index) else BigInt(0))
    test(new MgardFp32ProlongationLevel64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        configure(dut.io.cfg, dut.clock)
        send(dut.io.in, dut.clock, input)
        receive(dut.io.out, dut.clock, words("level6_prolongated_old_fp32.bin"))
      }
  }

  it should "match the independent mass-restriction checkpoint" in {
    test(new MgardFp32MassRestrictionLevel64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        configure(dut.io.cfg, dut.clock)
        send(dut.io.in, dut.clock, words("level6_residual_buffer_fp32.bin"))
        receive(dut.io.out, dut.clock, words("level6_restricted_buffer_fp32.bin"))
      }
  }

  it should "match the independent old-mesh inverse-mass checkpoint" in {
    test(new MgardFp32MassInverseLevel64)
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        configure(dut.io.cfg, dut.clock)
        send(dut.io.in, dut.clock, words("level6_restricted_buffer_fp32.bin"))
        receive(dut.io.out, dut.clock, words("level6_correction_buffer_fp32.bin"))
      }
  }
}
