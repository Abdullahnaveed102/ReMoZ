/*
 * ReMoZ | mgard | MgardFp32HierarchyPermutation64Spec
 *
 * - Match upstream natural-to-shuffled and reciprocal address orders.
 */

package modularhwcomp.families.mgard

import chisel3._
import chiseltest._
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Complete upstream-address checks for MGARD shuffle and unshuffle. */
class MgardFp32HierarchyPermutation64Spec extends AnyFlatSpec
    with ChiselScalatestTester {

  private def words(fileName: String): IndexedSeq[BigInt] = {
    val payload = Mgard64Reference.bytes(fileName)
    require(payload.length == 256)
    val bytes = ByteBuffer.wrap(payload).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def check(
      dut: modularhwcomp.blocking.FramedStaticPermutation,
      input: IndexedSeq[BigInt],
      expected: IndexedSeq[BigInt]): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    input.indices.foreach { index =>
      dut.io.in.bits.samples(0).poke(input(index).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == 63).B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
    }
    val observed = ArrayBuffer.empty[BigInt]
    while (observed.size < 64) {
      if (dut.io.out.valid.peek().litToBoolean) {
        val index = observed.size
        dut.io.out.bits.samples(0).expect(expected(index).U)
        dut.io.out.bits.frameStart.expect((index == 0).B)
        dut.io.out.bits.frameEnd.expect((index == 63).B)
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      dut.clock.step()
    }
    assert(!dut.io.error.valid.peek().litToBoolean)
  }

  behavior of "MGARD FP32 hierarchy permutation"

  it should "match upstream natural-to-shuffled and reciprocal address orders" in {
    val natural = words("input_fp32.bin")
    val shuffled = MgardFp32HierarchyProfile64.AddressOrder.map(natural).
      toIndexedSeq
    test(new MgardFp32HierarchyShuffle64) { dut =>
      check(dut, natural, shuffled)
    }
    test(new MgardFp32HierarchyUnshuffle64) { dut =>
      check(dut, shuffled, natural)
    }
  }
}
