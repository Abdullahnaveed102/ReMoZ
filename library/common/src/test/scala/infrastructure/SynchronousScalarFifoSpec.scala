/*
 * ReMoZ | infrastructure | SynchronousScalarFifoSpec
 *
 * - Preserve capacity and order with inferred storage.
 * - Preserve capacity and order with explicit block storage.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.Queue

/** Contract checks for inferred and explicit-memory scalar FIFO mappings. */
class SynchronousScalarFifoSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SynchronousScalarFifo"

  private def check(useExplicitBlockRam: Boolean, entries: Int = 64): Unit = {
    test(new SynchronousScalarFifo(
      entries = entries,
      dataBits = 32,
      responseDepth = 3,
      useExplicitBlockRam = useExplicitBlockRam
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.enq.valid.poke(false.B)
      dut.io.enq.bits.poke(0.U)
      dut.io.deq.ready.poke(false.B)

      // A collect-then-replay client must be able to occupy every address even
      // while the memory controller has prefetched values internally.
      val firstFrame = (0 until entries).map(index =>
        BigInt("81000000", 16) + index)
      firstFrame.foreach { value =>
        dut.io.enq.valid.poke(true.B)
        dut.io.enq.bits.poke(value.U)
        while (!dut.io.enq.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.enq.valid.poke(false.B)
      dut.io.count.expect(entries.U)
      dut.io.enq.ready.expect(false.B)

      val drained = Queue.empty[BigInt]
      var drainCycles = 0
      dut.io.deq.ready.poke(true.B)
      while (drained.size < firstFrame.size && drainCycles < 100) {
        if (dut.io.deq.valid.peek().litToBoolean) {
          drained.enqueue(dut.io.deq.bits.peek().litValue)
        }
        dut.clock.step()
        drainCycles += 1
      }
      assert(drained.toSeq == firstFrame)
      dut.io.count.expect(0.U)

      // Exercise pointer wraparound, simultaneous enqueue/dequeue, and
      // independent producer/consumer stalls against a software FIFO model.
      val secondFrame = (0 until 257).map(index =>
        BigInt("a5000000", 16) + index * 17)
      val expected = Queue.empty[BigInt]
      var offered = 0
      var received = 0
      var cycles = 0
      while (received < secondFrame.size && cycles < 1000) {
        val offer = offered < secondFrame.size && cycles % 5 != 1
        val consume = cycles % 7 != 2 && cycles % 7 != 3
        dut.io.enq.valid.poke(offer.B)
        if (offer) dut.io.enq.bits.poke(secondFrame(offered).U)
        dut.io.deq.ready.poke(consume.B)

        val enqueueFire =
          offer && dut.io.enq.ready.peek().litToBoolean
        val dequeueFire =
          consume && dut.io.deq.valid.peek().litToBoolean
        if (dequeueFire) {
          assert(expected.nonEmpty)
          assert(dut.io.deq.bits.peek().litValue == expected.front)
          expected.dequeue()
          received += 1
        }
        if (enqueueFire) {
          expected.enqueue(secondFrame(offered))
          offered += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(offered == secondFrame.size)
      assert(received == secondFrame.size)
      assert(expected.isEmpty)
      dut.io.count.expect(0.U)

      // Reset discards logical occupancy and pending prefetched responses; the
      // data array itself does not need clearing before the FIFO can be reused.
      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke("hdeadbeef".U)
      while (!dut.io.enq.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.enq.valid.poke(false.B)
      dut.reset.poke(true.B)
      dut.clock.step(2)
      dut.reset.poke(false.B)
      dut.io.count.expect(0.U)
      dut.io.deq.valid.expect(false.B)

      // Reuse after a reset with outstanding memory/response-queue state.
      // The memory is not cleared, so accepting an old response would fail the
      // independent value check even if occupancy looked correct.
      dut.io.enq.valid.poke(true.B)
      dut.io.enq.bits.poke("h12345678".U)
      dut.clock.step()
      dut.io.enq.valid.poke(false.B)
      dut.io.deq.ready.poke(true.B)
      var reuseCycles = 0
      while (!dut.io.deq.valid.peek().litToBoolean && reuseCycles < 20) {
        dut.clock.step()
        reuseCycles += 1
      }
      assert(reuseCycles < 20)
      dut.io.deq.bits.expect("h12345678".U)
      dut.clock.step()
      dut.io.count.expect(0.U)
    }
  }

  it should "preserve capacity and order with inferred storage" in {
    check(useExplicitBlockRam = false)
  }

  it should "preserve capacity and order with explicit block storage" in {
    check(useExplicitBlockRam = true)
  }

  it should "preserve non-power-of-two wrap and reset reuse under primitive checks" in {
    check(useExplicitBlockRam = true, entries = 5)
  }
}
