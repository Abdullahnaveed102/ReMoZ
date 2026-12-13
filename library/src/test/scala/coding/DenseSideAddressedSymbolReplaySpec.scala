/*
 * ReMoZ | coding | DenseSideAddressedSymbolReplaySpec
 *
 * - Replay UInt16 symbols exactly under independent stalls.
 * - Reject a sentinel mismatch without exposing that response.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Behavioral coverage for the generic retained dense-to-symbol bridge. */
class DenseSideAddressedSymbolReplaySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private def initialize(dut: DenseSideAddressedSymbolReplay): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.denseRead.ready.poke(false.B)
    dut.io.denseIn.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def descriptor(
      dut: DenseSideAddressedSymbolReplay,
      frameId: Int,
      denseCount: Int,
      sideCount: Int): Unit = {
    dut.io.descriptor.bits.frameId.poke(frameId.U)
    dut.io.descriptor.bits.denseCount.poke(denseCount.U)
    dut.io.descriptor.bits.sideCount.poke(sideCount.U)
    dut.io.descriptor.bits.metadata.poke(0.U)
    dut.io.descriptor.valid.poke(true.B)
    while (!dut.io.descriptor.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  behavior of "DenseSideAddressedSymbolReplay"

  it should "replay UInt16 symbols exactly under independent stalls" in {
    test(new DenseSideAddressedSymbolReplay(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 8,
      maxSideItems = 8,
      metadataBits = 32,
      sideSentinel = Some(0)
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.clock.step()
      val values = Vector(
        (0, true), (5, false), (0, true), (65000, false))
      descriptor(dut, 3, values.size, sideCount = 2)

      val random = new Random(0x44454e53)
      var pending: Option[Int] = None
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var held: Option[(Int, Boolean, Boolean)] = None
      var cycles = 0
      while (observed.size < values.size && cycles < 1000) {
        dut.io.denseRead.ready.poke((random.nextInt(4) != 0).B)
        dut.io.denseIn.valid.poke(
          (pending.nonEmpty && random.nextInt(4) != 0).B)
        pending.foreach { index =>
          dut.io.denseIn.bits.data.poke(values(index)._1.U)
          dut.io.denseIn.bits.needsSide.poke(values(index)._2.B)
          dut.io.denseIn.bits.frameStart.poke((index == 0).B)
          dut.io.denseIn.bits.frameEnd.poke((index == values.size - 1).B)
        }
        dut.io.out.ready.poke((random.nextInt(5) != 0).B)

        val requestFire = dut.io.denseRead.valid.peekBoolean() &&
          dut.io.denseRead.ready.peekBoolean()
        val requested = dut.io.denseRead.bits.peek().litValue.toInt
        val responseFire = dut.io.denseIn.valid.peekBoolean() &&
          dut.io.denseIn.ready.peekBoolean()
        val current = if (dut.io.out.valid.peekBoolean()) Some((
          dut.io.out.bits.symbol.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peekBoolean(),
          dut.io.out.bits.frameEnd.peekBoolean())) else None
        held.foreach(previous => assert(current.contains(previous)))
        val outputFire = current.nonEmpty && dut.io.out.ready.peekBoolean()
        if (outputFire) observed += current.get
        held = if (current.nonEmpty && !outputFire) current else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (responseFire) pending = None
        if (requestFire) {
          assert(pending.isEmpty)
          pending = Some(requested)
        }
        cycles += 1
      }
      assert(cycles < 1000)
      assert(observed.map(_._1).toVector == values.map(_._1))
      assert(observed.map(_._2).toVector ==
        Vector(true, false, false, false))
      assert(observed.map(_._3).toVector ==
        Vector(false, false, false, true))
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject a sentinel mismatch without exposing that response" in {
    test(new DenseSideAddressedSymbolReplay(
      symbolBits = 16,
      sideBits = 32,
      maxFrameItems = 4,
      maxSideItems = 4,
      metadataBits = 8,
      sideSentinel = Some(0)
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      descriptor(dut, 4, denseCount = 1, sideCount = 0)
      while (!dut.io.denseRead.valid.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.denseIn.bits.data.poke(0.U)
      dut.io.denseIn.bits.needsSide.poke(false.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      while (!dut.io.denseIn.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(false.B)

      // A fresh descriptor is admitted after the registered error pulse.
      descriptor(dut, 5, denseCount = 1, sideCount = 0)
      while (!dut.io.denseRead.valid.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.denseIn.bits.data.poke(7.U)
      dut.io.denseIn.bits.needsSide.poke(false.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.symbol.expect(7.U)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "validate final side cardinality even without a sentinel" in {
    test(new DenseSideAddressedSymbolReplay(
      symbolBits = 12,
      sideBits = 20,
      maxFrameItems = 4,
      maxSideItems = 4,
      metadataBits = 8,
      sideSentinel = None
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      descriptor(dut, 6, denseCount = 1, sideCount = 1)
      while (!dut.io.denseRead.valid.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.denseIn.bits.data.poke(11.U)
      dut.io.denseIn.bits.needsSide.poke(false.B)
      dut.io.denseIn.bits.frameStart.poke(true.B)
      dut.io.denseIn.bits.frameEnd.poke(true.B)
      dut.io.denseIn.valid.poke(true.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.denseIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
    }
  }
}
