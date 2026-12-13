/*
 * ReMoZ | peh | PredictiveEscapeMappedSymbolReplayAddressedSpec
 *
 * - Replay zero-escape dense symbols with exact markers.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class PredictiveEscapeMappedSymbolReplayAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  behavior of "PredictiveEscapeMappedSymbolReplayAddressed"

  it should "replay zero-escape dense symbols with exact markers" in {
    test(new PredictiveEscapeMappedSymbolReplayAddressed(
      maxFrameSamples = 8,
      metadataBits = 8
    )) { dut =>
      dut.io.descriptor.valid.poke(false.B)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.denseIn.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      val codes = Vector(2, 0, 5)
      dut.io.descriptor.bits.frameId.poke(4.U)
      dut.io.descriptor.bits.denseCount.poke(codes.length.U)
      dut.io.descriptor.bits.sideCount.poke(1.U)
      dut.io.descriptor.bits.metadata.poke(0.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      var pending: Option[Int] = None
      var output = Vector.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while (output.length < codes.length && cycles < 100) {
        dut.io.denseIn.valid.poke(pending.nonEmpty.B)
        pending.foreach { address =>
          dut.io.denseIn.bits.data.poke(codes(address).U)
          dut.io.denseIn.bits.needsSide.poke((codes(address) == 0).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke(
            (address + 1 == codes.length).B)
        }
        val request = dut.io.denseRead.valid.peek().litToBoolean
        val address = dut.io.denseRead.bits.peek().litValue.toInt
        val response = dut.io.denseIn.valid.peek().litToBoolean &&
          dut.io.denseIn.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val beat = if (outFire) Some((
          dut.io.out.bits.symbol.peek().litValue.toInt,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        )) else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (response) pending = None
        if (request) pending = Some(address)
        beat.foreach(value => output :+= value)
        cycles += 1
      }

      output.map(_._1) shouldBe codes
      output.map(_._2) shouldBe Vector(true, false, false)
      output.map(_._3) shouldBe Vector(false, false, true)
      dut.io.busy.expect(false.B)
    }
  }
}
