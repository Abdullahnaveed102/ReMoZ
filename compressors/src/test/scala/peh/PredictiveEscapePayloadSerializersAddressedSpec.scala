/*
 * ReMoZ | peh | PredictiveEscapePayloadSerializersAddressedSpec
 *
 * - Replay exact little-endian raw bytes under stalls.
 * - Pack addressed seven-bit codes then ordered side samples.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Random

class PredictiveEscapePayloadSerializersAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private val metadata = (BigInt(2) << 32) | 1

  private def pokeCommonHeader(
      dut: PredictiveEscapeRawPayloadSerializerAddressed,
      mode: Int,
      samples: Int,
      sides: Int,
      payloadBytes: Int
  ): Unit = {
    dut.io.cfg.bits.mode.poke(mode.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.sampleBytes.poke(2.U)
    dut.io.cfg.bits.frameId.poke(7.U)
    dut.io.cfg.bits.sampleCount.poke(samples.U)
    dut.io.cfg.bits.errorBound.poke(1.U)
    dut.io.cfg.bits.restartInterval.poke(2.U)
    dut.io.cfg.bits.sideCount.poke(sides.U)
    dut.io.cfg.bits.leafCount.poke(0.U)
    dut.io.cfg.bits.treeBytes.poke(0.U)
    dut.io.cfg.bits.entropyBitCount.poke(0.U)
    dut.io.cfg.bits.payloadByteCount.poke(payloadBytes.U)
  }

  behavior of "PredictiveEscapeRawPayloadSerializerAddressed"

  it should "replay exact little-endian raw bytes under stalls" in {
    test(new PredictiveEscapeRawPayloadSerializerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.descriptor.valid.poke(false.B)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.denseIn.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val samples = Vector(0x1234, 0xabcd, 0)
      val expected = Vector(0x34, 0x12, 0xcd, 0xab, 0x00, 0x00)
      pokeCommonHeader(dut, 0, samples.length, 0, expected.length)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.descriptor.bits.frameId.poke(7.U)
      dut.io.descriptor.bits.denseCount.poke(samples.length.U)
      dut.io.descriptor.bits.sideCount.poke(0.U)
      dut.io.descriptor.bits.metadata.poke(metadata.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val random = new Random(0x12ab)
      var pending: Option[Int] = None
      var output = Vector.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while (output.length < expected.length && cycles < 1000) {
        dut.io.denseIn.valid.poke(
          (pending.nonEmpty && random.nextBoolean()).B)
        pending.foreach { address =>
          dut.io.denseIn.bits.data.poke(samples(address).U)
          dut.io.denseIn.bits.needsSide.poke(false.B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke(
            (address + 1 == samples.length).B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val request = dut.io.denseRead.valid.peek().litToBoolean
        val address = dut.io.denseRead.bits.peek().litValue.toInt
        val response = dut.io.denseIn.valid.peek().litToBoolean &&
          dut.io.denseIn.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val beat = if (outFire) {
          Some((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (response) pending = None
        if (request) pending = Some(address)
        beat.foreach(value => output :+= value)
        cycles += 1
      }

      output.map(_._1) shouldBe expected
      output.head._2 shouldBe true
      output.last._3 shouldBe true
      dut.io.busy.expect(false.B)
    }
  }

  behavior of "PredictiveEscapeFixedPayloadSerializerAddressed"

  it should "pack addressed seven-bit codes then ordered side samples" in {
    test(new PredictiveEscapeFixedPayloadSerializerAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.descriptor.valid.poke(false.B)
      dut.io.denseRead.ready.poke(true.B)
      dut.io.denseIn.valid.poke(false.B)
      dut.io.sideRead.ready.poke(true.B)
      dut.io.sideIn.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      val codes = Vector(1, 0, 127)
      val needsSide = Vector(false, true, false)
      val sides = Vector(0x1234)
      val expected = Vector(0x01, 0xc0, 0x1f, 0x34, 0x12)

      dut.io.cfg.bits.mode.poke(1.U)
      dut.io.cfg.bits.signedData.poke(false.B)
      dut.io.cfg.bits.sampleBytes.poke(2.U)
      dut.io.cfg.bits.frameId.poke(8.U)
      dut.io.cfg.bits.sampleCount.poke(codes.length.U)
      dut.io.cfg.bits.errorBound.poke(1.U)
      dut.io.cfg.bits.restartInterval.poke(2.U)
      dut.io.cfg.bits.sideCount.poke(sides.length.U)
      dut.io.cfg.bits.leafCount.poke(0.U)
      dut.io.cfg.bits.treeBytes.poke(0.U)
      dut.io.cfg.bits.entropyBitCount.poke(0.U)
      dut.io.cfg.bits.payloadByteCount.poke(expected.length.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.descriptor.bits.frameId.poke(8.U)
      dut.io.descriptor.bits.denseCount.poke(codes.length.U)
      dut.io.descriptor.bits.sideCount.poke(sides.length.U)
      dut.io.descriptor.bits.metadata.poke(metadata.U)
      dut.io.descriptor.valid.poke(true.B)
      while (!dut.io.descriptor.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.descriptor.valid.poke(false.B)

      val random = new Random(0x71ed)
      var densePending: Option[Int] = None
      var sidePending: Option[Int] = None
      var output = Vector.empty[(Int, Boolean, Boolean)]
      var cycles = 0
      while (output.length < expected.length && cycles < 1000) {
        dut.io.denseIn.valid.poke(
          (densePending.nonEmpty && random.nextBoolean()).B)
        densePending.foreach { address =>
          dut.io.denseIn.bits.data.poke(codes(address).U)
          dut.io.denseIn.bits.needsSide.poke(needsSide(address).B)
          dut.io.denseIn.bits.frameStart.poke((address == 0).B)
          dut.io.denseIn.bits.frameEnd.poke(
            (address + 1 == codes.length).B)
        }
        dut.io.sideIn.valid.poke(
          (sidePending.nonEmpty && random.nextBoolean()).B)
        sidePending.foreach { address =>
          dut.io.sideIn.bits.data.poke(sides(address).U)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val denseRequest = dut.io.denseRead.valid.peek().litToBoolean
        val denseAddress = dut.io.denseRead.bits.peek().litValue.toInt
        val denseResponse = dut.io.denseIn.valid.peek().litToBoolean &&
          dut.io.denseIn.ready.peek().litToBoolean
        val sideRequest = dut.io.sideRead.valid.peek().litToBoolean
        val sideAddress = dut.io.sideRead.bits.peek().litValue.toInt
        val sideResponse = dut.io.sideIn.valid.peek().litToBoolean &&
          dut.io.sideIn.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val beat = if (outFire) {
          Some((
            dut.io.out.bits.data.peek().litValue.toInt,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        } else None
        dut.io.error.valid.expect(false.B)
        dut.clock.step()

        if (denseResponse) densePending = None
        if (sideResponse) sidePending = None
        if (denseRequest) densePending = Some(denseAddress)
        if (sideRequest) sidePending = Some(sideAddress)
        beat.foreach(value => output :+= value)
        cycles += 1
      }

      output.map(_._1) shouldBe expected
      output.head._2 shouldBe true
      output.last._3 shouldBe true
      dut.io.busy.expect(false.B)
    }
  }
}
