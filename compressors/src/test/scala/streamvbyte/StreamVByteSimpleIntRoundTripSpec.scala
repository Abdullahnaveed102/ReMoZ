/*
 * ReMoZ | streamvbyte | StreamVByteSimpleIntRoundTripSpec
 *
 * - Clear all codec and layout state across varied 32-bit frames.
 * - Round-trip a 16-bit frame through both complete tops.
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeCommand
import modularhwcomp.testutil.StreamVByteGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only direct composition of the two complete production codec tops. */
class StreamVByteSimpleIntRoundTripHarness(
    sampleBits: Int = 32,
    maxValuesPerFrame: Int = 32,
    useProductionStorage: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(new FrameCommand))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(4, sampleBits)))
    val out = Decoupled(new SampleBeat(4, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new StreamVByteSimpleIntCompressor(
    sampleBits = sampleBits,
    maxValuesPerFrame = maxValuesPerFrame,
    outBytes = 4,
    useSynchronousGroupStorage = useProductionStorage,
    useExplicitBlockRamGroupStorage = useProductionStorage
  ))
  val decompressor = Module(new StreamVByteSimpleIntDecompressor(
    sampleBits = sampleBits,
    maxValuesPerFrame = maxValuesPerFrame,
    inBytes = 4,
    useSynchronousKeyStorage = useProductionStorage,
    useExplicitBlockRamKeyStorage = useProductionStorage
  ))

  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** Exercises complete forward/inverse state clearing across repeated frames. */
class StreamVByteSimpleIntRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "StreamVByte simple integer hardware composition"

  private def sendConfig(
      dut: StreamVByteSimpleIntRoundTripHarness,
      values: Seq[BigInt],
      bits: Int,
      frameId: Int
  ): Unit = {
    pokeCommand(dut.io.decompressorCfg.bits, frameId, 0, values.size,
      elementBits = bits, signed = false)
    dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
    dut.io.decompressorCfg.valid.poke(true.B)
    while (!dut.io.decompressorCfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.decompressorCfg.valid.poke(false.B)

    pokeCommand(dut.io.compressorCfg.bits, frameId, values.size, values.size,
      elementBits = bits, signed = false)
    dut.io.compressorCfg.valid.poke(true.B)
    while (!dut.io.compressorCfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.compressorCfg.valid.poke(false.B)
  }

  private def pokeGroup(
      dut: StreamVByteSimpleIntRoundTripHarness,
      values: Seq[BigInt],
      index: Int,
      total: Int
  ): Unit = {
    for (lane <- 0 until 4) {
      dut.io.in.bits.samples(lane).poke(
        if (lane < values.size) values(lane).U else 0.U)
    }
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke((index == 0).B)
    dut.io.in.bits.frameEnd.poke((index == total - 1).B)
  }

  private def runFrame(
      dut: StreamVByteSimpleIntRoundTripHarness,
      values: Seq[BigInt],
      bits: Int,
      frameId: Int,
      random: Random
  ): Unit = {
    val groups = values.grouped(4).toSeq
    val observed = ArrayBuffer.empty[BigInt]

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.compressorResult.ready.poke(false.B)
    dut.io.decompressorResult.ready.poke(false.B)
    sendConfig(dut, values, bits, frameId)

    var sendIndex = 0
    var holding = false
    var cycles = 0
    while ((!dut.io.compressorResult.valid.peek().litToBoolean ||
        !dut.io.decompressorResult.valid.peek().litToBoolean) && cycles < 120000) {
      if (!holding && sendIndex < groups.size && random.nextBoolean()) holding = true
      if (holding) {
        pokeGroup(dut, groups(sendIndex), sendIndex, groups.size)
        dut.io.in.valid.poke(true.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val count = dut.io.out.bits.nSamples.peek().litValue.toInt
        for (lane <- 0 until count) {
          observed += dut.io.out.bits.samples(lane).peek().litValue
        }
      }
      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 120000)
    assert(sendIndex == groups.size)
    assert(observed.toSeq == values)
    dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
    dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
    dut.io.compressorResult.bits.outputBytes(0).expect(
      StreamVByteGolden.file(values, bits).size.U)
    dut.io.decompressorResult.bits.outputItems(0).expect(values.size.U)

    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.compressorResult.ready.poke(true.B)
    dut.io.decompressorResult.ready.poke(true.B)
    dut.clock.step()
    dut.io.compressorResult.ready.poke(false.B)
    dut.io.decompressorResult.ready.poke(false.B)
  }

  it should "clear all codec and layout state across varied 32-bit frames" in {
    test(new StreamVByteSimpleIntRoundTripHarness(
        sampleBits = 32, maxValuesPerFrame = 32)) { dut =>
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      val frames = Seq(
        Seq.empty[BigInt],
        Seq[BigInt](0),
        Seq[BigInt](255, 256, 65535, 65536, 16777215),
        Seq.fill[BigInt](8)(BigInt("ffffffff", 16)),
        Seq[BigInt](1, 2, 3, 4, 5, 16777216, BigInt("deadbeef", 16))
      )
      val random = new Random(0x52545031L)
      frames.zipWithIndex.foreach { case (values, index) =>
        runFrame(dut, values, bits = 32, frameId = 100 + index, random)
      }
    }
  }

  it should "round-trip a 16-bit frame through both complete tops" in {
    test(new StreamVByteSimpleIntRoundTripHarness(
        sampleBits = 16, maxValuesPerFrame = 16)) { dut =>
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      runFrame(dut, Seq[BigInt](0, 255, 256, 65535, 1, 0x1234),
        bits = 16, frameId = 110, random = new Random(0x52543136L))
    }
  }
  it should "round-trip a full production-depth frame through both BRAM paths" in {
    test(new StreamVByteSimpleIntRoundTripHarness(
        sampleBits = 32,
        maxValuesPerFrame = 4096,
        useProductionStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.compressorCfg.valid.poke(false.B)
      dut.io.decompressorCfg.valid.poke(false.B)
      val values = Seq.tabulate(4096) { index =>
        (index & 3) match {
          case 0 => BigInt(index & 0xff)
          case 1 => BigInt(0x100 + index)
          case 2 => BigInt(0x10000 + index)
          case _ => BigInt(0x1000000 + index)
        }
      }
      runFrame(dut, values, bits = 32, frameId = 111,
        random = new Random(0x50524f44L))
    }
  }
}
