/*
 * ReMoZ | boh | BlockOffsetHuffmanRoundTripSpec
 *
 * - Round-trip iterative-histogram compressed and raw-fallback frames under stalls.
 * - Round-trip pipelined-histogram compressed and raw-fallback frames under stalls.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Small production-shaped harness that connects BOH1 bytes without a test shim. */
class BlockOffsetHuffmanRoundTripHarness(
    val useIterativeHistogram: Boolean = true,
    val useGroupedHistogram: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val compressCfg = Flipped(Decoupled(
      new BlockOffsetHuffmanCodecConfig(4)))
    val decompressCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 16)))
    val out = Decoupled(new SampleBeat(1, 16))
    val compressResult = Decoupled(new FrameResult(1))
    val decompressResult = Decoupled(new FrameResult(1))
  })

  private val compressor = Module(new BlockOffsetHuffmanCompressor(
    sampleBits = 16,
    maxFrameSamples = 16,
    maxBlockSize = 4,
    maxLeaves = 8,
    maxCodeBits = 8,
    outBytes = 4,
    signedData = false,
    useExplicitBlockRam = true,
    useIterativeHistogram = useIterativeHistogram,
    usePipelinedHistogram = !useGroupedHistogram,
    useParentTableConverter = true,
    useGroupedHistogram = useGroupedHistogram,
    histogramGroupSize = 2
  ))
  private val decompressor = Module(new BlockOffsetHuffmanDecompressor(
    sampleBits = 16,
    maxFrameSamples = 16,
    maxBlockSize = 4,
    maxLeaves = 8,
    maxCodeBits = 8,
    inBytes = 4,
    signedData = false,
    useExplicitBlockRam = true
  ))

  compressor.io.cfg <> io.compressCfg
  compressor.io.in <> io.in
  decompressor.io.cfg <> io.decompressCfg
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressResult <> compressor.io.result
  io.decompressResult <> decompressor.io.result
}

/**
  * Verifies the actual complete compressor/decompressor composition for both
  * compressed selection and automatic raw fallback under end-to-end stalls.
  */
class BlockOffsetHuffmanRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockOffsetHuffman compressor/decompressor pair"

  private def initialize(dut: BlockOffsetHuffmanRoundTripHarness): Unit = {
    dut.io.compressCfg.valid.poke(false.B)
    dut.io.decompressCfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.compressResult.ready.poke(false.B)
    dut.io.decompressResult.ready.poke(false.B)
  }

  private def configure(
      dut: BlockOffsetHuffmanRoundTripHarness,
      frameId: Int,
      count: Int,
      blockSize: Int
  ): Unit = {
    dut.io.compressCfg.bits.frame.contractVersion.poke(
      ProtocolVersion.current.U)
    dut.io.compressCfg.bits.frame.frameId.poke(frameId.U)
    dut.io.compressCfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.compressCfg.bits.frame.inputItemCount.poke(count.U)
    dut.io.compressCfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.compressCfg.bits.frame.sourceItemCount.poke(count.U)
    dut.io.compressCfg.bits.frame.elementBits.poke(16.U)
    dut.io.compressCfg.bits.frame.signedData.poke(false.B)
    dut.io.compressCfg.bits.frame.flags.poke(0.U)
    dut.io.compressCfg.bits.blockSize.poke(blockSize.U)

    dut.io.decompressCfg.bits.contractVersion.poke(
      ProtocolVersion.current.U)
    dut.io.decompressCfg.bits.frameId.poke(frameId.U)
    dut.io.decompressCfg.bits.inputCountKnown.poke(false.B)
    dut.io.decompressCfg.bits.inputItemCount.poke(0.U)
    dut.io.decompressCfg.bits.sourceCountKnown.poke(true.B)
    dut.io.decompressCfg.bits.sourceItemCount.poke(count.U)
    dut.io.decompressCfg.bits.elementBits.poke(16.U)
    dut.io.decompressCfg.bits.signedData.poke(false.B)
    dut.io.decompressCfg.bits.flags.poke(0.U)

    var compPending = true
    var decompPending = true
    var cycles = 0
    while ((compPending || decompPending) && cycles < 1000) {
      dut.io.compressCfg.valid.poke(compPending.B)
      dut.io.decompressCfg.valid.poke(decompPending.B)
      val compFire =
        compPending && dut.io.compressCfg.ready.peek().litToBoolean
      val decompFire =
        decompPending && dut.io.decompressCfg.ready.peek().litToBoolean
      dut.clock.step()
      if (compFire) compPending = false
      if (decompFire) decompPending = false
      cycles += 1
    }
    assert(cycles < 1000)
    dut.io.compressCfg.valid.poke(false.B)
    dut.io.decompressCfg.valid.poke(false.B)
  }

  private def runPair(
      dut: BlockOffsetHuffmanRoundTripHarness,
      frameId: Int,
      samples: Seq[Int],
      blockSize: Int,
      random: Random
  ): (Seq[Int], BigInt, BigInt) = {
    configure(dut, frameId, samples.size, blockSize)
    val observed = ArrayBuffer.empty[Int]
    var send = 0
    var holding = false
    var compSeen = false
    var decompSeen = false
    var compressedBytes = BigInt(0)
    var decompressedInputBytes = BigInt(0)
    var cycles = 0

    while ((!compSeen || !decompSeen) && cycles < 50000) {
      if (!holding && send < samples.size && random.nextInt(3) != 0) {
        holding = true
      }
      if (holding) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.samples(0).poke(samples(send).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((send == 0).B)
        dut.io.in.bits.frameEnd.poke((send == samples.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }

      val outReady = random.nextInt(4) != 0
      dut.io.out.ready.poke(outReady.B)
      dut.io.compressResult.ready.poke(false.B)
      dut.io.decompressResult.ready.poke(false.B)

      val inputFire = holding && dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean && outReady) {
        observed += dut.io.out.bits.samples(0).peek().litValue.toInt
      }
      if (dut.io.compressResult.valid.peek().litToBoolean) {
        dut.io.compressResult.bits.status.expect(StreamStatus.Success)
        compressedBytes =
          dut.io.compressResult.bits.outputBytes(0).peek().litValue
        compSeen = true
      }
      if (dut.io.decompressResult.valid.peek().litToBoolean) {
        dut.io.decompressResult.bits.status.expect(StreamStatus.Success)
        decompressedInputBytes =
          dut.io.decompressResult.bits.inputItems.peek().litValue
        decompSeen = true
      }

      dut.clock.step()
      if (inputFire) {
        send += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 50000)
    assert(send == samples.size)
    dut.io.in.valid.poke(false.B)
    dut.io.compressResult.ready.poke(true.B)
    dut.io.decompressResult.ready.poke(true.B)
    dut.clock.step()
    dut.io.compressResult.ready.poke(false.B)
    dut.io.decompressResult.ready.poke(false.B)
    (observed.toSeq, compressedBytes, decompressedInputBytes)
  }

  private def verifyRoundTrip(
      useIterativeHistogram: Boolean,
      useGroupedHistogram: Boolean = false
  ): Unit = {
    test(new BlockOffsetHuffmanRoundTripHarness(
      useIterativeHistogram, useGroupedHistogram))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0"))
      )) { dut =>
        initialize(dut)
        val random = new Random(0xb0cdec)

        val compressible =
          Seq(100, 101, 100, 101, 50, 51, 50, 51)
        val compressed =
          runPair(dut, 51, compressible, blockSize = 4, random)
        assert(compressed._1 == compressible)
        assert(compressed._2 == 40)
        assert(compressed._3 == compressed._2)

        val fallback = (0 until 9)
        val raw = runPair(dut, 52, fallback, blockSize = 4, random)
        assert(raw._1 == fallback)
        assert(raw._2 == 46)
        assert(raw._3 == raw._2)
      }
  }

  it should "round-trip iterative-histogram compressed and raw-fallback frames under stalls" in {
    verifyRoundTrip(useIterativeHistogram = true)
  }

  it should "round-trip pipelined-histogram compressed and raw-fallback frames under stalls" in {
    verifyRoundTrip(useIterativeHistogram = false)
  }

  it should "round-trip grouped-histogram compressed and raw-fallback frames under stalls" in {
    verifyRoundTrip(
      useIterativeHistogram = false,
      useGroupedHistogram = true)
  }
}
