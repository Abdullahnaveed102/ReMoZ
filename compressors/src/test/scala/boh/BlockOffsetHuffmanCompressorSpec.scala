/*
 * ReMoZ | boh | BlockOffsetHuffmanCompressorSpec
 *
 * - Emit exact compressed/raw/empty frames and reject signed data.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Byte-exact integration tests for the complete bounded BOH1 compressor.
  *
  * The same DUT processes compressed, raw, empty, and rejected frames. This
  * checks section ordering, exact fallback, wide-output stalls, and cleanup
  * between configurations rather than validating each child only in isolation.
  */
class BlockOffsetHuffmanCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockOffsetHuffmanCompressor"

  private final case class ResultSeen(
      frameId: Int,
      status: BigInt,
      inputItems: BigInt,
      outputBytes: BigInt,
      blockCount: BigInt)

  private final case class FrameSeen(
      bytes: Seq[Int],
      markers: Seq[(Boolean, Boolean)],
      result: ResultSeen)

  private def littleEndian(value: BigInt, count: Int): Seq[Int] =
    (0 until count).map(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  private def header(
      raw: Boolean,
      sampleBytes: Int,
      blockSize: Int,
      sampleCount: Int,
      blockCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payloadBytes: Int
  ): Seq[Int] =
    Seq('B', 'O', 'H', '1').map(_.toInt) ++
      Seq(if (raw) 1 else 0, sampleBytes, blockSize, 0) ++
      littleEndian(sampleCount, 4) ++
      littleEndian(blockCount, 2) ++
      littleEndian(leafCount, 2) ++
      littleEndian(treeBytes, 2) ++
      Seq(0, 0) ++
      littleEndian(entropyBits, 4) ++
      littleEndian(payloadBytes, 4)

  private def initialize(dut: BlockOffsetHuffmanCompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveConfig(
      dut: BlockOffsetHuffmanCompressor,
      frameId: Int,
      count: Int,
      blockSize: Int,
      signed: Boolean = false
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(count.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(count.U)
    dut.io.cfg.bits.frame.elementBits.poke(dut.sampleBits.U)
    dut.io.cfg.bits.frame.signedData.poke(signed.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(blockSize.U)
    dut.io.cfg.valid.poke(true.B)

    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(dut.io.cfg.ready.peek().litToBoolean,
      s"BOH1 compressor did not accept frame $frameId configuration")
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def captureResult(
      dut: BlockOffsetHuffmanCompressor,
      frameId: Int
  ): ResultSeen = {
    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 5000) {
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cycles += 1
    }
    assert(dut.io.result.valid.peek().litToBoolean,
      s"BOH1 compressor did not report frame $frameId")
    val result = ResultSeen(
      dut.io.result.bits.frameId.peek().litValue.toInt,
      dut.io.result.bits.status.peek().litValue,
      dut.io.result.bits.inputItems.peek().litValue,
      dut.io.result.bits.outputBytes(0).peek().litValue,
      dut.io.result.bits.blockCount.peek().litValue
    )
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    result
  }

  private def runFrame(
      dut: BlockOffsetHuffmanCompressor,
      frameId: Int,
      samples: Seq[Int],
      blockSize: Int,
      random: Random
  ): FrameSeen = {
    driveConfig(dut, frameId, samples.size, blockSize)

    val bytes = ArrayBuffer.empty[Int]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    var sendIndex = 0
    var holding = false
    var ended = false
    var cycles = 0

    while (!ended && cycles < 20000) {
      if (!holding && sendIndex < samples.size &&
          random.nextInt(3) != 0) {
        holding = true
      }

      if (holding) {
        dut.io.in.bits.samples(0).poke(samples(sendIndex).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sendIndex == samples.size - 1).B)
        dut.io.in.valid.poke(true.B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke((random.nextInt(4) != 0).B)

      val inFire =
        dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
      val outFire =
        dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
      if (outFire) {
        val data = dut.io.out.bits.data.peek().litValue
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        for (lane <- 0 until count) {
          bytes += ((data >> (8 * lane)) & 0xff).toInt
        }
        markers += ((
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
        ended = dut.io.out.bits.frameEnd.peek().litToBoolean
      }

      dut.clock.step()
      if (inFire) {
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }

    assert(sendIndex == samples.size,
      s"BOH1 compressor accepted $sendIndex/" + samples.size + " samples")
    assert(ended, s"BOH1 frame $frameId did not emit a final byte beat")
    val result = captureResult(dut, frameId)
    FrameSeen(bytes.toSeq, markers.toSeq, result)
  }

  it should "emit exact compressed/raw/empty frames and reject signed data" in {
    test(new BlockOffsetHuffmanCompressor(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      outBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      useParentTableConverter = true,
      moduleId = 640
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val random = new Random(0xb0c1)

      val compressed = runFrame(
        dut, frameId = 21,
        samples = Seq(100, 101, 100, 101, 50, 51, 50, 51),
        blockSize = 4, random)
      val compressedHeader = header(
        raw = false, sampleBytes = 2, blockSize = 4,
        sampleCount = 8, blockCount = 2, leafCount = 2,
        treeBytes = 7, entropyBits = 8, payloadBytes = 12)
      val bases = Seq(0x64, 0x00, 0x32, 0x00)
      val tree = Seq(0, 1, 0, 0, 1, 1, 0)
      assert(compressed.bytes ==
        compressedHeader ++ bases ++ tree ++ Seq(0x55))
      assert(compressed.markers.count(_._1) == 1)
      assert(compressed.markers.head._1)
      assert(compressed.markers.count(_._2) == 1)
      assert(compressed.markers.last._2)
      assert(compressed.result == ResultSeen(
        21, StreamStatus.Success.litValue, 8, 40, 2))

      val rawSamples = Seq(0x1234, 0xabcd)
      val raw = runFrame(
        dut, frameId = 22, rawSamples, blockSize = 2, random)
      val rawHeader = header(
        raw = true, sampleBytes = 2, blockSize = 2,
        sampleCount = 2, blockCount = 0, leafCount = 0,
        treeBytes = 0, entropyBits = 0, payloadBytes = 4)
      val rawBody = rawSamples.flatMap(value => littleEndian(value, 2))
      assert(raw.bytes == rawHeader ++ rawBody)
      assert(raw.result == ResultSeen(
        22, StreamStatus.Success.litValue, 2, 32, 1))

      val capacitySamples = 0 until 9
      val capacityFallback = runFrame(
        dut, frameId = 25, capacitySamples, blockSize = 4, random)
      val capacityHeader = header(
        raw = true, sampleBytes = 2, blockSize = 4,
        sampleCount = 9, blockCount = 0, leafCount = 0,
        treeBytes = 0, entropyBits = 0, payloadBytes = 18)
      val capacityBody =
        capacitySamples.flatMap(value => littleEndian(value, 2))
      assert(capacityFallback.bytes == capacityHeader ++ capacityBody)
      assert(capacityFallback.result == ResultSeen(
        25, StreamStatus.Success.litValue, 9, 46, 3))

      val empty = runFrame(
        dut, frameId = 23, samples = Seq.empty,
        blockSize = 4, random)
      val emptyHeader = header(
        raw = true, sampleBytes = 2, blockSize = 4,
        sampleCount = 0, blockCount = 0, leafCount = 0,
        treeBytes = 0, entropyBits = 0, payloadBytes = 0)
      assert(empty.bytes == emptyHeader)
      assert(empty.result == ResultSeen(
        23, StreamStatus.Success.litValue, 0, 28, 0))

      driveConfig(
        dut, frameId = 24, count = 1, blockSize = 1, signed = true)
      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      val rejected = captureResult(dut, frameId = 24)
      assert(rejected.frameId == 24)
      assert(rejected.status == StreamStatus.UnsupportedConfig.litValue)
      assert(rejected.inputItems == 0)
      assert(rejected.outputBytes == 0)
    }
  }
}

