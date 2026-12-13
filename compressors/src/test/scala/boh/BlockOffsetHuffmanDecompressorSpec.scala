/*
 * ReMoZ | boh | BlockOffsetHuffmanDecompressorSpec
 *
 * - Decode compressed, raw, and empty frames and reuse after errors.
 * - Reject unsupported signed commands without accepting bytes.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** End-to-end BOH1 inverse tests with exact formats, stalls, errors, and reuse. */
class BlockOffsetHuffmanDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BlockOffsetHuffmanDecompressor"

  private final case class ResultSeen(
      frameId: Int,
      status: BigInt,
      inputItems: BigInt,
      outputItems: BigInt,
      blockCount: BigInt
  )

  private final case class DecodeSeen(
      samples: Seq[Int],
      markers: Seq[(Boolean, Boolean)],
      result: ResultSeen
  )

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

  private def initialize(dut: BlockOffsetHuffmanDecompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveConfig(
      dut: BlockOffsetHuffmanDecompressor,
      frameId: Int,
      inputBytes: Int,
      sourceSamples: Int,
      signed: Boolean = false
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(inputBytes.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sourceSamples.U)
    dut.io.cfg.bits.elementBits.poke(dut.sampleBits.U)
    dut.io.cfg.bits.signedData.poke(signed.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)

    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(dut.io.cfg.ready.peek().litToBoolean)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def driveFrame(
      dut: BlockOffsetHuffmanDecompressor,
      frameId: Int,
      bytes: Seq[Int],
      sourceSamples: Int,
      random: Random,
      firstStart: Boolean = true
  ): DecodeSeen = {
    driveConfig(dut, frameId, bytes.size, sourceSamples)

    val beats = bytes.grouped(dut.inBytes).toSeq
    val observed = ArrayBuffer.empty[Int]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    var send = 0
    var holding = false
    var result: Option[ResultSeen] = None
    var cycles = 0

    while (result.isEmpty && cycles < 30000) {
      if (!holding && send < beats.size && random.nextInt(3) != 0) {
        holding = true
      }
      if (holding) {
        val beat = beats(send)
        val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (packed, (byte, lane)) =>
            packed | (BigInt(byte & 0xff) << (8 * lane))
        }
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(data.U)
        dut.io.in.bits.nBytes.poke(beat.size.U)
        dut.io.in.bits.frameStart.poke(
          (send == 0 && firstStart).B)
        dut.io.in.bits.frameEnd.poke((send == beats.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }

      val outReady = random.nextInt(4) != 0
      dut.io.out.ready.poke(outReady.B)
      dut.io.result.ready.poke(false.B)

      val inputFire =
        dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean && outReady) {
        dut.io.out.bits.nSamples.expect(1.U)
        observed += dut.io.out.bits.samples(0).peek().litValue.toInt
        markers += ((
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        result = Some(ResultSeen(
          dut.io.result.bits.frameId.peek().litValue.toInt,
          dut.io.result.bits.status.peek().litValue,
          dut.io.result.bits.inputItems.peek().litValue,
          dut.io.result.bits.outputItems(0).peek().litValue,
          dut.io.result.bits.blockCount.peek().litValue
        ))
      }

      dut.clock.step()
      if (inputFire) {
        send += 1
        holding = false
      }
      cycles += 1
    }

    assert(cycles < 30000, s"BOH1 inverse frame $frameId timed out")
    assert(result.nonEmpty)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    DecodeSeen(observed.toSeq, markers.toSeq, result.get)
  }

  it should "decode compressed, raw, and empty frames and reuse after errors" in {
    test(new BlockOffsetHuffmanDecompressor(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      inBytes = 4,
      signedData = false,
      useExplicitBlockRam = true,
      moduleId = 641
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val random = new Random(0xb0d1)

      val compressedHeader = header(
        raw = false, sampleBytes = 2, blockSize = 4,
        sampleCount = 8, blockCount = 2, leafCount = 2,
        treeBytes = 7, entropyBits = 8, payloadBytes = 12)
      val compressed = compressedHeader ++
        Seq(0x64, 0x00, 0x32, 0x00) ++
        Seq(0, 1, 0, 0, 1, 1, 0) ++ Seq(0x55)
      val decoded = driveFrame(dut, 31, compressed, 8, random)
      assert(decoded.samples ==
        Seq(100, 101, 100, 101, 50, 51, 50, 51))
      assert(decoded.markers.count(_._1) == 1)
      assert(decoded.markers.head._1)
      assert(decoded.markers.count(_._2) == 1)
      assert(decoded.markers.last._2)
      assert(decoded.result == ResultSeen(
        31, StreamStatus.Success.litValue, 40, 8, 2))

      val rawValues = Seq(0x1234, 0xabcd)
      val rawHeader = header(
        raw = true, sampleBytes = 2, blockSize = 2,
        sampleCount = 2, blockCount = 0, leafCount = 0,
        treeBytes = 0, entropyBits = 0, payloadBytes = 4)
      val raw = rawHeader ++
        rawValues.flatMap(value => littleEndian(value, 2))
      val rawDecoded = driveFrame(dut, 32, raw, 2, random)
      assert(rawDecoded.samples == rawValues)
      assert(rawDecoded.result == ResultSeen(
        32, StreamStatus.Success.litValue, 32, 2, 0))

      val empty = header(
        raw = true, sampleBytes = 2, blockSize = 4,
        sampleCount = 0, blockCount = 0, leafCount = 0,
        treeBytes = 0, entropyBits = 0, payloadBytes = 0)
      val emptyDecoded = driveFrame(dut, 33, empty, 0, random)
      assert(emptyDecoded.samples.isEmpty)
      assert(emptyDecoded.result == ResultSeen(
        33, StreamStatus.Success.litValue, 28, 0, 0))

      // Two entropy bytes are declared, but all eight symbols finish after
      // eight bits. Exact bit-count validation must reject the ninth bit.
      val badHeader = header(
        raw = false, sampleBytes = 2, blockSize = 4,
        sampleCount = 8, blockCount = 2, leafCount = 2,
        treeBytes = 7, entropyBits = 9, payloadBytes = 13)
      val bad = badHeader ++
        Seq(0x64, 0x00, 0x32, 0x00) ++
        Seq(0, 1, 0, 0, 1, 1, 0) ++ Seq(0x55, 0x00)
      val rejected = driveFrame(dut, 34, bad, 8, random)
      assert(rejected.result.frameId == 34)
      assert(rejected.result.status == StreamStatus.MalformedStream.litValue)

      val badMarker = driveFrame(
        dut, 35, raw, 2, random, firstStart = false)
      assert(badMarker.result.status ==
        StreamStatus.ProtocolViolation.litValue)

      val recovered = driveFrame(dut, 36, raw, 2, random)
      assert(recovered.samples == rawValues)
      assert(recovered.result.status == StreamStatus.Success.litValue)
    }
  }

  it should "reject unsupported signed commands without accepting bytes" in {
    test(new BlockOffsetHuffmanDecompressor(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      inBytes = 4,
      signedData = false
    )) { dut =>
      initialize(dut)
      driveConfig(dut, 40, inputBytes = 28, sourceSamples = 0,
        signed = true)
      dut.io.in.ready.expect(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
