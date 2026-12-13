/*
 * ReMoZ | sz3 | Sz3Binary32StagedCodecSpec
 *
 * - Escape unseen indices before the entropy alphabet overflows.
 * - Encode staged bytes that match the independent numeric oracle.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorFlags
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** End-to-end byte-format checks for the numeric IEEE-binary32 SZ3 profile. */
class Sz3Binary32StagedCodecSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the typed binary32 SZ3 staged codec pair"

  private val MaxSamples = 8
  private val MaxCodeEntries = 6
  private val MaxCodeBits = 6
  private val MaxStagedBytes = 256

  private final case class Source(
      frameId: Int,
      errorBoundBits: Long,
      samples: Vector[Long])
  private final case class Encoded(
      source: Source,
      reconstructed: Vector[Long],
      raw: Vector[Long],
      bytes: Vector[Int])

  private def littleEndian(word: Long, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((word >>> (8 * index)) & 0xffL).toInt)

  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0")))
  private val bits = Sz3Binary32TraversalOracle.bits _
  private val sources = Vector(
    Source(110, bits(0.25f), Vector(
      bits(2.0f), bits(3.25f), bits(-1.5f), bits(9.0f),
      0x7fc12345L, 0x00000001L)),
    Source(111, bits(0.5f), Vector(
      bits(0.0f), bits(1.0f), bits(2.0f), bits(3.0f)))
  )
  private val overflowSource = Source(112, bits(0.001f), Vector(
    bits(-8.0f), bits(-3.0f), bits(7.0f), bits(1.0f),
    bits(11.0f), bits(-5.0f), bits(4.0f), bits(9.0f)
  ))
  private val encodedFrames = ArrayBuffer.empty[Encoded]

  private def initializeForward(
      dut: Sz3Binary32SampleToStagedCompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
  }

  private def produce(
      dut: Sz3Binary32SampleToStagedCompressor,
      source: Source,
      random: Random): Encoded = {
    val oracle = Sz3Binary32TraversalOracle(
      source.samples, source.errorBoundBits, MaxCodeEntries - 1)
    dut.io.cfg.bits.frameId.poke(source.frameId.U)
    dut.io.cfg.bits.sampleCount.poke(source.samples.size.U)
    dut.io.cfg.bits.errorBoundBits.poke(source.errorBoundBits.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val bytes = ArrayBuffer.empty[Int]
    var sent = 0
    var holding = false
    var infoCount = -1
    var resultSeen = false
    var cycles = 0
    while (!resultSeen && cycles < 50000) {
      if (!holding && sent < source.samples.size && random.nextBoolean())
        holding = true
      dut.io.in.valid.poke(holding.B)
      if (holding) {
        dut.io.in.bits.samples(0).poke(source.samples(sent).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent + 1 == source.samples.size).B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.info.ready.poke(random.nextBoolean().B)
      dut.io.result.ready.poke(random.nextBoolean().B)

      val sourceFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val outputFire = dut.io.out.valid.peek().litToBoolean &&
        dut.io.out.ready.peek().litToBoolean
      val resultFire = dut.io.result.valid.peek().litToBoolean &&
        dut.io.result.ready.peek().litToBoolean
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(source.frameId.U)
        dut.io.info.bits.sampleCount.expect(source.samples.size.U)
        infoCount = dut.io.info.bits.stagedByteCount.peek().litValue.toInt
      }
      if (outputFire) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
        bytes += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(source.samples.size.U)
      }
      dut.clock.step()
      if (sourceFire) { sent += 1; holding = false }
      if (resultFire) resultSeen = true
      cycles += 1
    }
    assert(cycles < 50000 && resultSeen)
    assert(sent == source.samples.size)
    assert(infoCount == bytes.size)
    assert(bytes.nonEmpty)

    val errorDoubleBits = java.lang.Double.doubleToRawLongBits(
      Sz3Binary32TraversalOracle.float(source.errorBoundBits).toDouble)
    assert(bytes.slice(45, 53).toVector == littleEndian(errorDoubleBits, 8))
    val encodedRawCount = bytes.slice(57, 65).zipWithIndex
      .map { case (byte, index) => byte.toLong << (8 * index) }.sum
    assert(encodedRawCount == oracle.raw.size,
      s"encoded raw count $encodedRawCount != oracle ${oracle.raw.size}")
    assert(bytes.slice(65, 65 + 4 * oracle.raw.size).toVector ==
      oracle.raw.flatMap(word => littleEndian(word, 4)))
    Encoded(source, oracle.reconstructed, oracle.raw, bytes.toVector)
  }

  private def initializeInverse(
      dut: Sz3Binary32StagedToSampleDecompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
  }

  private def consume(
      dut: Sz3Binary32StagedToSampleDecompressor,
      encoded: Encoded,
      bytes: Vector[Int],
      expectedStatus: StreamStatus.Type,
      random: Random): Unit = {
    dut.io.cfg.bits.frameId.poke(encoded.source.frameId.U)
    dut.io.cfg.bits.stagedByteCount.poke(bytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[Long]
    var sent = 0
    var holding = false
    var infoSeen = false
    var resultSeen = false
    var cycles = 0
    while (!resultSeen && cycles < 50000) {
      if (!holding && sent < bytes.size && random.nextBoolean()) holding = true
      dut.io.in.valid.poke(holding.B)
      if (holding) {
        dut.io.in.bits.data.poke(bytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent + 1 == bytes.size).B)
      }
      dut.io.info.ready.poke(random.nextBoolean().B)
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.result.ready.poke(random.nextBoolean().B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val outputFire = dut.io.out.valid.peek().litToBoolean &&
        dut.io.out.ready.peek().litToBoolean
      val resultFire = dut.io.result.valid.peek().litToBoolean &&
        dut.io.result.ready.peek().litToBoolean
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(encoded.source.frameId.U)
        dut.io.info.bits.sampleCount.expect(encoded.source.samples.size.U)
        dut.io.info.bits.errorBoundBits.expect(encoded.source.errorBoundBits.U)
        infoSeen = true
      }
      if (outputFire) {
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        observed += dut.io.out.bits.samples(0).peek().litValue.toLong
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.status.expect(expectedStatus)
        dut.io.result.bits.inputItems.expect(bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(
          (if (expectedStatus == StreamStatus.Success)
            encoded.reconstructed.size else 0).U)
      }
      dut.clock.step()
      if (inputFire) { sent += 1; holding = false }
      if (resultFire) resultSeen = true
      cycles += 1
    }
    assert(cycles < 50000 && resultSeen)
    assert(sent == bytes.size)
    if (expectedStatus == StreamStatus.Success) {
      assert(infoSeen)
      assert(observed.toVector == encoded.reconstructed)
    } else {
      assert(!infoSeen && observed.isEmpty)
    }
  }

  it should "escape unseen indices before the entropy alphabet overflows" in {
    val unbounded = Sz3Binary32TraversalOracle(
      overflowSource.samples, overflowSource.errorBoundBits)
    val bounded = Sz3Binary32TraversalOracle(
      overflowSource.samples, overflowSource.errorBoundBits, MaxCodeEntries - 1)
    assert(unbounded.indices.distinct.size > MaxCodeEntries)
    assert(bounded.indices.distinct.size <= MaxCodeEntries)
    assert(bounded.raw.size > unbounded.raw.size)
  }

  it should "encode staged bytes that match the independent numeric oracle" in {
    encodedFrames.clear()
    test(new Sz3Binary32SampleToStagedCompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initializeForward(dut)
      val random = new Random(0x53334650454e43L)
      (sources :+ overflowSource).foreach(source =>
        encodedFrames += produce(dut, source, random))
    }
  }

  it should "decode the staged bytes and reject non-exact bound metadata" in {
    assert(encodedFrames.nonEmpty,
      "the preceding encoder regression must produce staged frames")
    test(new Sz3Binary32StagedToSampleDecompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initializeInverse(dut)
      val random = new Random(0x53334650444543L)
      encodedFrames.foreach(frame =>
        consume(dut, frame, frame.bytes, StreamStatus.Success, random))

      // A finite binary64 value that is not an exact widening of binary32 must
      // be rejected before metadata or reconstructed samples are released.
      val nonrepresentable = java.lang.Double.doubleToRawLongBits(0.1d)
      val malformed = encodedFrames.head.bytes.patch(
        45, littleEndian(nonrepresentable, 8), 8)
      consume(dut, encodedFrames.head, malformed,
        StreamStatus.ProtocolViolation, random)
    }
  }

  it should "preserve inverse semantics with registered bound validation" in {
    assert(encodedFrames.nonEmpty,
      "the preceding encoder regression must produce staged frames")
    test(new Sz3Binary32StagedToSampleDecompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes,
      useRegisteredDecodedDescriptorHandoff = true
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initializeInverse(dut)
      val random = new Random(0x53334650435554L)
      encodedFrames.foreach(frame =>
        consume(dut, frame, frame.bytes, StreamStatus.Success, random))

      val nonrepresentable = java.lang.Double.doubleToRawLongBits(0.1d)
      val malformed = encodedFrames.head.bytes.patch(
        45, littleEndian(nonrepresentable, 8), 8)
      consume(dut, encodedFrames.head, malformed,
        StreamStatus.ProtocolViolation, random)
    }
  }

  it should "reject nonpositive and nonfinite binary32 bounds" in {
    test(new Sz3Binary32SampleToStagedCompressor(
      MaxSamples, MaxCodeEntries, MaxCodeBits, MaxStagedBytes
    )).withAnnotations(annotations) { dut =>
      initializeForward(dut)
      Vector(0L, 0x80000000L, 0xbf800000L, 0x7f800000L, 0x7fc12345L)
        .foreach { bound =>
          dut.io.cfg.bits.frameId.poke(120.U)
          dut.io.cfg.bits.sampleCount.poke(2.U)
          dut.io.cfg.bits.errorBoundBits.poke(bound.U)
          dut.io.cfg.valid.poke(true.B)
          dut.io.cfg.ready.expect(true.B)
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
          dut.io.result.valid.expect(true.B)
          dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
          dut.clock.step()
        }
    }
  }
}
