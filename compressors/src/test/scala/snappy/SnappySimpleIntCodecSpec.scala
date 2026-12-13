/*
 * ReMoZ | snappy | SnappySimpleIntCodecSpec
 *
 * - Match exact golden bytes for literal-only and empty files.
 * - Produce a standard raw stream an independent decoder reconstructs.
 */

package modularhwcomp.pipelines.snappy

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.{ProtocolTestUtils, SnappyGolden}
import modularhwcomp.testutil.SnappyGolden.{Copy, Literal}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private object SnappyFileGolden {
  private def u64le(value: Long): Vector[Int] =
    Vector.tabulate(8)(index => ((value >>> (8 * index)) & 0xff).toInt)

  def wrap(elementBits: Int, sourceBytes: Int, payload: Seq[Int]): Vector[Int] =
    Vector('S', 'N', 'I', '1').map(_.toInt) ++
      Vector(elementBits, 0, 0, 0) ++
      u64le(sourceBytes) ++ u64le(payload.size) ++ payload

  def payload(file: Seq[Int]): Vector[Int] = {
    require(file.take(4) == Vector('S', 'N', 'I', '1').map(_.toInt))
    val payloadBytes = (0 until 8).foldLeft(BigInt(0)) {
      case (value, index) =>
        value | (BigInt(file(16 + index) & 0xff) << (8 * index))
    }.toInt
    require(file.size == 24 + payloadBytes)
    file.drop(24).toVector
  }
}

/** Exact SNI1 framing, raw interoperability, failures, and complete round-trip. */
class SnappySimpleIntCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappySimpleIntCompressor"

  private def run(
      dut: SnappySimpleIntCompressor,
      frameId: Int,
      source: Seq[Int],
      elementBits: Int
  ): (Vector[Int], BigInt) = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, source.size, source.size, elementBits)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val random = new Random(0x534e0300L + frameId)
    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
    dut.io.result.ready.poke(true.B)
    while (status < 0 && cycles < 20000) {
      if (sent < source.size && cycles % 4 != 1) {
        dut.io.in.valid.poke(true.B)
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, source(sent), 1,
          start = sent == 0, end = sent == source.size - 1)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val data = dut.io.out.bits.data.peek().litValue
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        (0 until count).foreach(index =>
          output += ((data >> (8 * index)) & 0xff).toInt)
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        status = dut.io.result.bits.status.peek().litValue
        dut.io.result.bits.outputBytes(0).expect(output.size.U)
      }
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(sent == source.size && status >= 0 && cycles < 20000)
    (output.toVector, status)
  }

  it should "match exact golden bytes for literal-only and empty files" in {
    test(new SnappySimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4
    )) { dut =>
      val literals = Vector(1, 2, 3, 4)
      val first = run(dut, 1, literals, elementBits = 16)
      val expectedRaw =
        SnappyGolden.encodeRaw(Seq(Literal(literals)))
      assert(first._1 ==
        SnappyFileGolden.wrap(16, literals.size, expectedRaw))
      assert(first._2 == StreamStatus.Success.litValue)

      val empty = run(dut, 2, Vector.empty, elementBits = 8)
      assert(empty._1 ==
        SnappyFileGolden.wrap(8, 0, Vector(0)))
      assert(empty._2 == StreamStatus.Success.litValue)
    }
  }

  it should "produce a standard raw stream an independent decoder reconstructs" in {
    test(new SnappySimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4
    )) { dut =>
      val source =
        ("abcd" * 10 + "TAIL!").getBytes("US-ASCII").map(_ & 0xff).toVector
      val result = run(dut, 3, source, elementBits = 8)
      assert(result._2 == StreamStatus.Success.litValue)
      assert(result._1.take(4) ==
        Vector('S', 'N', 'I', '1').map(_.toInt))
      val payload = SnappyFileGolden.payload(result._1)
      assert(SnappyGolden.decodeRaw(payload) == source)
      assert(payload.size < source.size + 2)
    }
  }

  it should "preserve exact files with every frame-sized shared store in RAM" in {
    test(new SnappySimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val literals = Vector(1, 2, 3, 4)
      val first = run(dut, 51, literals, elementBits = 16)
      val expected = SnappyFileGolden.wrap(16, literals.size,
        SnappyGolden.encodeRaw(Seq(Literal(literals))))
      assert(first._1 == expected)
      assert(first._2 == StreamStatus.Success.litValue)

      val source = ("abcd" * 10 + "TAIL!").map(_.toInt).toVector
      val second = run(dut, 52, source, elementBits = 8)
      assert(second._2 == StreamStatus.Success.litValue)
      assert(SnappyGolden.decodeRaw(SnappyFileGolden.payload(second._1)) == source)
    }
  }

  it should "preserve exact files with the direct-hash II=3 recipe" in {
    test(new SnappySimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useRegisteredCandidateHashAddress = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val source = ("abcd" * 10 + "TAIL!").map(_.toInt).toVector
      val result = run(dut, 53, source, elementBits = 8)
      assert(result._2 == StreamStatus.Success.litValue)
      assert(SnappyGolden.decodeRaw(
        SnappyFileGolden.payload(result._1)) == source)
    }
  }
}

class SnappySimpleIntDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SnappySimpleIntDecompressor"

  private def run(
      dut: SnappySimpleIntDecompressor,
      frameId: Int,
      file: Seq[Int],
      sourceBytes: Int,
      elementBits: Int
  ): (Vector[Int], BigInt) = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, file.size, sourceBytes, elementBits)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    while (status < 0 && cycles < 20000) {
      if (sent < file.size) {
        val count = math.min(4, file.size - sent)
        val data = (0 until count).foldLeft(BigInt(0)) {
          case (value, lane) =>
            value | (BigInt(file(sent + lane)) << (8 * lane))
        }
        dut.io.in.valid.poke(true.B)
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, data, count,
          start = sent == 0, end = sent + count == file.size)
      } else dut.io.in.valid.poke(false.B)
      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val sentCount =
        if (inFire) dut.io.in.bits.nBytes.peek().litValue.toInt else 0
      if (dut.io.out.valid.peek().litToBoolean) {
        output += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        status = dut.io.result.bits.status.peek().litValue
      }
      dut.clock.step()
      sent += sentCount
      cycles += 1
    }
    assert(sent == file.size && status >= 0 && cycles < 20000)
    (output.toVector, status)
  }

  it should "decode software-shaped literals and every COPY form" in {
    test(new SnappySimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val records = Seq(
        Literal("abcdefgh".map(_.toInt).toVector),
        Copy(1, 4, 8),
        Copy(2, 8, 12),
        Copy(3, 8, 4)
      )
      val raw = SnappyGolden.encodeRaw(records)
      val expected = SnappyGolden.decodeRaw(raw)
      val file = SnappyFileGolden.wrap(8, expected.size, raw)
      val result = run(dut, 10, file, expected.size, 8)
      assert(result._1 == expected)
      assert(result._2 == StreamStatus.Success.litValue)
    }
  }

  it should "decode an empty file and report a malformed zero offset" in {
    test(new SnappySimpleIntDecompressor(64, 8, 4)) { dut =>
      val empty = SnappyFileGolden.wrap(8, 0, Vector(0))
      val emptyResult = run(dut, 11, empty, 0, 8)
      assert(emptyResult._1.isEmpty)
      assert(emptyResult._2 == StreamStatus.Success.litValue)

      val invalidRaw = Vector(1, 0x02, 0, 0)
      val invalid = SnappyFileGolden.wrap(8, 1, invalidRaw)
      val invalidResult = run(dut, 12, invalid, 1, 8)
      assert(invalidResult._1.isEmpty)
      assert(invalidResult._2 == StreamStatus.InvalidOffset.litValue)
    }
  }

  it should "preserve a long overlap through the direct token path" in {
    test(new SnappySimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val raw = SnappyGolden.encodeRaw(Seq(
        Literal(Vector('Z'.toInt)),
        Copy(2, 1, 63)))
      val expected = Vector.fill(64)('Z'.toInt)
      val file = SnappyFileGolden.wrap(8, expected.size, raw)
      val result = run(dut, 13, file, expected.size, 8)
      assert(result._1 == expected)
      assert(result._2 == StreamStatus.Success.litValue)
    }
  }
  it should "decode and recover with every retained memory RAM-backed" in {
    test(new SnappySimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val records = Seq(
        Literal("abcdefgh".map(_.toInt).toVector),
        Copy(1, 4, 8),
        Copy(2, 8, 12),
        Copy(3, 8, 4))
      val raw = SnappyGolden.encodeRaw(records)
      val expected = SnappyGolden.decodeRaw(raw)
      val file = SnappyFileGolden.wrap(8, expected.size, raw)
      val decoded = run(dut, 14, file, expected.size, 8)
      assert(decoded._1 == expected)
      assert(decoded._2 == StreamStatus.Success.litValue)

      val invalidRaw = Vector(1, 0x02, 0, 0)
      val invalidFile = SnappyFileGolden.wrap(8, 1, invalidRaw)
      val invalid = run(dut, 15, invalidFile, 1, 8)
      assert(invalid._1.isEmpty)
      assert(invalid._2 == StreamStatus.InvalidOffset.litValue)

      val recoverySource = Vector(9, 8, 7)
      val recoveryRaw =
        SnappyGolden.encodeRaw(Seq(Literal(recoverySource)))
      val recoveryFile =
        SnappyFileGolden.wrap(8, recoverySource.size, recoveryRaw)
      val recovered =
        run(dut, 16, recoveryFile, recoverySource.size, 8)
      assert(recovered._1 == recoverySource)
      assert(recovered._2 == StreamStatus.Success.litValue)
    }
  }
}

private class SnappyRoundTripHarness(
    maxFrameBytes: Int = 64,
    tokenLiteralBytes: Int = 8,
    tableEntries: Int = 32
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in  = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new SnappySimpleIntCompressor(
    maxFrameBytes, tokenLiteralBytes, tableEntries, outBytes = 4
  ))
  val decompressor = Module(new SnappySimpleIntDecompressor(
    maxFrameBytes, tokenLiteralBytes, inBytes = 4
  ))

  compressor.io.cfg.valid := io.cfg.valid && decompressor.io.cfg.ready
  compressor.io.cfg.bits  := io.cfg.bits
  decompressor.io.cfg.valid := io.cfg.valid && compressor.io.cfg.ready
  decompressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.bits.inputCountKnown := false.B
  decompressor.io.cfg.bits.inputItemCount  := 0.U
  io.cfg.ready := compressor.io.cfg.ready && decompressor.io.cfg.ready

  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

class SnappySimpleIntRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete modular Snappy path"

  it should "round-trip empty, literal, repetitive, and mixed frames" in {
    test(new SnappyRoundTripHarness(
      maxFrameBytes = 32, tableEntries = 16
    )) { dut =>
      val random = new Random(0x534e0400L)
      val frames = Seq(
        Vector.empty[Int],
        Vector(1, 2, 3),
        Vector.fill(23)('Z'.toInt),
        ("abcd" * 5 + "TAIL!").map(_.toInt).toVector,
        Vector.fill(2)((0 until 12).map(_ => random.nextInt(256))).flatten
      )

      frames.zipWithIndex.foreach { case (source, frameIndex) =>
        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits, 20 + frameIndex,
          source.size, source.size, elementBits = 8)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[Int]
        var sent = 0
        var compressorDone = false
        var decompressorDone = false
        var cycles = 0
        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)
        while ((!compressorDone || !decompressorDone) && cycles < 800) {
          if (sent < source.size) {
            dut.io.in.valid.poke(true.B)
            ProtocolTestUtils.pokeByteBeat(
              dut.io.in.bits, source(sent), 1,
              start = sent == 0, end = sent == source.size - 1)
          } else dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(true.B)

          val inFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean) {
            observed += dut.io.out.bits.data.peek().litValue.toInt
          }
          if (dut.io.compressorResult.valid.peek().litToBoolean) {
            dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
            compressorDone = true
          }
          if (dut.io.decompressorResult.valid.peek().litToBoolean) {
            dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
            decompressorDone = true
          }
          dut.clock.step()
          if (inFire) sent += 1
          cycles += 1
        }
        assert(
          sent == source.size && compressorDone && decompressorDone &&
            cycles < 800,
          s"frame=$frameIndex sent=$sent/${source.size} " +
            s"compressorDone=$compressorDone decompressorDone=$decompressorDone " +
            s"output=${observed.size} cycles=$cycles")
        assert(observed.toVector == source)
      }
    }
  }

}
