/*
 * ReMoZ | lz4 | Lz4SimpleIntCodecSpec
 *
 * - Match exact golden bytes for literal-only and empty files.
 * - Produce a standard block that an independent decoder reconstructs.
 */

package modularhwcomp.pipelines.lz4

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.{Lz4Golden, ProtocolTestUtils}
import modularhwcomp.testutil.Lz4Golden.Sequence
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact wrapper, raw-block interoperability, failures, and complete round-trip. */
class Lz4SimpleIntCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4SimpleIntCompressor"

  private def run(
      dut: Lz4SimpleIntCompressor,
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

    val random = new Random(0x4c340400L + frameId)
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
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4
    )) { dut =>
      val literals = Vector(1, 2, 3, 4)
      val first = run(dut, 1, literals, elementBits = 16)
      val expectedPayload =
        Lz4Golden.encodeBlock(Seq(Sequence(literals)))
      assert(first._1 == Lz4Golden.wrap(16, literals.size, expectedPayload))
      assert(first._2 == StreamStatus.Success.litValue)

      val empty = run(dut, 2, Vector.empty, elementBits = 8)
      assert(empty._1 == Lz4Golden.wrap(
        8, 0, Lz4Golden.encodeBlock(Seq(Sequence(Vector.empty)))))
      assert(empty._2 == StreamStatus.Success.litValue)
    }
  }

  it should "produce a standard block that an independent decoder reconstructs" in {
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4
    )) { dut =>
      val source =
        ("abcd" * 10 + "TAIL!").getBytes("US-ASCII").map(_ & 0xff).toVector
      val result = run(dut, 3, source, elementBits = 8)
      assert(result._2 == StreamStatus.Success.litValue)
      assert(result._1.take(4) == Vector('L', '4', 'I', '1').map(_.toInt))
      val payloadBytes = (0 until 8).foldLeft(BigInt(0)) {
        case (value, index) =>
          value | (BigInt(result._1(16 + index)) << (8 * index))
      }.toInt
      val payload = result._1.drop(24)
      assert(payload.size == payloadBytes)
      assert(Lz4Golden.decodeBlock(payload, source.size) == source)
      assert(payload.size < source.size + 1)
    }
  }

  it should "preserve exact files with every frame-sized forward store in RAM" in {
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val literals = Vector(1, 2, 3, 4)
      val first = run(dut, 41, literals, elementBits = 16)
      val expected = Lz4Golden.wrap(16, literals.size,
        Lz4Golden.encodeBlock(Seq(Sequence(literals))))
      assert(first._1 == expected)
      assert(first._2 == StreamStatus.Success.litValue)

      val source = ("abcd" * 10 + "TAIL!").map(_.toInt).toVector
      val second = run(dut, 42, source, elementBits = 8)
      assert(second._2 == StreamStatus.Success.litValue)
      assert(Lz4Golden.decodeBlock(second._1.drop(24), source.size) == source)
    }
  }

  it should "preserve exact files with the direct-hash II=3 recipe" in {
    test(new Lz4SimpleIntCompressor(
      maxFrameBytes = 64, tokenLiteralBytes = 8,
      tableEntries = 32, outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = true,
      useRegisteredCandidateHashAddress = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val source = ("abcd" * 10 + "TAIL!").map(_.toInt).toVector
      val result = run(dut, 43, source, elementBits = 8)
      assert(result._2 == StreamStatus.Success.litValue)
      assert(
        Lz4Golden.decodeBlock(result._1.drop(24), source.size) == source)
    }
  }
}

class Lz4SimpleIntDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Lz4SimpleIntDecompressor"

  private def run(
      dut: Lz4SimpleIntDecompressor,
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

  it should "decode a software-shaped block with an overlapping match" in {
    test(new Lz4SimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val sequences = Seq(
        Sequence("abcd".map(_.toInt).toVector, offset = 4, matchLength = 8),
        Sequence("TAIL!".map(_.toInt).toVector)
      )
      val expected =
        "abcdabcdabcdTAIL!".getBytes("US-ASCII").map(_ & 0xff).toVector
      val payload = Lz4Golden.encodeBlock(sequences)
      val file = Lz4Golden.wrap(8, expected.size, payload)
      val result = run(dut, 10, file, expected.size, 8)
      assert(result._1 == expected)
      assert(result._2 == StreamStatus.Success.litValue)
    }
  }

  it should "preserve a long offset-one overlap through the direct token path" in {
    test(new Lz4SimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val expected = Vector.fill(23)('Z'.toInt)
      val payload = Lz4Golden.encodeBlock(Seq(
        Sequence(Vector('Z'.toInt), offset = 1, matchLength = 17),
        Sequence(Vector.fill(5)('Z'.toInt))))
      val file = Lz4Golden.wrap(8, expected.size, payload)
      val result = run(dut, 12, file, expected.size, 8)
      assert(result._1 == expected)
      assert(result._2 == StreamStatus.Success.litValue)
    }
  }

  it should "report an invalid offset from a malformed wrapped block" in {
    test(new Lz4SimpleIntDecompressor(
      64, 8, 4, useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true)) { dut =>
      val file = Lz4Golden.wrap(8, 4, Vector(0x00, 0x00, 0x00))
      val result = run(dut, 11, file, 4, 8)
      assert(result._1.isEmpty)
      assert(result._2 == StreamStatus.InvalidOffset.litValue)
    }
  }
  it should "decode and recover with every retained memory RAM-backed" in {
    test(new Lz4SimpleIntDecompressor(
      64, 8, 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val sequences = Seq(
        Sequence("abcd".map(_.toInt).toVector, offset = 4, matchLength = 8),
        Sequence("TAIL!".map(_.toInt).toVector))
      val expected =
        "abcdabcdabcdTAIL!".getBytes("US-ASCII").map(_ & 0xff).toVector
      val payload = Lz4Golden.encodeBlock(sequences)
      val file = Lz4Golden.wrap(8, expected.size, payload)
      val decoded = run(dut, 13, file, expected.size, 8)
      assert(decoded._1 == expected)
      assert(decoded._2 == StreamStatus.Success.litValue)

      val invalidFile =
        Lz4Golden.wrap(8, 4, Vector(0x00, 0x00, 0x00))
      val invalid = run(dut, 14, invalidFile, 4, 8)
      assert(invalid._1.isEmpty)
      assert(invalid._2 == StreamStatus.InvalidOffset.litValue)

      val recoverySource = Vector(9, 8, 7)
      val recoveryPayload =
        Lz4Golden.encodeBlock(Seq(Sequence(recoverySource)))
      val recoveryFile =
        Lz4Golden.wrap(8, recoverySource.size, recoveryPayload)
      val recovered =
        run(dut, 15, recoveryFile, recoverySource.size, 8)
      assert(recovered._1 == recoverySource)
      assert(recovered._2 == StreamStatus.Success.litValue)
    }
  }
}

private class Lz4RoundTripHarness(
    maxFrameBytes: Int = 64,
    tokenLiteralBytes: Int = 8,
    tableEntries: Int = 32,
    useProductionForwardStorage: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in  = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new Lz4SimpleIntCompressor(
    maxFrameBytes = maxFrameBytes,
    tokenLiteralBytes = tokenLiteralBytes,
    tableEntries = tableEntries,
    outBytes = 4,
    useBlockRamCandidateTable = useProductionForwardStorage,
    useBlockRamCandidateMetadata = useProductionForwardStorage,
    useRegisteredCompareBoundary = useProductionForwardStorage,
    useBlockRamSourceStorage = useProductionForwardStorage,
    useBlockRamContainerStorage = useProductionForwardStorage,
    useDirectTokenBlockSerializer = useProductionForwardStorage,
    useBlockRamFormatStorage = useProductionForwardStorage
  ))
  val decompressor = Module(new Lz4SimpleIntDecompressor(
    maxFrameBytes, tokenLiteralBytes, inBytes = 4,
    useBlockRamHistory = false,
    registerParserInput = true,
    useDirectTokenParser = true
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

class Lz4SimpleIntRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete modular LZ4 path"

  it should "round-trip empty, literal, repetitive, and mixed frames" in {
    test(new Lz4RoundTripHarness(
      maxFrameBytes = 32,
      tableEntries = 16,
      useProductionForwardStorage = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new Random(0x4c340500L)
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
        while ((!compressorDone || !decompressorDone) && cycles < 500) {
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
          sent == source.size && compressorDone && decompressorDone && cycles < 500,
          s"frame=$frameIndex sent=$sent/${source.size} compressorDone=$compressorDone " +
            s"decompressorDone=$decompressorDone output=${observed.size} cycles=$cycles")
        assert(observed.toVector == source)
      }
    }
  }
}
