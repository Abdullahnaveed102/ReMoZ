/*
 * ReMoZ | zfp | ZfpSimpleIntCodecSpec
 *
 * - Match the local C compressor byte for byte.
 * - Decode the exact file produced by the local C compressor.
 */

package modularhwcomp.pipelines.zfp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private object ZfpFileGoldenVectors {
  val sparseSeven: Vector[BigInt] =
    Vector(0, 65536, 0, 0, 0, 0, 0).map(BigInt(_))
  val sparseSevenFile: Vector[Int] = Vector(
    0x7a, 0x66, 0x70, 0x05, 0x60, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x88, 0x0f, 0x00, 0x04, 0x2b,
    0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )
}

/** Exact C output and result accounting for the complete forward pipeline. */
class ZfpSimpleIntCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpSimpleIntCompressor"

  it should "match the local C compressor byte for byte" in {
    Seq(false, true).foreach { registered =>
      test(new ZfpSimpleIntCompressor(
        outBytes = 4,
        useRegisteredLiftBoundary = registered
      )) { dut =>
      import ZfpFileGoldenVectors._

      ProtocolTestUtils.pokeCommand(
        dut.io.cfg.bits, 40, sparseSeven.size, sparseSeven.size,
        elementBits = 32, signed = true)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val random = new Random(0x7f1902)
      val output = ArrayBuffer.empty[Int]
      var sent = 0
      var done = false
      var cycles = 0
      while (!done && cycles < 10000) {
        if (sent < sparseSeven.size && cycles % 3 != 1) {
          dut.io.in.valid.poke(true.B)
          ProtocolTestUtils.pokeSampleBeat(
            dut.io.in.bits,
            sparseSeven(sent),
            start = sent == 0,
            end = sent == sparseSeven.size - 1
          )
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
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(sparseSeven.size.U)
          dut.io.result.bits.outputBytes(0).expect(sparseSevenFile.size.U)
          dut.io.result.bits.blockCount.expect(2.U)
          done = true
        }
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }
      assert(done && sent == sparseSeven.size && cycles < 10000)
      assert(output.toVector == sparseSevenFile)
    }
  }
    }
}

/** C-produced input, malformed file handling, and complete inverse accounting. */
class ZfpSimpleIntDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "ZfpSimpleIntDecompressor"

  private def run(
      dut: ZfpSimpleIntDecompressor,
      frameId: Int,
      file: Seq[Int],
      expectedCount: Int
  ): (Vector[BigInt], BigInt) = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, file.size, expectedCount,
      elementBits = 32, signed = true)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val output = ArrayBuffer.empty[BigInt]
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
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
          start = sent == 0,
          end = sent + count == file.size
        )
      } else dut.io.in.valid.poke(false.B)

      val inFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      val sentCount =
        if (inFire) dut.io.in.bits.nBytes.peek().litValue.toInt else 0
      if (dut.io.out.valid.peek().litToBoolean) {
        output += dut.io.out.bits.samples(0).peek().litValue
      }
      if (dut.io.result.valid.peek().litToBoolean)
        status = dut.io.result.bits.status.peek().litValue
      dut.clock.step()
      sent += sentCount
      cycles += 1
    }
    assert(status >= 0 && cycles < 20000)
    if (status == StreamStatus.Success.litValue)
      assert(sent == file.size)
    (output.toVector, status)
  }

  it should "decode the exact file produced by the local C compressor" in {
    Seq(false, true).foreach { planeParallel =>
      test(new ZfpSimpleIntDecompressor(
        inBytes = 4,
        usePlaneParallelDecoder = planeParallel
      )) { dut =>
        import ZfpFileGoldenVectors._
        val result = run(dut, 41, sparseSevenFile, sparseSeven.size)
        assert(result._1 == sparseSeven)
        assert(result._2 == StreamStatus.Success.litValue)
      }
    }
  }

  it should "report a malformed C header without releasing samples" in {
    Seq(false, true).foreach { planeParallel =>
      test(new ZfpSimpleIntDecompressor(
        inBytes = 4,
        usePlaneParallelDecoder = planeParallel
      )) { dut =>
        import ZfpFileGoldenVectors._
        val corrupt = sparseSevenFile.updated(0, 0x7b)
        val result = run(dut, 42, corrupt, sparseSeven.size)
        assert(result._1.isEmpty)
        assert(result._2 == StreamStatus.MalformedStream.litValue)
      }
    }
  }
}

private class ZfpSimpleIntRoundTripHarness(
    useRegisteredLiftBoundary: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val out = Decoupled(new SampleBeat(1, 32))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new ZfpSimpleIntCompressor(
    outBytes = 4,
    useRegisteredLiftBoundary = useRegisteredLiftBoundary
  ))
  val decompressor = Module(new ZfpSimpleIntDecompressor(inBytes = 4))

  compressor.io.cfg.valid := io.cfg.valid && decompressor.io.cfg.ready
  compressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.valid := io.cfg.valid && compressor.io.cfg.ready
  decompressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.bits.inputCountKnown := false.B
  decompressor.io.cfg.bits.inputItemCount := 0.U
  io.cfg.ready := compressor.io.cfg.ready && decompressor.io.cfg.ready

  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

class ZfpSimpleIntRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete modular zfp int32 path"

  it should "round-trip partial blocks, boundaries, and random signed bit patterns" in {
    test(new ZfpSimpleIntRoundTripHarness(
      useRegisteredLiftBoundary = true
    )) { dut =>
      val random = new Random(0x7f1903)
      val mask = (BigInt(1) << 32) - 1
      val frames = Seq(
        Vector(BigInt(0)),
        Vector(BigInt("80000000", 16), BigInt("7fffffff", 16)),
        Vector(BigInt(1), BigInt(2), BigInt(3)),
        Vector(BigInt(0), BigInt(65536), BigInt(0), BigInt(0),
          BigInt(0), BigInt(0), BigInt(0)),
        Vector.fill(9)(BigInt(random.nextInt()) & mask)
      )

      frames.zipWithIndex.foreach { case (source, frameIndex) =>
        ProtocolTestUtils.pokeCommand(
          dut.io.cfg.bits, 50 + frameIndex,
          source.size, source.size, elementBits = 32, signed = true)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val output = ArrayBuffer.empty[BigInt]
        var sent = 0
        var compressorDone = false
        var decompressorDone = false
        var cycles = 0
        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)

        while ((!compressorDone || !decompressorDone) && cycles < 40000) {
          if (sent < source.size && random.nextBoolean()) {
            dut.io.in.valid.poke(true.B)
            ProtocolTestUtils.pokeSampleBeat(
              dut.io.in.bits,
              source(sent),
              start = sent == 0,
              end = sent == source.size - 1
            )
          } else dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(random.nextBoolean().B)

          val inFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean)
            output += dut.io.out.bits.samples(0).peek().litValue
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
        assert(cycles < 40000)
        assert(compressorDone && decompressorDone && sent == source.size)
        assert(output.toVector == source)
      }
    }
  }
}
