/*
 * ReMoZ | szp | SzpSimpleIntDecompressorSpec
 *
 * - Decode independent golden frames for both supported widths.
 * - Terminate a frame with a malformed zero denominator.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Golden-frame inverse tests with stalls and malformed-header termination. */
class SzpSimpleIntDecompressorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpSimpleIntDecompressor"

  private def pokeCommand(
      dut: SzpSimpleIntDecompressor,
      byteCount: Int,
      sourceCount: Int,
      bits: Int
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(44.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(byteCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sourceCount.U)
    dut.io.cfg.bits.elementBits.poke(bits.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
  }

  private def decompress(
      dut: SzpSimpleIntDecompressor,
      bytes: Seq[Int],
      sourceCount: Int,
      bits: Int
  ): (Seq[BigInt], BigInt) = {
    pokeCommand(dut, bytes.size, sourceCount, bits)
    dut.io.cfg.valid.poke(true.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val beats = bytes.grouped(4).toSeq
    val observed = ArrayBuffer.empty[BigInt]
    val random = new Random(0x535a5044L + bits + sourceCount)
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
    while (status < 0 && cycles < 10000) {
      if (sent < beats.size) {
        val beat = beats(sent)
        val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, index)) => value | (BigInt(byte) << (8 * index))
        }
        dut.io.in.bits.data.poke(data.U)
        dut.io.in.bits.nBytes.poke(beat.size.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == beats.size - 1).B)
        dut.io.in.valid.poke(true.B)
      } else dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(random.nextBoolean().B)
      dut.io.result.ready.poke(true.B)
      val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean)
        observed += dut.io.out.bits.samples(0).peek().litValue
      if (dut.io.result.valid.peek().litToBoolean)
        status = dut.io.result.bits.status.peek().litValue
      dut.clock.step()
      if (inFire) sent += 1
      cycles += 1
    }
    assert(cycles < 10000)
    (observed.toSeq, status)
  }

  it should "decode independent golden frames for both supported widths" in {
    Seq(16 -> Seq[BigInt](10, 10, 11, 300, 290, 290, 65535),
      32 -> Seq[BigInt](1000000, 999999, 123456, 123456, 700000000)).foreach {
      case (bits, values) =>
        test(new SzpSimpleIntDecompressor(
          bits,
          maxBlockSize = 8,
          inBytes = 4,
          useSequentialMagnitudeUnpacker = false,
          useIterativeRationalDequantizer = true,
          useShiftReservoirMagnitudeUnpacker = true,
          useShiftSignMagnitudeExpander = true,
          useSequentialSignUnpacker = true
        )) { dut =>
          val cfg = SzpSimpleIntGolden.Config(bits, 3, 3, 2)
          val bytes = SzpSimpleIntGolden.compress(values, cfg)
          val expected = values.map(value =>
            SzpSimpleIntGolden.reconstruct(SzpSimpleIntGolden.quantize(value, cfg), cfg))
          val (observed, status) = decompress(dut, bytes, values.size, bits)
          assert(observed == expected)
          assert(status == StreamStatus.Success.litValue)
        }
    }
  }

  it should "terminate a frame with a malformed zero denominator" in {
    test(new SzpSimpleIntDecompressor(16, maxBlockSize = 8, inBytes = 4)) { dut =>
      val cfg = SzpSimpleIntGolden.Config(16, 3, 3, 2)
      val bytes = SzpSimpleIntGolden.compress(Seq[BigInt](10, 11), cfg)
        .updated(6, 0).updated(7, 0).updated(8, 0).updated(9, 0)
      val (observed, status) = decompress(dut, bytes, 2, 16)
      assert(observed.isEmpty)
      assert(status == StreamStatus.MalformedStream.litValue)
    }
  }
}
