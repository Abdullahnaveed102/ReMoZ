/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackCodecSpec
 *
 * - Match exact compressed, raw-fallback, and empty BFP1 bytes.
 * - Decode independent compressed and raw BFP1 streams under stalls.
 */

package modularhwcomp.pipelines.blockforbitpack

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol._
import modularhwcomp.testutil.BlockForBitpackGolden
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Byte-exact, fallback, stalled inverse, malformed, and recovery coverage. */
class BlockForBitpackCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the BFP1 block-min FOR/bitpack pair"

  private val SampleBits = 16
  private val BlockSize = 64
  private val MaxSamples = 4096
  private val BusBytes = 4

  private def pokeCodecConfig(
      cfg: BlockForBitpackCodecConfig,
      frameId: Int,
      count: Int
  ): Unit = {
    pokeCommand(
      cfg.frame,
      frameId,
      count,
      count,
      elementBits = SampleBits,
      signed = false
    )
    cfg.blockSize.poke(BlockSize.U)
  }

  private def packBeat(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, lane)) =>
        value | (BigInt(byte & 0xff) << (8 * lane))
    }

  private def compressedSamples: Vector[BigInt] =
    Vector.tabulate(131) { index =>
      if (index % 11 == 0) BigInt(index & 15)
      else if (index < 64) BigInt(3)
      else if (index < 128) BigInt(100 + (index & 7))
      else BigInt(42)
    }

  it should "match exact compressed, raw-fallback, and empty BFP1 bytes" in {
    test(new BlockForBitpackCompressor(
      SampleBits, MaxSamples, BlockSize, BusBytes,
      useExplicitBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new Random(0xbf01001L)
      val dense = Vector.tabulate(64) { index =>
        BigInt((index * 40503 + 17) & 0xffff)
      }
      val workloads = Seq(
        (101, compressedSamples),
        (102, dense),
        (103, Vector.empty[BigInt])
      )

      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      workloads.foreach { case (frameId, samples) =>
        val expected = BlockForBitpackGolden.compress(
          samples, SampleBits, BlockSize)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        pokeCodecConfig(dut.io.cfg.bits, frameId, samples.size)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[Int]
        var sent = 0
        var holding = false
        var cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean &&
            cycles < 300000) {
          if (!holding && sent < samples.size && random.nextBoolean()) {
            holding = true
          }
          if (holding) {
            pokeSampleBeat(
              dut.io.in.bits,
              samples(sent),
              start = sent == 0,
              end = sent == samples.size - 1
            )
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }
          dut.io.out.ready.poke(random.nextBoolean().B)

          val inputFire =
            dut.io.in.valid.peek().litToBoolean &&
              dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean) {
            val count = dut.io.out.bits.nBytes.peek().litValue.toInt
            val data = dut.io.out.bits.data.peek().litValue
            for (lane <- 0 until count)
              observed += ((data >> (8 * lane)) & 0xff).toInt
          }
          dut.clock.step()
          if (inputFire) {
            sent += 1
            holding = false
          }
          cycles += 1
        }

        dut.io.in.valid.poke(false.B)
        assert(cycles < 300000)
        assert(sent == samples.size)
        assert(observed.toVector == expected,
          s"frame $frameId differs from the independent BFP1 oracle")
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(samples.size.U)
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.bits.blockCount.expect(
          (if (samples.isEmpty) 0
           else (samples.size + BlockSize - 1) / BlockSize).U)

        if (frameId == 101) assert(!BlockForBitpackGolden.isRaw(expected))
        if (frameId == 102 || frameId == 103)
          assert(BlockForBitpackGolden.isRaw(expected))

        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
    }
  }

  it should "decode independent compressed and raw BFP1 streams under stalls" in {
    test(new BlockForBitpackDecompressor(
      SampleBits, MaxSamples, BlockSize, BusBytes))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val random = new Random(0xbf01002L)
      val dense = Vector.tabulate(65) { index =>
        BigInt((index * 32749 + 123) & 0xffff)
      }
      val workloads = Seq(
        (201, compressedSamples),
        (202, dense),
        (203, Vector.empty[BigInt])
      )

      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      workloads.foreach { case (frameId, samples) =>
        val bytes = BlockForBitpackGolden.compress(
          samples, SampleBits, BlockSize)
        val beats = bytes.grouped(BusBytes).toVector
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        pokeCommand(
          dut.io.cfg.bits,
          frameId,
          bytes.size,
          samples.size,
          elementBits = SampleBits,
          signed = false
        )
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var beatIndex = 0
        var holding = false
        var cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean &&
            cycles < 300000) {
          if (!holding && beatIndex < beats.size &&
              random.nextBoolean()) holding = true
          if (holding) {
            val beat = beats(beatIndex)
            pokeByteBeat(
              dut.io.in.bits,
              packBeat(beat),
              beat.size,
              start = beatIndex == 0,
              end = beatIndex == beats.size - 1
            )
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }
          dut.io.out.ready.poke(random.nextBoolean().B)

          val inputFire =
            dut.io.in.valid.peek().litToBoolean &&
              dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean) {
            observed += dut.io.out.bits.samples(0).peek().litValue
          }
          dut.clock.step()
          if (inputFire) {
            beatIndex += 1
            holding = false
          }
          cycles += 1
        }

        dut.io.in.valid.poke(false.B)
        assert(cycles < 300000)
        assert(beatIndex == beats.size)
        assert(observed.toVector == samples,
          s"frame $frameId inverse differs from source samples")
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(samples.size.U)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
    }
  }

  it should "reject malformed BFP1 metadata and padding, then recover" in {
    test(new BlockForBitpackDecompressor(
      SampleBits, MaxSamples, BlockSize, BusBytes))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val samples = Vector[BigInt](1, 2, 3)
      val valid = BlockForBitpackGolden.compress(
        samples, SampleBits, BlockSize)
      assert(!BlockForBitpackGolden.isRaw(valid))
      val cases = Seq(
        valid.updated(0, 'X'.toInt),
        valid.updated(20, valid(20) + 1),
        valid.updated(30, 17),
        valid.updated(31, valid(31) | 0x80),
        valid
      )

      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      cases.zipWithIndex.foreach { case (bytes, index) =>
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        pokeCommand(
          dut.io.cfg.bits,
          300 + index,
          bytes.size,
          samples.size,
          elementBits = SampleBits,
          signed = false
        )
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        bytes.grouped(BusBytes).toVector.zipWithIndex.foreach {
          case (beat, beatIndex) =>
            pokeByteBeat(
              dut.io.in.bits,
              packBeat(beat),
              beat.size,
              start = beatIndex == 0,
              end = beatIndex ==
                (bytes.size + BusBytes - 1) / BusBytes - 1
            )
            dut.io.in.valid.poke(true.B)
            while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
            dut.clock.step()
        }
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean &&
            cycles < 100000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 100000)
        if (index < cases.size - 1) {
          dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
        } else {
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.outputItems(0).expect(samples.size.U)
        }
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
    }
  }
}

