/*
 * ReMoZ | blocking | BlockPipelineRoundTripSpec
 *
 * - Round-trip changing block configurations and signed range patterns.
 * - Round-trip unsigned values above the signed range under stalls.
 */

package modularhwcomp.blocking

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding._
import modularhwcomp.protocol._
import modularhwcomp.statistics.{BitWidthDetector, BlockMinMax}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeSampleBeat, signedBits}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only graph containing every shared block module in forward/inverse order. */
class BlockPipelineRoundTripHarness(
    sampleBits: Int = 32,
    maxBlockSize: Int = 8,
    signedData: Boolean = true
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockConfig(maxBlockSize)))
    val in  = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize))
  val collector = Module(new BlockCollector(sampleBits, maxBlockSize))
  val minMax = Module(new BlockMinMax(sampleBits, maxBlockSize, signedData))
  val width = Module(new BitWidthDetector(sampleBits, maxBlockSize))
  val offsets = Module(new BlockOffsetEncoder(sampleBits, maxBlockSize))
  val packer = Module(new FixedWidthBlockPacker(sampleBits, maxBlockSize))
  val unpacker = Module(new FixedWidthBlockUnpacker(sampleBits, maxBlockSize))
  val reconstruct = Module(new BlockOffsetDecoder(sampleBits, maxBlockSize))

  scheduler.io.cfg <> io.cfg
  scheduler.io.in <> io.in
  collector.io.in <> scheduler.io.out
  minMax.io.in <> collector.io.out
  width.io.in <> minMax.io.out
  offsets.io.in <> width.io.out
  packer.io.in <> offsets.io.out
  unpacker.io.in <> packer.io.out
  reconstruct.io.in <> unpacker.io.out
  io.out <> reconstruct.io.out
}

/** Stresses the complete block graph across widths, partial blocks, frames, and stalls. */
class BlockPipelineRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "shared block module composition"

  it should "round-trip changing block configurations and signed range patterns" in {
    test(new BlockPipelineRoundTripHarness(sampleBits = 32, maxBlockSize = 8, signedData = true)) { dut =>
      val random = new Random(0xb10c5eed)
      val frames = Seq(
        (31, 4, Seq[BigInt](
          7, 7, 7, 7,
          -5, -4, -3, -2,
          BigInt(Int.MinValue), BigInt(Int.MaxValue), 0, 1,
          100, 99
        )),
        (32, 3, Seq.fill(11)(BigInt(random.nextInt()))),
        (33, 1, Seq[BigInt](-1, 0, 1, Int.MinValue, Int.MaxValue))
      )

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      frames.foreach { case (frameId, blockSize, samples) =>
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.blockSize.poke(blockSize.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val expectedBlocks = samples.grouped(blockSize).toSeq
        val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[BigInt])]
        var sendIndex = 0
        var holding = false
        var cycles = 0

        while (observed.size < expectedBlocks.size && cycles < 20000) {
          if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
          if (holding) {
            pokeSampleBeat(
              dut.io.in.bits,
              signedBits(samples(sendIndex), 32),
              start = sendIndex == 0,
              end = sendIndex == samples.size - 1
            )
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }

          dut.io.out.ready.poke(random.nextBoolean().B)
          val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
          val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

          if (outFire) {
            val count = dut.io.out.bits.tag.itemCount.peek().litValue.toInt
            dut.io.out.bits.tag.frameId.expect(frameId.U)
            observed += ((
              dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
              count,
              dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
              (0 until 8).map(index => dut.io.out.bits.samples(index).peek().litValue)
            ))
          }

          dut.clock.step()
          if (inFire) {
            sendIndex += 1
            holding = false
          }
          cycles += 1
        }

        assert(cycles < 20000, s"frame $frameId did not drain")
        assert(sendIndex == samples.size)
        assert(observed.size == expectedBlocks.size)

        observed.zip(expectedBlocks).zipWithIndex.foreach {
          case (((blockIndex, count, last, lanes), expected), index) =>
            val expectedRaw = expected.map(signedBits(_, 32)) ++ Seq.fill(8 - expected.size)(BigInt(0))
            assert(blockIndex == index)
            assert(count == expected.size)
            assert(last == (index == expectedBlocks.size - 1))
            assert(lanes == expectedRaw)
        }
      }
    }
  }

  it should "round-trip unsigned values above the signed range under stalls" in {
    test(new BlockPipelineRoundTripHarness(sampleBits = 16, maxBlockSize = 8, signedData = false)) { dut =>
      val random = new Random(0x51a9ed)
      val frameId = 44
      val blockSize = 5
      val samples = Seq[BigInt](0, 65535, 32768, 1, 65534, 40000, 39999, 2)
      val expectedBlocks = samples.grouped(blockSize).toSeq
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[BigInt])]

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(frameId.U)
      dut.io.cfg.bits.blockSize.poke(blockSize.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < expectedBlocks.size && cycles < 10000) {
        if (!holding && sendIndex < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          pokeSampleBeat(
            dut.io.in.bits,
            signedBits(samples(sendIndex), 16),
            start = sendIndex == 0,
            end = sendIndex == samples.size - 1
          )
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          val count = dut.io.out.bits.tag.itemCount.peek().litValue.toInt
          dut.io.out.bits.tag.frameId.expect(frameId.U)
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            count,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 8).map(index => dut.io.out.bits.samples(index).peek().litValue)
          ))
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 10000, "unsigned frame did not drain")
      assert(sendIndex == samples.size)
      assert(observed.size == expectedBlocks.size)
      observed.zip(expectedBlocks).zipWithIndex.foreach {
        case (((blockIndex, count, last, lanes), expected), index) =>
          val expectedRaw = expected.map(signedBits(_, 16)) ++ Seq.fill(8 - expected.size)(BigInt(0))
          assert(blockIndex == index)
          assert(count == expected.size)
          assert(last == (index == expectedBlocks.size - 1))
          assert(lanes == expectedRaw)
      }
    }
  }
}
