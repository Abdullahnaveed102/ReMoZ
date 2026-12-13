/*
 * ReMoZ | zfp | ZfpEmbeddedBitPlaneRoundTripSpec
 *
 * - Round-trip random blocks across repeated active-lane patterns.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.{StreamStatus, ZfpInt32LiftedBlock}
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Full coefficient slice including the sequential embedded payload pair. */
class ZfpEmbeddedBitPlaneRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in    = Flipped(Decoupled(new ZfpInt32LiftedBlock))
    val out   = Decoupled(new ZfpInt32LiftedBlock)
    val error = Valid(StreamStatus())
  })

  val mapper = Module(new ZfpNegabinaryMapper)
  val precision = Module(new ZfpReversiblePrecisionDetector)
  val prefixEncoder = Module(new ZfpPrecisionPrefixEncoder)
  val embeddedEncoder = Module(new ZfpEmbeddedBitPlaneEncoder)
  val embeddedDecoder = Module(new ZfpEmbeddedBitPlaneDecoder)
  val prefixDecoder = Module(new ZfpPrecisionPrefixDecoder)
  val strip = Module(new ZfpPrecisionMetadataStripper)
  val unmapper = Module(new ZfpNegabinaryUnmapper)

  mapper.io.in <> io.in
  precision.io.in <> mapper.io.out
  prefixEncoder.io.in <> precision.io.out
  embeddedEncoder.io.in <> prefixEncoder.io.out
  embeddedDecoder.io.in <> embeddedEncoder.io.out
  prefixDecoder.io.in <> embeddedDecoder.io.out
  strip.io.in <> prefixDecoder.io.out
  unmapper.io.in <> strip.io.out
  io.out <> unmapper.io.out
  io.error := embeddedDecoder.io.error
}

/** Stresses exact coefficient reconstruction, tags, and independent endpoint stalls. */
class ZfpEmbeddedBitPlaneRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "zfp embedded bit-plane composition"

  it should "round-trip random blocks across repeated active-lane patterns" in {
    test(new ZfpEmbeddedBitPlaneRoundTripHarness) { dut =>
      val random = new Random(0x0b17c0de)
      val directed = Seq(
        Seq.fill(4)(BigInt(0)),
        Seq(BigInt(1), BigInt(0), BigInt(0), BigInt(0)),
        Seq(BigInt("80000000", 16), BigInt(0), BigInt(0), BigInt(0)),
        Seq(BigInt("80000001", 16), BigInt("80000000", 16),
          BigInt("80000000", 16), BigInt(0))
      )
      val inputs = directed ++ Seq.fill(24)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32)
      )
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[BigInt])]
      var sendIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < inputs.size && cycles < 10000) {
        if (!holding && sendIndex < inputs.size && random.nextBoolean())
          holding = true

        if (holding) {
          dut.io.in.bits.tag.frameId.poke(83.U)
          dut.io.in.bits.tag.blockIndex.poke(sendIndex.U)
          dut.io.in.bits.tag.itemCount.poke((sendIndex % 4 + 1).U)
          dut.io.in.bits.tag.lastBlock.poke((sendIndex == inputs.size - 1).B)
          for (lane <- 0 until 4)
            dut.io.in.bits.coefficients(lane).poke(inputs(sendIndex)(lane).U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        dut.io.error.valid.expect(false.B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 4).map(lane =>
              dut.io.out.bits.coefficients(lane).peek().litValue)
          ))
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 10000)
      assert(sendIndex == inputs.size)
      assert(observed.size == inputs.size)
      observed.zip(inputs).zipWithIndex.foreach {
        case (((blockIndex, itemCount, lastBlock, coefficients), expected), index) =>
          assert(blockIndex == index)
          assert(itemCount == index % 4 + 1)
          assert(lastBlock == (index == inputs.size - 1))
          assert(coefficients == expected)
      }
    }
  }
}
