/*
 * ReMoZ | zfp | ZfpCoefficientMetadataRoundTripSpec
 *
 * - Round-trip random coefficient blocks through independent stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.ZfpInt32LiftedBlock
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of every coefficient and precision module in this milestone. */
class ZfpCoefficientMetadataRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new ZfpInt32LiftedBlock))
    val out = Decoupled(new ZfpInt32LiftedBlock)
  })

  val mapper = Module(new ZfpNegabinaryMapper)
  val precision = Module(new ZfpReversiblePrecisionDetector)
  val prefixEncoder = Module(new ZfpPrecisionPrefixEncoder)
  val prefixDecoder = Module(new ZfpPrecisionPrefixDecoder)
  val strip = Module(new ZfpPrecisionMetadataStripper)
  val unmapper = Module(new ZfpNegabinaryUnmapper)

  mapper.io.in <> io.in
  precision.io.in <> mapper.io.out
  prefixEncoder.io.in <> precision.io.out
  prefixDecoder.io.in <> prefixEncoder.io.out
  strip.io.in <> prefixDecoder.io.out
  unmapper.io.in <> strip.io.out
  io.out <> unmapper.io.out
}

/** Stresses exact composition, identity lane order, tags, and combinational stalls. */
class ZfpCoefficientMetadataRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "zfp coefficient/precision metadata composition"

  it should "round-trip random coefficient blocks through independent stalls" in {
    test(new ZfpCoefficientMetadataRoundTripHarness) { dut =>
      val random = new Random(0x2f0c0de)
      val inputs = Seq.fill(512)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32)
      )
      val observed = ArrayBuffer.empty[(Int, Int, Boolean, Seq[BigInt])]
      var sendIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < inputs.size && cycles < 20000) {
        if (!holding && sendIndex < inputs.size && random.nextBoolean()) holding = true
        if (holding) {
          dut.io.in.bits.tag.frameId.poke(79.U)
          dut.io.in.bits.tag.blockIndex.poke(sendIndex.U)
          dut.io.in.bits.tag.itemCount.poke((sendIndex % 4 + 1).U)
          dut.io.in.bits.tag.lastBlock.poke((sendIndex == inputs.size - 1).B)
          for (lane <- 0 until 4) {
            dut.io.in.bits.coefficients(lane).poke(inputs(sendIndex)(lane).U)
          }
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          observed += ((
            dut.io.out.bits.tag.blockIndex.peek().litValue.toInt,
            dut.io.out.bits.tag.itemCount.peek().litValue.toInt,
            dut.io.out.bits.tag.lastBlock.peek().litToBoolean,
            (0 until 4).map(lane => dut.io.out.bits.coefficients(lane).peek().litValue)
          ))
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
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
