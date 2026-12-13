/*
 * ReMoZ | zfp | ZfpEmbeddedStreamRoundTripSpec
 *
 * - Round-trip repeated blocks across word boundaries and endpoint stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ZfpCoefficientGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Full coefficient path with physical 64-bit serialization in the middle. */
class ZfpEmbeddedStreamRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new ZfpInt32EmbeddedStreamConfig))
    val in    = Flipped(Decoupled(new ZfpInt32LiftedBlock))
    val out   = Decoupled(new ZfpInt32LiftedBlock)
    val error = Valid(StreamStatus())
  })

  val mapper = Module(new ZfpNegabinaryMapper)
  val precision = Module(new ZfpReversiblePrecisionDetector)
  val prefixEncoder = Module(new ZfpPrecisionPrefixEncoder)
  val embeddedEncoder = Module(new ZfpEmbeddedBitPlaneEncoder)
  val streamWriter = Module(new ZfpEmbeddedStreamWriter)
  val streamReader = Module(new ZfpEmbeddedStreamReader)
  val embeddedDecoder = Module(new ZfpEmbeddedBitPlaneDecoder)
  val prefixDecoder = Module(new ZfpPrecisionPrefixDecoder)
  val strip = Module(new ZfpPrecisionMetadataStripper)
  val unmapper = Module(new ZfpNegabinaryUnmapper)

  streamReader.io.cfg <> io.cfg
  mapper.io.in <> io.in
  precision.io.in <> mapper.io.out
  prefixEncoder.io.in <> precision.io.out
  embeddedEncoder.io.in <> prefixEncoder.io.out
  streamWriter.io.in <> embeddedEncoder.io.out
  streamReader.io.in <> streamWriter.io.out
  embeddedDecoder.io.in <> streamReader.io.out
  prefixDecoder.io.in <> embeddedDecoder.io.out
  strip.io.in <> prefixDecoder.io.out
  unmapper.io.in <> strip.io.out
  io.out <> unmapper.io.out

  io.error.valid :=
    streamReader.io.error.valid || embeddedDecoder.io.error.valid
  io.error.bits := Mux(
    streamReader.io.error.valid,
    streamReader.io.error.bits,
    embeddedDecoder.io.error.bits
  )
}

/** Verifies that physical packing preserves the already-tested coefficient pair. */
class ZfpEmbeddedStreamRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "zfp embedded 64-bit stream composition"

  it should "round-trip repeated blocks across word boundaries and endpoint stalls" in {
    test(new ZfpEmbeddedStreamRoundTripHarness) { dut =>
      val random = new Random(0x5b17c0de)
      val directed = Seq(
        Seq.fill(4)(BigInt(0)),
        Seq(BigInt(1), BigInt(0), BigInt(0), BigInt(0)),
        Seq(BigInt("80000000", 16), BigInt(0), BigInt(0), BigInt(0)),
        Seq(BigInt("80000001", 16), BigInt("80000000", 16),
          BigInt("80000000", 16), BigInt(0))
      )
      val inputs = directed ++ Seq.fill(2)(
        Seq.fill(4)(BigInt(random.nextInt()) & ZfpCoefficientGolden.Mask32)
      )
      val finalItemCount = 3
      val sourceItems = (inputs.size - 1) * 4 + finalItemCount
      val observed = ArrayBuffer.empty[
        (Int, Int, Boolean, Seq[BigInt])]
      var inputIndex = 0
      var holding = false
      var cycles = 0

      dut.io.cfg.bits.frameId.poke(94.U)
      dut.io.cfg.bits.sourceItemCount.poke(sourceItems.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      while (observed.size < inputs.size && cycles < 20000) {
        if (!holding && inputIndex < inputs.size && random.nextBoolean())
          holding = true
        if (holding) {
          dut.io.in.bits.tag.frameId.poke(94.U)
          dut.io.in.bits.tag.blockIndex.poke(inputIndex.U)
          dut.io.in.bits.tag.itemCount.poke(
            (if (inputIndex == inputs.size - 1) finalItemCount else 4).U)
          dut.io.in.bits.tag.lastBlock.poke(
            (inputIndex == inputs.size - 1).B)
          for (lane <- 0 until 4)
            dut.io.in.bits.coefficients(lane).poke(inputs(inputIndex)(lane).U)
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
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000)
      assert(inputIndex == inputs.size)
      assert(observed.size == inputs.size)
      observed.zip(inputs).zipWithIndex.foreach {
        case (((blockIndex, itemCount, lastBlock, coefficients), expected), index) =>
          assert(blockIndex == index)
          assert(itemCount ==
            (if (index == inputs.size - 1) finalItemCount else 4))
          assert(lastBlock == (index == inputs.size - 1))
          assert(coefficients == expected)
      }
    }
  }
}
