/*
 * ReMoZ | sz3 | Sz3LinearRoundTripSpec
 *
 * - Preserve the absolute bound across signed extremes and stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only graph that supplies the same prediction to both arithmetic sides.
  * A later SZ3 scheduler/buffer iteration will own that prediction lifetime.
  */
class Sz3LinearRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val quantizerCfg   = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val reconstructorCfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in             = Flipped(Decoupled(new Sz3PredictionSample))
    val out            = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val error          = Valid(StreamStatus())
  })

  val quantizer = Module(new Sz3LinearQuantizer)
  val reconstructor = Module(new Sz3LinearReconstructor)

  quantizer.io.cfg <> io.quantizerCfg
  reconstructor.io.cfg <> io.reconstructorCfg
  quantizer.io.in <> io.in

  reconstructor.io.in.valid := quantizer.io.out.valid
  reconstructor.io.in.bits.quantIndex :=
    quantizer.io.out.bits.quantIndex
  reconstructor.io.in.bits.predictedValue :=
    io.in.bits.predictedValue
  reconstructor.io.in.bits.unpredictableValue :=
    quantizer.io.out.bits.unpredictableValue
  reconstructor.io.in.bits.frameStart :=
    quantizer.io.out.bits.frameStart
  reconstructor.io.in.bits.frameEnd :=
    quantizer.io.out.bits.frameEnd
  quantizer.io.out.ready := reconstructor.io.in.ready

  io.out <> reconstructor.io.out
  io.error := reconstructor.io.error
}

/** Proves the widened forward result is exactly reconstructible and bounded. */
class Sz3LinearRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SZ3 linear quantizer/reconstructor pair"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def signed(value: BigInt): BigInt =
    if (value.testBit(31)) value - (BigInt(1) << 32) else value

  it should "preserve the absolute bound across signed extremes and stalls" in {
    test(new Sz3LinearRoundTripHarness) { dut =>
      val errorBound = 5
      val random = new Random(0x5333)
      val directed = Seq(
        (0, 0),
        (6, 0),
        (-6, 0),
        (Int.MaxValue, Int.MaxValue - 7),
        (Int.MinValue, Int.MinValue + 7),
        (Int.MaxValue, Int.MinValue),
        (Int.MinValue, Int.MaxValue)
      )
      val randomPairs = Seq.fill(80)((random.nextInt(), random.nextInt()))
      val pairs = directed ++ randomPairs
      val observed = ArrayBuffer.empty[BigInt]

      dut.io.quantizerCfg.bits.frameId.poke(45.U)
      dut.io.quantizerCfg.bits.absErrorBound.poke(errorBound.U)
      dut.io.reconstructorCfg.bits.frameId.poke(45.U)
      dut.io.reconstructorCfg.bits.absErrorBound.poke(errorBound.U)
      dut.io.quantizerCfg.valid.poke(true.B)
      dut.io.reconstructorCfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.quantizerCfg.valid.poke(false.B)
      dut.io.reconstructorCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < pairs.size && cycles < 4000) {
        if (!holding && sendIndex < pairs.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val (original, predicted) = pairs(sendIndex)
          dut.io.in.bits.originalValue.poke(bits(original).U)
          dut.io.in.bits.predictedValue.poke(bits(predicted).U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((sendIndex == pairs.size - 1).B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += signed(dut.io.out.bits.samples(0).peek().litValue)
          dut.io.error.valid.expect(false.B)
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 4000)
      assert(sendIndex == pairs.size)
      assert(observed.size == pairs.size)
      pairs.map(_._1).zip(observed).foreach { case (original, reconstructed) =>
        assert((BigInt(original) - reconstructed).abs <= errorBound,
          s"original=$original reconstructed=$reconstructed")
      }
      dut.io.quantizerCfg.ready.expect(true.B)
      dut.io.reconstructorCfg.ready.expect(true.B)
    }
  }
}
