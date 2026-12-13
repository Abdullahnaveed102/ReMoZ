/*
 * ReMoZ | sz3 | Sz3PredictionStreamRoundTripSpec
 *
 * - Preserve reconstructed values across every new boundary under stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.families.sz3.{
  Sz3QuantizedSampleSplitter,
  Sz3RecoverySampleJoiner
}
import modularhwcomp.families.sz3.Sz3InterpolationPredictor
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Test-only composition of the new prediction and stream boundaries with the
  * existing quantizer/reconstructor pair.
  */
class Sz3PredictionStreamRoundTripHarness(val maxSamples: Int = 64)
    extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
    val in = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
    val feedback = Decoupled(new Sz3ReconstructedFeedback)
    val recovered = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val error = Output(Bool())
  })

  val predictor = Module(new Sz3InterpolationPredictor(maxSamples))
  val quantizer = Module(new Sz3LinearQuantizer)
  val splitter = Module(new Sz3QuantizedSampleSplitter)
  val joiner = Module(new Sz3RecoverySampleJoiner)
  val reconstructor = Module(new Sz3LinearReconstructor)

  predictor.io.in <> io.in

  // Reserve the prediction independently for the forward and inverse paths.
  val forwardPrediction = Module(new Queue(new Sz3PredictionSample, 1))
  val inversePrediction = Module(new Queue(new Sz3PredictionSample, 1))
  forwardPrediction.io.enq.bits := predictor.io.out.bits
  inversePrediction.io.enq.bits := predictor.io.out.bits
  forwardPrediction.io.enq.valid :=
    predictor.io.out.valid && inversePrediction.io.enq.ready
  inversePrediction.io.enq.valid :=
    predictor.io.out.valid && forwardPrediction.io.enq.ready
  predictor.io.out.ready :=
    forwardPrediction.io.enq.ready && inversePrediction.io.enq.ready

  quantizer.io.in <> forwardPrediction.io.deq
  splitter.io.in <> quantizer.io.out
  joiner.io.prediction <> inversePrediction.io.deq
  joiner.io.index <> splitter.io.index
  joiner.io.unpredictable <> splitter.io.unpredictable
  reconstructor.io.in <> joiner.io.out
  io.feedback <> splitter.io.feedback
  io.recovered <> reconstructor.io.out

  // Both configured arithmetic stages must start the frame atomically.
  quantizer.io.cfg.bits := io.cfg.bits
  reconstructor.io.cfg.bits := io.cfg.bits
  quantizer.io.cfg.valid := io.cfg.valid && reconstructor.io.cfg.ready
  reconstructor.io.cfg.valid := io.cfg.valid && quantizer.io.cfg.ready
  io.cfg.ready := quantizer.io.cfg.ready && reconstructor.io.cfg.ready

  io.error :=
    predictor.io.error.valid ||
    splitter.io.error.valid ||
    joiner.io.error.valid ||
    reconstructor.io.error.valid
}

/** Exercises prediction, dense/sparse split/join, and reconstruction together. */
class Sz3PredictionStreamRoundTripSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the SZ3 prediction and stream-boundary arithmetic path"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  final case class Vector(
      kind: Sz3InterpolationKind.Type,
      original: Int,
      first: Int,
      second: Int,
      prediction: Int
  )

  private def quantized(original: Int, prediction: Int, eb: BigInt): BigInt = {
    val difference = BigInt(original) - BigInt(prediction)
    val rawIndex = difference.abs / eb + 1
    val halfIndex = rawIndex / 2
    val displacement =
      if (difference < 0) -2 * halfIndex * eb else 2 * halfIndex * eb
    val candidate = BigInt(prediction) + displacement
    val safe = rawIndex < 65536 &&
      candidate >= Int.MinValue && candidate <= Int.MaxValue &&
      (candidate - BigInt(original)).abs <= eb
    if (safe) candidate else BigInt(original)
  }

  it should "preserve reconstructed values across every new boundary under stalls" in {
    test(new Sz3PredictionStreamRoundTripHarness(maxSamples = 64)) { dut =>
      val vectors = Seq(
        Vector(Sz3InterpolationKind.Zero, 2, 0, 0, 0),
        Vector(Sz3InterpolationKind.Linear, 1, -4, -3, -3),
        Vector(Sz3InterpolationKind.CopyLeft, 8, 7, 0, 7),
        Vector(Sz3InterpolationKind.LinearExtrapolate,
          Int.MaxValue, 10, 3, 0),
        Vector(Sz3InterpolationKind.Linear,
          -1, Int.MinValue, Int.MaxValue, 0),
        Vector(Sz3InterpolationKind.LinearExtrapolate, 39, -10, 20, 35),
        Vector(Sz3InterpolationKind.CopyLeft, -110, -100, 0, -100)
      )
      val expected = vectors.map(vector =>
        quantized(vector.original, vector.prediction, eb = 3))
      val random = new Random(0x5341)

      dut.io.in.valid.poke(false.B)
      dut.io.feedback.ready.poke(false.B)
      dut.io.recovered.ready.poke(false.B)
      dut.io.cfg.bits.frameId.poke(120.U)
      dut.io.cfg.bits.absErrorBound.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var sent = 0
      var feedbackReceived = 0
      var recoveredReceived = 0
      var holding = false
      var cycles = 0

      while ((feedbackReceived < vectors.size ||
          recoveredReceived < vectors.size) && cycles < 5000) {
        if (!holding && sent < vectors.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val vector = vectors(sent)
          dut.io.in.bits.visit.frameId.poke(120.U)
          dut.io.in.bits.visit.visitOrdinal.poke(sent.U)
          dut.io.in.bits.visit.currentIndex.poke(sent.U)
          dut.io.in.bits.visit.firstIndex.poke(
            (if (sent == 0) 0 else 1).U)
          dut.io.in.bits.visit.secondIndex.poke(
            (if (sent == 0 ||
              vector.kind == Sz3InterpolationKind.CopyLeft) 0 else 2).U)
          dut.io.in.bits.visit.kind.poke(vector.kind)
          dut.io.in.bits.visit.level.poke((if (sent == 0) 0 else 1).U)
          dut.io.in.bits.visit.stride.poke((if (sent == 0) 0 else 1).U)
          dut.io.in.bits.visit.frameStart.poke((sent == 0).B)
          dut.io.in.bits.visit.frameEnd.poke((sent == vectors.size - 1).B)
          dut.io.in.bits.originalValue.poke(bits(vector.original).U)
          dut.io.in.bits.firstValue.poke(bits(vector.first).U)
          dut.io.in.bits.secondValue.poke(bits(vector.second).U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.feedback.ready.poke(random.nextBoolean().B)
        dut.io.recovered.ready.poke(random.nextBoolean().B)

        val inputFire =
          dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val feedbackFire =
          dut.io.feedback.valid.peek().litToBoolean &&
            dut.io.feedback.ready.peek().litToBoolean
        val recoveredFire =
          dut.io.recovered.valid.peek().litToBoolean &&
            dut.io.recovered.ready.peek().litToBoolean

        if (dut.io.feedback.valid.peek().litToBoolean) {
          dut.io.feedback.bits.value.expect(
            (expected(feedbackReceived) & BigInt("ffffffff", 16)).U)
          dut.io.feedback.bits.frameStart.expect((feedbackReceived == 0).B)
          dut.io.feedback.bits.frameEnd.expect(
            (feedbackReceived == vectors.size - 1).B)
        }
        if (dut.io.recovered.valid.peek().litToBoolean) {
          dut.io.recovered.bits.samples(0).expect(
            (expected(recoveredReceived) & BigInt("ffffffff", 16)).U)
          dut.io.recovered.bits.nSamples.expect(1.U)
          dut.io.recovered.bits.frameStart.expect((recoveredReceived == 0).B)
          dut.io.recovered.bits.frameEnd.expect(
            (recoveredReceived == vectors.size - 1).B)
        }
        dut.io.error.expect(false.B)

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        if (feedbackFire) feedbackReceived += 1
        if (recoveredFire) recoveredReceived += 1
        cycles += 1
      }

      assert(cycles < 5000)
      assert(sent == vectors.size)
      assert(feedbackReceived == vectors.size)
      assert(recoveredReceived == vectors.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
