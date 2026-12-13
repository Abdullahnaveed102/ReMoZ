/*
 * ReMoZ | prediction | CcsdsPreprocessorSpec
 *
 * - Match every UInt8 sample/predictor pair and reconstruct exactly.
 * - Match every SInt8 stored pair and reconstruct exactly.
 */

package modularhwcomp.prediction

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.{CodeBeat, SampleBeat}
import modularhwcomp.quantization.{CcsdsPredictionErrorMapper, CcsdsPredictionErrorUnmapper}
import modularhwcomp.testutil.ReadyValidFrameLifecycleMonitor
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

/** Complete reusable preprocessor round trip with an accepted-value mapper tap. */
private class CcsdsPreprocessorRoundTripHarness(
    sampleBits: Int,
    signedData: Boolean
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val mapped = Valid(new CodeBeat(1, sampleBits))
  })

  val predictor = Module(
    new UnitDelayPredictionErrorEncoder(sampleBits, signedData))
  val mapper = Module(new CcsdsPredictionErrorMapper(sampleBits, signedData))
  val unmapper = Module(new CcsdsPredictionErrorUnmapper(sampleBits, signedData))
  val reconstructor = Module(
    new UnitDelayPredictionErrorDecoder(sampleBits, signedData))

  predictor.io.in <> io.in
  mapper.io.in <> predictor.io.out
  unmapper.io.in <> mapper.io.out
  reconstructor.io.in <> unmapper.io.out
  io.out <> reconstructor.io.out

  io.mapped.valid := mapper.io.out.valid && mapper.io.out.ready
  io.mapped.bits := mapper.io.out.bits
}

/**
  * Proves the selected UInt16 behavior, the generic signed path, and exhaustive
  * 8-bit agreement with the independent CCSDS boundary-mapping equation.
  */
class CcsdsPreprocessorSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "CCSDS Unit-Delay preprocessor"

  private final case class Beat(
      bits: BigInt,
      start: Boolean,
      end: Boolean,
      mapped: BigInt
  )

  private def mask(bits: Int): BigInt = (BigInt(1) << bits) - 1

  private def outputPayload(dut: CcsdsPreprocessorRoundTripHarness): BigInt =
    dut.io.out.bits.samples(0).peek().litValue |
      (dut.io.out.bits.nSamples.peek().litValue << 16) |
      (BigInt(if (dut.io.out.bits.frameStart.peek().litToBoolean) 1 else 0) << 24) |
      (BigInt(if (dut.io.out.bits.frameEnd.peek().litToBoolean) 1 else 0) << 25)

  private def toNumeric(stored: BigInt, bits: Int, signedData: Boolean): BigInt = {
    val canonical = stored & mask(bits)
    if (signedData && canonical.testBit(bits - 1))
      canonical - (BigInt(1) << bits)
    else canonical
  }

  private def mapError(
      sampleStored: BigInt,
      predictorStored: BigInt,
      bits: Int,
      signedData: Boolean
  ): BigInt = {
    val minimum = if (signedData) -(BigInt(1) << (bits - 1)) else BigInt(0)
    val maximum = if (signedData) (BigInt(1) << (bits - 1)) - 1 else mask(bits)
    val sample = toNumeric(sampleStored, bits, signedData)
    val predictor = toNumeric(predictorStored, bits, signedData)
    val error = sample - predictor
    val theta = (predictor - minimum).min(maximum - predictor)
    val mapped =
      if (error >= 0 && error <= theta) 2 * error
      else if (error < 0 && -error <= theta) -2 * error - 1
      else theta + error.abs
    assert(mapped >= 0 && mapped <= mask(bits))
    mapped
  }

  private def twoSampleFrames(bits: Int, signedData: Boolean): Iterator[Beat] =
    (BigInt(0) to mask(bits)).iterator.flatMap { predictor =>
      (BigInt(0) to mask(bits)).iterator.flatMap { sample =>
        Iterator(
          Beat(predictor, start = true, end = false, mapped = predictor),
          Beat(
            sample,
            start = false,
            end = true,
            mapped = mapError(sample, predictor, bits, signedData)
          )
        )
      }
    }

  private def pokeInput(
      dut: CcsdsPreprocessorRoundTripHarness,
      beat: Beat
  ): Unit = {
    dut.io.in.bits.samples(0).poke(beat.bits.U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(beat.start.B)
    dut.io.in.bits.frameEnd.poke(beat.end.B)
  }

  /** Run one no-stall sequence and check both the intermediate map and inverse. */
  private def runExhaustive8(signedData: Boolean): Unit = {
    test(new CcsdsPreprocessorRoundTripHarness(8, signedData))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val source = twoSampleFrames(8, signedData)
      val expectedMapped = mutable.Queue.empty[Beat]
      val expectedOutput = mutable.Queue.empty[Beat]
      var sourceDone = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      while ((!sourceDone || expectedMapped.nonEmpty || expectedOutput.nonEmpty ||
          dut.io.out.valid.peek().litToBoolean) && cycles < 600000) {
        if (dut.io.mapped.valid.peek().litToBoolean) {
          val expected = expectedMapped.dequeue()
          dut.io.mapped.bits.codes(0).expect(expected.mapped.U)
          dut.io.mapped.bits.nCodes.expect(1.U)
          dut.io.mapped.bits.frameStart.expect(expected.start.B)
          dut.io.mapped.bits.frameEnd.expect(expected.end.B)
        }
        if (dut.io.out.valid.peek().litToBoolean) {
          val expected = expectedOutput.dequeue()
          dut.io.out.bits.samples(0).expect(expected.bits.U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect(expected.start.B)
          dut.io.out.bits.frameEnd.expect(expected.end.B)
        }

        if (!sourceDone && dut.io.in.ready.peek().litToBoolean) {
          if (source.hasNext) {
            val beat = source.next()
            pokeInput(dut, beat)
            dut.io.in.valid.poke(true.B)
            expectedMapped.enqueue(beat)
            expectedOutput.enqueue(beat)
          } else {
            sourceDone = true
            dut.io.in.valid.poke(false.B)
          }
        } else if (sourceDone) {
          dut.io.in.valid.poke(false.B)
        }

        dut.clock.step()
        cycles += 1
      }

      assert(sourceDone, "exhaustive source did not finish")
      assert(expectedMapped.isEmpty, "mapped results did not drain")
      assert(expectedOutput.isEmpty, "round-trip results did not drain")
      assert(cycles < 600000, "exhaustive round trip timed out")
    }
  }

  it should "match every UInt8 sample/predictor pair and reconstruct exactly" in {
    runExhaustive8(signedData = false)
  }

  it should "match every SInt8 stored pair and reconstruct exactly" in {
    runExhaustive8(signedData = true)
  }

  it should "preserve UInt16 blocks, markers, and stalled payloads" in {
    val random = new Random(0x12101664L)
    val frames = Vector.tabulate(41) { frame =>
      val length = 1 + random.nextInt(64)
      Vector.tabulate(length) { index =>
        val directed = Vector[BigInt](0, 65535, 1, 65534, 32768, 32767)
        val value = if (frame == 0 && index < directed.size) directed(index)
        else BigInt(random.nextInt(65536))
        Beat(
          value,
          start = index == 0,
          end = index == length - 1,
          mapped = if (index == 0) value else 0
        )
      }
    }.flatten

    test(new CcsdsPreprocessorRoundTripHarness(16, signedData = false)) { dut =>
      val lifecycle = new ReadyValidFrameLifecycleMonitor(
        "CcsdsPreprocessorRoundTrip.out")
      val expected = mutable.Queue.empty[Beat]
      var sendIndex = 0
      var receiveCount = 0
      var holdingInput = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (receiveCount < frames.size && cycles < 50000) {
        if (!holdingInput && sendIndex < frames.size && random.nextInt(4) != 0)
          holdingInput = true
        dut.io.in.valid.poke(holdingInput.B)
        if (holdingInput) pokeInput(dut, frames(sendIndex))

        dut.io.out.ready.poke((random.nextInt(3) != 0).B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outValid = dut.io.out.valid.peek().litToBoolean
        val outReady = dut.io.out.ready.peek().litToBoolean
        val outFire = outValid && outReady

        lifecycle.observe(
          valid = outValid,
          ready = outReady,
          payload = outputPayload(dut),
          items = dut.io.out.bits.nSamples.peek().litValue.toInt,
          frameStart = dut.io.out.bits.frameStart.peek().litToBoolean,
          frameEnd = dut.io.out.bits.frameEnd.peek().litToBoolean)

        if (inFire) {
          expected.enqueue(frames(sendIndex))
          sendIndex += 1
        }
        if (outFire) {
          val beat = expected.dequeue()
          dut.io.out.bits.samples(0).expect(beat.bits.U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect(beat.start.B)
          dut.io.out.bits.frameEnd.expect(beat.end.B)
          receiveCount += 1
        }

        dut.clock.step()
        if (inFire) holdingInput = false
        cycles += 1
      }

      assert(sendIndex == frames.size)
      assert(receiveCount == frames.size)
      assert(expected.isEmpty)
      assert(cycles < 50000)
      assert(lifecycle.transferCount == frames.size)
      assert(lifecycle.itemCount == frames.size)
      assert(lifecycle.frameCount == frames.count(_.end))
      lifecycle.requireDrained()
    }
  }

  it should "discard partial-frame state on reset and accept a clean block" in {
    test(new CcsdsPreprocessorRoundTripHarness(16, signedData = false)) { dut =>
      val lifecycle = new ReadyValidFrameLifecycleMonitor(
        "CcsdsPreprocessorRoundTrip.out")
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      pokeInput(dut, Beat(60000, start = true, end = false, mapped = 60000))
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()

      dut.reset.poke(true.B)
      lifecycle.observe(
        valid = dut.io.out.valid.peek().litToBoolean,
        ready = dut.io.out.ready.peek().litToBoolean,
        payload = outputPayload(dut),
        items = dut.io.out.bits.nSamples.peek().litValue.toInt,
        frameStart = dut.io.out.bits.frameStart.peek().litToBoolean,
        frameEnd = dut.io.out.bits.frameEnd.peek().litToBoolean,
        reset = true)
      dut.clock.step(2)
      dut.reset.poke(false.B)

      pokeInput(dut, Beat(17, start = true, end = true, mapped = 17))
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(17.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      lifecycle.observe(
        valid = dut.io.out.valid.peek().litToBoolean,
        ready = dut.io.out.ready.peek().litToBoolean,
        payload = outputPayload(dut),
        items = dut.io.out.bits.nSamples.peek().litValue.toInt,
        frameStart = dut.io.out.bits.frameStart.peek().litToBoolean,
        frameEnd = dut.io.out.bits.frameEnd.peek().litToBoolean)
      dut.clock.step()
      assert(lifecycle.resetCount == 1)
      assert(lifecycle.transferCount == 1)
      assert(lifecycle.frameCount == 1)
      lifecycle.requireDrained()
    }
  }

  it should "reject unsupported widths at elaboration" in {
    assertThrows[IllegalArgumentException](
      new UnitDelayPredictionErrorEncoder(1, signedData = false))
    assertThrows[IllegalArgumentException](
      new UnitDelayPredictionErrorDecoder(33, signedData = false))
    assertThrows[IllegalArgumentException](
      new CcsdsPredictionErrorMapper(1, signedData = false))
    assertThrows[IllegalArgumentException](
      new CcsdsPredictionErrorUnmapper(33, signedData = true))
  }
}
