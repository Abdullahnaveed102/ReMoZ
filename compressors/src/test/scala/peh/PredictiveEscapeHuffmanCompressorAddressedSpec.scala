/*
 * ReMoZ | peh | PredictiveEscapeHuffmanCompressorAddressedSpec
 *
 * - Match the oracle bytes for raw fixed and Huffman modes.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

class PredictiveEscapeHuffmanCompressorAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private final case class Fixture(
      frameId: Int,
      mode: Int,
      samples: Seq[Int],
      errorBound: Int,
      restartInterval: Int,
      sideCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payload: Seq[Int]
  )

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  private def pack7(values: Seq[Int]): Seq[Int] = {
    val packed = values.zipWithIndex.foldLeft(BigInt(0)) {
      case (acc, (value, index)) => acc | (BigInt(value) << (7 * index))
    }
    (0 until ((values.size * 7 + 7) / 8)).map(index =>
      ((packed >> (8 * index)) & 0xff).toInt)
  }

  private def expectedFile(fixture: Fixture): Seq[Int] =
    Seq('P', 'E', 'H', '1').map(_.toInt) ++
      Seq(fixture.mode, 2, 1, 0) ++
      le(fixture.frameId, 2) ++ Seq(0, 0) ++
      le(fixture.samples.size, 4) ++
      le(fixture.errorBound, 4) ++
      le(fixture.restartInterval, 4) ++
      le(fixture.sideCount, 4) ++
      le(fixture.leafCount, 2) ++
      le(fixture.treeBytes, 2) ++
      le(fixture.entropyBits, 4) ++
      le(fixture.payload.size, 4) ++ fixture.payload

  private val fixtures = Seq(
    Fixture(
      frameId = 0x71,
      mode = 0,
      samples = Seq(0, 65535, 0, 65535, 0),
      errorBound = 1,
      restartInterval = 5,
      sideCount = 0,
      leafCount = 0,
      treeBytes = 0,
      entropyBits = 0,
      payload = Seq(0, 0, 255, 255, 0, 0, 255, 255, 0, 0)
    ),
    Fixture(
      frameId = 0x72,
      mode = 1,
      samples = Seq(100, 103, 106, 109, 112),
      errorBound = 1,
      restartInterval = 5,
      sideCount = 1,
      leafCount = 0,
      treeBytes = 0,
      entropyBits = 0,
      payload = pack7(Seq(0, 65, 65, 65, 65)) ++ le(100, 2)
    ),
    Fixture(
      frameId = 0x73,
      mode = 2,
      samples = Seq.fill(16)(100),
      errorBound = 1,
      restartInterval = 16,
      sideCount = 1,
      leafCount = 2,
      treeBytes = 5,
      entropyBits = 16,
      payload = Seq(0, 1, 0, 1, 64, 0x7f, 0xff, 100, 0)
    )
  )

  behavior of "PredictiveEscapeHuffmanCompressorAddressed"

  it should "match the oracle bytes for raw fixed and Huffman modes" in {
    Seq(false, true).foreach { overlapHistogram =>
    test(new PredictiveEscapeHuffmanCompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useExplicitBlockRam = false,
      overlapArtifactHistogramWithMapping = overlapHistogram
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val random = new Random(0x61646472)
      fixtures.foreach { fixture =>
        dut.io.cfg.bits.frame.contractVersion.poke(
          ProtocolVersion.current.U)
        dut.io.cfg.bits.frame.frameId.poke(fixture.frameId.U)
        dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
        dut.io.cfg.bits.frame.inputItemCount.poke(fixture.samples.size.U)
        dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
        dut.io.cfg.bits.frame.sourceItemCount.poke(fixture.samples.size.U)
        dut.io.cfg.bits.frame.elementBits.poke(16.U)
        dut.io.cfg.bits.frame.signedData.poke(false.B)
        dut.io.cfg.bits.frame.flags.poke(0.U)
        dut.io.cfg.bits.errorBound.poke(fixture.errorBound.U)
        dut.io.cfg.bits.restartInterval.poke(fixture.restartInterval.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val expected = expectedFile(fixture)
        val observed = ArrayBuffer.empty[Int]
        var inputIndex = 0
        var inputHolding = false
        var outputEnded = false
        var cycles = 0
        while (!outputEnded && cycles < 200000) {
          if (!inputHolding && inputIndex < fixture.samples.size &&
              random.nextInt(3) != 0) inputHolding = true
          dut.io.in.valid.poke(inputHolding.B)
          dut.io.in.bits.samples(0).poke(
            fixture.samples(math.min(inputIndex, fixture.samples.size - 1)).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == fixture.samples.size).B)
          dut.io.out.ready.poke((random.nextInt(4) != 0).B)

          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          val outputFire = dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
          if (outputFire) {
            dut.io.out.bits.nBytes.expect(1.U)
            dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
            observed += dut.io.out.bits.data.peek().litValue.toInt
            outputEnded = dut.io.out.bits.frameEnd.peek().litToBoolean
          }
          if (!outputEnded && dut.io.result.valid.peek().litToBoolean) {
            fail("addressed compressor terminated before global frame end: " +
              dut.io.result.bits.status.peek().litValue)
          }
          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            inputHolding = false
          }
          cycles += 1
        }

        cycles should be < 200000
        inputIndex shouldBe fixture.samples.size
        observed.toSeq shouldBe expected
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        cycles = 0
        while (!dut.io.result.valid.peek().litToBoolean && cycles < 20000) {
          dut.clock.step()
          cycles += 1
        }
        cycles should be < 20000
        dut.io.result.bits.frameId.expect(fixture.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(fixture.samples.size.U)
        dut.io.result.bits.outputItems(0).expect(expected.size.U)
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
    }
    }
  }
}
