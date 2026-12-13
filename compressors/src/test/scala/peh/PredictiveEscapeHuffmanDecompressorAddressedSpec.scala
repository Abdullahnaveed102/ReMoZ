/*
 * ReMoZ | peh | PredictiveEscapeHuffmanDecompressorAddressedSpec
 *
 * - Decode exact raw, fixed, and Huffman fixtures under stalls.
 * - Reject a command/header identity mismatch and recover.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Byte-exact raw/fixed/Huffman evidence for the no-wide-record PEH1 inverse. */
class PredictiveEscapeHuffmanDecompressorAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production-style addressed PEH1 inverse"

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
  ) {
    val file: Seq[Int] = header(this) ++ payload
  }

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

  private def header(fixture: Fixture): Seq[Int] =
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
      le(fixture.payload.size, 4)

  private val rawFixture = Fixture(
    0x81, 0, Seq(0, 65535, 0, 65535, 0), 1, 5,
    0, 0, 0, 0,
    Seq(0, 0, 255, 255, 0, 0, 255, 255, 0, 0))
  private val fixedFixture = Fixture(
    0x82, 1, Seq(100, 103, 106, 109, 112), 1, 5,
    1, 0, 0, 0,
    pack7(Seq(0, 65, 65, 65, 65)) ++ le(100, 2))
  private val huffmanFixture = Fixture(
    0x83, 2, Seq.fill(16)(100), 1, 16,
    1, 2, 5, 16,
    Seq(0, 1, 0, 1, 64, 0x7f, 0xff, 100, 0))

  private def initialize(
      dut: PredictiveEscapeHuffmanDecompressorAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveConfig(
      dut: PredictiveEscapeHuffmanDecompressorAddressed,
      fixture: Fixture,
      frameIdOverride: Option[Int] = None): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameIdOverride.getOrElse(fixture.frameId).U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(fixture.file.size.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(fixture.samples.size.U)
    dut.io.cfg.bits.elementBits.poke(16.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peekBoolean() && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def run(
      dut: PredictiveEscapeHuffmanDecompressorAddressed,
      fixture: Fixture,
      random: Random): Seq[Int] = {
    driveConfig(dut, fixture)
    val observed = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var holding = false
    var outputEnded = false
    var cycles = 0
    while (!outputEnded && cycles < 200000) {
      if (!holding && inputIndex < fixture.file.size &&
          random.nextInt(3) != 0) holding = true
      dut.io.in.valid.poke(holding.B)
      dut.io.in.bits.data.poke(
        fixture.file(math.min(inputIndex, fixture.file.size - 1)).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
      dut.io.in.bits.frameEnd.poke((inputIndex == fixture.file.size - 1).B)
      dut.io.out.ready.poke((random.nextInt(4) != 0).B)

      val inputFire = dut.io.in.valid.peekBoolean() &&
        dut.io.in.ready.peekBoolean()
      val outputFire = dut.io.out.valid.peekBoolean() &&
        dut.io.out.ready.peekBoolean()
      if (outputFire) {
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        observed += dut.io.out.bits.samples(0).peek().litValue.toInt
        outputEnded = dut.io.out.bits.frameEnd.peekBoolean()
      }
      dut.clock.step()
      if (inputFire) {
        inputIndex += 1
        holding = false
      }
      cycles += 1
    }
    assert(cycles < 200000)
    assert(inputIndex == fixture.file.size)
    assert(outputEnded)
    dut.io.in.valid.poke(false.B)

    cycles = 0
    while (!dut.io.result.valid.peekBoolean() && cycles < 10000) {
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 10000)
    dut.io.result.bits.status.expect(StreamStatus.Success)
    dut.io.result.bits.frameId.expect(fixture.frameId.U)
    dut.io.result.bits.inputItems.expect(fixture.file.size.U)
    dut.io.result.bits.outputItems(0).expect(fixture.samples.size.U)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    observed.toSeq
  }

  it should "decode exact raw, fixed, and Huffman fixtures under stalls" in {
    test(new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      inBytes = 1,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initialize(dut)
      Seq(rawFixture, fixedFixture, huffmanFixture).zipWithIndex.foreach {
        case (fixture, index) =>
          assert(run(dut, fixture, new Random(0x7220 + index)) ===
            fixture.samples)
      }
    }
  }

  it should "reject a command/header identity mismatch and recover" in {
    test(new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 64,
      maxCodeEntries = 64,
      maxCodeBits = 63,
      inBytes = 1,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initialize(dut)
      driveConfig(dut, fixedFixture, Some(fixedFixture.frameId + 1))
      var index = 0
      var cycles = 0
      while (!dut.io.result.valid.peekBoolean() && cycles < 10000) {
        dut.io.in.valid.poke((index < fixedFixture.file.size).B)
        dut.io.in.bits.data.poke(fixedFixture.file(index).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == fixedFixture.file.size - 1).B)
        dut.io.out.ready.poke(true.B)
        val fire = dut.io.in.ready.peekBoolean()
        dut.clock.step()
        if (fire) index += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(cycles < 10000)
      dut.io.result.bits.status.expect(StreamStatus.LengthMismatch)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      assert(run(dut, rawFixture, new Random(0x722f)) === rawFixture.samples)
    }
  }
}
