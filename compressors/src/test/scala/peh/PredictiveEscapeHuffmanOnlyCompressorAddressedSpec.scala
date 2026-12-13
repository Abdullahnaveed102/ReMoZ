/*
 * ReMoZ | peh | PredictiveEscapeHuffmanOnlyCompressorAddressedSpec
 *
 * - Emit forced-Huffman oracle bytes under stalls and reuse.
 * - Remain consumable by the existing strict addressed inverse.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact forced-Huffman bytes, reuse, strict inverse, and structural scope. */
class PredictiveEscapeHuffmanOnlyCompressorAddressedSpec
    extends AnyFlatSpec
    with ChiselScalatestTester
    with Matchers {

  private final case class Fixture(
      frameId: Int,
      samples: Seq[Int],
      errorBound: Int,
      restartInterval: Int,
      sideCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payload: Seq[Int]
  ) {
    val file: Seq[Int] =
      Seq('P', 'E', 'H', '1').map(_.toInt) ++
        Seq(2, 2, 1, 0) ++
        littleEndian(frameId, 2) ++ Seq(0, 0) ++
        littleEndian(samples.size, 4) ++
        littleEndian(errorBound, 4) ++
        littleEndian(restartInterval, 4) ++
        littleEndian(sideCount, 4) ++
        littleEndian(leafCount, 2) ++
        littleEndian(treeBytes, 2) ++
        littleEndian(entropyBits, 4) ++
        littleEndian(payload.size, 4) ++ payload
  }

  private final case class Result(
      frameId: Int,
      status: BigInt,
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt
  )

  private def littleEndian(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  // This escape-heavy frame would be raw in the adaptive compressor. The
  // independent software oracle's forced-Huffman bytes are intentionally
  // larger and prove that this top does not silently retain selection logic.
  private val escapeHeavy = Fixture(
    frameId = 0x91,
    samples = Seq(0, 65535, 0, 65535, 0),
    errorBound = 1,
    restartInterval = 5,
    sideCount = 5,
    leafCount = 1,
    treeBytes = 2,
    entropyBits = 5,
    payload = Seq(
      1, 0,                         // one-leaf preorder tree
      0,                            // five one-bit zero codes
      0, 0, 255, 255, 0, 0, 255, 255, 0, 0
    )
  )

  // The adaptive compressor selects fixed for this short ramp. Forcing
  // Huffman produces the same mapper semantics but a mode-2 PEH1 payload.
  private val fixedFriendly = Fixture(
    frameId = 0x92,
    samples = Seq(100, 103, 106, 109, 112),
    errorBound = 1,
    restartInterval = 5,
    sideCount = 1,
    leafCount = 2,
    treeBytes = 5,
    entropyBits = 5,
    payload = Seq(
      0, 1, 0, 1, 65,              // leaves 0 and 65
      120,                          // code stream 0,1,1,1,1 MSB-first
      100, 0                        // exact restart anchor
    )
  )

  private def initialize(
      dut: PredictiveEscapeHuffmanOnlyCompressorAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveConfig(
      dut: PredictiveEscapeHuffmanOnlyCompressorAddressed,
      fixture: Fixture): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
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
    var cycles = 0
    while (!dut.io.cfg.ready.peekBoolean() && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    cycles should be < 1000
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def compress(
      dut: PredictiveEscapeHuffmanOnlyCompressorAddressed,
      fixture: Fixture,
      random: Random): (Seq[Int], Result, Int) = {
    driveConfig(dut, fixture)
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

      val inputFire = dut.io.in.valid.peekBoolean() &&
        dut.io.in.ready.peekBoolean()
      val outputFire = dut.io.out.valid.peekBoolean() &&
        dut.io.out.ready.peekBoolean()
      if (outputFire) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        observed += dut.io.out.bits.data.peek().litValue.toInt
        outputEnded = dut.io.out.bits.frameEnd.peekBoolean()
      }
      if (!outputEnded && dut.io.result.valid.peekBoolean()) {
        fail("Huffman-only compressor terminated before the global frame end")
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
    outputEnded shouldBe true
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)

    var resultWait = 0
    while (!dut.io.result.valid.peekBoolean() && resultWait < 20000) {
      dut.clock.step()
      resultWait += 1
    }
    resultWait should be < 20000
    val result = Result(
      dut.io.result.bits.frameId.peek().litValue.toInt,
      dut.io.result.bits.status.peek().litValue,
      dut.io.result.bits.inputItems.peek().litValue,
      dut.io.result.bits.outputItems(0).peek().litValue,
      dut.io.result.bits.outputBytes(0).peek().litValue
    )
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.result.ready.poke(false.B)
    (observed.toSeq, result, cycles + resultWait)
  }

  behavior of "PredictiveEscapeHuffmanOnlyCompressorAddressed"

  it should "emit forced-Huffman oracle bytes under stalls and reuse" in {
    test(new PredictiveEscapeHuffmanOnlyCompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useExplicitBlockRam = false,
      mapperQuotientBitsPerCycle = 3,
      registerArtifactCodebookWrites = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initialize(dut)
      val sequence = Seq(
        escapeHeavy,
        fixedFriendly,
        escapeHeavy.copy(frameId = 0x93)
      )
      val random = new Random(0x686f6e6c)
      sequence.foreach { fixture =>
        val (bytes, result, _) = compress(dut, fixture, random)
        bytes shouldBe fixture.file
        bytes(4) shouldBe 2
        result.frameId shouldBe fixture.frameId
        result.status shouldBe StreamStatus.Success.litValue
        result.inputItems shouldBe fixture.samples.size
        result.outputItems shouldBe fixture.file.size
        result.outputBytes shouldBe fixture.file.size
      }
    }
  }

  it should "remain consumable by the existing strict addressed inverse" in {
    test(new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      inBytes = 1,
      useExplicitBlockRam = false
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      dut.clock.step()

      val random = new Random(0x696e7632)
      Seq(escapeHeavy, fixedFriendly).foreach { fixture =>
        dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
        dut.io.cfg.bits.frameId.poke(fixture.frameId.U)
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
        cycles should be < 1000
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val restored = ArrayBuffer.empty[Int]
        var inputIndex = 0
        var inputHolding = false
        var outputEnded = false
        cycles = 0
        while (!outputEnded && cycles < 200000) {
          if (!inputHolding && inputIndex < fixture.file.size &&
              random.nextInt(3) != 0) inputHolding = true
          dut.io.in.valid.poke(inputHolding.B)
          dut.io.in.bits.data.poke(
            fixture.file(math.min(inputIndex, fixture.file.size - 1)).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == fixture.file.size).B)
          dut.io.out.ready.poke((random.nextInt(4) != 0).B)

          val inputFire = dut.io.in.valid.peekBoolean() &&
            dut.io.in.ready.peekBoolean()
          val outputFire = dut.io.out.valid.peekBoolean() &&
            dut.io.out.ready.peekBoolean()
          if (outputFire) {
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect(restored.isEmpty.B)
            restored += dut.io.out.bits.samples(0).peek().litValue.toInt
            outputEnded = dut.io.out.bits.frameEnd.peekBoolean()
          }
          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            inputHolding = false
          }
          cycles += 1
        }
        cycles should be < 200000
        restored.toSeq shouldBe fixture.samples
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        while (!dut.io.result.valid.peekBoolean() && cycles < 220000) {
          dut.clock.step()
          cycles += 1
        }
        cycles should be < 220000
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.ready.poke(true.B)
        dut.clock.step()
        dut.io.result.ready.poke(false.B)
      }
    }
  }

  it should "omit adaptive raw fixed and selector implementations" in {
    val rtl = (new ChiselStage).emitVerilog(
      new PredictiveEscapeHuffmanOnlyCompressorAddressed(
        sampleBits = 16,
        signedData = false,
        maxFrameSamples = 16,
        maxCodeEntries = 16,
        maxCodeBits = 15,
        outBytes = 1,
        useExplicitBlockRam = false
      ),
      Array(
        "--target-dir",
        "target/peh_huffman_only_structural_elaboration"
      )
    )

    rtl should include("module PredictiveEscapeHuffmanOnlyCompressorAddressed")
    rtl should include("module PredictiveEscapeHuffmanArtifactScheduler")
    rtl should include("module PredictiveEscapeHuffmanPayloadAssemblerAddressed")
    rtl should not include "module PredictiveEscapeRawFrameStoreAddressed"
    rtl should not include "module PredictiveEscapeRawPayloadSerializerAddressed"
    rtl should not include "module PredictiveEscapeFixedPayloadSerializerAddressed"
    rtl should not include "module PredictiveEscapeCandidateSelectorAddressed"
  }
}
