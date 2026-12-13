/*
 * ReMoZ | peh | PredictiveEscapeHuffmanCodecSpec
 *
 * - Select and emit byte-exact raw, fixed, and Huffman files.
 * - Preserve all byte-exact modes with the iterative mapper.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Byte-exact selection, inverse semantics, stalls, rejection, and recovery. */
class PredictiveEscapeHuffmanCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete PEH1 codec pair"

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

  private final case class Result(
      frameId: Int,
      status: BigInt,
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt)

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
  )

  private val fixedFixture = Fixture(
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
  )

  private val huffmanFixture = Fixture(
    frameId = 0x73,
    mode = 2,
    samples = Seq.fill(16)(100),
    errorBound = 1,
    restartInterval = 16,
    sideCount = 1,
    leafCount = 2,
    treeBytes = 5,
    entropyBits = 16,
    // Preorder internal/leaf tags, symbols 0 and 64, then MSB-first codes.
    payload = Seq(0, 1, 0, 1, 64, 0x7f, 0xff, 100, 0)
  )

  private val fixtures = Seq(rawFixture, fixedFixture, huffmanFixture)

  private def initializeCompressor(
      dut: PredictiveEscapeHuffmanCompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveCompressorConfig(
      dut: PredictiveEscapeHuffmanCompressor,
      fixture: Fixture
  ): Unit = {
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
    assert(cycles < 1000)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def takeCompressorResult(
      dut: PredictiveEscapeHuffmanCompressor
  ): Result = {
    var cycles = 0
    while (!dut.io.result.valid.peekBoolean() && cycles < 20000) {
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000)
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
    result
  }

  private def compress(
      dut: PredictiveEscapeHuffmanCompressor,
      fixture: Fixture,
      random: Random
  ): (Seq[Int], Result) = {
    driveCompressorConfig(dut, fixture)
    val observed = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var inputHolding = false
    var outputEnded = false
    var cycles = 0
    while (!outputEnded && cycles < 100000) {
      if (!inputHolding && inputIndex < fixture.samples.size &&
          random.nextInt(3) != 0) inputHolding = true
      dut.io.in.valid.poke(inputHolding.B)
      dut.io.in.bits.samples(0).poke(
        fixture.samples(math.min(inputIndex, fixture.samples.size - 1)).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
      dut.io.in.bits.frameEnd.poke(
        (inputIndex == fixture.samples.size - 1).B)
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
        val status = dut.io.result.bits.status.peek().litValue
        val outputBytes = dut.io.result.bits.outputBytes(0).peek().litValue
        fail(s"compressor terminated with status $status after " +
          s"$outputBytes bytes without a global frame end")
      }
      dut.clock.step()
      if (inputFire) {
        inputIndex += 1
        inputHolding = false
      }
      cycles += 1
    }
    assert(cycles < 100000)
    assert(inputIndex == fixture.samples.size)
    assert(outputEnded)
    dut.io.in.valid.poke(false.B)
    val result = takeCompressorResult(dut)
    (observed.toSeq, result)
  }

  private def initializeDecompressor(
      dut: PredictiveEscapeHuffmanDecompressor
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
  }

  private def driveDecompressorConfig(
      dut: PredictiveEscapeHuffmanDecompressor,
      frameId: Int,
      inputBytes: Int,
      sourceSamples: Int
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(inputBytes.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(sourceSamples.U)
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

  private def takeDecompressorResult(
      dut: PredictiveEscapeHuffmanDecompressor
  ): Result = {
    var cycles = 0
    while (!dut.io.result.valid.peekBoolean() && cycles < 20000) {
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000)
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
    result
  }

  private def decompress(
      dut: PredictiveEscapeHuffmanDecompressor,
      fixture: Fixture,
      bytes: Seq[Int],
      random: Random
  ): (Seq[Int], Result) = {
    driveDecompressorConfig(
      dut, fixture.frameId, bytes.size, fixture.samples.size)
    val observed = ArrayBuffer.empty[Int]
    var inputIndex = 0
    var inputHolding = false
    var outputEnded = false
    var cycles = 0
    while (!outputEnded && cycles < 100000) {
      if (!inputHolding && inputIndex < bytes.size &&
          random.nextInt(3) != 0) inputHolding = true
      dut.io.in.valid.poke(inputHolding.B)
      dut.io.in.bits.data.poke(
        bytes(math.min(inputIndex, bytes.size - 1)).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
      dut.io.in.bits.frameEnd.poke((inputIndex == bytes.size - 1).B)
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
        inputHolding = false
      }
      cycles += 1
    }
    assert(cycles < 100000)
    assert(inputIndex == bytes.size)
    assert(outputEnded)
    dut.io.in.valid.poke(false.B)
    val result = takeDecompressorResult(dut)
    (observed.toSeq, result)
  }

  it should "select and emit byte-exact raw, fixed, and Huffman files" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x70656831)
      fixtures.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          s"mode ${fixture.mode}: ${observed.mkString(",")} != " +
            fixture.file.mkString(","))
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "preserve all byte-exact modes with the iterative mapper" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useIterativeMapper = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x69706568)
      fixtures.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          s"iterative mode ${fixture.mode}: ${observed.mkString(",")} != " +
            fixture.file.mkString(","))
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "preserve all byte-exact modes with the addressed production path" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x61647031)
      fixtures.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          s"addressed mode ${fixture.mode}: ${observed.mkString(",")} != " +
            fixture.file.mkString(","))
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "preserve all byte-exact modes with addressed frame replay" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedHuffmanFrameReader = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x61646631)
      fixtures.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          s"addressed-frame mode ${fixture.mode}: " +
            s"${observed.mkString(",")} != ${fixture.file.mkString(",")}")
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "preserve all byte-exact modes with addressed analysis and replay" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x616e6131)
      fixtures.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          s"addressed-analysis mode ${fixture.mode}: " +
            s"${observed.mkString(",")} != ${fixture.file.mkString(",")}")
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "preserve all modes and fixed-path reuse with scheduled storage" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true,
      useScheduledFixedPayload = true,
      useExplicitFixedPayloadBlockRam = true,
      trustInternalFormatBoundaries = true,
      useRegisteredChildErrorBoundary = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val random = new Random(0x73636866)
      val sequence = fixtures ++ Seq(fixedFixture.copy(frameId = 0x74))
      sequence.foreach { fixture =>
        val (observed, result) = compress(dut, fixture, random)
        assert(observed == fixture.file,
          "scheduled-fixed mode " + fixture.mode + ": " +
            observed.mkString(",") + " != " + fixture.file.mkString(","))
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.samples.size)
        assert(result.outputItems == fixture.file.size)
        assert(result.outputBytes == fixture.file.size)
      }
    }
  }

  it should "select Huffman at the exact two-entry bound" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 2,
      maxCodeBits = 2,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true,
      useScheduledFixedPayload = true,
      useExplicitFixedPayloadBlockRam = true,
      trustInternalFormatBoundaries = true,
      useRegisteredChildErrorBoundary = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      val fixture = huffmanFixture.copy(frameId = 0x75)
      val (observed, result) =
        compress(dut, fixture, new Random(0x74776f65))
      assert(observed == fixture.file)
      assert(result.frameId == fixture.frameId)
      assert(result.status == StreamStatus.Success.litValue)
      assert(result.inputItems == fixture.samples.size)
      assert(result.outputItems == fixture.file.size)
      assert(result.outputBytes == fixture.file.size)
    }
  }

  it should "propagate a registered analyzer capacity error and recover" in {
    test(new PredictiveEscapeHuffmanCompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 2,
      maxCodeBits = 1,
      outBytes = 1,
      useIterativeMapper = true,
      useAddressedPrefixEncoder = true,
      useAddressedEntropyAnalyzer = true,
      useExplicitEntropyFrameBlockRam = true,
      useAddressedHuffmanFrameReader = true,
      useExplicitHuffmanFrameBlockRam = true,
      useScheduledFixedPayload = true,
      useExplicitFixedPayloadBlockRam = true,
      trustInternalFormatBoundaries = true,
      useRegisteredChildErrorBoundary = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      dut.io.out.ready.poke(true.B)

      // E = 1 maps these samples to three distinct dense symbols
      // [0, 65, 66], overflowing the deliberately two-entry histogram.
      val overflowFixture = fixedFixture.copy(
        frameId = 0x75,
        samples = Seq(100, 103, 109),
        restartInterval = 3,
        payload = pack7(Seq(0, 65, 66)) ++ le(100, 2)
      )
      driveCompressorConfig(dut, overflowFixture)

      for ((sample, index) <- overflowFixture.samples.zipWithIndex) {
        dut.io.in.bits.samples(0).poke(sample.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (index == overflowFixture.samples.size - 1).B)
        dut.io.in.valid.poke(true.B)

        var cycles = 0
        while (!dut.io.in.ready.peekBoolean() && cycles < 20000) {
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 20000)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      var cycles = 0
      while (!dut.io.result.valid.peekBoolean() && cycles < 20000) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      dut.io.out.valid.expect(false.B)
      dut.io.result.bits.frameId.expect(overflowFixture.frameId.U)
      dut.io.result.bits.status.expect(StreamStatus.CapacityExceeded)
      dut.io.result.bits.inputItems.expect(overflowFixture.samples.size.U)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.result.bits.outputBytes(0).expect(0.U)
      dut.io.result.bits.blockCount.expect(0.U)

      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      // Reuse the analyzer at its exact two-entry capacity, then traverse the
      // Huffman path to prove that the registered abort fully resets children.
      val recoveryFixture = huffmanFixture.copy(frameId = 0x76)
      val (observed, result) =
        compress(dut, recoveryFixture, new Random(0x72656376))
      assert(observed == recoveryFixture.file)
      assert(result.frameId == recoveryFixture.frameId)
      assert(result.status == StreamStatus.Success.litValue)
      assert(result.inputItems == recoveryFixture.samples.size)
      assert(result.outputItems == recoveryFixture.file.size)
      assert(result.outputBytes == recoveryFixture.file.size)
    }
  }

  it should "decode all modes through the selected addressed boundary under stalls" in {
    test(new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      inBytes = 1,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true,
      usePipelinedReconstructor = true,
      useRegisteredChildErrorBoundary = true,
      trustInternalFormatBoundaries = true,
      useScheduledFixedPayloadParser = true,
      useRegisteredPayloadBoundary = true,
      useRegisteredConfigBoundary = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeDecompressor(dut)
      val random = new Random(0x696e7631)
      fixtures.foreach { fixture =>
        val (observed, result) =
          decompress(dut, fixture, fixture.file, random)
        assert(observed.size == fixture.samples.size)
        observed.zip(fixture.samples).foreach { case (actual, expected) =>
          assert(math.abs(actual - expected) <= fixture.errorBound)
        }
        if (fixture.mode == 0 || fixture.mode == 2)
          assert(observed == fixture.samples)
        assert(result.frameId == fixture.frameId)
        assert(result.status == StreamStatus.Success.litValue)
        assert(result.inputItems == fixture.file.size)
        assert(result.outputItems == fixture.samples.size)
      }
    }
  }

  it should "reject a malformed file and recover for the next valid frame" in {
    test(new PredictiveEscapeHuffmanDecompressor(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      inBytes = 1,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true,
      usePipelinedReconstructor = true,
      useRegisteredChildErrorBoundary = true,
      trustInternalFormatBoundaries = true,
      useScheduledFixedPayloadParser = true,
      useRegisteredPayloadBoundary = true,
      useRegisteredConfigBoundary = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initializeDecompressor(dut)
      val malformed = rawFixture.file.updated(0, 'X'.toInt)
      driveDecompressorConfig(
        dut, rawFixture.frameId, malformed.size, rawFixture.samples.size)
      var index = 0
      var cycles = 0
      while (!dut.io.result.valid.peekBoolean() && cycles < 20000) {
        dut.io.in.valid.poke((index < malformed.size).B)
        dut.io.in.bits.data.poke(
          malformed(math.min(index, malformed.size - 1)).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((index == 0).B)
        dut.io.in.bits.frameEnd.poke((index == malformed.size - 1).B)
        dut.io.out.ready.poke(true.B)
        val fire = dut.io.in.valid.peekBoolean() &&
          dut.io.in.ready.peekBoolean()
        dut.clock.step()
        if (fire) index += 1
        cycles += 1
      }
      assert(cycles < 20000)
      dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
      dut.io.in.valid.poke(false.B)
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      val (observed, result) = decompress(
        dut, rawFixture, rawFixture.file, new Random(0x72656331))
      assert(observed == rawFixture.samples)
      assert(result.status == StreamStatus.Success.litValue)
    }
  }
}
