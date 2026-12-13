/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameCompressorSpec
 *
 * - Emit the exact software-golden empty and raw frames.
 * - Continue after a nonfinal proof-fallback raw block with no candidate owner.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Complete-frame forward tests for the scalar-byte BOL1 controller.
  *
  * Payload literals are frozen outputs of the independent software format
  * oracle, not bytes produced by another RTL module. The tests deliberately
  * keep the inverse path out of the fixture construction so a shared hardware
  * defect cannot make a forward result appear correct.
  */
class Binary32OddLatticeFrameCompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeFrameCompressor"

  private final case class Config(
      frameId: Int,
      blockSize: Int,
      inputItemCount: BigInt,
      sourceItemCount: BigInt,
      errorBoundBits: BigInt = BigInt("3f800000", 16),
      inputCountKnown: Boolean = true,
      sourceCountKnown: Boolean = true,
      contractVersion: Int = ProtocolVersion.current,
      elementBits: Int = 32,
      signedData: Boolean = false,
      flags: Int = 0
  )

  private final case class InputSample(
      bits: BigInt,
      nSamples: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  private final case class OutputByte(
      value: Int,
      nBytes: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  private final case class Result(
      frameId: Int,
      status: BigInt,
      sourceId: Int,
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt,
      blockCount: BigInt
  )

  private final case class Run(
      acceptedInputBeats: Int,
      acceptedInputItems: BigInt,
      outputs: Vector[OutputByte],
      result: Result,
      sawInputBackpressure: Boolean,
      sawOutputBackpressure: Boolean,
      sawResultBackpressure: Boolean
  )

  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val One = BigInt("3f800000", 16)
  private val PositiveZero = BigInt(0)
  private val NegativeZero = BigInt("80000000", 16)
  private val PositiveInfinity = BigInt("7f800000", 16)
  private val QuietNaN = BigInt("7fc00001", 16)

  // All source words bypass numeric arithmetic, so the exact raw record wins.
  private val RawWords = Vector(
    PositiveZero, NegativeZero, PositiveInfinity, QuietNaN)
  private val RawPayload = Vector(
    0x00, 0x04,
    0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x80,
    0x00, 0x00, 0x80, 0x7f,
    0x01, 0x00, 0xc0, 0x7f
  )
  private val SingleOneRawPayload = Vector(
    0x00, 0x01,
    0x00, 0x00, 0x80, 0x3f
  )

  // Frozen by the independent oracle with E=1e-3. Exact post-rounding proof
  // fails for the first block, so it falls back to raw without a candidate
  // owner; the following three constants form a numeric block.
  private val ProofFallbackWords = Vector(
    BigInt("c14e15b5", 16),
    BigInt("c38a7ae2", 16),
    BigInt("c3e470a3", 16))
  private val ProofFallbackRawPayload = Vector(0x00, 0x03) ++
    ProofFallbackWords.flatMap(word => little(word, 4))
  private val ThreeOnesNumericPayload = Vector(
    0x01, 0x03, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00)

  // Eight copies of 1.0 select the 13-byte zero-width numeric record.
  private val NumericWords = Vector.fill(8)(One)
  private val NumericPayload = Vector(
    0x01, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )

  // Position one bypasses through the exact qNaN side word.
  private val MixedWords = Vector(One, QuietNaN) ++ Vector.fill(6)(One)
  private val MixedPayload = Vector(
    0x02, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x02,
    0x01, 0x00, 0xc0, 0x7f
  )

  private def little(value: BigInt, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((value >> (8 * index)) & 0xff).toInt)

  private def header(config: Config): Vector[Int] =
    Vector('B'.toInt, 'O'.toInt, 'L'.toInt, '1'.toInt, 32,
      config.blockSize, 0, 0) ++
      little(config.errorBoundBits, 4) ++
      little(config.sourceItemCount, 8)

  private def normalInput(words: Vector[BigInt]): Vector[InputSample] =
    words.indices.map { index =>
      InputSample(
        words(index),
        nSamples = 1,
        frameStart = index == 0,
        frameEnd = index + 1 == words.size)
    }.toVector

  private def pokeConfig(
      dut: Binary32OddLatticeFrameCompressor,
      config: Config
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(config.contractVersion.U)
    dut.io.cfg.bits.frame.frameId.poke(config.frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(config.inputCountKnown.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(config.inputItemCount.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(config.sourceCountKnown.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(config.sourceItemCount.U)
    dut.io.cfg.bits.frame.elementBits.poke(config.elementBits.U)
    dut.io.cfg.bits.frame.signedData.poke(config.signedData.B)
    dut.io.cfg.bits.frame.flags.poke(config.flags.U)
    dut.io.cfg.bits.blockSize.poke(config.blockSize.U)
    dut.io.cfg.bits.errorBoundBits.poke(config.errorBoundBits.U(32.W))
  }

  private def expectConfig(
      dut: Binary32OddLatticeFrameCompressor,
      config: Config
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.expect(config.contractVersion.U)
    dut.io.cfg.bits.frame.frameId.expect(config.frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.expect(config.inputCountKnown.B)
    dut.io.cfg.bits.frame.inputItemCount.expect(config.inputItemCount.U)
    dut.io.cfg.bits.frame.sourceCountKnown.expect(config.sourceCountKnown.B)
    dut.io.cfg.bits.frame.sourceItemCount.expect(config.sourceItemCount.U)
    dut.io.cfg.bits.frame.elementBits.expect(config.elementBits.U)
    dut.io.cfg.bits.frame.signedData.expect(config.signedData.B)
    dut.io.cfg.bits.frame.flags.expect(config.flags.U)
    dut.io.cfg.bits.blockSize.expect(config.blockSize.U)
    dut.io.cfg.bits.errorBoundBits.expect(config.errorBoundBits.U(32.W))
  }

  private def pokeInput(
      dut: Binary32OddLatticeFrameCompressor,
      token: InputSample
  ): Unit = {
    dut.io.in.bits.samples(0).poke(token.bits.U(32.W))
    dut.io.in.bits.nSamples.poke(token.nSamples.U)
    dut.io.in.bits.frameStart.poke(token.frameStart.B)
    dut.io.in.bits.frameEnd.poke(token.frameEnd.B)
  }

  private def expectInput(
      dut: Binary32OddLatticeFrameCompressor,
      token: InputSample
  ): Unit = {
    dut.io.in.bits.samples(0).expect(token.bits.U(32.W))
    dut.io.in.bits.nSamples.expect(token.nSamples.U)
    dut.io.in.bits.frameStart.expect(token.frameStart.B)
    dut.io.in.bits.frameEnd.expect(token.frameEnd.B)
  }

  private def snapshotOutput(
      dut: Binary32OddLatticeFrameCompressor
  ): OutputByte = OutputByte(
    dut.io.out.bits.data.peek().litValue.toInt,
    dut.io.out.bits.nBytes.peek().litValue.toInt,
    dut.io.out.bits.frameStart.peek().litToBoolean,
    dut.io.out.bits.frameEnd.peek().litToBoolean)

  private def snapshotResult(
      dut: Binary32OddLatticeFrameCompressor
  ): Result = Result(
    dut.io.result.bits.frameId.peek().litValue.toInt,
    dut.io.result.bits.status.peek().litValue,
    dut.io.result.bits.sourceId.peek().litValue.toInt,
    dut.io.result.bits.inputItems.peek().litValue,
    dut.io.result.bits.outputItems(0).peek().litValue,
    dut.io.result.bits.outputBytes(0).peek().litValue,
    dut.io.result.bits.blockCount.peek().litValue)

  private def initialize(dut: Binary32OddLatticeFrameCompressor): Unit = {
    pokeConfig(dut, Config(0, 1, 0, 0))
    dut.io.cfg.valid.poke(false.B)
    pokeInput(dut, InputSample(0, 1, frameStart = false, frameEnd = false))
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
    dut.io.cfg.ready.expect(true.B)
  }

  private def offerConfig(
      dut: Binary32OddLatticeFrameCompressor,
      config: Config,
      producerDelay: Int = 0
  ): Unit = {
    pokeConfig(dut, config)
    dut.io.cfg.valid.poke(false.B)
    for (_ <- 0 until producerDelay) {
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
    }

    dut.io.cfg.valid.poke(true.B)
    var wait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && wait < 64) {
      expectConfig(dut, config)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 64, "frame compressor did not accept its command")
    expectConfig(dut, config)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  /** Runs one already accepted command with concurrent randomized channels. */
  private def runAccepted(
      dut: Binary32OddLatticeFrameCompressor,
      input: Vector[InputSample],
      randomSeed: Option[Long],
      resultStallCycles: Int
  ): Run = {
    val random = new Random(randomSeed.getOrElse(0L))
    val randomized = randomSeed.nonEmpty
    val outputs = ArrayBuffer.empty[OutputByte]
    var result: Option[Result] = None
    var inputIndex = 0
    var acceptedInputBeats = 0
    var acceptedInputItems = BigInt(0)
    var holdingInput = false
    var heldInput: Option[InputSample] = None
    var heldOutput: Option[OutputByte] = None
    var heldResult: Option[Result] = None
    var sawInputBackpressure = false
    var sawOutputBackpressure = false
    var sawResultBackpressure = false
    var resultValidCycles = 0
    var cycles = 0

    dut.io.cfg.valid.poke(false.B)
    while (result.isEmpty && cycles < 1500000) {
      if (!holdingInput && inputIndex < input.size &&
          (!randomized || random.nextInt(4) != 0)) {
        holdingInput = true
      }
      if (holdingInput) pokeInput(dut, input(inputIndex))
      dut.io.in.valid.poke(holdingInput.B)
      heldInput.foreach(expectInput(dut, _))

      val outputValid = dut.io.out.valid.peek().litToBoolean
      val observedOutput =
        if (outputValid) Some(snapshotOutput(dut)) else None
      heldOutput.foreach { expected =>
        assert(outputValid, "output valid dropped under backpressure")
        assert(observedOutput.contains(expected),
          "output byte or frame markers changed under backpressure")
      }
      val outputReady = if (!outputValid) {
        if (randomized) random.nextBoolean() else true
      } else if (!sawOutputBackpressure) {
        false
      } else if (randomized) {
        random.nextInt(4) != 0
      } else true
      dut.io.out.ready.poke(outputReady.B)

      val resultValid = dut.io.result.valid.peek().litToBoolean
      val observedResult =
        if (resultValid) Some(snapshotResult(dut)) else None
      heldResult.foreach { expected =>
        assert(resultValid, "result valid dropped under backpressure")
        assert(observedResult.contains(expected),
          "terminal result changed under backpressure")
      }
      if (resultValid) resultValidCycles += 1
      val resultReady = resultValid &&
        resultValidCycles > resultStallCycles &&
        (!randomized || resultValidCycles >= resultStallCycles + 5 ||
          random.nextBoolean())
      dut.io.result.ready.poke(resultReady.B)

      val inputReady = dut.io.in.ready.peek().litToBoolean
      val inputFire = holdingInput && inputReady
      val outputFire = outputValid && outputReady
      val resultFire = resultValid && resultReady

      if (holdingInput && !inputReady) {
        sawInputBackpressure = true
        heldInput = Some(input(inputIndex))
      } else heldInput = None

      if (outputValid && !outputReady) {
        sawOutputBackpressure = true
        heldOutput = observedOutput
      } else heldOutput = None

      if (resultValid && !resultReady) {
        sawResultBackpressure = true
        heldResult = observedResult
      } else heldResult = None

      if (inputFire) {
        acceptedInputBeats += 1
        acceptedInputItems += input(inputIndex).nSamples
        inputIndex += 1
        holdingInput = false
      }
      if (outputFire) outputs += observedOutput.get
      if (resultFire) result = observedResult

      dut.clock.step()
      cycles += 1
    }

    assert(cycles < 1500000,
      "frame compressor did not publish a terminal result")
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    Run(
      acceptedInputBeats,
      acceptedInputItems,
      outputs.toVector,
      result.get,
      sawInputBackpressure,
      sawOutputBackpressure,
      sawResultBackpressure)
  }

  private def run(
      dut: Binary32OddLatticeFrameCompressor,
      config: Config,
      input: Vector[InputSample],
      randomSeed: Option[Long] = None,
      resultStallCycles: Int = 2,
      configProducerDelay: Int = 0
  ): Run = {
    offerConfig(dut, config, configProducerDelay)
    runAccepted(dut, input, randomSeed, resultStallCycles)
  }

  private def expectResult(
      seen: Result,
      config: Config,
      status: StreamStatus.Type,
      inputItems: BigInt,
      outputBytes: BigInt,
      blocks: BigInt
  ): Unit = {
    assert(seen.frameId == config.frameId)
    assert(seen.status == status.litValue)
    assert(seen.sourceId == 740)
    assert(seen.inputItems == inputItems)
    assert(seen.outputItems == outputBytes)
    assert(seen.outputBytes == outputBytes)
    assert(seen.blockCount == blocks)
  }

  private def expectOutputFrame(
      seen: Vector[OutputByte],
      expectedBytes: Vector[Int],
      complete: Boolean
  ): Unit = {
    assert(seen.map(_.value) == expectedBytes)
    seen.zipWithIndex.foreach { case (byte, index) =>
      assert(byte.nBytes == 1)
      assert(byte.frameStart == (index == 0))
      assert(byte.frameEnd ==
        (complete && index + 1 == expectedBytes.size))
    }
  }

  it should "emit the exact software-golden empty and raw frames" in {
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)

      val empty = Config(0x101, 8, 0, 0)
      val emptySeen = run(
        dut, empty, Vector.empty,
        randomSeed = Some(0x424f4c31L),
        resultStallCycles = 4,
        configProducerDelay = 3)
      expectOutputFrame(emptySeen.outputs, header(empty), complete = true)
      expectResult(emptySeen.result, empty, StreamStatus.Success,
        inputItems = 0, outputBytes = 20, blocks = 0)
      assert(emptySeen.acceptedInputBeats == 0)
      assert(emptySeen.sawOutputBackpressure)
      assert(emptySeen.sawResultBackpressure)

      val raw = Config(0x102, 8, RawWords.size, RawWords.size)
      val rawSeen = run(
        dut, raw, normalInput(RawWords),
        randomSeed = Some(0x52415731L),
        resultStallCycles = 5,
        configProducerDelay = 2)
      expectOutputFrame(
        rawSeen.outputs, header(raw) ++ RawPayload, complete = true)
      expectResult(rawSeen.result, raw, StreamStatus.Success,
        inputItems = RawWords.size,
        outputBytes = 20 + RawPayload.size,
        blocks = 1)
      assert(rawSeen.acceptedInputBeats == RawWords.size)
      assert(rawSeen.acceptedInputItems == RawWords.size)
      assert(rawSeen.sawInputBackpressure)
      assert(rawSeen.sawOutputBackpressure)
      assert(rawSeen.sawResultBackpressure)
    }
  }

  it should "continue after a nonfinal proof-fallback raw block with no candidate owner" in {
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val words = ProofFallbackWords ++ Vector.fill(3)(One)
      val config = Config(
        frameId = 0x103,
        blockSize = 3,
        inputItemCount = words.size,
        sourceItemCount = words.size,
        errorBoundBits = BigInt("3a83126f", 16))
      val seen = run(
        dut, config, normalInput(words),
        randomSeed = Some(0x50524642L),
        resultStallCycles = 4,
        configProducerDelay = 2)

      val expected =
        header(config) ++ ProofFallbackRawPayload ++ ThreeOnesNumericPayload
      expectOutputFrame(seen.outputs, expected, complete = true)
      expectResult(seen.result, config, StreamStatus.Success,
        inputItems = words.size,
        outputBytes = expected.size,
        blocks = 2)
      assert(seen.acceptedInputBeats == words.size)
      assert(seen.acceptedInputItems == words.size)
      assert(seen.outputs(header(config).size).value == 0x00)
      assert(seen.outputs(
        header(config).size + ProofFallbackRawPayload.size).value == 0x01)
    }
  }

  it should "emit exact numeric, mixed, and partial-final records across independent blocks" in {
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val words = NumericWords ++ MixedWords ++ Vector(One)
      val config = Config(0x201, 8, words.size, words.size)
      val seen = run(
        dut, config, normalInput(words),
        randomSeed = Some(0x4d554c54L),
        resultStallCycles = 6,
        configProducerDelay = 4)

      expectOutputFrame(
        seen.outputs,
        header(config) ++ NumericPayload ++ MixedPayload ++
          SingleOneRawPayload,
        complete = true)
      expectResult(seen.result, config, StreamStatus.Success,
        inputItems = words.size,
        outputBytes = 20 + NumericPayload.size + MixedPayload.size +
          SingleOneRawPayload.size,
        blocks = 3)
      assert(seen.acceptedInputBeats == words.size)
      assert(seen.acceptedInputItems == words.size)
      assert(seen.sawInputBackpressure)
      assert(seen.sawOutputBackpressure)
      assert(seen.sawResultBackpressure)
    }
  }

  it should "reject unsupported configurations without bytes and hold a queued command stably" in {
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val base = Config(0x300, 8, 0, 0)
      val invalid = Vector(
        base.copy(frameId = 0x301, contractVersion = ProtocolVersion.current + 1),
        base.copy(frameId = 0x302, inputCountKnown = false),
        base.copy(frameId = 0x303, sourceCountKnown = false),
        base.copy(frameId = 0x304, inputItemCount = 1),
        base.copy(frameId = 0x305, elementBits = 16),
        base.copy(frameId = 0x306, signedData = true),
        base.copy(frameId = 0x307, flags = 1),
        base.copy(frameId = 0x308, blockSize = 0),
        base.copy(frameId = 0x309, blockSize = 65),
        base.copy(frameId = 0x30a, errorBoundBits = 0),
        base.copy(frameId = 0x30b,
          errorBoundBits = BigInt("bf800000", 16)),
        Config(0x30c, 1, (BigInt(1) << 32) + 1,
          (BigInt(1) << 32) + 1),
        // FrameResult.blockCount cannot encode the required 2^32 blocks.
        Config(0x30f, 1, BigInt(1) << 32, BigInt(1) << 32)
      )

      invalid.foreach { config =>
        val seen = run(
          dut, config, Vector.empty,
          randomSeed = Some(config.frameId.toLong),
          resultStallCycles = 2,
          configProducerDelay = config.frameId & 1)
        assert(seen.outputs.isEmpty)
        assert(seen.acceptedInputBeats == 0)
        expectResult(seen.result, config, StreamStatus.UnsupportedConfig,
          inputItems = 0, outputBytes = 0, blocks = 0)
      }

      // Hold a valid recovery command against real cfg backpressure while the
      // preceding rejected result remains unaccepted. Both tokens must remain
      // exact until their respective handshakes.
      val rejected = base.copy(
        frameId = 0x30d,
        errorBoundBits = BigInt("7f800000", 16))
      val recovery = base.copy(frameId = 0x30e)
      offerConfig(dut, rejected)
      var wait = 0
      while (!dut.io.result.valid.peek().litToBoolean && wait < 16) {
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
        wait += 1
      }
      assert(wait < 16, "unsupported command did not publish its result")
      val rejectedResult = snapshotResult(dut)
      expectResult(rejectedResult, rejected, StreamStatus.UnsupportedConfig,
        inputItems = 0, outputBytes = 0, blocks = 0)

      pokeConfig(dut, recovery)
      dut.io.cfg.valid.poke(true.B)
      for (_ <- 0 until 4) {
        dut.io.cfg.ready.expect(false.B)
        expectConfig(dut, recovery)
        dut.io.result.valid.expect(true.B)
        assert(snapshotResult(dut) == rejectedResult,
          "rejected result changed while stalled")
        dut.clock.step()
      }
      dut.io.result.ready.poke(true.B)
      dut.io.cfg.ready.expect(false.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      wait = 0
      while (!dut.io.cfg.ready.peek().litToBoolean && wait < 16) {
        expectConfig(dut, recovery)
        dut.clock.step()
        wait += 1
      }
      assert(wait < 16, "queued recovery command did not become ready")
      expectConfig(dut, recovery)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val recoverySeen = runAccepted(
        dut, Vector.empty, Some(0x5245434fL), resultStallCycles = 3)
      expectOutputFrame(
        recoverySeen.outputs, header(recovery), complete = true)
      expectResult(recoverySeen.result, recovery, StreamStatus.Success,
        inputItems = 0, outputBytes = 20, blocks = 0)
    }
  }

  it should "account for malformed input exactly and recover back-to-back" in {
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)

      val wrongStart = Config(0x401, 8, 4, 4)
      val wrongStartSeen = run(
        dut,
        wrongStart,
        Vector(InputSample(One, 1, frameStart = false, frameEnd = false)),
        randomSeed = Some(0x401L),
        resultStallCycles = 3)
      expectOutputFrame(
        wrongStartSeen.outputs, header(wrongStart), complete = false)
      expectResult(wrongStartSeen.result, wrongStart,
        StreamStatus.ProtocolViolation,
        inputItems = 1, outputBytes = 20, blocks = 0)
      assert(wrongStartSeen.acceptedInputBeats == 1)
      assert(wrongStartSeen.acceptedInputItems == 1)

      val zeroLane = Config(0x402, 8, 1, 1)
      val zeroLaneSeen = run(
        dut,
        zeroLane,
        Vector(InputSample(One, 0, frameStart = true, frameEnd = true)),
        randomSeed = Some(0x402L),
        resultStallCycles = 2)
      expectOutputFrame(
        zeroLaneSeen.outputs, header(zeroLane), complete = false)
      expectResult(zeroLaneSeen.result, zeroLane,
        StreamStatus.ProtocolViolation,
        inputItems = 0, outputBytes = 20, blocks = 0)
      assert(zeroLaneSeen.acceptedInputBeats == 1)
      assert(zeroLaneSeen.acceptedInputItems == 0)

      val wrongCountEnd = Config(0x403, 8, 1, 1)
      val wrongCountSeen = run(
        dut,
        wrongCountEnd,
        Vector(InputSample(One, 1, frameStart = true, frameEnd = false)),
        randomSeed = Some(0x403L),
        resultStallCycles = 4)
      expectOutputFrame(
        wrongCountSeen.outputs, header(wrongCountEnd), complete = false)
      expectResult(wrongCountSeen.result, wrongCountEnd,
        StreamStatus.ProtocolViolation,
        inputItems = 1, outputBytes = 20, blocks = 0)

      val recovery = Config(0x404, 8, RawWords.size, RawWords.size)
      val recoverySeen = run(
        dut, recovery, normalInput(RawWords),
        randomSeed = Some(0x404L),
        resultStallCycles = 5)
      expectOutputFrame(
        recoverySeen.outputs,
        header(recovery) ++ RawPayload,
        complete = true)
      expectResult(recoverySeen.result, recovery, StreamStatus.Success,
        inputItems = RawWords.size,
        outputBytes = 20 + RawPayload.size,
        blocks = 1)
    }
  }
}
