/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameDecompressorSpec
 *
 * - Accept the exact empty BOL1 frame and hold its result under backpressure.
 * - Decode one software-golden raw block without changing stored bits.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * End-to-end frame-controller tests for the scalar-byte BOL1 inverse.
  *
  * The raw, numeric, and mixed block literals are software-valid golden bytes
  * independently decoded by
  * `evaluation/scripts/binary32_odd_lattice_block_format.py`. No forward RTL
  * participates in fixture construction or expected reconstruction.
  */
class Binary32OddLatticeFrameDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeFrameDecompressor"

  private final case class Command(
      frameId: Int,
      inputCountKnown: Boolean,
      inputItemCount: BigInt,
      sourceCountKnown: Boolean,
      sourceItemCount: BigInt,
      contractVersion: Int = ProtocolVersion.current,
      elementBits: Int = 32,
      signedData: Boolean = false,
      flags: Int = 0
  )

  private final case class InputByte(
      value: Int,
      nBytes: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  private final case class OutputSample(
      bits: BigInt,
      nSamples: Int,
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
      acceptedInputBytes: Int,
      outputs: Vector[OutputSample],
      result: Result,
      sawInputBackpressure: Boolean,
      sawOutputBackpressure: Boolean,
      sawResultBackpressure: Boolean
  )

  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val One = BigInt("3f800000", 16)
  private val NegativeZero = BigInt("80000000", 16)
  private val QuietNaN = BigInt("7fc00001", 16)

  // mode=0, N=4, then +0, -0, 1.0, qNaN as u32 little-endian.
  private val RawPayload = Vector(
    0x00, 0x04,
    0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x80,
    0x00, 0x00, 0x80, 0x3f,
    0x01, 0x00, 0xc0, 0x7f
  )
  private val RawWords = Vector(BigInt(0), NegativeZero, One, QuietNaN)
  private val SingleOneRawPayload = Vector(
    0x00, 0x01,
    0x00, 0x00, 0x80, 0x3f
  )

  // mode=1, N=8, width=0, scale=0, base=1; there is no code payload.
  private val NumericPayload = Vector(
    0x01, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )
  private val NumericWords = Vector.fill(8)(One)

  // mode=2; bitmap 0x02 bypasses position one, whose exact side word is qNaN.
  private val MixedPayload = Vector(
    0x02, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x02,
    0x01, 0x00, 0xc0, 0x7f
  )
  private val MixedWords = Vector(One, QuietNaN) ++ Vector.fill(6)(One)

  private def little(value: BigInt, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((value >> (8 * index)) & 0xff).toInt)

  private def header(
      blockSize: Int,
      sourceItemCount: BigInt,
      errorBoundBits: BigInt = ErrorBoundOne
  ): Vector[Int] =
    Vector('B'.toInt, 'O'.toInt, 'L'.toInt, '1'.toInt, 32,
      blockSize, 0, 0) ++
      little(errorBoundBits, 4) ++ little(sourceItemCount, 8)

  private def normalInput(bytes: Vector[Int]): Vector[InputByte] =
    bytes.indices.map { index =>
      InputByte(
        bytes(index),
        nBytes = 1,
        frameStart = index == 0,
        frameEnd = index + 1 == bytes.size
      )
    }.toVector

  private def initialize(dut: Binary32OddLatticeFrameDecompressor): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.data.poke(0.U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    dut.clock.step()
  }

  private def pokeCommand(
      dut: Binary32OddLatticeFrameDecompressor,
      command: Command
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(command.contractVersion.U)
    dut.io.cfg.bits.frameId.poke(command.frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(command.inputCountKnown.B)
    dut.io.cfg.bits.inputItemCount.poke(command.inputItemCount.U)
    dut.io.cfg.bits.sourceCountKnown.poke(command.sourceCountKnown.B)
    dut.io.cfg.bits.sourceItemCount.poke(command.sourceItemCount.U)
    dut.io.cfg.bits.elementBits.poke(command.elementBits.U)
    dut.io.cfg.bits.signedData.poke(command.signedData.B)
    dut.io.cfg.bits.flags.poke(command.flags.U)
  }

  private def offerCommand(
      dut: Binary32OddLatticeFrameDecompressor,
      command: Command,
      producerDelay: Int = 0
  ): Unit = {
    pokeCommand(dut, command)
    dut.io.cfg.valid.poke(false.B)
    for (_ <- 0 until producerDelay) dut.clock.step()

    dut.io.cfg.valid.poke(true.B)
    var wait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && wait < 32) {
      pokeCommand(dut, command)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 32, "frame inverse did not accept the next command")
    pokeCommand(dut, command)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def snapshotOutput(
      dut: Binary32OddLatticeFrameDecompressor
  ): OutputSample = OutputSample(
    dut.io.out.bits.samples(0).peek().litValue,
    dut.io.out.bits.nSamples.peek().litValue.toInt,
    dut.io.out.bits.frameStart.peek().litToBoolean,
    dut.io.out.bits.frameEnd.peek().litToBoolean
  )

  private def snapshotResult(
      dut: Binary32OddLatticeFrameDecompressor
  ): Result = Result(
    dut.io.result.bits.frameId.peek().litValue.toInt,
    dut.io.result.bits.status.peek().litValue,
    dut.io.result.bits.sourceId.peek().litValue.toInt,
    dut.io.result.bits.inputItems.peek().litValue,
    dut.io.result.bits.outputItems(0).peek().litValue,
    dut.io.result.bits.outputBytes(0).peek().litValue,
    dut.io.result.bits.blockCount.peek().litValue
  )

  /** Drives input and consumes both output channels concurrently. */
  private def run(
      dut: Binary32OddLatticeFrameDecompressor,
      command: Command,
      input: Vector[InputByte],
      randomSeed: Option[Long] = None,
      resultStallCycles: Int = 2,
      producerDelay: Int = 0
  ): Run = {
    offerCommand(dut, command, producerDelay)
    val random = new Random(randomSeed.getOrElse(0L))
    val randomized = randomSeed.nonEmpty
    val outputs = ArrayBuffer.empty[OutputSample]
    var result: Option[Result] = None
    var inputIndex = 0
    var holdingInput = false
    var acceptedInput = 0
    var heldOutput: Option[OutputSample] = None
    var heldResult: Option[Result] = None
    var outputHasStalled = false
    var resultValidCycles = 0
    var sawInputBackpressure = false
    var sawOutputBackpressure = false
    var sawResultBackpressure = false
    var cycles = 0

    while (result.isEmpty && cycles < 250000) {
      if (!holdingInput && inputIndex < input.size) {
        val start = !randomized || random.nextInt(4) != 0
        if (start) holdingInput = true
      }

      if (holdingInput) {
        val token = input(inputIndex)
        dut.io.in.bits.data.poke((token.value & 0xff).U)
        dut.io.in.bits.nBytes.poke(token.nBytes.U)
        dut.io.in.bits.frameStart.poke(token.frameStart.B)
        dut.io.in.bits.frameEnd.poke(token.frameEnd.B)
      }
      dut.io.in.valid.poke(holdingInput.B)

      val outputValid = dut.io.out.valid.peek().litToBoolean
      val observedOutput = if (outputValid) Some(snapshotOutput(dut)) else None
      heldOutput.foreach { expected =>
        assert(outputValid, "output valid dropped under backpressure")
        assert(observedOutput.contains(expected),
          "output payload or markers changed under backpressure")
      }
      val outputReady = if (!randomized) true
      else if (outputValid && !outputHasStalled) false
      else cycles % 9 == 8 || random.nextInt(3) != 0
      dut.io.out.ready.poke(outputReady.B)

      val resultValid = dut.io.result.valid.peek().litToBoolean
      val observedResult = if (resultValid) Some(snapshotResult(dut)) else None
      heldResult.foreach { expected =>
        assert(resultValid, "result valid dropped under backpressure")
        assert(observedResult.contains(expected),
          "terminal result changed under backpressure")
      }
      if (resultValid) resultValidCycles += 1
      val resultReady = resultValid &&
        resultValidCycles > resultStallCycles &&
        (!randomized || resultValidCycles >= resultStallCycles + 6 ||
          random.nextBoolean())
      dut.io.result.ready.poke(resultReady.B)

      val inputFire = holdingInput && dut.io.in.ready.peek().litToBoolean
      val outputFire = outputValid && outputReady
      val resultFire = resultValid && resultReady

      if (holdingInput && !inputFire) sawInputBackpressure = true
      if (outputValid && !outputReady) {
        sawOutputBackpressure = true
        outputHasStalled = true
        heldOutput = observedOutput
      } else {
        heldOutput = None
      }
      if (resultValid && !resultReady) {
        sawResultBackpressure = true
        heldResult = observedResult
      } else {
        heldResult = None
      }

      if (inputFire) {
        inputIndex += 1
        acceptedInput += 1
        holdingInput = false
      }
      if (outputFire) {
        outputs += observedOutput.get
        outputHasStalled = false
      }
      if (resultFire) result = observedResult

      dut.clock.step()
      cycles += 1
    }

    assert(cycles < 250000, "frame inverse did not publish a terminal result")
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.result.ready.poke(false.B)
    Run(
      acceptedInput,
      outputs.toVector,
      result.get,
      sawInputBackpressure,
      sawOutputBackpressure,
      sawResultBackpressure
    )
  }

  private def expectResult(
      seen: Result,
      command: Command,
      status: StreamStatus.Type,
      inputItems: BigInt,
      outputItems: BigInt,
      blocks: BigInt
  ): Unit = {
    assert(seen.frameId == command.frameId)
    assert(seen.status == status.litValue)
    assert(seen.sourceId == 741)
    assert(seen.inputItems == inputItems)
    assert(seen.outputItems == outputItems)
    assert(seen.outputBytes == 0)
    assert(seen.blockCount == blocks)
  }

  private def expectOutputFrame(
      seen: Vector[OutputSample],
      words: Vector[BigInt],
      complete: Boolean
  ): Unit = {
    assert(seen.map(_.bits) == words)
    seen.zipWithIndex.foreach { case (sample, index) =>
      assert(sample.nSamples == 1)
      assert(sample.frameStart == (index == 0))
      assert(sample.frameEnd ==
        (complete && index + 1 == words.size))
    }
  }

  private def sendInput(
      dut: Binary32OddLatticeFrameDecompressor,
      input: Vector[InputByte]
  ): Unit = input.foreach { token =>
    dut.io.in.bits.data.poke((token.value & 0xff).U)
    dut.io.in.bits.nBytes.poke(token.nBytes.U)
    dut.io.in.bits.frameStart.poke(token.frameStart.B)
    dut.io.in.bits.frameEnd.poke(token.frameEnd.B)
    dut.io.in.valid.poke(true.B)
    var wait = 0
    while (!dut.io.in.ready.peek().litToBoolean && wait < 250000) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 250000, "frame inverse did not accept an input byte")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  it should "accept the exact empty BOL1 frame and hold its result under backpressure" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val bytes = header(blockSize = 8, sourceItemCount = 0)
      val command = Command(
        frameId = 0x101,
        inputCountKnown = true,
        inputItemCount = bytes.size,
        sourceCountKnown = true,
        sourceItemCount = 0)
      val seen = run(
        dut, command, normalInput(bytes),
        resultStallCycles = 4, producerDelay = 2)

      assert(seen.acceptedInputBytes == bytes.size)
      assert(seen.outputs.isEmpty)
      assert(seen.sawResultBackpressure)
      expectResult(seen.result, command, StreamStatus.Success,
        inputItems = bytes.size, outputItems = 0, blocks = 0)
    }
  }

  it should "decode one software-golden raw block without changing stored bits" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val bytes = header(8, RawWords.size) ++ RawPayload
      val command = Command(
        frameId = 0x202,
        inputCountKnown = true,
        inputItemCount = bytes.size,
        sourceCountKnown = true,
        sourceItemCount = RawWords.size)
      val seen = run(dut, command, normalInput(bytes), resultStallCycles = 3)

      assert(seen.acceptedInputBytes == bytes.size)
      expectOutputFrame(seen.outputs, RawWords, complete = true)
      expectResult(seen.result, command, StreamStatus.Success,
        inputItems = bytes.size, outputItems = RawWords.size, blocks = 1)
    }
  }

  it should "decode numeric, mixed, and partial-final blocks from header-authoritative counts" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val expected = NumericWords ++ MixedWords ++ Vector(One)
      val bytes = header(8, expected.size) ++ NumericPayload ++ MixedPayload ++
        SingleOneRawPayload
      val command = Command(
        frameId = 0x303,
        inputCountKnown = false,
        inputItemCount = 0,
        sourceCountKnown = false,
        sourceItemCount = 0)
      val seen = run(
        dut,
        command,
        normalInput(bytes),
        randomSeed = Some(0x424f4c314652414dL),
        resultStallCycles = 3,
        producerDelay = 3)

      assert(seen.acceptedInputBytes == bytes.size)
      assert(seen.sawInputBackpressure,
        "serialized blocks should backpressure the prefetched next byte")
      assert(seen.sawOutputBackpressure)
      assert(seen.sawResultBackpressure)
      expectOutputFrame(seen.outputs, expected, complete = true)
      expectResult(seen.result, command, StreamStatus.Success,
        inputItems = bytes.size, outputItems = expected.size, blocks = 3)
    }
  }

  it should "reject unsupported configuration and source/count mismatches with exact accounting" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val bytes = header(8, RawWords.size) ++ RawPayload

      val unsupported = Command(
        frameId = 0x401,
        inputCountKnown = true,
        inputItemCount = bytes.size,
        sourceCountKnown = true,
        sourceItemCount = RawWords.size,
        elementBits = 16)
      val unsupportedSeen = run(dut, unsupported, normalInput(bytes))
      assert(unsupportedSeen.acceptedInputBytes == 0)
      expectResult(unsupportedSeen.result, unsupported,
        StreamStatus.UnsupportedConfig, 0, 0, 0)

      val sourceMismatch = Command(
        frameId = 0x402,
        inputCountKnown = true,
        inputItemCount = bytes.size,
        sourceCountKnown = true,
        sourceItemCount = RawWords.size + 1)
      val sourceSeen = run(dut, sourceMismatch, normalInput(bytes))
      assert(sourceSeen.acceptedInputBytes == 20)
      assert(sourceSeen.outputs.isEmpty)
      expectResult(sourceSeen.result, sourceMismatch,
        StreamStatus.LengthMismatch, 20, 0, 0)

      // The actual final marker contradicts a command that advertises one more
      // input byte. The malformed terminal beat is accepted as the observation
      // that proves the protocol violation and is therefore included in inputItems.
      val inputMismatch = Command(
        frameId = 0x403,
        inputCountKnown = true,
        inputItemCount = bytes.size + 1,
        sourceCountKnown = true,
        sourceItemCount = RawWords.size)
      val inputSeen = run(dut, inputMismatch, normalInput(bytes))
      assert(inputSeen.acceptedInputBytes == bytes.size)
      assert(inputSeen.outputs.isEmpty)
      expectResult(inputSeen.result, inputMismatch,
        StreamStatus.ProtocolViolation, bytes.size, 0, 0)
    }
  }

  it should "reject a valid grammar whose block count cannot fit FrameResult" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      // A syntactically valid header can name all 2^32 UInt32 block indices,
      // but a complete-frame result has only a UInt32 block-count field. The
      // wrapper must reject it before asking for payload.
      val bytes = header(1, BigInt(1) << 32)
      val input = normalInput(bytes).updated(
        bytes.size - 1,
        InputByte(
          bytes.last,
          nBytes = 1,
          frameStart = false,
          frameEnd = false))
      val command = Command(
        frameId = 0x404,
        inputCountKnown = false,
        inputItemCount = 0,
        sourceCountKnown = true,
        sourceItemCount = BigInt(1) << 32)
      val seen = run(dut, command, input)
      assert(seen.acceptedInputBytes == 20)
      assert(seen.outputs.isEmpty)
      expectResult(seen.result, command,
        StreamStatus.CapacityExceeded, 20, 0, 0)
    }
  }

  it should "commit one prior block but leak nothing from a malformed later block" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val firstBlock = NumericWords
      val bytes = header(8, 16) ++ NumericPayload ++ Vector(0x7f)
      // The intentionally malformed second-block mode has no frame end. A
      // frame parent aborts immediately after the durable malformed result.
      val input = bytes.indices.map { index =>
        InputByte(bytes(index), 1, frameStart = index == 0, frameEnd = false)
      }.toVector
      val command = Command(
        frameId = 0x505,
        inputCountKnown = false,
        inputItemCount = 0,
        sourceCountKnown = true,
        sourceItemCount = 16)
      val seen = run(
        dut,
        command,
        input,
        randomSeed = Some(0x4d414c464f524dL),
        resultStallCycles = 3)

      assert(seen.acceptedInputBytes == bytes.size)
      expectOutputFrame(seen.outputs, firstBlock, complete = false)
      expectResult(seen.result, command, StreamStatus.MalformedStream,
        inputItems = bytes.size, outputItems = 8, blocks = 1)
    }
  }

  it should "preserve registered start and countdown checks at physical boundaries" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)

      val emptyBytes = header(blockSize = 8, sourceItemCount = 0)
      val repeatedStart = normalInput(emptyBytes).updated(
        1,
        InputByte(emptyBytes(1), 1, frameStart = true, frameEnd = false))
      val startCommand = Command(
        frameId = 0x601,
        inputCountKnown = true,
        inputItemCount = emptyBytes.size,
        sourceCountKnown = true,
        sourceItemCount = 0)
      val startSeen = run(dut, startCommand, repeatedStart)
      assert(startSeen.acceptedInputBytes == 2)
      assert(startSeen.outputs.isEmpty)
      expectResult(startSeen.result, startCommand,
        StreamStatus.ProtocolViolation, inputItems = 2, outputItems = 0, blocks = 0)

      // A known count that is one byte short must reject the beat on which its
      // final marker was expected, before an incomplete block can be published.
      val shortBytes = header(8, RawWords.size) ++ RawPayload
      val shortCountCommand = Command(
        frameId = 0x602,
        inputCountKnown = true,
        inputItemCount = shortBytes.size - 1,
        sourceCountKnown = true,
        sourceItemCount = RawWords.size)
      val shortSeen = run(dut, shortCountCommand, normalInput(shortBytes))
      assert(shortSeen.acceptedInputBytes == shortBytes.size - 1)
      assert(shortSeen.outputs.isEmpty)
      expectResult(shortSeen.result, shortCountCommand,
        StreamStatus.ProtocolViolation,
        inputItems = shortBytes.size - 1, outputItems = 0, blocks = 0)


      // On the cycle after byte 19, the header parser publishes the valid
      // empty-frame header. An immediately offered byte must still lose to
      // the parent's already-ended envelope check and cannot commit Success.
      val immediateOverrun = normalInput(emptyBytes) :+
        InputByte(0xaa, 1, frameStart = false, frameEnd = false)
      val overrunCommand = Command(
        frameId = 0x603,
        inputCountKnown = true,
        inputItemCount = emptyBytes.size,
        sourceCountKnown = true,
        sourceItemCount = 0)
      val overrunSeen = run(dut, overrunCommand, immediateOverrun)
      assert(overrunSeen.acceptedInputBytes == emptyBytes.size + 1)
      assert(overrunSeen.outputs.isEmpty)
      expectResult(overrunSeen.result, overrunCommand,
        StreamStatus.ProtocolViolation,
        inputItems = emptyBytes.size + 1, outputItems = 0, blocks = 0)
    }
  }

  it should "account a terminal envelope fault that collides with final output" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val bytes = header(8, 1) ++ SingleOneRawPayload
      val command = Command(
        frameId = 0x605,
        inputCountKnown = true,
        inputItemCount = bytes.size,
        sourceCountKnown = true,
        sourceItemCount = 1)
      offerCommand(dut, command)
      sendInput(dut, normalInput(bytes))

      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 250000) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 250000, "single-sample frame did not reach output replay")
      val sample = snapshotOutput(dut)
      assert(sample == OutputSample(One, 1, frameStart = true, frameEnd = true))

      // The post-end beat and the held final sample both transfer. The terminal
      // result must include both physical handshakes rather than reporting the
      // pre-transfer output and block counters.
      dut.io.in.bits.data.poke(0xaa.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      wait = 0
      while (!dut.io.result.valid.peek().litToBoolean && wait < 32) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 32, "colliding terminal fault did not publish a result")
      expectResult(
        snapshotResult(dut),
        command,
        StreamStatus.ProtocolViolation,
        inputItems = bytes.size + 1,
        outputItems = 1,
        blocks = 1)
    }
  }

  it should "prioritize a child error over an unaccepted malformed colliding beat" in {
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val command = Command(
        frameId = 0x606,
        inputCountKnown = false,
        inputItemCount = 0,
        sourceCountKnown = false,
        sourceItemCount = 0)
      offerCommand(dut, command)

      // A physically canonical first beat with wrong BOL1 magic is accepted by
      // the frame controller, then rejected by the child header parser.
      dut.io.in.bits.data.poke(0.U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()

      // On the diagnostic cycle, present a separately malformed beat. It is
      // not accepted and cannot replace MalformedStream with ProtocolViolation.
      dut.io.in.bits.data.poke(0xaa.U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var wait = 0
      while (!dut.io.result.valid.peek().litToBoolean && wait < 16) {
        dut.clock.step()
        wait += 1
      }
      assert(wait < 16, "child-error collision did not terminate the frame")
      val held = snapshotResult(dut)
      for (_ <- 0 until 3) {
        dut.io.result.valid.expect(true.B)
        assert(snapshotResult(dut) == held)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.result.ready.poke(true.B)
      dut.clock.step()
      dut.io.result.ready.poke(false.B)

      expectResult(held, command, StreamStatus.MalformedStream,
        inputItems = 1, outputItems = 0, blocks = 0)
    }
  }
}
