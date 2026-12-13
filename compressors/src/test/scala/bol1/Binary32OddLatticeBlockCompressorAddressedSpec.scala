/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockCompressorAddressedSpec
 *
 * - Select exact raw bytes for an all-bypass block and recover back-to-back.
 * - Select the 13-byte zero-width numeric candidate for eight constants.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{BlockTag, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Connected forward tests from binary32 SampleBeat input through committed
  * BOL1 block bytes and exact owner release.
  *
  * Expected payloads are frozen outputs of the independent Python semantic and
  * byte-format oracles. No forward hardware module is used to build them.
  */
class Binary32OddLatticeBlockCompressorAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockCompressorAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private val MaxBlockSize = 64
  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val One = BigInt("3f800000", 16)
  private val PositiveZero = BigInt(0)
  private val NegativeZero = BigInt("80000000", 16)
  private val PositiveInfinity = BigInt("7f800000", 16)
  private val QuietNaN = BigInt("7fc00001", 16)

  // All four source words bypass numeric arithmetic, so the only canonical
  // selected representation is the exact raw record.
  private val RawWords = Vector(
    PositiveZero, NegativeZero, PositiveInfinity, QuietNaN)
  private val RawPayload = Vector(
    0x00, 0x04,
    0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x80,
    0x00, 0x00, 0x80, 0x7f,
    0x01, 0x00, 0xc0, 0x7f
  )

  // Eight identical finite-normal words prove base=1, scale=0, step=3 and
  // canonical width zero, leaving only the 13-byte candidate prefix.
  private val NumericWords = Vector.fill(8)(One)
  private val NumericPayload = Vector(
    0x01, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )

  // Position one is the only bypass. The bitmap and exact NaN side word add
  // five bytes to the same zero-width candidate prefix.
  private val MixedWords = Vector(One, QuietNaN) ++ Vector.fill(6)(One)
  private val MixedPayload = Vector(
    0x02, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x02,
    0x01, 0x00, 0xc0, 0x7f
  )

  private val RecoveryWords = Vector(One)
  private val RecoveryPayload = Vector(
    0x00, 0x01, 0x00, 0x00, 0x80, 0x3f)

  private def pokeTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.poke(tag.frameId.U)
    target.blockIndex.poke(tag.blockIndex.U)
    target.itemCount.poke(tag.itemCount.U)
    target.lastBlock.poke(tag.lastBlock.B)
  }

  private def expectTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.expect(tag.frameId.U)
    target.blockIndex.expect(tag.blockIndex.U)
    target.itemCount.expect(tag.itemCount.U)
    target.lastBlock.expect(tag.lastBlock.B)
  }

  private def sampleDiagnostic(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt]
  ): Unit = {
    if (dut.io.error.valid.peek().litToBoolean)
      diagnostics += dut.io.error.bits.peek().litValue
  }

  private def step(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      cycles: Int = 1
  ): Unit = {
    for (_ <- 0 until cycles) {
      dut.clock.step()
      sampleDiagnostic(dut, diagnostics)
    }
  }

  private def initialize(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt]
  ): Unit = {
    dut.io.command.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.samples(0).poke(0.U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.completion.ready.poke(false.B)
    step(dut, diagnostics)
    dut.io.command.ready.expect(true.B)
    dut.io.busy.expect(false.B)
  }

  private def offerCommand(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      producerDelay: Int = 0
  ): Unit = {
    pokeTag(dut.io.command.bits.tag, tag)
    dut.io.command.bits.errorBoundBits.poke(ErrorBoundOne.U(32.W))
    dut.io.command.valid.poke(false.B)
    for (_ <- 0 until producerDelay) {
      dut.io.command.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.completion.valid.expect(false.B)
      step(dut, diagnostics)
    }
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    step(dut, diagnostics)
    dut.io.command.valid.poke(false.B)
    dut.io.command.ready.expect(false.B)
    dut.io.busy.expect(true.B)
  }

  private def offerSample(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      word: BigInt,
      position: Int,
      producerDelay: Int,
      malformedTerminal: Boolean
  ): Unit = {
    val first = tag.blockIndex == 0 && position == 0
    val finalPosition = position + 1 == tag.itemCount
    val canonicalEnd = tag.lastBlock && finalPosition
    val end = if (malformedTerminal && finalPosition) !canonicalEnd else canonicalEnd

    dut.io.in.bits.samples(0).poke(word.U(32.W))
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(first.B)
    dut.io.in.bits.frameEnd.poke(end.B)
    dut.io.in.valid.poke(false.B)
    for (_ <- 0 until producerDelay) {
      dut.io.out.valid.expect(false.B)
      dut.io.completion.valid.expect(false.B)
      step(dut, diagnostics)
    }

    dut.io.in.valid.poke(true.B)
    var wait = 0
    while (!dut.io.in.ready.peek().litToBoolean && wait < 4096) {
      dut.io.in.bits.samples(0).expect(word.U)
      dut.io.in.bits.nSamples.expect(1.U)
      dut.io.in.bits.frameStart.expect(first.B)
      dut.io.in.bits.frameEnd.expect(end.B)
      dut.io.out.valid.expect(false.B)
      dut.io.completion.valid.expect(false.B)
      step(dut, diagnostics)
      wait += 1
    }
    assert(wait < 4096, s"source position $position was not accepted")
    dut.io.in.bits.samples(0).expect(word.U)
    dut.io.in.bits.nSamples.expect(1.U)
    dut.io.in.bits.frameStart.expect(first.B)
    dut.io.in.bits.frameEnd.expect(end.B)
    step(dut, diagnostics)
    dut.io.in.valid.poke(false.B)
  }

  private def offerBlock(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      words: Vector[BigInt],
      bubble: Int => Int = _ => 0,
      malformedTerminal: Boolean = false
  ): Unit = {
    require(words.size == tag.itemCount)
    words.zipWithIndex.foreach { case (word, position) =>
      offerSample(
        dut,
        diagnostics,
        tag,
        word,
        position,
        bubble(position),
        malformedTerminal)
    }
  }

  private def collectPayload(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      expected: Vector[Int],
      consumerStall: Int => Int = _ => 0
  ): Unit = {
    expected.zipWithIndex.foreach { case (byte, index) =>
      var wait = 0
      while (!dut.io.out.valid.peek().litToBoolean && wait < 262144) {
        dut.io.completion.valid.expect(false.B)
        step(dut, diagnostics)
        wait += 1
      }
      assert(wait < 262144, s"missing payload byte $index")
      dut.io.out.bits.data.expect(byte.U)
      dut.io.out.bits.nBytes.expect(1.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(
        (tag.lastBlock && index + 1 == expected.size).B)
      dut.io.completion.valid.expect(false.B)

      for (_ <- 0 until consumerStall(index)) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.data.expect(byte.U)
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(false.B)
        dut.io.out.bits.frameEnd.expect(
          (tag.lastBlock && index + 1 == expected.size).B)
        dut.io.completion.valid.expect(false.B)
        step(dut, diagnostics)
      }
      dut.io.out.ready.poke(true.B)
      dut.io.out.valid.expect(true.B)
      step(dut, diagnostics)
      dut.io.out.ready.poke(false.B)
    }
    dut.io.out.valid.expect(false.B)
  }

  private def expectCompletion(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      tag: Tag,
      status: StreamStatus.Type,
      serialized: Boolean,
      byteCount: Int,
      rawReleased: Boolean,
      candidateReleased: Boolean
  ): Unit = {
    expectTag(dut.io.completion.bits.rawTag, tag)
    expectTag(dut.io.completion.bits.candidateTag, tag)
    dut.io.completion.bits.status.expect(status)
    dut.io.completion.bits.serialized.expect(serialized.B)
    dut.io.completion.bits.committedByteCount.expect(byteCount.U)
    dut.io.completion.bits.rawOwnerReleased.expect(rawReleased.B)
    dut.io.completion.bits.candidateOwnerReleased.expect(candidateReleased.B)
  }

  private def acceptCompletion(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      status: StreamStatus.Type,
      serialized: Boolean,
      byteCount: Int,
      rawReleased: Boolean,
      candidateReleased: Boolean,
      consumerStall: Int = 0,
      forbidOutput: Boolean = false
  ): Unit = {
    var wait = 0
    while (!dut.io.completion.valid.peek().litToBoolean && wait < 262144) {
      if (forbidOutput) dut.io.out.valid.expect(false.B)
      step(dut, diagnostics)
      wait += 1
    }
    assert(wait < 262144, "connected forward service did not complete")
    if (forbidOutput) dut.io.out.valid.expect(false.B)
    expectCompletion(
      dut, tag, status, serialized, byteCount,
      rawReleased, candidateReleased)

    for (_ <- 0 until consumerStall) {
      dut.io.completion.valid.expect(true.B)
      expectCompletion(
        dut, tag, status, serialized, byteCount,
        rawReleased, candidateReleased)
      dut.io.command.ready.expect(false.B)
      if (forbidOutput) dut.io.out.valid.expect(false.B)
      step(dut, diagnostics)
    }
    dut.io.completion.ready.poke(true.B)
    dut.io.completion.valid.expect(true.B)
    expectCompletion(
      dut, tag, status, serialized, byteCount,
      rawReleased, candidateReleased)
    step(dut, diagnostics)
    dut.io.completion.ready.poke(false.B)

    var idleWait = 0
    while ((dut.io.busy.peek().litToBoolean ||
        !dut.io.command.ready.peek().litToBoolean) && idleWait < 64) {
      dut.io.out.valid.expect(false.B)
      dut.io.completion.valid.expect(false.B)
      step(dut, diagnostics)
      idleWait += 1
    }
    assert(idleWait < 64, "completion did not return the connected service to idle")
    dut.io.busy.expect(false.B)
    dut.io.command.ready.expect(true.B)
    dut.io.out.valid.expect(false.B)
    dut.io.completion.valid.expect(false.B)
  }

  private def runSuccess(
      dut: Binary32OddLatticeBlockCompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      words: Vector[BigInt],
      payload: Vector[Int],
      commandDelay: Int = 0,
      inputBubble: Int => Int = _ => 0,
      outputStall: Int => Int = _ => 0,
      completionStall: Int = 0
  ): Unit = {
    val priorDiagnostics = diagnostics.size
    offerCommand(dut, diagnostics, tag, commandDelay)
    offerBlock(dut, diagnostics, tag, words, inputBubble)
    collectPayload(dut, diagnostics, tag, payload, outputStall)
    acceptCompletion(
      dut,
      diagnostics,
      tag,
      StreamStatus.Success,
      serialized = true,
      byteCount = payload.size,
      rawReleased = true,
      candidateReleased = true,
      consumerStall = completionStall)
    assert(
      diagnostics.size == priorDiagnostics,
      "successful connected compression emitted a diagnostic")
  }

  it should "select exact raw bytes for an all-bypass block and recover back-to-back" in {
    test(new Binary32OddLatticeBlockCompressorAddressed(MaxBlockSize)) { dut =>
      val diagnostics = ArrayBuffer.empty[BigInt]
      initialize(dut, diagnostics)
      runSuccess(
        dut,
        diagnostics,
        Tag(0x101, blockIndex = 0, itemCount = 4, lastBlock = true),
        RawWords,
        RawPayload,
        commandDelay = 3,
        inputBubble = position => position % 3,
        outputStall = index => index % 2 + 1,
        completionStall = 3)

      // Immediate next-command success proves both durable owners were truly
      // released by completion rather than hidden behind a stale active bit.
      runSuccess(
        dut,
        diagnostics,
        Tag(0x102, blockIndex = 1, itemCount = 1, lastBlock = false),
        RecoveryWords,
        RecoveryPayload,
        outputStall = _ => 1,
        completionStall = 1)
      assert(diagnostics.isEmpty)
    }
  }

  it should "select the 13-byte zero-width numeric candidate for eight constants" in {
    test(new Binary32OddLatticeBlockCompressorAddressed(MaxBlockSize)) { dut =>
      val diagnostics = ArrayBuffer.empty[BigInt]
      initialize(dut, diagnostics)
      runSuccess(
        dut,
        diagnostics,
        Tag(0x201, blockIndex = 0, itemCount = 8, lastBlock = true),
        NumericWords,
        NumericPayload,
        commandDelay = 1,
        inputBubble = position => if (position % 3 == 0) 2 else 0,
        outputStall = index => if (index % 4 == 0) 2 else 0,
        completionStall = 2)
      assert(diagnostics.isEmpty)
    }
  }

  it should "select the 18-byte mixed candidate and preserve the exact NaN side word" in {
    test(new Binary32OddLatticeBlockCompressorAddressed(MaxBlockSize)) { dut =>
      val diagnostics = ArrayBuffer.empty[BigInt]
      initialize(dut, diagnostics)
      runSuccess(
        dut,
        diagnostics,
        Tag(0x301, blockIndex = 3, itemCount = 8, lastBlock = true),
        MixedWords,
        MixedPayload,
        inputBubble = position => position % 2,
        outputStall = _ => 1,
        completionStall = 3)
      assert(diagnostics.isEmpty)
    }
  }

  it should "retire a full malformed-terminal extent without bytes and accept a recovery block" in {
    test(new Binary32OddLatticeBlockCompressorAddressed(MaxBlockSize)) { dut =>
      val diagnostics = ArrayBuffer.empty[BigInt]
      initialize(dut, diagnostics)
      val malformed = Tag(
        0x401, blockIndex = 0, itemCount = 4, lastBlock = true)
      offerCommand(dut, diagnostics, malformed, producerDelay = 2)
      offerBlock(
        dut,
        diagnostics,
        malformed,
        RawWords,
        bubble = position => position % 2,
        malformedTerminal = true)
      acceptCompletion(
        dut,
        diagnostics,
        malformed,
        StreamStatus.ProtocolViolation,
        serialized = false,
        byteCount = 0,
        rawReleased = false,
        candidateReleased = false,
        consumerStall = 3,
        forbidOutput = true)
      assert(
        diagnostics.toVector == Vector(StreamStatus.ProtocolViolation.litValue),
        s"expected one public malformed-terminal diagnostic, got $diagnostics")

      runSuccess(
        dut,
        diagnostics,
        Tag(0x402, blockIndex = 0, itemCount = 1, lastBlock = true),
        RecoveryWords,
        RecoveryPayload,
        commandDelay = 1,
        inputBubble = _ => 1,
        outputStall = _ => 1,
        completionStall = 1)
    }
  }
}
