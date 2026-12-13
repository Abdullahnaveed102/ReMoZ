/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadDecompressorAddressedSpec
 *
 * - Parse, retain, and replay a raw block atomically under full boundary stalls.
 * - Reconstruct the independent zero-width numeric golden as eight exact ones.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.{BlockTag, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Connected byte-parser/addressed-reconstructor tests for one BOL1 block.
  *
  * The three successful byte literals below were decoded independently by
  * `evaluation/scripts/binary32_odd_lattice_block_format.py`.  The test does
  * not use any forward RTL to construct its expected payloads or samples.
  */
class Binary32OddLatticeBlockPayloadDecompressorAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockPayloadDecompressorAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private val MaxBlockSize = 64
  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val One = BigInt("3f800000", 16)
  private val QuietNaN = BigInt("7fc00001", 16)

  // 00 04 followed by +0, -0, 1.0, and one exact quiet-NaN word in u32le.
  private val RawPayload = Vector(
    0x00, 0x04,
    0x00, 0x00, 0x00, 0x00,
    0x00, 0x00, 0x00, 0x80,
    0x00, 0x00, 0x80, 0x3f,
    0x01, 0x00, 0xc0, 0x7f
  )
  private val RawWords = Vector(BigInt(0), BigInt("80000000", 16), One, QuietNaN)

  // mode=1, N=8, width=0, scale=0, base=1; no code payload is present.
  private val NumericPayload = Vector(
    0x01, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )
  private val NumericWords = Vector.fill(8)(One)

  // The 0x02 bitmap bypasses position one. Its sole side word is exact NaN.
  private val MixedPayload = Vector(
    0x02, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x02,
    0x01, 0x00, 0xc0, 0x7f
  )
  private val MixedWords = Vector(One, QuietNaN) ++ Vector.fill(6)(One)

  // N=3 and width=1 costs 14 bytes in either numeric or raw mode. The parser
  // can reject the candidate after its 13-byte prefix, before accepting code.
  private val NumericTiePrefix = Vector(
    0x01, 0x03, 0x01, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
  )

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
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt]
  ): Unit = {
    if (dut.io.error.valid.peek().litToBoolean)
      diagnostics += dut.io.error.bits.peek().litValue
  }

  private def step(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      cycles: Int = 1
  ): Unit = {
    for (_ <- 0 until cycles) {
      dut.clock.step()
      sampleDiagnostic(dut, diagnostics)
    }
  }

  private def initialize(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt]
  ): Unit = {
    dut.io.command.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.data.poke(0.U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.reconstructed.ready.poke(false.B)
    step(dut, diagnostics)
    dut.io.command.ready.expect(true.B)
    dut.io.busy.expect(false.B)
  }

  private def offerCommand(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      errorBound: BigInt = ErrorBoundOne,
      producerDelay: Int = 0
  ): Unit = {
    pokeTag(dut.io.command.bits.tag, tag)
    dut.io.command.bits.errorBoundBits.poke(errorBound.U(32.W))
    dut.io.command.valid.poke(false.B)
    for (_ <- 0 until producerDelay) {
      dut.io.command.ready.expect(true.B)
      dut.io.decision.valid.expect(false.B)
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
    }
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    step(dut, diagnostics)
    dut.io.command.valid.poke(false.B)
    dut.io.command.ready.expect(false.B)
    dut.io.busy.expect(true.B)
  }

  private def sendByte(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      byte: Int,
      frameStart: Boolean,
      frameEnd: Boolean,
      producerDelay: Int = 0
  ): Unit = {
    dut.io.in.bits.data.poke(byte.U(8.W))
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    dut.io.in.valid.poke(false.B)
    for (_ <- 0 until producerDelay) {
      dut.io.decision.valid.expect(false.B)
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
    }

    dut.io.in.valid.poke(true.B)
    var wait = 0
    while (!dut.io.in.ready.peek().litToBoolean && wait < 4096) {
      dut.io.in.bits.data.expect(byte.U)
      dut.io.in.bits.nBytes.expect(1.U)
      dut.io.in.bits.frameStart.expect(frameStart.B)
      dut.io.in.bits.frameEnd.expect(frameEnd.B)
      dut.io.decision.valid.expect(false.B)
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
      wait += 1
    }
    assert(wait < 4096, f"payload byte 0x$byte%02x was not accepted")
    dut.io.in.bits.data.expect(byte.U)
    dut.io.in.bits.nBytes.expect(1.U)
    dut.io.in.bits.frameStart.expect(frameStart.B)
    dut.io.in.bits.frameEnd.expect(frameEnd.B)
    step(dut, diagnostics)
    dut.io.in.valid.poke(false.B)
  }

  private def sendPayload(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      payload: Vector[Int],
      terminalFrameEnd: Boolean,
      bubble: Int => Int = _ => 0
  ): Unit = {
    require(payload.nonEmpty)
    payload.zipWithIndex.foreach { case (byte, index) =>
      sendByte(
        dut,
        diagnostics,
        byte,
        frameStart = false,
        frameEnd = terminalFrameEnd && index + 1 == payload.size,
        producerDelay = bubble(index)
      )
    }
  }

  private def expectDecision(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      tag: Tag,
      available: Boolean,
      status: StreamStatus.Type
  ): Unit = {
    expectTag(dut.io.decision.bits.tag, tag)
    dut.io.decision.bits.reconstructedAvailable.expect(available.B)
    dut.io.decision.bits.reconstructionStatus.expect(status)
  }

  private def acceptDecision(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      available: Boolean,
      status: StreamStatus.Type,
      consumerStall: Int = 0
  ): Unit = {
    var wait = 0
    while (!dut.io.decision.valid.peek().litToBoolean && wait < 32768) {
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
      wait += 1
    }
    assert(wait < 32768, "connected inverse did not publish a decision")
    expectDecision(dut, tag, available, status)
    dut.io.reconstructed.valid.expect(false.B)

    for (_ <- 0 until consumerStall) {
      dut.io.decision.valid.expect(true.B)
      expectDecision(dut, tag, available, status)
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
    }
    dut.io.decision.ready.poke(true.B)
    dut.io.decision.valid.expect(true.B)
    expectDecision(dut, tag, available, status)
    step(dut, diagnostics)
    dut.io.decision.ready.poke(false.B)
  }

  private def expectOutput(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      tag: Tag,
      words: Vector[BigInt],
      position: Int
  ): Unit = {
    dut.io.reconstructed.bits.samples(0).expect(words(position).U(32.W))
    dut.io.reconstructed.bits.nSamples.expect(1.U)
    dut.io.reconstructed.bits.frameStart.expect(
      (tag.blockIndex == 0 && position == 0).B)
    dut.io.reconstructed.bits.frameEnd.expect(
      (tag.lastBlock && position + 1 == words.size).B)
  }

  private def collectOutputs(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      words: Vector[BigInt],
      consumerStall: Int => Int = _ => 0
  ): Unit = {
    words.indices.foreach { position =>
      var wait = 0
      while (!dut.io.reconstructed.valid.peek().litToBoolean && wait < 32768) {
        dut.io.decision.valid.expect(false.B)
        step(dut, diagnostics)
        wait += 1
      }
      assert(wait < 32768, s"missing reconstructed position $position")
      expectOutput(dut, tag, words, position)

      for (_ <- 0 until consumerStall(position)) {
        dut.io.reconstructed.valid.expect(true.B)
        expectOutput(dut, tag, words, position)
        step(dut, diagnostics)
      }
      dut.io.reconstructed.ready.poke(true.B)
      dut.io.reconstructed.valid.expect(true.B)
      expectOutput(dut, tag, words, position)
      step(dut, diagnostics)
      dut.io.reconstructed.ready.poke(false.B)
    }
    dut.io.reconstructed.valid.expect(false.B)
  }

  private def awaitIdle(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt]
  ): Unit = {
    var wait = 0
    while ((dut.io.busy.peek().litToBoolean ||
        !dut.io.command.ready.peek().litToBoolean) && wait < 128) {
      dut.io.decision.valid.expect(false.B)
      dut.io.reconstructed.valid.expect(false.B)
      step(dut, diagnostics)
      wait += 1
    }
    assert(wait < 128, "connected inverse did not release its parsed owner")
    dut.io.busy.expect(false.B)
    dut.io.command.ready.expect(true.B)
    dut.io.decision.valid.expect(false.B)
    dut.io.reconstructed.valid.expect(false.B)
  }

  private def runSuccess(
      dut: Binary32OddLatticeBlockPayloadDecompressorAddressed,
      diagnostics: ArrayBuffer[BigInt],
      tag: Tag,
      payload: Vector[Int],
      words: Vector[BigInt],
      commandDelay: Int = 0,
      inputBubble: Int => Int = _ => 0,
      decisionStall: Int = 0,
      outputStall: Int => Int = _ => 0
  ): Unit = {
    require(tag.itemCount == words.size)
    val priorDiagnostics = diagnostics.size
    offerCommand(dut, diagnostics, tag, producerDelay = commandDelay)
    sendPayload(
      dut,
      diagnostics,
      payload,
      terminalFrameEnd = tag.lastBlock,
      bubble = inputBubble)
    acceptDecision(
      dut, diagnostics, tag, available = true,
      StreamStatus.Success, consumerStall = decisionStall)
    collectOutputs(dut, diagnostics, tag, words, outputStall)
    awaitIdle(dut, diagnostics)
    assert(
      diagnostics.size == priorDiagnostics,
      "successful connected inverse emitted a diagnostic")
  }

  it should "parse, retain, and replay a raw block atomically under full boundary stalls" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        val tag = Tag(0x101, blockIndex = 0, itemCount = 4, lastBlock = true)
        runSuccess(
          dut,
          diagnostics,
          tag,
          RawPayload,
          RawWords,
          commandDelay = 2,
          inputBubble = index => index % 3,
          decisionStall = 3,
          outputStall = position => position % 2 + 1)

        // A second complete command proves that the private parser owner was
        // released rather than merely hiding a still-live record.
        runSuccess(
          dut,
          diagnostics,
          Tag(0x102, blockIndex = 2, itemCount = 1, lastBlock = true),
          RecoveryPayload,
          Vector(One))
        assert(diagnostics.isEmpty)
    }
  }

  it should "reconstruct the independent zero-width numeric golden as eight exact ones" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        runSuccess(
          dut,
          diagnostics,
          Tag(0x201, blockIndex = 0, itemCount = 8, lastBlock = true),
          NumericPayload,
          NumericWords,
          commandDelay = 1,
          inputBubble = index => if (index % 4 == 0) 2 else 0,
          decisionStall = 2,
          outputStall = position => if (position % 3 == 0) 2 else 0)
        assert(diagnostics.isEmpty)
    }
  }

  it should "restore the independent mixed golden in source order with its exact NaN" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        runSuccess(
          dut,
          diagnostics,
          Tag(0x301, blockIndex = 3, itemCount = 8, lastBlock = true),
          MixedPayload,
          MixedWords,
          inputBubble = index => index % 2,
          decisionStall = 1,
          outputStall = _ => 1)
        assert(diagnostics.isEmpty)
    }
  }

  it should "reject a candidate that ties raw cost before consuming code and then recover" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        assert(2 + 4 * 3 == 13 + 1, "directed vector must remain a byte tie")
        val rejected = Tag(0x401, blockIndex = 0, itemCount = 3, lastBlock = true)
        offerCommand(dut, diagnostics, rejected, producerDelay = 1)
        // The rejected record has not reached an outer terminal byte: the
        // one-byte code field is deliberately not offered after prefix reject.
        sendPayload(
          dut, diagnostics, NumericTiePrefix,
          terminalFrameEnd = false, bubble = index => index % 2)
        acceptDecision(
          dut, diagnostics, rejected, available = false,
          StreamStatus.MalformedStream, consumerStall = 2)
        dut.io.reconstructed.valid.expect(false.B)
        awaitIdle(dut, diagnostics)
        assert(diagnostics.toVector == Vector(StreamStatus.MalformedStream.litValue))

        runSuccess(
          dut,
          diagnostics,
          Tag(0x402, blockIndex = 1, itemCount = 1, lastBlock = true),
          RecoveryPayload,
          Vector(One))
    }
  }

  it should "reject an early outer frame-end marker without leaking a sample and recover" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        val rejected = Tag(0x501, blockIndex = 0, itemCount = 4, lastBlock = true)
        offerCommand(dut, diagnostics, rejected)
        sendByte(
          dut,
          diagnostics,
          byte = 0x00,
          frameStart = false,
          frameEnd = true,
          producerDelay = 2)
        acceptDecision(
          dut, diagnostics, rejected, available = false,
          StreamStatus.ProtocolViolation, consumerStall = 2)
        dut.io.reconstructed.valid.expect(false.B)
        awaitIdle(dut, diagnostics)
        assert(diagnostics.toVector == Vector(StreamStatus.ProtocolViolation.litValue))

        runSuccess(
          dut,
          diagnostics,
          Tag(0x502, blockIndex = 0, itemCount = 1, lastBlock = false),
          RecoveryPayload,
          Vector(One))
    }
  }

  it should "reject an invalid positive-bound command before input and recover cleanly" in {
    test(new Binary32OddLatticeBlockPayloadDecompressorAddressed(MaxBlockSize)) {
      dut =>
        val diagnostics = ArrayBuffer.empty[BigInt]
        initialize(dut, diagnostics)
        val rejected = Tag(0x601, blockIndex = 0, itemCount = 8, lastBlock = true)
        offerCommand(
          dut, diagnostics, rejected,
          errorBound = BigInt(0), producerDelay = 2)
        dut.io.in.ready.expect(false.B)
        acceptDecision(
          dut, diagnostics, rejected, available = false,
          StreamStatus.UnsupportedConfig, consumerStall = 3)
        dut.io.reconstructed.valid.expect(false.B)
        awaitIdle(dut, diagnostics)
        assert(diagnostics.toVector == Vector(StreamStatus.UnsupportedConfig.litValue))

        runSuccess(
          dut,
          diagnostics,
          Tag(0x602, blockIndex = 0, itemCount = 8, lastBlock = false),
          NumericPayload,
          NumericWords,
          inputBubble = index => if (index == 0) 2 else 0,
          decisionStall = 1)
    }
  }
}
