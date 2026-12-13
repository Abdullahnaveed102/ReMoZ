/*
 * ReMoZ | boh | BlockOffsetHuffmanRetentionControllerSpec
 *
 * - Retain and replay a strictly smaller compressed candidate.
 * - Select exact raw fallback under stalls and drain for reuse.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Verifies BOH1 two-pass retention, exact fallback, stalls, and frame reuse. */
class BlockOffsetHuffmanRetentionControllerSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the BOH1 two-pass retention controller"

  private final case class HeaderSeen(
      raw: Boolean,
      signed: Boolean,
      sampleCount: Int,
      blockCount: Int,
      leafCount: Int,
      treeBytes: Int,
      entropyBits: Int,
      payloadBytes: Int)

  private final class Observed {
    val firstPass = ArrayBuffer.empty[Int]
    val headers = ArrayBuffer.empty[HeaderSeen]
    val raw = ArrayBuffer.empty[Int]
    val bases = ArrayBuffer.empty[Int]
    val offsets = ArrayBuffer.empty[Int]
    var doneCount = 0
  }

  private def initialize(
      dut: BlockOffsetHuffmanRetentionController
  ): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.candidate.valid.poke(false.B)
    dut.io.firstPass.ready.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.rawOut.ready.poke(false.B)
    dut.io.baseOut.ready.poke(false.B)
    dut.io.offsetOut.ready.poke(false.B)
  }

  private def ready(
      dut: BlockOffsetHuffmanRetentionController,
      random: Option[Random]
  ): Unit = {
    def choose(): Boolean = random.forall(_.nextInt(4) != 0)
    dut.io.firstPass.ready.poke(choose().B)
    dut.io.decision.ready.poke(choose().B)
    dut.io.rawOut.ready.poke(choose().B)
    dut.io.baseOut.ready.poke(choose().B)
    dut.io.offsetOut.ready.poke(choose().B)
  }

  private def tick(
      dut: BlockOffsetHuffmanRetentionController,
      observed: Observed,
      random: Option[Random] = None
  ): Unit = {
    ready(dut, random)
    if (dut.io.firstPass.valid.peek().litToBoolean &&
        dut.io.firstPass.ready.peek().litToBoolean) {
      observed.firstPass += dut.io.firstPass.bits.symbol.peek().litValue.toInt
    }
    if (dut.io.decision.valid.peek().litToBoolean &&
        dut.io.decision.ready.peek().litToBoolean) {
      observed.headers += HeaderSeen(
        dut.io.decision.bits.raw.peek().litToBoolean,
        dut.io.decision.bits.signedData.peek().litToBoolean,
        dut.io.decision.bits.sampleCount.peek().litValue.toInt,
        dut.io.decision.bits.blockCount.peek().litValue.toInt,
        dut.io.decision.bits.leafCount.peek().litValue.toInt,
        dut.io.decision.bits.treeBytes.peek().litValue.toInt,
        dut.io.decision.bits.entropyBitCount.peek().litValue.toInt,
        dut.io.decision.bits.payloadByteCount.peek().litValue.toInt
      )
    }
    if (dut.io.rawOut.valid.peek().litToBoolean &&
        dut.io.rawOut.ready.peek().litToBoolean) {
      observed.raw += dut.io.rawOut.bits.samples(0).peek().litValue.toInt
    }
    if (dut.io.baseOut.valid.peek().litToBoolean &&
        dut.io.baseOut.ready.peek().litToBoolean) {
      observed.bases += dut.io.baseOut.bits.samples(0).peek().litValue.toInt
    }
    if (dut.io.offsetOut.valid.peek().litToBoolean &&
        dut.io.offsetOut.ready.peek().litToBoolean) {
      observed.offsets += dut.io.offsetOut.bits.symbol.peek().litValue.toInt
    }
    if (dut.io.done.peek().litToBoolean) observed.doneCount += 1
    dut.clock.step()
  }

  private def sendConfig(
      dut: BlockOffsetHuffmanRetentionController,
      observed: Observed,
      frameId: Int,
      count: Int,
      blockSize: Int,
      signed: Boolean,
      random: Option[Random] = None
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(count.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(count.U)
    dut.io.cfg.bits.frame.elementBits.poke(dut.sampleBits.U)
    dut.io.cfg.bits.frame.signedData.poke(signed.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(blockSize.U)
    dut.io.cfg.valid.poke(true.B)
    var waitCycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && waitCycles < 200) {
      tick(dut, observed, random)
      waitCycles += 1
    }
    assert(dut.io.cfg.ready.peek().litToBoolean,
      "BOH1 retention did not become ready for configuration")
    tick(dut, observed, random)
    dut.io.cfg.valid.poke(false.B)
  }

  private def signedValue(value: Int, bits: Int): Int = {
    val sign = 1 << (bits - 1)
    if ((value & sign) != 0) value - (1 << bits) else value
  }

  private def sendBlock(
      dut: BlockOffsetHuffmanRetentionController,
      observed: Observed,
      frameId: Int,
      blockIndex: Int,
      values: Seq[Int],
      last: Boolean,
      signed: Boolean,
      random: Option[Random] = None
  ): Seq[Int] = {
    val mask = (1 << dut.sampleBits) - 1
    val base = if (signed) {
      values.minBy(value => signedValue(value, dut.sampleBits))
    } else values.min
    val offsets = values.map(value => (value - base) & mask)

    dut.io.in.bits.tag.frameId.poke(frameId.U)
    dut.io.in.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.in.bits.tag.itemCount.poke(values.size.U)
    dut.io.in.bits.tag.lastBlock.poke(last.B)
    dut.io.in.bits.base.poke(base.U)
    dut.io.in.bits.bitWidth.poke(dut.sampleBits.U)
    for (index <- 0 until dut.maxBlockSize) {
      dut.io.in.bits.offsets(index).poke(
        (if (index < offsets.size) offsets(index) else 0).U)
    }
    dut.io.in.valid.poke(true.B)
    var waitCycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && waitCycles < 500) {
      tick(dut, observed, random)
      waitCycles += 1
    }
    assert(dut.io.in.ready.peek().litToBoolean,
      s"BOH1 retention did not accept block $blockIndex")
    tick(dut, observed, random)
    dut.io.in.valid.poke(false.B)
    offsets
  }

  private def sendCandidate(
      dut: BlockOffsetHuffmanRetentionController,
      observed: Observed,
      frameId: Int,
      bounded: Boolean,
      leaves: Int,
      entropyBits: Int,
      random: Option[Random] = None
  ): Unit = {
    dut.io.candidate.bits.frameId.poke(frameId.U)
    dut.io.candidate.bits.bounded.poke(bounded.B)
    dut.io.candidate.bits.leafCount.poke(leaves.U)
    dut.io.candidate.bits.entropyBitCount.poke(entropyBits.U)
    dut.io.candidate.valid.poke(true.B)
    var waitCycles = 0
    while (!dut.io.candidate.ready.peek().litToBoolean && waitCycles < 500) {
      tick(dut, observed, random)
      waitCycles += 1
    }
    assert(dut.io.candidate.ready.peek().litToBoolean,
      "BOH1 retention did not finish its first pass")
    tick(dut, observed, random)
    dut.io.candidate.valid.poke(false.B)
  }

  private def runUntilDone(
      dut: BlockOffsetHuffmanRetentionController,
      observed: Observed,
      expectedDoneCount: Int,
      random: Option[Random] = None
  ): Unit = {
    var cycles = 0
    while (observed.doneCount < expectedDoneCount && cycles < 2000) {
      tick(dut, observed, random)
      cycles += 1
    }
    assert(observed.doneCount == expectedDoneCount,
      s"BOH1 retention did not finish after $cycles cycles")
  }

  it should "retain and replay a strictly smaller compressed candidate" in {
    test(new BlockOffsetHuffmanRetentionController(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val observed = new Observed
      initialize(dut)
      sendConfig(dut, observed, frameId = 11, count = 8,
        blockSize = 4, signed = false)
      val offsets0 = sendBlock(dut, observed, 11, 0,
        Seq(100, 101, 100, 101), last = false, signed = false)
      val offsets1 = sendBlock(dut, observed, 11, 1,
        Seq(50, 51, 50, 51), last = true, signed = false)
      sendCandidate(dut, observed, 11, bounded = true,
        leaves = 2, entropyBits = 8)
      runUntilDone(dut, observed, expectedDoneCount = 1)

      assert(observed.firstPass.toSeq == offsets0 ++ offsets1)
      assert(observed.headers.toSeq == Seq(HeaderSeen(
        raw = false, signed = false, sampleCount = 8, blockCount = 2,
        leafCount = 2, treeBytes = 7, entropyBits = 8,
        payloadBytes = 12)))
      assert(observed.raw.isEmpty)
      assert(observed.bases.toSeq == Seq(100, 50))
      assert(observed.offsets.toSeq == offsets0 ++ offsets1)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "select exact raw fallback under stalls and drain for reuse" in {
    test(new BlockOffsetHuffmanRetentionController(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      useExplicitBlockRam = false
    )) { dut =>
      val random = Some(new Random(0xb0f1))
      val observed = new Observed
      initialize(dut)

      val signedValues = Seq(0xfffe, 0xffff, 0x0000, 0x0001)
      sendConfig(dut, observed, frameId = 21, count = 4,
        blockSize = 4, signed = true, random)
      val signedOffsets = sendBlock(dut, observed, 21, 0,
        signedValues, last = true, signed = true, random)
      // 2 base bytes + 15 tree bytes + 1 entropy byte exceeds 8 raw bytes.
      sendCandidate(dut, observed, 21, bounded = true,
        leaves = 4, entropyBits = 8, random)
      runUntilDone(dut, observed, expectedDoneCount = 1, random)

      assert(observed.firstPass.toSeq == signedOffsets)
      assert(observed.headers.last == HeaderSeen(
        raw = true, signed = true, sampleCount = 4, blockCount = 0,
        leafCount = 0, treeBytes = 0, entropyBits = 0,
        payloadBytes = 8))
      assert(observed.raw.toSeq == signedValues)
      assert(observed.bases.isEmpty && observed.offsets.isEmpty)

      val firstPassStart = observed.firstPass.size
      val baseStart = observed.bases.size
      val offsetStart = observed.offsets.size
      sendConfig(dut, observed, frameId = 22, count = 8,
        blockSize = 4, signed = false, random)
      val second0 = sendBlock(dut, observed, 22, 0,
        Seq(10, 11, 10, 11), last = false, signed = false, random)
      val second1 = sendBlock(dut, observed, 22, 1,
        Seq(20, 21, 20, 21), last = true, signed = false, random)
      sendCandidate(dut, observed, 22, bounded = true,
        leaves = 2, entropyBits = 8, random)
      runUntilDone(dut, observed, expectedDoneCount = 2, random)

      assert(observed.firstPass.drop(firstPassStart).toSeq == second0 ++ second1)
      assert(observed.bases.drop(baseStart).toSeq == Seq(10, 20))
      assert(observed.offsets.drop(offsetStart).toSeq == second0 ++ second1)
      assert(!observed.headers.last.raw)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "handle an empty frame and reject an unsupported configuration" in {
    test(new BlockOffsetHuffmanRetentionController(
      sampleBits = 16,
      maxFrameSamples = 16,
      maxBlockSize = 4,
      maxLeaves = 8,
      maxCodeBits = 8,
      useExplicitBlockRam = false
    )) { dut =>
      val observed = new Observed
      initialize(dut)
      sendConfig(dut, observed, frameId = 31, count = 0,
        blockSize = 4, signed = false)
      runUntilDone(dut, observed, expectedDoneCount = 1)
      assert(observed.headers.toSeq == Seq(HeaderSeen(
        raw = true, signed = false, sampleCount = 0, blockCount = 0,
        leafCount = 0, treeBytes = 0, entropyBits = 0,
        payloadBytes = 0)))

      dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
      dut.io.cfg.bits.frame.frameId.poke(32.U)
      dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.inputItemCount.poke(1.U)
      dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
      dut.io.cfg.bits.frame.sourceItemCount.poke(1.U)
      dut.io.cfg.bits.frame.elementBits.poke(8.U)
      dut.io.cfg.bits.frame.signedData.poke(false.B)
      dut.io.cfg.bits.frame.flags.poke(0.U)
      dut.io.cfg.bits.blockSize.poke(4.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.cfg.ready.expect(true.B)
    }
  }
}
