/*
 * ReMoZ | peh | PredictiveEscapeHuffmanPayloadFormatSpec
 *
 * - Serialize tree, MSB entropy, and ordered side bytes exactly.
 * - Reject malformed headers without leaking bytes and recover.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.{
  PredictiveEscapeEntropyAnalysis,
  PredictiveEscapeHeader,
  PredictiveEscapeMode,
  StreamStatus
}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Exact Huffman section order, composition stalls, padding, and recovery. */
class PredictiveEscapeHuffmanPayloadFormatSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the PEH1 Huffman payload boundary"

  private val MaxFrame = 8
  private val MaxEntries = 4
  private val MaxCodeBits = 3
  private val codes = Seq(0, 1, 1, 0, 1)
  private val side = Seq(0x1234, 0xabcd)
  private val treeBytes = Seq(0, 1, 0, 1, 1)
  private val entropyByte = 0x68 // bits 0,1,1,0,1 then three zero pad bits
  private val golden = treeBytes ++ Seq(entropyByte, 0x34, 0x12, 0xcd, 0xab)
  private val metadata = (BigInt(5) << 32) | 1

  private def pokeHeader(header: PredictiveEscapeHeader): Unit = {
    header.mode.poke(PredictiveEscapeMode.huffman)
    header.signedData.poke(false.B)
    header.sampleBytes.poke(2.U)
    header.frameId.poke(0x33.U)
    header.sampleCount.poke(codes.size.U)
    header.errorBound.poke(1.U)
    header.restartInterval.poke(5.U)
    header.sideCount.poke(side.size.U)
    header.leafCount.poke(2.U)
    header.treeBytes.poke(treeBytes.size.U)
    header.entropyBitCount.poke(codes.size.U)
    header.payloadByteCount.poke(golden.size.U)
  }

  private def sendHeader(
      port: DecoupledIO[PredictiveEscapeHeader],
      clock: Clock
  ): Unit = {
    pokeHeader(port.bits)
    port.valid.poke(true.B)
    while (!port.ready.peek().litToBoolean) clock.step()
    clock.step()
    port.valid.poke(false.B)
  }

  private def pokeFrame(
      dut: PredictiveEscapeHuffmanPayloadSerializer
  ): Unit = {
    dut.io.frame.bits.frameId.poke(0x33.U)
    dut.io.frame.bits.denseCount.poke(codes.size.U)
    dut.io.frame.bits.sideCount.poke(side.size.U)
    dut.io.frame.bits.metadata.poke(metadata.U)
    for (index <- 0 until MaxFrame) {
      val used = index < codes.size
      val code = if (used) codes(index) else 0
      dut.io.frame.bits.denseData(index).poke(code.U)
      dut.io.frame.bits.denseNeedsSide(index).poke((used && code == 0).B)
      dut.io.frame.bits.sideData(index).poke(
        (if (index < side.size) side(index) else 0).U)
    }
  }

  private def pokeAnalysis(
      analysis: PredictiveEscapeEntropyAnalysis,
      entropyBits: Int = codes.size
  ): Unit = {
    analysis.frameId.poke(0x33.U)
    analysis.sampleCount.poke(codes.size.U)
    analysis.sideCount.poke(side.size.U)
    analysis.entropyBitCount.poke(entropyBits.U)

    analysis.codebook.frameId.poke(0x33.U)
    analysis.codebook.symbolCount.poke(codes.size.U)
    analysis.codebook.entryCount.poke(2.U)
    for (index <- 0 until MaxEntries) {
      analysis.codebook.entries(index).symbol.poke(
        (if (index == 1) 1 else 0).U)
      analysis.codebook.entries(index).code.poke(
        (if (index == 1) 1 else 0).U)
      analysis.codebook.entries(index).bitLength.poke(
        (if (index < 2) 1 else 0).U)
    }

    analysis.tree.frameId.poke(0x33.U)
    analysis.tree.symbolCount.poke(codes.size.U)
    analysis.tree.symbolOffset.poke(0.U)
    analysis.tree.stateNum.poke(2.U)
    analysis.tree.nodeCount.poke(3.U)
    analysis.tree.rootIndex.poke(2.U)
    for (index <- 0 until 2 * MaxEntries - 1) {
      val leaf = index < 2
      val root = index == 2
      analysis.tree.nodes(index).terminal.poke(leaf.B)
      analysis.tree.nodes(index).symbol.poke(
        (if (index == 1) 1 else 0).U)
      analysis.tree.nodes(index).leftValid.poke(root.B)
      analysis.tree.nodes(index).rightValid.poke(root.B)
      analysis.tree.nodes(index).leftIndex.poke(0.U)
      analysis.tree.nodes(index).rightIndex.poke((if (root) 1 else 0).U)
    }
  }

  private def sendBytes(
      dut: PredictiveEscapeHuffmanPayloadParser,
      bytes: Seq[Int]
  ): Unit = {
    var index = 0
    var cycles = 0
    while (index < bytes.size && cycles < 20000) {
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(bytes(index).U)
      dut.io.in.bits.nBytes.poke(1.U)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bytes.size - 1).B)
      val fire = dut.io.in.ready.peek().litToBoolean
      dut.clock.step()
      if (fire) index += 1
      cycles += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(index == bytes.size, s"accepted $index/${bytes.size} payload bytes")
  }

  it should "serialize tree, MSB entropy, and ordered side bytes exactly" in {
    test(new PredictiveEscapeHuffmanPayloadSerializer(
      16, signedData = false, MaxFrame, MaxEntries, MaxCodeBits)) { dut =>
      val random = new Random(0x48554631)
      dut.io.cfg.valid.poke(false.B)
      dut.io.frame.valid.poke(false.B)
      dut.io.analysis.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      sendHeader(dut.io.cfg, dut.clock)
      pokeFrame(dut)
      dut.io.frame.valid.poke(true.B)
      while (!dut.io.frame.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.frame.valid.poke(false.B)
      pokeAnalysis(dut.io.analysis.bits)
      dut.io.analysis.valid.poke(true.B)
      while (!dut.io.analysis.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.analysis.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 20000) {
        val ready = random.nextBoolean()
        dut.io.out.ready.poke(ready.B)
        dut.io.error.valid.expect(false.B)
        if (ready && dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.nBytes.expect(1.U)
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == golden.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      assert(observed.toSeq == golden)
    }
  }

  it should "reject malformed headers without leaking bytes and recover" in {
    test(new PredictiveEscapeHuffmanPayloadSerializer(
      16, signedData = false, MaxFrame, MaxEntries, MaxCodeBits)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.frame.valid.poke(false.B)
      dut.io.analysis.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      // A mismatched payload size violates exact PEH1 header arithmetic and
      // must be rejected before either retained input is requested.
      pokeHeader(dut.io.cfg.bits)
      dut.io.cfg.bits.payloadByteCount.poke((golden.size + 1).U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.io.out.valid.expect(false.B)
      dut.io.frame.ready.expect(false.B)
      dut.io.analysis.ready.expect(false.B)
      dut.clock.step()

      sendHeader(dut.io.cfg, dut.clock)
      pokeFrame(dut)
      dut.io.frame.valid.poke(true.B)
      while (!dut.io.frame.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.frame.valid.poke(false.B)
      pokeAnalysis(dut.io.analysis.bits)
      dut.io.analysis.valid.poke(true.B)
      while (!dut.io.analysis.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.analysis.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 20000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
          dut.io.out.bits.frameEnd.expect(
            (observed.size == golden.size - 1).B)
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      assert(observed.toSeq == golden)
    }
  }

  it should "parse the exact payload into canonical dense and side storage" in {
    test(new PredictiveEscapeHuffmanPayloadParser(
      16, signedData = false, MaxFrame, MaxEntries, MaxCodeBits))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      sendHeader(dut.io.cfg, dut.clock)
      sendBytes(dut, golden)

      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      for (_ <- 0 until 3) {
        dut.io.out.bits.frameId.expect(0x33.U)
        dut.io.out.bits.denseCount.expect(codes.size.U)
        dut.io.out.bits.sideCount.expect(side.size.U)
        dut.io.out.bits.metadata.expect(metadata.U)
        for (index <- 0 until MaxFrame) {
          val used = index < codes.size
          val code = if (used) codes(index) else 0
          dut.io.out.bits.denseData(index).expect(code.U)
          dut.io.out.bits.denseNeedsSide(index).expect(
            (used && code == 0).B)
          dut.io.out.bits.sideData(index).expect(
            (if (index < side.size) side(index) else 0).U)
        }
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
    }
  }

  it should "reject nonzero entropy padding and recover on a new payload" in {
    test(new PredictiveEscapeHuffmanPayloadParser(
      16, signedData = false, MaxFrame, MaxEntries, MaxCodeBits))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      sendHeader(dut.io.cfg, dut.clock)

      val malformedPrefix = treeBytes ++ Seq(entropyByte | 1)
      var index = 0
      var cycles = 0
      var sawError = false
      while (!sawError && cycles < 20000) {
        if (index < malformedPrefix.size) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke(malformedPrefix(index).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke(false.B)
          val fire = dut.io.in.ready.peek().litToBoolean
          if (fire) index += 1
        } else {
          dut.io.in.valid.poke(false.B)
        }
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(index == malformedPrefix.size && sawError)
      dut.io.in.valid.poke(false.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()

      sendHeader(dut.io.cfg, dut.clock)
      sendBytes(dut, golden)
      cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 20000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
    }
  }

  it should "reject stale analysis metadata without leaking payload bytes" in {
    test(new PredictiveEscapeHuffmanPayloadSerializer(
      16, signedData = false, MaxFrame, MaxEntries, MaxCodeBits,
      useAddressedFrameReader = true,
      useExplicitFrameBlockRam = true)).withAnnotations(
        Seq(VerilatorBackendAnnotation)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.frame.valid.poke(false.B)
      dut.io.analysis.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      sendHeader(dut.io.cfg, dut.clock)
      pokeFrame(dut)
      dut.io.frame.valid.poke(true.B)
      while (!dut.io.frame.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.frame.valid.poke(false.B)
      pokeAnalysis(dut.io.analysis.bits, entropyBits = codes.size + 1)
      dut.io.analysis.valid.poke(true.B)
      dut.clock.step()
      // Artifact capture is unconditional; identity is checked from the
      // registered record on the following cycle.
      dut.io.error.valid.expect(false.B)
      dut.io.analysis.valid.poke(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.error.valid.expect(false.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) {
        dut.io.error.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.clock.step()
      }

      sendHeader(dut.io.cfg, dut.clock)
      pokeFrame(dut)
      dut.io.frame.valid.poke(true.B)
      while (!dut.io.frame.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.frame.valid.poke(false.B)
      pokeAnalysis(dut.io.analysis.bits)
      dut.io.analysis.valid.poke(true.B)
      while (!dut.io.analysis.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.analysis.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var cycles = 0
      while (observed.size < golden.size && cycles < 20000) {
        dut.io.error.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 20000)
      assert(observed.toSeq == golden)
    }
  }
}
