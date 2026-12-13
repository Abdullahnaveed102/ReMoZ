/*
 * ReMoZ | coding | SparseHuffmanPrefixEncoderSparseLookupReadClientSpec
 *
 * - Encode all 150 symbols from the official HPEZ frame under stalls.
 * - Reject an out-of-order store response and accept a fresh frame.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.io.Source
import scala.util.Random

/** Official-alphabet and malformed-peer coverage for the wide read client. */
class SparseHuffmanPrefixEncoderSparseLookupReadClientSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class Entry(symbol: Int, code: Int, length: Int)

  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0")))

  private def initialize(
      dut: SparseHuffmanPrefixEncoderSparseLookupReadClient): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.codebookRead.ready.poke(false.B)
    dut.io.codebookIn.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def sendDescriptor(
      dut: SparseHuffmanPrefixEncoderSparseLookupReadClient,
      frameId: Int,
      symbolCount: Int,
      entryCount: Int): Unit = {
    dut.io.descriptor.bits.frameId.poke(frameId.U)
    dut.io.descriptor.bits.symbolCount.poke(symbolCount.U)
    dut.io.descriptor.bits.entryCount.poke(entryCount.U)
    dut.io.descriptor.bits.symbolOffset.poke(0.U)
    dut.io.descriptor.bits.stateNum.poke((entryCount + 1).U)
    dut.io.descriptor.bits.nodeCount.poke((2 * entryCount - 1).U)
    dut.io.descriptor.bits.rootIndex.poke((2 * entryCount - 2).U)
    dut.io.descriptor.bits.metadata.poke(0.U)
    dut.io.descriptor.valid.poke(true.B)
    while (!dut.io.descriptor.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
  }

  private def serveCodebook(
      dut: SparseHuffmanPrefixEncoderSparseLookupReadClient,
      entries: IndexedSeq[Entry],
      seed: Int): Unit = {
    val random = new Random(seed)
    var pending: Option[Int] = None
    var served = 0
    var cycles = 0
    while (served < entries.size && cycles < 200000) {
      dut.io.codebookRead.ready.poke((random.nextInt(4) != 0).B)
      dut.io.codebookIn.valid.poke(
        (pending.nonEmpty && random.nextInt(4) != 0).B)
      pending.foreach { index =>
        val entry = entries(index)
        dut.io.codebookIn.bits.index.poke(index.U)
        dut.io.codebookIn.bits.entry.symbol.poke(entry.symbol.U)
        dut.io.codebookIn.bits.entry.code.poke(entry.code.U)
        dut.io.codebookIn.bits.entry.bitLength.poke(entry.length.U)
        dut.io.codebookIn.bits.frameStart.poke((index == 0).B)
        dut.io.codebookIn.bits.frameEnd.poke((index == entries.size - 1).B)
      }
      val requestFire = dut.io.codebookRead.valid.peekBoolean() &&
        dut.io.codebookRead.ready.peekBoolean()
      val requested = dut.io.codebookRead.bits.peek().litValue.toInt
      val responseFire = dut.io.codebookIn.valid.peekBoolean() &&
        dut.io.codebookIn.ready.peekBoolean()
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      if (responseFire) {
        pending = None
        served += 1
      }
      if (requestFire) {
        assert(pending.isEmpty)
        pending = Some(requested)
      }
      cycles += 1
    }
    assert(cycles < 200000 && served == entries.size)
    dut.io.codebookRead.ready.poke(false.B)
    dut.io.codebookIn.valid.poke(false.B)
  }

  behavior of "SparseHuffmanPrefixEncoderSparseLookupReadClient"

  it should "encode all 150 symbols from the official HPEZ frame under stalls" in {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    val symbols = try {
      0 +: source.getLines().collect {
        case line if line.startsWith("QTRACE,") =>
          line.split(',')(5).toInt
      }.toVector
    } finally source.close()
    val alphabet = symbols.distinct.sorted
    val entries = alphabet.zipWithIndex.map { case (symbol, rank) =>
      Entry(symbol, rank, 8)
    }
    assert(symbols.size == 256 && alphabet.size == 150)

    test(new SparseHuffmanPrefixEncoderSparseLookupReadClient(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      metadataBits = 256,
      validateCodebook = false
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.clock.step()
      sendDescriptor(dut, 91, symbols.size, entries.size)
      serveCodebook(dut, entries, 0x4850455a)

      val expected = symbols.flatMap { symbol =>
        val code = entries.find(_.symbol == symbol).get.code
        (7 to 0 by -1).map(bit => (code >> bit) & 1)
      }
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val random = new Random(0x57494445)
      var symbolIndex = 0
      var holding = false
      var heldOutput: Option[(Int, Boolean, Boolean)] = None
      var cycles = 0
      while (observed.size < expected.size && cycles < 1000000) {
        if (!holding && symbolIndex < symbols.size && random.nextInt(4) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.symbol.poke(
          symbols(math.min(symbolIndex, symbols.size - 1)).U)
        dut.io.in.bits.frameStart.poke((symbolIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((symbolIndex == symbols.size - 1).B)
        dut.io.out.ready.poke((random.nextInt(5) != 0).B)
        dut.io.error.valid.expect(false.B)

        val current = if (dut.io.out.valid.peekBoolean()) Some((
          if (dut.io.out.bits.bit.peekBoolean()) 1 else 0,
          dut.io.out.bits.frameStart.peekBoolean(),
          dut.io.out.bits.frameEnd.peekBoolean())) else None
        heldOutput.foreach(previous => assert(current.contains(previous)))
        val inputFire = holding && dut.io.in.ready.peekBoolean()
        val outputFire = current.nonEmpty && dut.io.out.ready.peekBoolean()
        if (outputFire) observed += current.get
        heldOutput = if (current.nonEmpty && !outputFire) current else None
        dut.clock.step()
        if (inputFire) {
          symbolIndex += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 1000000 && symbolIndex == symbols.size)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2 && observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject an out-of-order store response and accept a fresh frame" in {
    test(new SparseHuffmanPrefixEncoderSparseLookupReadClient(
      symbolBits = 16,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      metadataBits = 8,
      validateCodebook = false
    )).withAnnotations(annotations) { dut =>
      initialize(dut)
      dut.io.codebookRead.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      sendDescriptor(dut, 1, 2, 2)
      while (!dut.io.codebookRead.valid.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.codebookIn.bits.index.poke(1.U)
      dut.io.codebookIn.bits.entry.symbol.poke(500.U)
      dut.io.codebookIn.bits.entry.code.poke(0.U)
      dut.io.codebookIn.bits.entry.bitLength.poke(1.U)
      dut.io.codebookIn.bits.frameStart.poke(true.B)
      dut.io.codebookIn.bits.frameEnd.poke(false.B)
      dut.io.codebookIn.valid.poke(true.B)
      while (!dut.io.codebookIn.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.codebookIn.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.busy.expect(false.B)

      // Descriptor admission recovers on the error pulse.
      sendDescriptor(dut, 2, 1, 1)
      serveCodebook(dut, Vector(Entry(60000, 0, 1)), 7)
      dut.io.in.bits.symbol.poke(60000.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
      dut.io.out.bits.bit.expect(false.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }
}
