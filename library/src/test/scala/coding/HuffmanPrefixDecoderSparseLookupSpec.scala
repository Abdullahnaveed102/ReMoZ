/*
 * ReMoZ | coding | HuffmanPrefixDecoderSparseLookupSpec
 *
 * - Invert variable-length MSB codes under arbitrary stalls.
 * - Decode the complete 150-symbol official HPEZ alphabet.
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

/** Reciprocal, malformed-stream, and official HPEZ alphabet coverage. */
class HuffmanPrefixDecoderSparseLookupSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class Entry(symbol: Int, code: Int, length: Int)

  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0")))

  private def initialize(dut: HuffmanPrefixDecoderSparseLookup): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.entry.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def load(
      dut: HuffmanPrefixDecoderSparseLookup,
      frameId: Int,
      symbolCount: Int,
      entries: Seq[Entry]
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.entryCount.poke(entries.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    entries.zipWithIndex.foreach { case (entry, index) =>
      dut.io.entry.bits.index.poke(index.U)
      dut.io.entry.bits.entry.symbol.poke(entry.symbol.U)
      dut.io.entry.bits.entry.code.poke(entry.code.U)
      dut.io.entry.bits.entry.bitLength.poke(entry.length.U)
      dut.io.entry.bits.frameStart.poke((index == 0).B)
      dut.io.entry.bits.frameEnd.poke((index == entries.size - 1).B)
      dut.io.entry.valid.poke(true.B)
      var cycles = 0
      while (!dut.io.entry.ready.peekBoolean() && cycles < 200000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200000)
      dut.clock.step()
      dut.io.entry.valid.poke(false.B)
    }
  }

  private def bitsFor(
      entries: Seq[Entry],
      symbols: Seq[Int]
  ): Seq[Int] = {
    val table = entries.map(entry => entry.symbol -> entry).toMap
    symbols.flatMap { symbol =>
      val entry = table(symbol)
      (entry.length - 1 to 0 by -1).map(bit => (entry.code >> bit) & 1)
    }
  }

  private def decode(
      dut: HuffmanPrefixDecoderSparseLookup,
      bits: Seq[Int],
      symbolCount: Int,
      seed: Int
  ): Seq[(Int, Boolean, Boolean)] = {
    val random = new Random(seed)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var bitIndex = 0
    var holding = false
    var heldOutput: Option[(Int, Boolean, Boolean)] = None
    var cycles = 0
    while ((bitIndex < bits.size || holding ||
        observed.size < symbolCount) && cycles < 3000000) {
      if (!holding && bitIndex < bits.size && random.nextInt(4) != 0)
        holding = true
      dut.io.in.valid.poke(holding.B)
      dut.io.in.bits.bit.poke(
        (bits(math.min(bitIndex, bits.size - 1)) != 0).B)
      dut.io.in.bits.frameStart.poke((bitIndex == 0).B)
      dut.io.in.bits.frameEnd.poke((bitIndex == bits.size - 1).B)
      dut.io.out.ready.poke((random.nextInt(5) != 0).B)
      dut.io.error.valid.expect(false.B)

      val current = if (dut.io.out.valid.peekBoolean()) Some((
        dut.io.out.bits.symbol.peekInt().toInt,
        dut.io.out.bits.frameStart.peekBoolean(),
        dut.io.out.bits.frameEnd.peekBoolean())) else None
      heldOutput.foreach(previous => assert(current.contains(previous)))
      val inputFire = holding && dut.io.in.ready.peekBoolean()
      val outputFire = current.nonEmpty && dut.io.out.ready.peekBoolean()
      if (outputFire) observed += current.get
      heldOutput = if (current.nonEmpty && !outputFire) current else None

      dut.clock.step()
      if (inputFire) {
        bitIndex += 1
        holding = false
      }
      cycles += 1
    }
    assert(cycles < 3000000)
    assert(bitIndex == bits.size)
    observed.toSeq
  }

  behavior of "HuffmanPrefixDecoderSparseLookup"

  it should "invert variable-length MSB codes under arbitrary stalls" in {
    test(new HuffmanPrefixDecoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 64,
      maxCodeEntries = 8,
      maxCodeBits = 8,
      validateCodebook = true
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      val entries = Seq(
        Entry(3, 0, 1), Entry(511, 2, 2),
        Entry(4097, 6, 3), Entry(65000, 7, 3))
      val random = new Random(0x4445434f)
      val symbols = Seq.fill(40)(entries(random.nextInt(entries.size)).symbol)
      load(dut, 8, symbols.size, entries)
      val observed = decode(dut, bitsFor(entries, symbols),
        symbols.size, 0x53504152)
      assert(observed.map(_._1) == symbols)
      assert(observed.head._2 && observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
    }
  }

  it should "decode the complete 150-symbol official HPEZ alphabet" in {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    val traceSymbols = try {
      0 +: source.getLines().collect {
        case line if line.startsWith("QTRACE,") => line.split(',')(5).toInt
      }.toVector
    } finally source.close()
    val symbols = traceSymbols.distinct.sorted
    val entries = symbols.zipWithIndex.map {
      case (symbol, rank) => Entry(symbol, rank, 8)
    }
    assert(traceSymbols.size == 256)
    assert(symbols.size == 150 && entries.size == 150)

    test(new HuffmanPrefixDecoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 8,
      validateCodebook = false
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      load(dut, 81, symbols.size, entries)
      val observed = decode(dut, bitsFor(entries, symbols),
        symbols.size, 0x4850455a)
      assert(observed.map(_._1) == symbols)
      assert(observed.head._2 && observed.last._3)
    }
  }

  it should "reject a physically early terminal bit and accept a reload" in {
    test(new HuffmanPrefixDecoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      validateCodebook = true
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      val entries = Seq(
        Entry(1, 0, 1), Entry(2, 2, 2), Entry(3, 3, 2))
      load(dut, 1, 3, entries)

      dut.io.in.bits.bit.poke(true.B)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var sawError = false
      var cycles = 0
      while (!dut.io.cfg.ready.peekBoolean() && cycles < 100) {
        dut.clock.step()
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        cycles += 1
      }
      assert(sawError && cycles < 100)

      load(dut, 2, 1, Seq(Entry(65000, 0, 1)))
      val observed = decode(dut, Seq(0), 1, 2)
      assert(observed == Seq((65000, true, true)))
    }
  }
}
