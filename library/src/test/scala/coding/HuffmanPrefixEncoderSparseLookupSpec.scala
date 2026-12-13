/*
 * ReMoZ | coding | HuffmanPrefixEncoderSparseLookupSpec
 *
 * - Match an independent MSB-first oracle under arbitrary stalls.
 * - Cover all 150 wide symbols in the official HPEZ oracle frame.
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

/** Behavioral and HPEZ-alphabet coverage for sparse wide-symbol lookup. */
class HuffmanPrefixEncoderSparseLookupSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private final case class Entry(symbol: Int, code: Int, length: Int)

  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0")))

  private def initialize(dut: HuffmanPrefixEncoderSparseLookup): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.entry.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def load(
      dut: HuffmanPrefixEncoderSparseLookup,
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
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200000)
      dut.clock.step()
      dut.io.entry.valid.poke(false.B)
    }
  }

  private def expectedBits(entries: Seq[Entry], symbols: Seq[Int]): Seq[Int] = {
    val table = entries.map(entry => entry.symbol -> entry).toMap
    symbols.flatMap { symbol =>
      val entry = table(symbol)
      (entry.length - 1 to 0 by -1).map(bit => (entry.code >> bit) & 1)
    }
  }

  private def encode(
      dut: HuffmanPrefixEncoderSparseLookup,
      symbols: Seq[Int],
      seed: Int
  ): Seq[(Int, Boolean, Boolean)] = {
    val random = new Random(seed)
    val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
    var sendIndex = 0
    var holding = false
    var heldOutput: Option[(Int, Boolean, Boolean)] = None
    var cycles = 0
    while ((sendIndex < symbols.size || holding ||
        !dut.io.cfg.ready.peekBoolean()) && cycles < 1000000) {
      if (!holding && sendIndex < symbols.size && random.nextInt(4) != 0)
        holding = true
      dut.io.in.valid.poke(holding.B)
      dut.io.in.bits.symbol.poke(
        symbols(math.min(sendIndex, symbols.size - 1)).U)
      dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
      dut.io.in.bits.frameEnd.poke((sendIndex == symbols.size - 1).B)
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
        sendIndex += 1
        holding = false
      }
      cycles += 1
    }
    assert(cycles < 1000000)
    assert(sendIndex == symbols.size)
    observed.toSeq
  }

  behavior of "HuffmanPrefixEncoderSparseLookup"

  it should "match an independent MSB-first oracle under arbitrary stalls" in {
    test(new HuffmanPrefixEncoderSparseLookup(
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
      val random = new Random(0x53504152)
      val symbols = Seq.fill(40)(entries(random.nextInt(entries.size)).symbol)
      load(dut, 7, symbols.size, entries)
      val observed = encode(dut, symbols, 0x4c4f4f4b)
      assert(observed.map(_._1) == expectedBits(entries, symbols))
      assert(observed.head._2 && observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
    }
  }

  it should "cover all 150 wide symbols in the official HPEZ oracle frame" in {
    val source = Source.fromFile(
      "src/test/resources/hpez/hpez_q2_reference_trace.csv")
    val symbols = try {
      0 +: source.getLines().collect {
        case line if line.startsWith("QTRACE,") => line.split(',')(5).toInt
      }.toVector
    } finally source.close()
    val alphabet = symbols.distinct.sorted
    assert(symbols.size == 256)
    assert(alphabet.size == 150)
    val entries = alphabet.zipWithIndex.map { case (symbol, rank) =>
      Entry(symbol, rank, 8)
    }

    test(new HuffmanPrefixEncoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 8,
      validateCodebook = false
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      load(dut, 81, symbols.size, entries)
      val observed = encode(dut, symbols, 0x4850455a)
      assert(observed.size == 2048)
      assert(observed.map(_._1) == expectedBits(entries, symbols))
      assert(observed.head._2 && observed.last._3)
    }
  }

  it should "reject prefix conflicts and recover for the next codebook" in {
    test(new HuffmanPrefixEncoderSparseLookup(
      symbolBits = 16,
      maxFrameSymbols = 8,
      maxCodeEntries = 4,
      maxCodeBits = 4,
      validateCodebook = true
    )).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      initialize(dut)
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.symbolCount.poke(2.U)
      dut.io.cfg.bits.entryCount.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      def offer(index: Int, entry: Entry, end: Boolean): Unit = {
        dut.io.entry.bits.index.poke(index.U)
        dut.io.entry.bits.entry.symbol.poke(entry.symbol.U)
        dut.io.entry.bits.entry.code.poke(entry.code.U)
        dut.io.entry.bits.entry.bitLength.poke(entry.length.U)
        dut.io.entry.bits.frameStart.poke((index == 0).B)
        dut.io.entry.bits.frameEnd.poke(end.B)
        dut.io.entry.valid.poke(true.B)
        var waitCycles = 0
        while (!dut.io.entry.ready.peekBoolean() && waitCycles < 20) {
          dut.clock.step()
          waitCycles += 1
        }
        assert(waitCycles < 20, s"entry $index did not become ready")
        dut.clock.step()
        dut.io.entry.valid.poke(false.B)
      }

      offer(0, Entry(1, 0, 1), end = false)
      offer(1, Entry(2, 0, 2), end = true)
      var sawError = false
      var cycles = 0
      while (!dut.io.cfg.ready.peekBoolean() && cycles < 20) {
        dut.clock.step()
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
          sawError = true
        }
        cycles += 1
      }
      assert(sawError && cycles < 20)

      load(dut, 2, 1, Seq(Entry(65000, 0, 1)))
      val observed = encode(dut, Seq(65000), 3)
      assert(observed == Seq((0, true, true)))
    }
  }
}
