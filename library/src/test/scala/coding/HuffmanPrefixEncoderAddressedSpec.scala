/*
 * ReMoZ | coding | HuffmanPrefixEncoderAddressedSpec
 *
 * - Match an independent MSB-first oracle under arbitrary stalls.
 * - Reject a conflicting streamed codebook and recover.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Locks the narrow load contract and exact behavior of the addressed core. */
class HuffmanPrefixEncoderAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanPrefixEncoderAddressed"

  private val SymbolBits = 4
  private val MaxFrame = 64
  private val MaxEntries = 8
  private val MaxCodeBits = 8

  private final case class Entry(symbol: Int, code: Int, length: Int)

  private def initialize(dut: HuffmanPrefixEncoderAddressed): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.entry.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def load(
      dut: HuffmanPrefixEncoderAddressed,
      frameId: Int,
      symbolCount: Int,
      entries: Seq[Entry]
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.symbolCount.poke(symbolCount.U)
    dut.io.cfg.bits.entryCount.poke(entries.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peekBoolean()) dut.clock.step()
    dut.io.error.valid.expect(false.B)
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
      while (!dut.io.entry.ready.peekBoolean() && cycles < 10000) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 10000)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.entry.valid.poke(false.B)
    }
  }

  private def expectedBits(
      entries: Seq[Entry],
      symbols: Seq[Int]
  ): Seq[Int] = {
    val bySymbol = entries.map(entry => entry.symbol -> entry).toMap
    symbols.flatMap { symbol =>
      val entry = bySymbol(symbol)
      (entry.length - 1 to 0 by -1).map(bit => (entry.code >> bit) & 1)
    }
  }

  it should "match an independent MSB-first oracle under arbitrary stalls" in {
    test(new HuffmanPrefixEncoderAddressed(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits,
      validateCodebook = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val entries = Seq(
        Entry(1, 0x0, 1),
        Entry(5, 0x2, 2),
        Entry(9, 0x6, 3),
        Entry(14, 0x7, 3)
      )
      val random = new Random(0x41485031)
      val symbols = Seq.fill(40)(entries(random.nextInt(entries.size)).symbol)
      val expected = expectedBits(entries, symbols)
      load(dut, 7, symbols.size, entries)

      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var sendIndex = 0
      var holding = false
      var heldOutput: Option[(Int, Boolean, Boolean)] = None
      var cycles = 0
      while (observed.size < expected.size && cycles < 20000) {
        if (!holding && sendIndex < symbols.size && random.nextInt(3) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.symbol.poke(
          symbols(math.min(sendIndex, symbols.size - 1)).U)
        dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((sendIndex == symbols.size - 1).B)
        dut.io.out.ready.poke((random.nextInt(4) != 0).B)
        dut.io.error.valid.expect(false.B)

        val current = if (dut.io.out.valid.peekBoolean()) Some((
          if (dut.io.out.bits.bit.peekBoolean()) 1 else 0,
          dut.io.out.bits.frameStart.peekBoolean(),
          dut.io.out.bits.frameEnd.peekBoolean()
        )) else None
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

      assert(cycles < 20000)
      assert(sendIndex == symbols.size)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2 && observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
    }
  }

  it should "reject a conflicting streamed codebook and recover" in {
    test(new HuffmanPrefixEncoderAddressed(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits,
      validateCodebook = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)

      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.symbolCount.poke(1.U)
      dut.io.cfg.bits.entryCount.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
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
        while (!dut.io.entry.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.entry.valid.poke(false.B)
      }

      // Code 0 is a prefix of code 00. The conflict is reported after the
      // second entry has been compared serially with the populated table.
      offer(0, Entry(1, 0, 1), end = false)
      offer(1, Entry(2, 0, 2), end = true)
      var sawError = false
      var cycles = 0
      while (!dut.io.cfg.ready.peekBoolean() && cycles < 1000) {
        if (dut.io.error.valid.peekBoolean()) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError && cycles < 1000)

      // A clean one-entry transaction must work immediately after failure.
      load(dut, 2, 1, Seq(Entry(7, 0, 1)))
      dut.io.in.bits.symbol.poke(7.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
      dut.io.out.bits.bit.expect(false.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }

  it should "reject entry framing and missing symbols without leaking output" in {
    test(new HuffmanPrefixEncoderAddressed(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.symbolCount.poke(1.U)
      dut.io.cfg.bits.entryCount.poke(1.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.entry.bits.index.poke(0.U)
      dut.io.entry.bits.entry.symbol.poke(1.U)
      dut.io.entry.bits.entry.code.poke(0.U)
      dut.io.entry.bits.entry.bitLength.poke(1.U)
      dut.io.entry.bits.frameStart.poke(false.B)
      dut.io.entry.bits.frameEnd.poke(true.B)
      dut.io.entry.valid.poke(true.B)
      while (!dut.io.entry.ready.peekBoolean()) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()
      dut.io.entry.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)

      load(dut, 2, 1, Seq(Entry(1, 0, 1)))
      dut.io.in.bits.symbol.poke(2.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
      // Missing-symbol detection follows the synchronous table response.
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
    }
  }
  it should "encode a trusted prevalidated codebook under stalls" in {
    test(new HuffmanPrefixEncoderAddressed(
      SymbolBits, MaxFrame, MaxEntries, MaxCodeBits,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      val entries = Seq(
        Entry(1, 0x0, 1), Entry(5, 0x2, 2),
        Entry(9, 0x6, 3), Entry(14, 0x7, 3))
      val symbols = Seq(14, 1, 9, 5, 14, 5, 1)
      val expected = expectedBits(entries, symbols)
      load(dut, 3, symbols.size, entries)

      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < expected.size && cycles < 5000) {
        if (!holding && sendIndex < symbols.size && cycles % 3 != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        dut.io.in.bits.symbol.poke(
          symbols(math.min(sendIndex, symbols.size - 1)).U)
        dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
        dut.io.in.bits.frameEnd.poke((sendIndex == symbols.size - 1).B)
        dut.io.out.ready.poke((cycles % 4 != 1).B)
        dut.io.error.valid.expect(false.B)

        val inputFire = holding && dut.io.in.ready.peekBoolean()
        val outputFire =
          dut.io.out.valid.peekBoolean() && dut.io.out.ready.peekBoolean()
        if (outputFire) {
          observed += ((
            if (dut.io.out.bits.bit.peekBoolean()) 1 else 0,
            dut.io.out.bits.frameStart.peekBoolean(),
            dut.io.out.bits.frameEnd.peekBoolean()))
        }
        dut.clock.step()
        if (inputFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 5000)
      assert(sendIndex == symbols.size)
      assert(observed.map(_._1).toSeq == expected)
      assert(observed.head._2 && observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
    }
  }

  it should "reject duplicate symbols in checked and trusted modes and recover" in {
    Seq(true, false).foreach { checked =>
      test(new HuffmanPrefixEncoderAddressed(
        SymbolBits, MaxFrame, MaxEntries, MaxCodeBits,
        validateCodebook = checked
      )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        dut.io.cfg.bits.frameId.poke(1.U)
        dut.io.cfg.bits.symbolCount.poke(1.U)
        dut.io.cfg.bits.entryCount.poke(2.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        def offer(index: Int, code: Int, end: Boolean): Unit = {
          dut.io.entry.bits.index.poke(index.U)
          dut.io.entry.bits.entry.symbol.poke(3.U)
          dut.io.entry.bits.entry.code.poke(code.U)
          dut.io.entry.bits.entry.bitLength.poke(1.U)
          dut.io.entry.bits.frameStart.poke((index == 0).B)
          dut.io.entry.bits.frameEnd.poke(end.B)
          dut.io.entry.valid.poke(true.B)
          var waitCycles = 0
          while (!dut.io.entry.ready.peekBoolean() && waitCycles < 2000) {
            dut.io.error.valid.expect(false.B)
            dut.clock.step()
            waitCycles += 1
          }
          assert(waitCycles < 2000)
          dut.clock.step()
          dut.io.entry.valid.poke(false.B)
        }

        offer(0, code = 0, end = false)
        offer(1, code = 1, end = true)
        var sawDuplicateError = false
        var waitCycles = 0
        while (!dut.io.cfg.ready.peekBoolean() && waitCycles < 2000) {
          if (dut.io.error.valid.peekBoolean()) {
            dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
            sawDuplicateError = true
          }
          dut.io.out.valid.expect(false.B)
          dut.clock.step()
          waitCycles += 1
        }
        assert(sawDuplicateError && waitCycles < 2000)

        load(dut, 2, 1, Seq(Entry(7, 1, 1)))
        dut.io.out.ready.poke(true.B)
        dut.io.in.bits.symbol.poke(7.U)
        dut.io.in.bits.frameStart.poke(true.B)
        dut.io.in.bits.frameEnd.poke(true.B)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        while (!dut.io.out.valid.peekBoolean()) dut.clock.step()
        dut.io.out.bits.bit.expect(true.B)
        dut.io.out.bits.frameStart.expect(true.B)
        dut.io.out.bits.frameEnd.expect(true.B)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "retain earlier bits on a later missing symbol and recover by reload" in {
    test(new HuffmanPrefixEncoderAddressed(
      SymbolBits, MaxFrame, MaxEntries, MaxCodeBits,
      validateCodebook = false
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      initialize(dut)
      load(dut, 1, 2, Seq(Entry(1, 2, 2)))
      dut.io.out.ready.poke(true.B)

      dut.io.in.bits.symbol.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      val prefix = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var waitCycles = 0
      while (prefix.size < 2 && waitCycles < 100) {
        if (dut.io.out.valid.peekBoolean()) {
          prefix += ((
            if (dut.io.out.bits.bit.peekBoolean()) 1 else 0,
            dut.io.out.bits.frameStart.peekBoolean(),
            dut.io.out.bits.frameEnd.peekBoolean()))
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        waitCycles += 1
      }
      assert(prefix.toSeq == Seq((1, true, false), (0, false, false)))

      dut.io.in.bits.symbol.poke(2.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peekBoolean()) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)

      load(dut, 2, 1, Seq(Entry(2, 0, 1)))
      dut.io.in.bits.symbol.poke(2.U)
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
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
    }
  }

}
