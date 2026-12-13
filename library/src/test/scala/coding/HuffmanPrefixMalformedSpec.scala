/*
 * ReMoZ | coding | HuffmanPrefixMalformedSpec
 *
 * - Reject non-prefix-free and noncanonical books then recover.
 * - Reject truncation, impossible prefixes, and missing final markers.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises codebook, symbol, prefix, and physical-frame recovery failures. */
class HuffmanPrefixMalformedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "HuffmanPrefixEncoder validation"

  private val SymbolBits = 8
  private val MaxFrame = 16
  private val MaxEntries = 4
  private val MaxCodeBits = 8

  private case class Entry(symbol: Int, code: Int, length: Int)

  private def pokeCodebook(
      bits: HuffmanCodebook,
      symbolCount: Int,
      entries: Seq[Entry],
      dirtyInactive: Boolean = false
  ): Unit = {
    bits.frameId.poke(1.U)
    bits.symbolCount.poke(symbolCount.U)
    bits.entryCount.poke(entries.size.U)
    for (i <- 0 until MaxEntries) {
      val entry = entries.lift(i).getOrElse(
        if (dirtyInactive && i == MaxEntries - 1) Entry(99, 1, 1)
        else Entry(0, 0, 0)
      )
      bits.entries(i).symbol.poke(entry.symbol.U)
      bits.entries(i).code.poke(entry.code.U)
      bits.entries(i).bitLength.poke(entry.length.U)
    }
  }

  it should "reject non-prefix-free and noncanonical books then recover" in {
    test(new HuffmanPrefixEncoder(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def offerBook(
          symbols: Int,
          entries: Seq[Entry],
          expectError: Boolean,
          dirtyInactive: Boolean = false
      ): Unit = {
        pokeCodebook(
          dut.io.codebook.bits,
          symbols,
          entries,
          dirtyInactive
        )
        dut.io.codebook.valid.poke(true.B)
        while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
        }
        dut.clock.step()
        dut.io.codebook.valid.poke(false.B)
      }

      // 0 is a prefix of 00.
      offerBook(
        1,
        Seq(Entry(1, 0, 1), Entry(2, 0, 2)),
        expectError = true
      )
      offerBook(
        1,
        Seq(Entry(1, 0, 1)),
        expectError = true,
        dirtyInactive = true
      )

      offerBook(1, Seq(Entry(1, 0, 1)), expectError = false)
      dut.io.in.bits.symbol.poke(3.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      offerBook(1, Seq(Entry(1, 0, 1)), expectError = false)
      dut.io.in.bits.symbol.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.bit.expect(false.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }

  behavior of "HuffmanPrefixDecoder validation"

  it should "reject truncation, impossible prefixes, and missing final markers" in {
    test(new HuffmanPrefixDecoder(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)

      def offerBook(symbolCount: Int, entries: Seq[Entry]): Unit = {
        pokeCodebook(dut.io.codebook.bits, symbolCount, entries)
        dut.io.codebook.valid.poke(true.B)
        while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        dut.io.codebook.valid.poke(false.B)
      }

      def offerBit(
          bit: Boolean,
          start: Boolean,
          end: Boolean,
          expectError: Boolean
      ): Unit = {
        dut.io.in.bits.bit.poke(bit.B)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        dut.io.in.ready.expect(true.B)
        dut.io.error.valid.expect(expectError.B)
        if (expectError) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
        }
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      val incompleteBook = Seq(Entry(1, 0, 1), Entry(2, 2, 2))

      // The prefix "1" needs another bit, so ending the frame here truncates it.
      offerBook(1, incompleteBook)
      offerBit(bit = true, start = true, end = true, expectError = true)

      // "11" is not assigned and is not a prefix of any longer entry.
      offerBook(1, incompleteBook)
      offerBit(bit = true, start = true, end = false, expectError = false)
      offerBit(bit = true, start = false, end = false, expectError = true)

      // A complete final symbol must carry the physical frame-end marker.
      offerBook(1, Seq(Entry(7, 0, 1)))
      offerBit(bit = false, start = true, end = false, expectError = true)

      // Clean recovery after all terminal failures.
      offerBook(1, Seq(Entry(7, 0, 1)))
      offerBit(bit = false, start = true, end = true, expectError = false)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.symbol.expect(7.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
    }
  }
}
