/*
 * ReMoZ | coding | HuffmanPrefixCodecSpec
 *
 * - Round-trip changing prefix tables under independent stalls.
 * - Emit the exact MSB-first code sequence.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition that atomically forks one codebook to both directions. */
private class HuffmanPrefixRoundTripHarness(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends Module {
  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val bitEnable = Input(Bool())
    val encoderError = Valid(StreamStatus())
    val decoderError = Valid(StreamStatus())
  })

  val encoder = Module(new HuffmanPrefixEncoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  ))
  val decoder = Module(new HuffmanPrefixDecoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  ))

  encoder.io.codebook.valid :=
    io.codebook.valid && decoder.io.codebook.ready
  decoder.io.codebook.valid :=
    io.codebook.valid && encoder.io.codebook.ready
  encoder.io.codebook.bits := io.codebook.bits
  decoder.io.codebook.bits := io.codebook.bits
  io.codebook.ready :=
    encoder.io.codebook.ready && decoder.io.codebook.ready

  encoder.io.in <> io.in
  decoder.io.in.valid := encoder.io.out.valid && io.bitEnable
  decoder.io.in.bits  := encoder.io.out.bits
  encoder.io.out.ready := decoder.io.in.ready && io.bitEnable
  io.out <> decoder.io.out

  io.encoderError := encoder.io.error
  io.decoderError := decoder.io.error
}

/** Locks bit ordering, changing codebooks, and end-to-end stall behavior. */
class HuffmanPrefixCodecSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the explicit-codebook Huffman pair"

  private val SymbolBits = 8
  private val MaxFrame = 64
  private val MaxEntries = 4
  private val MaxCodeBits = 8

  private case class Entry(symbol: Int, code: Int, length: Int)

  private def pokeCodebook(
      bits: HuffmanCodebook,
      frameId: Int,
      symbolCount: Int,
      entries: Seq[Entry]
  ): Unit = {
    bits.frameId.poke(frameId.U)
    bits.symbolCount.poke(symbolCount.U)
    bits.entryCount.poke(entries.size.U)
    for (i <- 0 until MaxEntries) {
      val entry = entries.lift(i).getOrElse(Entry(0, 0, 0))
      bits.entries(i).symbol.poke(entry.symbol.U)
      bits.entries(i).code.poke(entry.code.U)
      bits.entries(i).bitLength.poke(entry.length.U)
    }
  }

  it should "round-trip changing prefix tables under independent stalls" in {
    test(new HuffmanPrefixRoundTripHarness(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      val random = new Random(0x48ff10)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]

      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.bitEnable.poke(false.B)

      def runFrame(
          frameId: Int,
          entries: Seq[Entry],
          symbols: Seq[Int]
      ): Unit = {
        pokeCodebook(
          dut.io.codebook.bits,
          frameId,
          symbols.size,
          entries
        )
        dut.io.codebook.valid.poke(true.B)
        while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.codebook.valid.poke(false.B)

        observed.clear()
        var sendIndex = 0
        var offering = false
        var cycles = 0
        while (observed.size < symbols.size && cycles < 10000) {
          if (!offering && sendIndex < symbols.size && random.nextBoolean()) {
            offering = true
          }
          dut.io.in.valid.poke(offering.B)
          if (sendIndex < symbols.size) {
            dut.io.in.bits.symbol.poke(symbols(sendIndex).U)
            dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
            dut.io.in.bits.frameEnd.poke(
              (sendIndex == symbols.size - 1).B
            )
          }

          dut.io.bitEnable.poke(random.nextBoolean().B)
          dut.io.out.ready.poke(random.nextBoolean().B)

          dut.io.encoderError.valid.expect(false.B)
          dut.io.decoderError.valid.expect(false.B)

          val inFire =
            offering && dut.io.in.ready.peek().litToBoolean
          val outFire =
            dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean
          if (outFire) {
            observed += ((
              dut.io.out.bits.symbol.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            ))
          }

          dut.clock.step()
          if (inFire) {
            sendIndex += 1
            offering = false
          }
          cycles += 1
        }

        assert(cycles < 10000)
        assert(sendIndex == symbols.size)
        assert(observed.map(_._1).toSeq == symbols)
        assert(observed.zipWithIndex.forall { case ((_, start, end), i) =>
          start == (i == 0) && end == (i == symbols.size - 1)
        })

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.bitEnable.poke(false.B)
      }

      val fourSymbolBook = Seq(
        Entry(3, 0x0, 1),
        Entry(5, 0x2, 2),
        Entry(9, 0x6, 3),
        Entry(12, 0x7, 3)
      )
      val randomSymbols =
        Seq.fill(40)(fourSymbolBook(random.nextInt(4)).symbol)
      runFrame(4, fourSymbolBook, randomSymbols)
      runFrame(5, Seq(Entry(7, 0, 1)), Seq.fill(11)(7))
    }
  }

  it should "emit the exact MSB-first code sequence" in {
    test(new HuffmanPrefixEncoder(
      SymbolBits,
      MaxFrame,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      val entries = Seq(
        Entry(3, 0x0, 1),
        Entry(5, 0x2, 2),
        Entry(9, 0x6, 3),
        Entry(12, 0x7, 3)
      )
      val symbols = Seq(3, 5, 9, 12)
      val expectedBits = Seq(0, 1, 0, 1, 1, 0, 1, 1, 1)
      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]

      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      pokeCodebook(dut.io.codebook.bits, 1, symbols.size, entries)
      dut.io.codebook.valid.poke(true.B)
      while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.codebook.valid.poke(false.B)

      var sendIndex = 0
      var cycles = 0
      while (observed.size < expectedBits.size && cycles < 200) {
        if (sendIndex < symbols.size) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.symbol.poke(symbols(sendIndex).U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (sendIndex == symbols.size - 1).B
          )
        } else {
          dut.io.in.valid.poke(false.B)
        }

        val inFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += ((
            if (dut.io.out.bits.bit.peek().litToBoolean) 1 else 0,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        if (inFire) sendIndex += 1
        cycles += 1
      }

      assert(observed.map(_._1).toSeq == expectedBits)
      assert(observed.head._2)
      assert(observed.last._3)
      assert(observed.drop(1).forall(!_._2))
      assert(observed.dropRight(1).forall(!_._3))
    }
  }

  it should "support a true one-entry codebook capacity" in {
    test(new HuffmanPrefixRoundTripHarness(
      symbolBits = 8,
      maxFrameSymbols = 8,
      maxCodeEntries = 1,
      maxCodeBits = 1
    )) { dut =>
      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.bitEnable.poke(true.B)
      dut.io.out.ready.poke(true.B)

      dut.io.codebook.bits.frameId.poke(1.U)
      dut.io.codebook.bits.symbolCount.poke(3.U)
      dut.io.codebook.bits.entryCount.poke(1.U)
      dut.io.codebook.bits.entries(0).symbol.poke(7.U)
      dut.io.codebook.bits.entries(0).code.poke(0.U)
      dut.io.codebook.bits.entries(0).bitLength.poke(1.U)
      dut.io.codebook.valid.poke(true.B)
      while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.codebook.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var sent = 0
      var cycles = 0
      while (observed.size < 3 && cycles < 100) {
        if (sent < 3) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.symbol.poke(7.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == 2).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        val inFire =
          dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
        val outFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          observed += dut.io.out.bits.symbol.peek().litValue.toInt
        }
        dut.io.encoderError.valid.expect(false.B)
        dut.io.decoderError.valid.expect(false.B)
        dut.clock.step()
        if (inFire) sent += 1
        cycles += 1
      }

      assert(observed.toSeq == Seq(7, 7, 7))
    }
  }
}
