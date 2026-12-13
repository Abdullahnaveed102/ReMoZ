/*
 * ReMoZ | coding | MsbHuffmanComposedRoundTripSpec
 *
 * - Round-trip repeated non-byte-aligned frames under independent stalls.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only parent for the fully connected explicit-codebook byte round trip.
  *
  * The parent atomically forks the codebook and counted-byte configuration.
  * In production that coordination, frame discard, and status aggregation
  * remain explicit controller responsibilities rather than hidden data edges.
  */
private class MsbHuffmanByteRoundTripHarness(
    symbolBits: Int,
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int,
    frameIdBits: Int = 16
) extends Module {
  private val maxBits = maxFrameSymbols * maxCodeBits

  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits
    )))
    val cfg = Flipped(Decoupled(new EntropyByteUnpackConfig(
      maxBits,
      frameIdBits
    )))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropySymbolBeat(symbolBits))
    val info = Decoupled(new EntropyByteFrameInfo(maxBits, frameIdBits))
    val byteEnable = Input(Bool())
    val decoderBitEnable = Input(Bool())
    val encoderError = Valid(StreamStatus())
    val packerError = Valid(StreamStatus())
    val unpackerError = Valid(StreamStatus())
    val decoderError = Valid(StreamStatus())
  })

  val encoder = Module(new HuffmanPrefixEncoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))
  val packer = Module(new MsbEntropyBitToByte(maxBits, frameIdBits))
  val unpacker = Module(new MsbByteToEntropyBit(maxBits, frameIdBits))
  val decoder = Module(new HuffmanPrefixDecoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    frameIdBits
  ))

  encoder.io.codebook.valid :=
    io.codebook.valid && decoder.io.codebook.ready
  decoder.io.codebook.valid :=
    io.codebook.valid && encoder.io.codebook.ready
  encoder.io.codebook.bits := io.codebook.bits
  decoder.io.codebook.bits := io.codebook.bits
  io.codebook.ready :=
    encoder.io.codebook.ready && decoder.io.codebook.ready

  packer.io.cfg.valid := io.cfg.valid && unpacker.io.cfg.ready
  unpacker.io.cfg.valid := io.cfg.valid && packer.io.cfg.ready
  packer.io.cfg.bits := io.cfg.bits
  unpacker.io.cfg.bits := io.cfg.bits
  io.cfg.ready := packer.io.cfg.ready && unpacker.io.cfg.ready

  encoder.io.in <> io.in
  packer.io.in <> encoder.io.out

  unpacker.io.in.valid := packer.io.out.valid && io.byteEnable
  unpacker.io.in.bits := packer.io.out.bits
  packer.io.out.ready := unpacker.io.in.ready && io.byteEnable

  decoder.io.in.valid := unpacker.io.out.valid && io.decoderBitEnable
  decoder.io.in.bits := unpacker.io.out.bits
  unpacker.io.out.ready := decoder.io.in.ready && io.decoderBitEnable

  io.out <> decoder.io.out
  io.info <> packer.io.info
  io.encoderError := encoder.io.error
  io.packerError := packer.io.error
  io.unpackerError := unpacker.io.error
  io.decoderError := decoder.io.error
}

/**
  * Proves the native four-node graph with real RTL, non-byte-aligned frames,
  * repeated codebooks, independent stalls, and stable reserved outputs.
  */
class MsbHuffmanComposedRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the connected MSB Huffman byte round trip"

  private val SymbolBits = 8
  private val MaxFrameSymbols = 64
  private val MaxCodeEntries = 4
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
    for (i <- 0 until MaxCodeEntries) {
      val entry = entries.lift(i).getOrElse(Entry(0, 0, 0))
      bits.entries(i).symbol.poke(entry.symbol.U)
      bits.entries(i).code.poke(entry.code.U)
      bits.entries(i).bitLength.poke(entry.length.U)
    }
  }

  it should "round-trip repeated non-byte-aligned frames under independent stalls" in {
    test(new MsbHuffmanByteRoundTripHarness(
      SymbolBits,
      MaxFrameSymbols,
      MaxCodeEntries,
      MaxCodeBits
    )) { dut =>
      val random = new Random(0x4d534248)
      dut.io.codebook.valid.poke(false.B)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.info.ready.poke(false.B)
      dut.io.byteEnable.poke(false.B)
      dut.io.decoderBitEnable.poke(false.B)

      def noError(): Unit = {
        dut.io.encoderError.valid.expect(false.B)
        dut.io.packerError.valid.expect(false.B)
        dut.io.unpackerError.valid.expect(false.B)
        dut.io.decoderError.valid.expect(false.B)
      }

      def loadCodebook(
          frameId: Int,
          entries: Seq[Entry],
          symbolCount: Int
      ): Unit = {
        pokeCodebook(
          dut.io.codebook.bits,
          frameId,
          symbolCount,
          entries
        )
        dut.io.codebook.valid.poke(true.B)
        while (!dut.io.codebook.ready.peek().litToBoolean) {
          noError()
          dut.clock.step()
        }
        noError()
        dut.clock.step()
        dut.io.codebook.valid.poke(false.B)
      }

      def loadConfig(frameId: Int, bitCount: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.bitCount.poke(bitCount.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) {
          noError()
          dut.clock.step()
        }
        noError()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def runFrame(
          frameId: Int,
          entries: Seq[Entry],
          symbols: Seq[Int]
      ): Unit = {
        val lengths = entries.map(entry => entry.symbol -> entry.length).toMap
        val bitCount = symbols.map(lengths).sum
        assert(bitCount % 8 != 0)

        loadCodebook(frameId, entries, symbols.size)
        loadConfig(frameId, bitCount)

        val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        var sendIndex = 0
        var offering = false
        var infoSeen = false
        var heldInfo = Option.empty[(BigInt, BigInt, BigInt)]
        var heldOutput = Option.empty[(Int, Boolean, Boolean)]
        var cycles = 0

        while ((observed.size < symbols.size || !infoSeen) &&
            cycles < 10000) {
          if (!offering && sendIndex < symbols.size &&
              random.nextBoolean()) {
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

          val byteEnable = random.nextBoolean()
          val decoderBitEnable = random.nextBoolean()
          val outReady = random.nextBoolean()
          val infoReady = random.nextBoolean()
          dut.io.byteEnable.poke(byteEnable.B)
          dut.io.decoderBitEnable.poke(decoderBitEnable.B)
          dut.io.out.ready.poke(outReady.B)
          dut.io.info.ready.poke(infoReady.B)
          noError()

          val inFire =
            offering && dut.io.in.ready.peek().litToBoolean

          if (dut.io.info.valid.peek().litToBoolean) {
            val current = (
              dut.io.info.bits.frameId.peek().litValue,
              dut.io.info.bits.bitCount.peek().litValue,
              dut.io.info.bits.byteCount.peek().litValue
            )
            heldInfo.foreach(previous => assert(current == previous))
            if (infoReady) {
              assert(current == (
                BigInt(frameId),
                BigInt(bitCount),
                BigInt((bitCount + 7) / 8)
              ))
              infoSeen = true
              heldInfo = None
            } else {
              heldInfo = Some(current)
            }
          } else {
            assert(heldInfo.isEmpty)
          }

          if (dut.io.out.valid.peek().litToBoolean) {
            val current = (
              dut.io.out.bits.symbol.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            )
            heldOutput.foreach(previous => assert(current == previous))
            if (outReady) {
              observed += current
              heldOutput = None
            } else {
              heldOutput = Some(current)
            }
          } else {
            assert(heldOutput.isEmpty)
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
        assert(infoSeen)
        assert(observed.map(_._1.toInt).toSeq == symbols)
        assert(observed.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == symbols.size - 1)
        })

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.info.ready.poke(false.B)
        dut.io.byteEnable.poke(false.B)
        dut.io.decoderBitEnable.poke(false.B)
      }

      val fourSymbolBook = Seq(
        Entry(3, 0x0, 1),
        Entry(5, 0x2, 2),
        Entry(9, 0x6, 3),
        Entry(12, 0x7, 3)
      )
      runFrame(11, fourSymbolBook, Seq(3, 5, 9, 12))
      runFrame(12, Seq(Entry(7, 0, 1)), Seq.fill(5)(7))
    }
  }
}
