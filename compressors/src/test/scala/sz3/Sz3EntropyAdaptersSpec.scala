/*
 * ReMoZ | sz3 | Sz3EntropyAdaptersSpec
 *
 * - Round-trip centered and unpredictable indices under stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding.{HuffmanPrefixDecoder, HuffmanPrefixEncoder}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only complete SZ3 index path through the generic Huffman pair. */
private class Sz3EntropyRoundTripHarness(
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends Module {
  private val symbolBits = Sz3IntConstants.QuantIndexBits

  val io = IO(new Bundle {
    val codebook = Flipped(Decoupled(new HuffmanCodebook(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits
    )))
    val in = Flipped(Decoupled(new Sz3QuantizationIndex))
    val out = Decoupled(new Sz3QuantizationIndex)
    val bitEnable = Input(Bool())
    val encoderError = Valid(StreamStatus())
    val decoderError = Valid(StreamStatus())
  })

  val toEntropy = Module(new Sz3QuantIndexToEntropySymbol)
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
  val toIndex = Module(new Sz3EntropySymbolToQuantIndex)

  toEntropy.io.in <> io.in
  encoder.io.in <> toEntropy.io.out

  encoder.io.codebook.valid :=
    io.codebook.valid && decoder.io.codebook.ready
  decoder.io.codebook.valid :=
    io.codebook.valid && encoder.io.codebook.ready
  encoder.io.codebook.bits := io.codebook.bits
  decoder.io.codebook.bits := io.codebook.bits
  io.codebook.ready :=
    encoder.io.codebook.ready && decoder.io.codebook.ready

  decoder.io.in.valid := encoder.io.out.valid && io.bitEnable
  decoder.io.in.bits  := encoder.io.out.bits
  encoder.io.out.ready := decoder.io.in.ready && io.bitEnable

  toIndex.io.in <> decoder.io.out
  io.out <> toIndex.io.out
  io.encoderError := encoder.io.error
  io.decoderError := decoder.io.error
}

/** Proves that SZ3 family semantics survive the generic entropy boundary. */
class Sz3EntropyAdaptersSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the SZ3 entropy adapters"

  it should "round-trip centered and unpredictable indices under stalls" in {
    val maxFrame = 64
    val maxEntries = 4
    val maxCodeBits = 8
    test(new Sz3EntropyRoundTripHarness(
      maxFrame,
      maxEntries,
      maxCodeBits
    )) { dut =>
      val random = new Random(0x523e)
      val entries = Seq(
        (32768, 0x0, 1),
        (0, 0x2, 2),
        (32767, 0x6, 3),
        (32769, 0x7, 3)
      )
      val indices = Seq.fill(48)(entries(random.nextInt(entries.size))._1)

      dut.io.codebook.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.bitEnable.poke(false.B)

      dut.io.codebook.bits.frameId.poke(12.U)
      dut.io.codebook.bits.symbolCount.poke(indices.size.U)
      dut.io.codebook.bits.entryCount.poke(entries.size.U)
      for (i <- 0 until maxEntries) {
        dut.io.codebook.bits.entries(i).symbol.poke(entries(i)._1.U)
        dut.io.codebook.bits.entries(i).code.poke(entries(i)._2.U)
        dut.io.codebook.bits.entries(i).bitLength.poke(entries(i)._3.U)
      }
      dut.io.codebook.valid.poke(true.B)
      while (!dut.io.codebook.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.codebook.valid.poke(false.B)

      val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      var sendIndex = 0
      var offering = false
      var cycles = 0
      while (observed.size < indices.size && cycles < 10000) {
        if (!offering && sendIndex < indices.size && random.nextBoolean()) {
          offering = true
        }
        dut.io.in.valid.poke(offering.B)
        if (sendIndex < indices.size) {
          dut.io.in.bits.quantIndex.poke(indices(sendIndex).U)
          dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((sendIndex == indices.size - 1).B)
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
            dut.io.out.bits.quantIndex.peek().litValue.toInt,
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
      assert(observed.map(_._1).toSeq == indices)
      assert(observed.zipWithIndex.forall { case ((_, start, end), i) =>
        start == (i == 0) && end == (i == indices.size - 1)
      })
    }
  }
}
