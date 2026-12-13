/*
 * ReMoZ | coding | BoundedHuffmanCodebookBuilderSpec
 *
 * - Match the stable software oracle across changing sparse frames.
 * - Generate prefix-free tables for random bounded histograms.
 */

package modularhwcomp.coding

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

/**
  * Compares the hardware builder with an independent stable-tree oracle and
  * checks malformed records, output stalls, frame reuse, and capacity edges.
  */
class BoundedHuffmanCodebookBuilderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "BoundedHuffmanCodebookBuilder"

  private val SymbolBits = 8
  private val MaxFrame = 64
  private val MaxAlphabet = 8
  private val MaxEntries = 8
  private val MaxCodeBits = 8

  private case class ExpectedEntry(symbol: Int, code: BigInt, length: Int)
  private case class OracleNode(
      frequency: Int,
      creationIndex: Int,
      symbol: Option[Int],
      left: Option[OracleNode] = None,
      right: Option[OracleNode] = None
  )

  /** Stable `(frequency, creationIndex)` tree model, independent of the RTL. */
  private def buildOracle(
      offset: Int,
      frequencies: Seq[Int]
  ): Seq[ExpectedEntry] = {
    val leaves = frequencies.zipWithIndex
      .collect {
        case (frequency, lane) if frequency > 0 => (frequency, lane)
      }
      .zipWithIndex.map { case ((frequency, lane), creationIndex) =>
        OracleNode(frequency, creationIndex, Some(offset + lane))
      }
    require(leaves.nonEmpty)

    val queue = mutable.ArrayBuffer.from(leaves)
    var nextIndex = leaves.size
    while (queue.size > 1) {
      val ordered = queue.sortBy(node =>
        (node.frequency, node.creationIndex)
      )
      queue.clear()
      queue ++= ordered.drop(2)
      val left = ordered(0)
      val right = ordered(1)
      queue += OracleNode(
        left.frequency + right.frequency,
        nextIndex,
        None,
        Some(left),
        Some(right)
      )
      nextIndex += 1
    }

    val codes = mutable.Map.empty[Int, ExpectedEntry]
    def visit(node: OracleNode, code: BigInt, length: Int): Unit = {
      node.symbol match {
        case Some(symbol) =>
          codes(symbol) = ExpectedEntry(
            symbol,
            if (length == 0) BigInt(0) else code,
            if (length == 0) 1 else length
          )
        case None =>
          visit(node.left.get, code << 1, length + 1)
          visit(node.right.get, (code << 1) | 1, length + 1)
      }
    }
    visit(queue.head, BigInt(0), 0)
    leaves.map(leaf => codes(leaf.symbol.get)).toSeq
  }

  private def initialize(
      dut: BoundedHuffmanCodebookBuilder
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
  }

  private def pokeRecord(
      bits: SymbolHistogramRecord,
      frameId: Int,
      symbolCount: Int,
      offset: Int,
      alphabetSize: Int,
      frequencies: Seq[Int],
      maxAlphabet: Int
  ): Unit = {
    bits.frameId.poke(frameId.U)
    bits.symbolCount.poke(symbolCount.U)
    bits.alphabetOffset.poke(offset.U)
    bits.alphabetSize.poke(alphabetSize.U)
    for (i <- 0 until maxAlphabet) {
      bits.frequencies(i).poke(frequencies.lift(i).getOrElse(0).U)
    }
  }

  it should "match the stable software oracle across changing sparse frames" in {
    test(new BoundedHuffmanCodebookBuilder(
      SymbolBits,
      MaxFrame,
      MaxAlphabet,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      val random = new Random(0x485546)
      initialize(dut)

      def runFrame(
          frameId: Int,
          offset: Int,
          frequencies: Seq[Int]
      ): Unit = {
        val symbolCount = frequencies.sum
        val expected = buildOracle(offset, frequencies)
        pokeRecord(
          dut.io.in.bits,
          frameId,
          symbolCount,
          offset,
          frequencies.size,
          frequencies,
          MaxAlphabet
        )
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 500) {
          dut.io.error.valid.expect(false.B)
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 500)

        // Backpressure must not alter any generated codebook field.
        val stallCycles = 2 + random.nextInt(4)
        for (_ <- 0 until stallCycles) {
          dut.io.out.valid.expect(true.B)
          dut.io.out.bits.frameId.expect(frameId.U)
          dut.io.out.bits.symbolCount.expect(symbolCount.U)
          dut.io.out.bits.entryCount.expect(expected.size.U)
          expected.indices.foreach { i =>
            dut.io.out.bits.entries(i).symbol.expect(expected(i).symbol.U)
            dut.io.out.bits.entries(i).code.expect(expected(i).code.U)
            dut.io.out.bits.entries(i).bitLength.expect(
              expected(i).length.U
            )
          }
          for (i <- expected.size until MaxEntries) {
            dut.io.out.bits.entries(i).symbol.expect(0.U)
            dut.io.out.bits.entries(i).code.expect(0.U)
            dut.io.out.bits.entries(i).bitLength.expect(0.U)
          }
          dut.clock.step()
        }

        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }

      runFrame(
        frameId = 3,
        offset = 20,
        frequencies = Seq(7, 0, 2, 1, 0, 5)
      )
      runFrame(
        frameId = 4,
        offset = 100,
        frequencies = Seq(1, 1, 1, 1, 1, 1, 1, 1)
      )
      runFrame(
        frameId = 5,
        offset = 250,
        frequencies = Seq(11)
      )
    }
  }

  it should "generate prefix-free tables for random bounded histograms" in {
    test(new BoundedHuffmanCodebookBuilder(
      SymbolBits,
      MaxFrame,
      MaxAlphabet,
      MaxEntries,
      MaxCodeBits
    )) { dut =>
      val random = new Random(0x5eed4855)
      initialize(dut)
      dut.io.out.ready.poke(true.B)

      for (frame <- 0 until 12) {
        val alphabetSize = 1 + random.nextInt(MaxAlphabet)
        val raw = Seq.fill(alphabetSize)(random.nextInt(6))
        val frequencies =
          if (raw.exists(_ > 0)) raw else raw.updated(0, 1)
        val scaled =
          if (frequencies.sum <= MaxFrame) frequencies
          else frequencies.map(_ min 1)
        val expected = buildOracle(16, scaled)

        pokeRecord(
          dut.io.in.bits,
          frame,
          scaled.sum,
          16,
          alphabetSize,
          scaled,
          MaxAlphabet
        )
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 500) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 500)
        dut.io.out.bits.entryCount.expect(expected.size.U)
        expected.indices.foreach { i =>
          dut.io.out.bits.entries(i).symbol.expect(expected(i).symbol.U)
          dut.io.out.bits.entries(i).code.expect(expected(i).code.U)
          dut.io.out.bits.entries(i).bitLength.expect(expected(i).length.U)
        }
        dut.clock.step()
      }
    }
  }

  it should "reject malformed or unsupported records and recover" in {
    val maxEntries = 4
    test(new BoundedHuffmanCodebookBuilder(
      SymbolBits,
      MaxFrame,
      MaxAlphabet,
      maxEntries,
      maxCodeBits = 4
    )) { dut =>
      initialize(dut)
      dut.io.out.ready.poke(true.B)

      def offer(
          symbolCount: Int,
          offset: Int,
          alphabetSize: Int,
          frequencies: Seq[Int],
          expectedStatus: Option[StreamStatus.Type]
      ): Unit = {
        pokeRecord(
          dut.io.in.bits,
          1,
          symbolCount,
          offset,
          alphabetSize,
          frequencies,
          MaxAlphabet
        )
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.io.error.valid.expect(expectedStatus.nonEmpty.B)
        expectedStatus.foreach(status => dut.io.error.bits.expect(status))
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
      }

      offer(
        symbolCount = 0,
        offset = 0,
        alphabetSize = 1,
        frequencies = Seq(0),
        expectedStatus = Some(StreamStatus.UnsupportedConfig)
      )
      offer(
        symbolCount = 2,
        offset = 255,
        alphabetSize = 2,
        frequencies = Seq(1, 1),
        expectedStatus = Some(StreamStatus.UnsupportedConfig)
      )
      offer(
        symbolCount = 3,
        offset = 10,
        alphabetSize = 2,
        frequencies = Seq(1, 1),
        expectedStatus = Some(StreamStatus.MalformedStream)
      )
      offer(
        symbolCount = 2,
        offset = 10,
        alphabetSize = 2,
        frequencies = Seq(1, 1, 1),
        expectedStatus = Some(StreamStatus.MalformedStream)
      )
      offer(
        symbolCount = 5,
        offset = 10,
        alphabetSize = 5,
        frequencies = Seq(1, 1, 1, 1, 1),
        expectedStatus = Some(StreamStatus.MalformedStream)
      )

      offer(
        symbolCount = 6,
        offset = 10,
        alphabetSize = 4,
        frequencies = Seq(3, 0, 2, 1),
        expectedStatus = None
      )
      var cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 200) {
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      dut.io.out.bits.entryCount.expect(3.U)
      dut.clock.step()
    }
  }
}
