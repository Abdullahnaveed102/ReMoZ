/*
 * ReMoZ | ccsds121 | CcsdsBasicSequenceToBlockParserSpec
 *
 * - Recover mixed raw and Rice fields without inter-block alignment.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chiseltest._
import chisel3.util._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only native connection from checked sequence bytes into Basic fields. */
private class CcsdsBasicSequenceToBlockParserHarness extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new CcsdsBasicSequenceParseConfig(4, 256)))
    val block = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new ByteBeat(1)))

    val header = Decoupled(new CcsdsBasicBlockHeader(8, 4, 5))
    val raw = Decoupled(new CodeBeat(1, 8))
    val unary = Decoupled(new EntropyBitBeat)
    val remainder = Decoupled(new EntropyBitBeat)
    val sequenceInfo = Decoupled(new CcsdsBasicSequenceInfo(4, 256))
    val blockComplete = Valid(new BlockTag)
    val error = Valid(StreamStatus())
  })

  private val sequence = Module(
    new CcsdsBasicSequenceByteParser(8, 4, 5, 4, 256))
  private val blockParser = Module(new CcsdsBasicBlockParser(8, 4, 5))

  sequence.io.cfg <> io.cfg
  sequence.io.block <> io.block
  sequence.io.in <> io.in
  blockParser.io.cfg <> sequence.io.parseCfg
  blockParser.io.in <> sequence.io.out

  io.header <> blockParser.io.header
  io.raw <> blockParser.io.raw
  io.unary <> blockParser.io.unary
  io.remainder <> blockParser.io.remainder
  io.sequenceInfo <> sequence.io.info
  io.blockComplete := sequence.io.blockComplete
  io.error.valid := sequence.io.error.valid || blockParser.io.error.valid
  io.error.bits := Mux(
    sequence.io.error.valid, sequence.io.error.bits, blockParser.io.error.bits)
}

/** Proves the sequence inverse drives the existing Basic parser directly. */
class CcsdsBasicSequenceToBlockParserSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the connected CCSDS sequence and Basic parsers"

  private final case class Tag(index: Int, itemCount: Int, last: Boolean)

  private def fixedBits(value: Int, width: Int): Vector[Boolean] =
    (width - 1 to 0 by -1).map(shift =>
      ((value >> shift) & 1) != 0).toVector

  private def unary(values: Seq[Int]): Vector[Boolean] =
    values.toVector.flatMap(value => Vector.fill(value)(false) :+ true)

  private def raw(reference: Int, values: Vector[Int]): Vector[Boolean] =
    fixedBits(15, 4) ++ fixedBits(reference, 8) ++
      values.flatMap(fixedBits(_, 8))

  private def split(
      reference: Int,
      values: Vector[Int],
      k: Int): Vector[Boolean] =
    fixedBits(k + 1, 4) ++ fixedBits(reference, 8) ++
      unary(values.map(_ >> k)) ++
      values.flatMap(value => fixedBits(value & ((1 << k) - 1), k))

  private def bytes(bits: Vector[Boolean]): Vector[Int] =
    bits.padTo(((bits.size + 7) / 8) * 8, false)
      .grouped(8)
      .map(group => group.foldLeft(0)((value, bit) =>
        (value << 1) | (if (bit) 1 else 0)))
      .toVector

  it should "recover mixed raw and Rice fields without inter-block alignment" in {
    test(new CcsdsBasicSequenceToBlockParserHarness) { dut =>
      val blocks = Vector(
        raw(0xA5, Vector(0x12, 0xFE)),
        split(7, Vector(0, 2), 0),
        split(0x80, Vector(1, 6), 2))
      val allBits = blocks.flatten
      val inputBytes = bytes(allBits)
      val tags = Vector(
        Tag(0, 3, last = false),
        Tag(1, 3, last = false),
        Tag(2, 3, last = true))
      val random = new Random(0x121B10CL)

      dut.io.cfg.valid.poke(false.B)
      dut.io.block.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.header.ready.poke(false.B)
      dut.io.raw.ready.poke(false.B)
      dut.io.unary.ready.poke(false.B)
      dut.io.remainder.ready.poke(false.B)
      dut.io.sequenceInfo.ready.poke(false.B)
      dut.clock.step()

      dut.io.cfg.bits.frameId.poke(29.U)
      dut.io.cfg.bits.blockCount.poke(3.U)
      dut.io.cfg.bits.byteCount.poke(inputBytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val headers = ArrayBuffer.empty[(Boolean, Int, Int)]
      val rawValues = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val unaryBits = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
      val remainderBits = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
      val completed = ArrayBuffer.empty[Int]
      var tagIndex = 0
      var byteIndex = 0
      var cycles = 0

      while ((!dut.io.sequenceInfo.valid.peek().litToBoolean ||
          completed.size < 3) && cycles < 20000) {
        val headerReady = random.nextInt(4) != 0
        val rawReady = random.nextInt(4) != 0
        val unaryReady = random.nextInt(4) != 0
        val remainderReady = random.nextInt(4) != 0
        dut.io.header.ready.poke(headerReady.B)
        dut.io.raw.ready.poke(rawReady.B)
        dut.io.unary.ready.poke(unaryReady.B)
        dut.io.remainder.ready.poke(remainderReady.B)

        val haveTag = tagIndex < tags.size
        dut.io.block.valid.poke(haveTag.B)
        if (haveTag) {
          val tag = tags(tagIndex)
          dut.io.block.bits.frameId.poke(29.U)
          dut.io.block.bits.blockIndex.poke(tag.index.U)
          dut.io.block.bits.itemCount.poke(tag.itemCount.U)
          dut.io.block.bits.lastBlock.poke(tag.last.B)
        }

        val haveByte = byteIndex < inputBytes.size
        dut.io.in.valid.poke(haveByte.B)
        if (haveByte) {
          dut.io.in.bits.data.poke(inputBytes(byteIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((byteIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((byteIndex == inputBytes.size - 1).B)
        }

        if (dut.io.block.valid.peek().litToBoolean &&
            dut.io.block.ready.peek().litToBoolean) tagIndex += 1
        if (dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean) byteIndex += 1
        if (dut.io.header.valid.peek().litToBoolean && headerReady) {
          headers += ((
            dut.io.header.bits.raw.peek().litToBoolean,
            dut.io.header.bits.k.peek().litValue.toInt,
            dut.io.header.bits.reference.peek().litValue.toInt))
        }
        if (dut.io.raw.valid.peek().litToBoolean && rawReady) {
          rawValues += ((
            dut.io.raw.bits.codes(0).peek().litValue.toInt,
            dut.io.raw.bits.frameStart.peek().litToBoolean,
            dut.io.raw.bits.frameEnd.peek().litToBoolean))
        }
        if (dut.io.unary.valid.peek().litToBoolean && unaryReady) {
          unaryBits += ((
            dut.io.unary.bits.bit.peek().litToBoolean,
            dut.io.unary.bits.frameStart.peek().litToBoolean,
            dut.io.unary.bits.frameEnd.peek().litToBoolean))
        }
        if (dut.io.remainder.valid.peek().litToBoolean && remainderReady) {
          remainderBits += ((
            dut.io.remainder.bits.bit.peek().litToBoolean,
            dut.io.remainder.bits.frameStart.peek().litToBoolean,
            dut.io.remainder.bits.frameEnd.peek().litToBoolean))
        }
        if (dut.io.blockComplete.valid.peek().litToBoolean) {
          completed +=
            dut.io.blockComplete.bits.blockIndex.peek().litValue.toInt
        }
        assert(!dut.io.error.valid.peek().litToBoolean)
        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 20000)
      assert(tagIndex == 3)
      assert(byteIndex == inputBytes.size)
      assert(completed.toVector == Vector(0, 1, 2))
      assert(headers.toVector == Vector(
        (true, 0, 0xA5),
        (false, 0, 7),
        (false, 2, 0x80)))
      assert(rawValues.map(_._1).toVector == Vector(0x12, 0xFE))
      assert(rawValues.map(value => (value._2, value._3)).toVector ==
        Vector((true, false), (false, true)))
      val expectedUnary = unary(Vector(0, 2)) ++ unary(Vector(0, 1))
      assert(unaryBits.map(_._1).toVector == expectedUnary)
      assert(unaryBits.count(_._2) == 2)
      assert(unaryBits.count(_._3) == 2)
      assert(remainderBits.map(_._1).toVector ==
        (fixedBits(1, 2) ++ fixedBits(2, 2)))
      assert(remainderBits.head._2 && remainderBits.last._3)
      dut.io.sequenceInfo.bits.frameId.expect(29.U)
      dut.io.sequenceInfo.bits.blockCount.expect(3.U)
      dut.io.sequenceInfo.bits.bitCount.expect(63.U)
      dut.io.sequenceInfo.bits.byteCount.expect(8.U)
      dut.io.sequenceInfo.ready.poke(true.B)
      dut.clock.step()
    }
  }
}
