/*
 * ReMoZ | ccsds121 | CcsdsBasicSequenceGoldenParitySpec
 *
 * - Emit the externally checked bytes exactly.
 * - Derive each external vector's logical extent from its grammar.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Locks this hardware format boundary to byte vectors independently checked
  * by `evaluation/tests/test_ccsds121_reference.py` against libaec 1.1.2.
  */
class CcsdsBasicSequenceGoldenParitySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the CCSDS Basic sequence golden byte boundary"

  private final case class Golden(
      name: String,
      validBits: Int,
      payloadHex: String)

  private val vectors = Vector(
    Golden("constant-1234", 83,
      "104d2fffffffffffffffe0"),
    Golden("ramp-1000", 209,
      "103e82492492492492492492492492492492492492492492492480"),
    Golden("random-seed-7", 1028,
      "fa5cdb121ca26e74718bc1636bb3be24d6decb5732c01de060fd7dc3b7" +
        "b38998dd95ae1bc3f6265d4a53fcb19e69c7131b2af442f944784a4b6" +
        "241b179df182d14f8956dabcf4ce1d237903416973fe2a25125f289b180" +
        "cb746de3f4b3493464d41e0a62399bac78a50236be26c93da852df2d61" +
        "4ab8aaf21b22ffa592817ebed0"))

  private def bytes(hex: String): Vector[Int] =
    hex.grouped(2).map(Integer.parseInt(_, 16)).toVector

  private def bits(vector: Golden): Vector[Boolean] =
    bytes(vector.payloadHex).flatMap(byte =>
      (7 to 0 by -1).map(bit => ((byte >> bit) & 1) != 0))
      .take(vector.validBits)

  private def pokeOnlyBlock(
      tag: modularhwcomp.protocol.BlockTag,
      frameId: Int): Unit = {
    tag.frameId.poke(frameId.U)
    tag.blockIndex.poke(0.U)
    tag.itemCount.poke(64.U)
    tag.lastBlock.poke(true.B)
  }

  it should "emit the externally checked bytes exactly" in {
    vectors.zipWithIndex.foreach { case (golden, vectorIndex) =>
      withClue(golden.name + ": ") {
        test(new CcsdsBasicSequenceBytePacker(
          maxCodes = 63, maxBlocks = 1, maxBits = 2048)) { dut =>
          dut.io.cfg.valid.poke(false.B)
          dut.io.block.valid.poke(false.B)
          dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(true.B)
          dut.io.info.ready.poke(false.B)
          dut.clock.step()

          val frameId = 200 + vectorIndex
          dut.io.cfg.bits.frameId.poke(frameId.U)
          dut.io.cfg.bits.blockCount.poke(1.U)
          dut.io.cfg.valid.poke(true.B)
          while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)

          pokeOnlyBlock(dut.io.block.bits, frameId)
          dut.io.block.valid.poke(true.B)
          while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.block.valid.poke(false.B)

          val expectedBits = bits(golden)
          val output = ArrayBuffer.empty[Int]
          expectedBits.zipWithIndex.foreach { case (bit, index) =>
            dut.io.in.bits.bit.poke(bit.B)
            dut.io.in.bits.frameStart.poke((index == 0).B)
            dut.io.in.bits.frameEnd.poke((index == expectedBits.size - 1).B)
            dut.io.in.valid.poke(true.B)
            while (!dut.io.in.ready.peek().litToBoolean) {
              if (dut.io.out.valid.peek().litToBoolean)
                output += dut.io.out.bits.data.peek().litValue.toInt
              dut.clock.step()
            }
            if (dut.io.out.valid.peek().litToBoolean)
              output += dut.io.out.bits.data.peek().litValue.toInt
            dut.clock.step()
          }
          dut.io.in.valid.poke(false.B)

          var cycles = 0
          while (!dut.io.info.valid.peek().litToBoolean && cycles < 1000) {
            if (dut.io.out.valid.peek().litToBoolean)
              output += dut.io.out.bits.data.peek().litValue.toInt
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 1000)
          assert(output.toVector == bytes(golden.payloadHex))
          dut.io.info.bits.bitCount.expect(golden.validBits.U)
          dut.io.info.bits.byteCount.expect(output.size.U)
        }
      }
    }
  }

  it should "derive each external vector's logical extent from its grammar" in {
    vectors.zipWithIndex.foreach { case (golden, vectorIndex) =>
      withClue(golden.name + ": ") {
        test(new CcsdsBasicSequenceByteParser(
          sampleBits = 16, maxCodes = 63, maxK = 13,
          maxBlocks = 1, maxBits = 2048)) { dut =>
          dut.io.cfg.valid.poke(false.B)
          dut.io.block.valid.poke(false.B)
          dut.io.in.valid.poke(false.B)
          dut.io.parseCfg.ready.poke(true.B)
          dut.io.out.ready.poke(true.B)
          dut.io.info.ready.poke(false.B)
          dut.clock.step()

          val input = bytes(golden.payloadHex)
          val frameId = 300 + vectorIndex
          dut.io.cfg.bits.frameId.poke(frameId.U)
          dut.io.cfg.bits.blockCount.poke(1.U)
          dut.io.cfg.bits.byteCount.poke(input.size.U)
          dut.io.cfg.valid.poke(true.B)
          while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)

          pokeOnlyBlock(dut.io.block.bits, frameId)
          dut.io.block.valid.poke(true.B)
          while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.block.valid.poke(false.B)

          val output = ArrayBuffer.empty[Boolean]
          var inputIndex = 0
          var cycles = 0
          while (!dut.io.info.valid.peek().litToBoolean && cycles < 20000) {
            dut.io.in.valid.poke((inputIndex < input.size).B)
            if (inputIndex < input.size) {
              dut.io.in.bits.data.poke(input(inputIndex).U)
              dut.io.in.bits.nBytes.poke(1.U)
              dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
              dut.io.in.bits.frameEnd.poke((inputIndex == input.size - 1).B)
            }
            if (dut.io.in.valid.peek().litToBoolean &&
                dut.io.in.ready.peek().litToBoolean) inputIndex += 1
            if (dut.io.out.valid.peek().litToBoolean)
              output += dut.io.out.bits.bit.peek().litToBoolean
            assert(!dut.io.error.valid.peek().litToBoolean)
            dut.clock.step()
            cycles += 1
          }
          assert(cycles < 20000)
          assert(output.toVector == bits(golden))
          dut.io.info.bits.frameId.expect(frameId.U)
          dut.io.info.bits.blockCount.expect(1.U)
          dut.io.info.bits.bitCount.expect(golden.validBits.U)
          dut.io.info.bits.byteCount.expect(input.size.U)
        }
      }
    }
  }
}
