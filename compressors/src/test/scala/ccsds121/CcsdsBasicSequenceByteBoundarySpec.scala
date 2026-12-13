/*
 * ReMoZ | ccsds121 | CcsdsBasicSequenceByteBoundarySpec
 *
 * - Concatenate unaligned blocks and pad only the final byte.
 * - Restore block frames across byte boundaries under independent stalls.
 */

package modularhwcomp.formats.ccsds121

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Independent byte oracle, sequence framing, stall, and recovery coverage. */
class CcsdsBasicSequenceByteBoundarySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the CCSDS Basic sequence byte boundaries"

  private final case class Tag(
      frameId: Int,
      blockIndex: Int,
      itemCount: Int,
      last: Boolean)

  private def fixedBits(value: Int, width: Int): Vector[Boolean] =
    (width - 1 to 0 by -1).map { shift =>
      ((value >> shift) & 1) != 0
    }.toVector

  private def unary(values: Seq[Int]): Vector[Boolean] =
    values.toVector.flatMap(value => Vector.fill(value)(false) :+ true)

  private def rawBlock(
      reference: Int,
      values: Vector[Int],
      sampleBits: Int = 8): Vector[Boolean] =
    fixedBits(15, 4) ++ fixedBits(reference, sampleBits) ++
      values.flatMap(fixedBits(_, sampleBits))

  private def splitBlock(
      reference: Int,
      values: Vector[Int],
      k: Int,
      sampleBits: Int = 8): Vector[Boolean] =
    fixedBits(k + 1, 4) ++ fixedBits(reference, sampleBits) ++
      unary(values.map(_ >> k)) ++
      values.flatMap(value => fixedBits(value & ((1 << k) - 1), k))

  private def oracleBytes(bits: Vector[Boolean]): Vector[Int] =
    bits.padTo(((bits.size + 7) / 8) * 8, false)
      .grouped(8)
      .map(group => group.foldLeft(0)((value, bit) =>
        (value << 1) | (if (bit) 1 else 0)))
      .toVector

  private def pokeTag(port: modularhwcomp.protocol.BlockTag, tag: Tag): Unit = {
    port.frameId.poke(tag.frameId.U)
    port.blockIndex.poke(tag.blockIndex.U)
    port.itemCount.poke(tag.itemCount.U)
    port.lastBlock.poke(tag.last.B)
  }

  private def initializePacker(dut: CcsdsBasicSequenceBytePacker): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.block.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.clock.step()
  }

  private def configurePacker(
      dut: CcsdsBasicSequenceBytePacker,
      frameId: Int,
      blockCount: Int,
      random: Random,
      bytes: ArrayBuffer[(Int, Boolean, Boolean)],
      completed: ArrayBuffer[Int]
  ): Unit = {
    dut.io.cfg.bits.frameId.poke(frameId.U)
    dut.io.cfg.bits.blockCount.poke(blockCount.U)
    dut.io.cfg.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 100) {
      observePacker(dut, random, bytes, completed)
      cycles += 1
    }
    assert(cycles < 100)
    observePacker(dut, random, bytes, completed)
    dut.io.cfg.valid.poke(false.B)
  }

  private def observePacker(
      dut: CcsdsBasicSequenceBytePacker,
      random: Random,
      bytes: ArrayBuffer[(Int, Boolean, Boolean)],
      completed: ArrayBuffer[Int]
  ): Unit = {
    val ready = random.nextInt(4) != 0
    dut.io.out.ready.poke(ready.B)
    if (dut.io.out.valid.peek().litToBoolean && ready) {
      bytes += ((
        dut.io.out.bits.data.peek().litValue.toInt,
        dut.io.out.bits.frameStart.peek().litToBoolean,
        dut.io.out.bits.frameEnd.peek().litToBoolean))
    }
    if (dut.io.blockComplete.valid.peek().litToBoolean) {
      completed += dut.io.blockComplete.bits.blockIndex.peek().litValue.toInt
    }
    dut.clock.step()
  }

  private def sendBlockToPacker(
      dut: CcsdsBasicSequenceBytePacker,
      tag: Tag,
      bits: Vector[Boolean],
      random: Random,
      bytes: ArrayBuffer[(Int, Boolean, Boolean)],
      completed: ArrayBuffer[Int]
  ): Unit = {
    pokeTag(dut.io.block.bits, tag)
    dut.io.block.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.block.ready.peek().litToBoolean && cycles < 1000) {
      observePacker(dut, random, bytes, completed)
      cycles += 1
    }
    assert(cycles < 1000)
    observePacker(dut, random, bytes, completed)
    dut.io.block.valid.poke(false.B)

    bits.zipWithIndex.foreach { case (bit, index) =>
      dut.io.in.bits.bit.poke(bit.B)
      dut.io.in.bits.frameStart.poke((index == 0).B)
      dut.io.in.bits.frameEnd.poke((index == bits.size - 1).B)
      dut.io.in.valid.poke(true.B)
      var waitCycles = 0
      while (!dut.io.in.ready.peek().litToBoolean && waitCycles < 1000) {
        observePacker(dut, random, bytes, completed)
        waitCycles += 1
      }
      assert(waitCycles < 1000)
      observePacker(dut, random, bytes, completed)
    }
    dut.io.in.valid.poke(false.B)
  }

  private val blocks = Vector(
    rawBlock(0xA5, Vector(0x12, 0xFE)),
    splitBlock(7, Vector(0, 2), k = 0),
    splitBlock(0x80, Vector(1, 6), k = 2))
  private val blockTags = Vector(
    Tag(29, 0, 3, last = false),
    Tag(29, 1, 3, last = false),
    Tag(29, 2, 3, last = true))
  private val sequenceBits = blocks.flatten
  private val sequenceBytes = oracleBytes(sequenceBits)

  it should "concatenate unaligned blocks and pad only the final byte" in {
    test(new CcsdsBasicSequenceBytePacker(4, 4, 256)) { dut =>
      val random = new Random(0x1215E0L)
      val output = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val completed = ArrayBuffer.empty[Int]
      initializePacker(dut)
      configurePacker(dut, 29, blocks.size, random, output, completed)
      blocks.zip(blockTags).foreach { case (bits, tag) =>
        sendBlockToPacker(dut, tag, bits, random, output, completed)
      }

      var cycles = 0
      while ((!dut.io.info.valid.peek().litToBoolean ||
          output.size < sequenceBytes.size || completed.size < blockTags.size) &&
          cycles < 5000) {
        observePacker(dut, random, output, completed)
        cycles += 1
      }
      assert(cycles < 5000)
      assert(sequenceBits.size == 63)
      assert(output.map(_._1).toVector == sequenceBytes)
      assert(output.zipWithIndex.forall { case ((_, start, end), index) =>
        start == (index == 0) && end == (index == output.size - 1)
      })
      assert(completed.toVector == Vector(0, 1, 2))
      dut.io.info.bits.frameId.expect(29.U)
      dut.io.info.bits.blockCount.expect(3.U)
      dut.io.info.bits.bitCount.expect(sequenceBits.size.U)
      dut.io.info.bits.byteCount.expect(sequenceBytes.size.U)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  private def initializeParser(dut: CcsdsBasicSequenceByteParser): Unit = {
    dut.io.cfg.valid.poke(false.B)
    dut.io.block.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.parseCfg.ready.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.info.ready.poke(false.B)
    dut.clock.step()
  }

  private def runParser(
      dut: CcsdsBasicSequenceByteParser,
      inputBytes: Vector[Int],
      inputTags: Vector[Tag],
      bitCount: Int,
      seed: Long
  ): (Vector[(Boolean, Boolean, Boolean)], Vector[(Int, Int)], Vector[Int]) = {
    val random = new Random(seed)
    val output = ArrayBuffer.empty[(Boolean, Boolean, Boolean)]
    val parseConfigs = ArrayBuffer.empty[(Int, Int)]
    val completed = ArrayBuffer.empty[Int]
    var tagIndex = 0
    var byteIndex = 0

    dut.io.cfg.bits.frameId.poke(inputTags.head.frameId.U)
    dut.io.cfg.bits.blockCount.poke(inputTags.size.U)
    dut.io.cfg.bits.byteCount.poke(inputBytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    var cycles = 0
    while ((!dut.io.info.valid.peek().litToBoolean ||
        output.size < bitCount || completed.size < inputTags.size) &&
        cycles < 20000) {
      val parseReady = random.nextInt(4) != 0
      val outReady = random.nextInt(4) != 0
      dut.io.parseCfg.ready.poke(parseReady.B)
      dut.io.out.ready.poke(outReady.B)

      val haveTag = tagIndex < inputTags.size
      dut.io.block.valid.poke(haveTag.B)
      if (haveTag) pokeTag(dut.io.block.bits, inputTags(tagIndex))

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
      if (dut.io.parseCfg.valid.peek().litToBoolean && parseReady) {
        parseConfigs += ((
          dut.io.parseCfg.bits.frameId.peek().litValue.toInt,
          dut.io.parseCfg.bits.codeCount.peek().litValue.toInt))
      }
      if (dut.io.out.valid.peek().litToBoolean && outReady) {
        output += ((
          dut.io.out.bits.bit.peek().litToBoolean,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean))
      }
      if (dut.io.blockComplete.valid.peek().litToBoolean) {
        completed += dut.io.blockComplete.bits.blockIndex.peek().litValue.toInt
      }
      assert(!dut.io.error.valid.peek().litToBoolean)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20000)
    assert(tagIndex == inputTags.size)
    assert(byteIndex == inputBytes.size)
    (output.toVector, parseConfigs.toVector, completed.toVector)
  }

  it should "restore block frames across byte boundaries under independent stalls" in {
    test(new CcsdsBasicSequenceByteParser(8, 4, 5, 4, 256)) { dut =>
      initializeParser(dut)
      val (output, configs, completed) = runParser(
        dut, sequenceBytes, blockTags, sequenceBits.size, 0xDE121L)
      assert(output.map(_._1) == sequenceBits)
      val expectedMarkers = blocks.flatMap { block =>
        block.indices.map(index =>
          (index == 0, index == block.size - 1))
      }
      assert(output.map(value => (value._2, value._3)) == expectedMarkers)
      assert(configs == Vector((29, 2), (29, 2), (29, 2)))
      assert(completed == Vector(0, 1, 2))
      dut.io.info.bits.frameId.expect(29.U)
      dut.io.info.bits.blockCount.expect(3.U)
      dut.io.info.bits.bitCount.expect(63.U)
      dut.io.info.bits.byteCount.expect(8.U)
      dut.io.info.ready.poke(true.B)
      dut.clock.step()
      dut.io.busy.expect(false.B)
    }
  }

  it should "reject nonzero final padding before exposing the terminal bit" in {
    test(new CcsdsBasicSequenceByteParser(8, 4, 5, 2, 64)) { dut =>
      initializeParser(dut)
      val bits = rawBlock(3, Vector(9))
      val bytes = oracleBytes(bits).updated(2, oracleBytes(bits)(2) | 1)
      val tag = Tag(8, 0, 2, last = true)

      dut.io.cfg.bits.frameId.poke(8.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.bits.byteCount.poke(bytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      pokeTag(dut.io.block.bits, tag)
      dut.io.block.valid.poke(true.B)
      while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.block.valid.poke(false.B)
      dut.io.parseCfg.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      var byteIndex = 0
      var emitted = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 500) {
        dut.io.in.valid.poke((byteIndex < bytes.size).B)
        if (byteIndex < bytes.size) {
          dut.io.in.bits.data.poke(bytes(byteIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((byteIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((byteIndex == bytes.size - 1).B)
        }
        if (dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean) byteIndex += 1
        if (dut.io.out.valid.peek().litToBoolean) emitted += 1
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.MalformedStream)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      assert(emitted == 19)
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)

      val recovered = runParser(
        dut, oracleBytes(bits), Vector(tag), bits.size, 0x1210L)
      assert(recovered._1.map(_._1) == bits)
    }
  }

  it should "reject an unsupported option and recover for a clean sequence" in {
    test(new CcsdsBasicSequenceByteParser(8, 4, 5, 2, 64)) { dut =>
      initializeParser(dut)
      val invalidBits = fixedBits(0, 4) ++ fixedBits(0, 8) ++
        fixedBits(0, 8)
      val invalidBytes = oracleBytes(invalidBits)
      val tag = Tag(12, 0, 2, last = true)

      dut.io.cfg.bits.frameId.poke(12.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.bits.byteCount.poke(invalidBytes.size.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      pokeTag(dut.io.block.bits, tag)
      dut.io.block.valid.poke(true.B)
      while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.block.valid.poke(false.B)
      dut.io.parseCfg.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      var byteIndex = 0
      var emitted = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 500) {
        dut.io.in.valid.poke((byteIndex < invalidBytes.size).B)
        if (byteIndex < invalidBytes.size) {
          dut.io.in.bits.data.poke(invalidBytes(byteIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((byteIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((byteIndex == invalidBytes.size - 1).B)
        }
        if (dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean) byteIndex += 1
        if (dut.io.out.valid.peek().litToBoolean) emitted += 1
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.UnsupportedConfig)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      assert(emitted == 3)
      dut.io.in.valid.poke(false.B)
      dut.clock.step(2)

      val valid = rawBlock(5, Vector(7))
      val recovered = runParser(
        dut, oracleBytes(valid), Vector(tag), valid.size, 0x1211L)
      assert(recovered._1.map(_._1) == valid)
    }
  }

  it should "reject an incorrect block identity and a sequence that exceeds capacity" in {
    test(new CcsdsBasicSequenceBytePacker(4, 2, 20)) { dut =>
      val random = new Random(9)
      val output = ArrayBuffer.empty[(Int, Boolean, Boolean)]
      val completed = ArrayBuffer.empty[Int]
      initializePacker(dut)
      configurePacker(dut, 7, 1, random, output, completed)

      pokeTag(dut.io.block.bits, Tag(7, 1, 2, last = true))
      dut.io.block.valid.poke(true.B)
      while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.block.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step(2)

      configurePacker(dut, 7, 1, random, output, completed)
      pokeTag(dut.io.block.bits, Tag(7, 0, 2, last = true))
      dut.io.block.valid.poke(true.B)
      while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.block.valid.poke(false.B)
      val tooLong = Vector.fill(21)(false)
      var sawCapacity = false
      tooLong.zipWithIndex.foreach { case (bit, index) =>
        if (!sawCapacity) {
          dut.io.in.bits.bit.poke(bit.B)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == tooLong.size - 1).B)
          dut.io.in.valid.poke(true.B)
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          if (dut.io.error.valid.peek().litToBoolean) {
            dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
            sawCapacity = true
          }
        }
      }
      assert(sawCapacity)
      dut.io.in.valid.poke(false.B)
    }
  }

  it should "reject physical tail bits beyond a non-byte-aligned parser capacity" in {
    test(new CcsdsBasicSequenceByteParser(8, 4, 5, 1, 20)) { dut =>
      initializeParser(dut)
      val encoded = oracleBytes(rawBlock(3, Vector(9, 10))).take(3)
      val tag = Tag(44, 0, 3, last = true)

      dut.io.cfg.bits.frameId.poke(44.U)
      dut.io.cfg.bits.blockCount.poke(1.U)
      dut.io.cfg.bits.byteCount.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      pokeTag(dut.io.block.bits, tag)
      dut.io.block.valid.poke(true.B)
      while (!dut.io.block.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.block.valid.poke(false.B)
      dut.io.parseCfg.ready.poke(true.B)
      dut.io.out.ready.poke(true.B)

      var byteIndex = 0
      var emitted = 0
      var sawError = false
      var cycles = 0
      while (!sawError && cycles < 500) {
        dut.io.in.valid.poke((byteIndex < encoded.size).B)
        if (byteIndex < encoded.size) {
          dut.io.in.bits.data.poke(encoded(byteIndex).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((byteIndex == 0).B)
          dut.io.in.bits.frameEnd.poke((byteIndex == encoded.size - 1).B)
        }
        if (dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean) byteIndex += 1
        if (dut.io.out.valid.peek().litToBoolean) emitted += 1
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.CapacityExceeded)
          sawError = true
        }
        dut.clock.step()
        cycles += 1
      }
      assert(sawError)
      assert(emitted == 20)
    }
  }
}
