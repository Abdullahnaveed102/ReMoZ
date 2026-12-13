/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadParserAddressedSpec
 *
 * - Parse raw, numeric, mixed, and zero-width candidate records.
 * - Reject invalid commands, modes, counts, widths, scales, and cost ties.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Focused grammar, ownership, and recovery tests for the strict BOL1 parser. */
class Binary32OddLatticeBlockPayloadParserAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockPayloadParserAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private final case class Descriptor(
      available: Boolean,
      status: BigInt,
      mode: Int,
      scale: Int,
      base: BigInt,
      step: BigInt,
      width: Int,
      bypassCount: Int,
      numericCount: Int,
      bytes: BigInt
  )

  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val Mask32 = (BigInt(1) << 32) - 1
  private val Mask64 = (BigInt(1) << 64) - 1

  private def initialize(
      dut: Binary32OddLatticeBlockPayloadParserAddressed
  ): Unit = {
    dut.io.command.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.descriptor.ready.poke(false.B)
    dut.io.read.valid.poke(false.B)
    dut.io.readOut.ready.poke(false.B)
    dut.io.release.valid.poke(false.B)
  }

  private def pokeTag(tag: Tag)(
      frameId: UInt,
      blockIndex: UInt,
      itemCount: UInt,
      lastBlock: Bool
  ): Unit = {
    frameId.poke(tag.frameId.U)
    blockIndex.poke(tag.blockIndex.U)
    itemCount.poke(tag.itemCount.U)
    lastBlock.poke(tag.lastBlock.B)
  }

  private def command(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      tag: Tag,
      errorBoundBits: BigInt = ErrorBoundOne
  ): Unit = {
    pokeTag(tag)(
      dut.io.command.bits.tag.frameId,
      dut.io.command.bits.tag.blockIndex,
      dut.io.command.bits.tag.itemCount,
      dut.io.command.bits.tag.lastBlock
    )
    dut.io.command.bits.errorBoundBits.poke(errorBoundBits.U)
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)
  }

  private def byte(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      value: Int,
      frameEnd: Boolean,
      frameStart: Boolean = false,
      nBytes: Int = 1
  ): Unit = {
    dut.io.in.bits.data.poke((value & 0xff).U)
    dut.io.in.bits.nBytes.poke(nBytes.U)
    dut.io.in.bits.frameStart.poke(frameStart.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000, "parser never accepted the expected payload byte")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def byteThenMutate(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      value: Int,
      frameEnd: Boolean,
      mutatedValue: Int = 0xff
  ): Unit = {
    dut.io.in.bits.data.poke((value & 0xff).U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(frameEnd.B)
    dut.io.in.valid.poke(true.B)
    var cycles = 0
    while (!dut.io.in.ready.peek().litToBoolean && cycles < 1000) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000, "parser never accepted the mutable payload byte")
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.data.poke((mutatedValue & 0xff).U)
    dut.io.in.bits.nBytes.poke(0.U)
    dut.io.in.bits.frameStart.poke(true.B)
    dut.io.in.bits.frameEnd.poke((!frameEnd).B)
  }

  private def bytes(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      payload: Vector[Int],
      tag: Tag
  ): Unit = payload.indices.foreach { index =>
    byte(
      dut,
      payload(index),
      frameEnd = tag.lastBlock && index == payload.size - 1
    )
  }

  private def descriptor(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      stall: Int = 0
  ): (Descriptor, Boolean) = {
    var cycles = 0
    var sawError = dut.io.error.valid.peek().litToBoolean
    while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 2000) {
      dut.io.read.ready.expect(false.B)
      dut.clock.step()
      sawError ||= dut.io.error.valid.peek().litToBoolean
      cycles += 1
    }
    assert(cycles < 2000, "parser did not publish a terminal descriptor")
    val seen = Descriptor(
      dut.io.descriptor.bits.artifactAvailable.peek().litToBoolean,
      dut.io.descriptor.bits.parseStatus.peek().litValue,
      dut.io.descriptor.bits.mode.peek().litValue.toInt,
      dut.io.descriptor.bits.scale.peek().litValue.toInt,
      dut.io.descriptor.bits.base.peek().litValue,
      dut.io.descriptor.bits.step.peek().litValue,
      dut.io.descriptor.bits.bitWidth.peek().litValue.toInt,
      dut.io.descriptor.bits.bypassCount.peek().litValue.toInt,
      dut.io.descriptor.bits.numericCount.peek().litValue.toInt,
      dut.io.descriptor.bits.parsedBlockByteCount.peek().litValue
    )
    for (_ <- 0 until stall) {
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.bits.artifactAvailable.expect(seen.available.B)
      assert(dut.io.descriptor.bits.parseStatus.peek().litValue == seen.status)
      dut.io.descriptor.bits.parsedBlockByteCount.expect(seen.bytes.U)
      dut.io.read.ready.expect(false.B)
      dut.clock.step()
    }
    dut.io.descriptor.ready.poke(true.B)
    dut.clock.step()
    dut.io.descriptor.ready.poke(false.B)
    (seen, sawError)
  }

  private def release(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      tag: Tag
  ): Unit = {
    pokeTag(tag)(
      dut.io.release.bits.tag.frameId,
      dut.io.release.bits.tag.blockIndex,
      dut.io.release.bits.tag.itemCount,
      dut.io.release.bits.tag.lastBlock
    )
    dut.io.release.valid.poke(true.B)
    dut.io.release.ready.expect(true.B)
    dut.clock.step()
    dut.io.release.valid.poke(false.B)
  }

  private def read(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      tag: Tag,
      position: Int
  ): (BigInt, BigInt, BigInt, Boolean) = {
    pokeTag(tag)(
      dut.io.read.bits.tag.frameId,
      dut.io.read.bits.tag.blockIndex,
      dut.io.read.bits.tag.itemCount,
      dut.io.read.bits.tag.lastBlock
    )
    dut.io.read.bits.position.poke(position.U)
    dut.io.read.valid.poke(true.B)
    dut.io.read.ready.expect(true.B)
    dut.clock.step()
    dut.io.read.valid.poke(false.B)
    var cycles = 0
    while (!dut.io.readOut.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "addressed parsed read did not return")
    dut.io.readOut.bits.position.expect(position.U)
    val result = (
      dut.io.readOut.bits.rawBits.peek().litValue,
      dut.io.readOut.bits.code.peek().litValue,
      dut.io.readOut.bits.bypassBits.peek().litValue,
      dut.io.readOut.bits.bypass.peek().litToBoolean
    )
    dut.io.readOut.ready.poke(true.B)
    dut.clock.step()
    dut.io.readOut.ready.poke(false.B)
    result
  }

  private def little(value: BigInt, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((value >> (8 * index)) & 0xff).toInt)

  private def prefix(
      mode: Int,
      count: Int,
      width: Int,
      scale: Int = 0,
      base: BigInt = 5
  ): Vector[Int] =
    Vector(mode, count, width) ++
      little(BigInt(scale) & 0xffff, 2) ++
      little(base & Mask64, 8)

  private def packed(codes: Vector[BigInt], width: Int): Vector[Int] = {
    val value = codes.zipWithIndex.foldLeft(BigInt(0)) {
      case (accumulator, (code, index)) =>
        accumulator | (code << (index * width))
    }
    val byteCount = (codes.size * width + 7) / 8
    little(value, byteCount)
  }

  private def raw(values: Vector[BigInt]): Vector[Int] =
    Vector(Binary32OddLatticeBlockFormat.RawMode, values.size) ++
      values.flatMap(value => little(value & Mask32, 4))

  private def expectFailure(
      dut: Binary32OddLatticeBlockPayloadParserAddressed,
      expectedStatus: StreamStatus.Type
  ): Unit = {
    val (seen, sawError) = descriptor(dut, stall = 2)
    assert(!seen.available)
    assert(seen.status == expectedStatus.litValue)
    assert(seen.mode == 0 && seen.scale == 0 && seen.base == 0)
    assert(seen.step == 0 && seen.width == 0)
    assert(seen.bypassCount == 0 && seen.numericCount == 0)
    assert(seen.bytes == 0)
    assert(sawError)
    dut.io.read.ready.expect(false.B)
    dut.io.busy.expect(false.B)
    dut.io.command.ready.expect(true.B)
  }

  it should "parse raw, numeric, mixed, and zero-width candidate records" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(64)) { dut =>
      initialize(dut)

      val rawTag = Tag(1, 0, 2, lastBlock = false)
      val rawWords = Vector(BigInt("3f800000", 16), BigInt("7fc12345", 16))
      val rawPayload = raw(rawWords)
      command(dut, rawTag)
      bytes(dut, rawPayload, rawTag)
      val rawDescriptor = descriptor(dut, stall = 3)._1
      assert(rawDescriptor == Descriptor(
        available = true, StreamStatus.Success.litValue,
        Binary32OddLatticeBlockFormat.RawMode, 0, 0, 0, 0, 0, 0,
        rawPayload.size))
      rawWords.indices.foreach { position =>
        assert(read(dut, rawTag, position) ==
          ((rawWords(position), BigInt(0), BigInt(0), false)))
      }
      release(dut, rawTag)

      val numericTag = Tag(2, 4, 4, lastBlock = true)
      val numericCodes = Vector[BigInt](0, 1, 2, 3)
      val numericPayload = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 4, width = 2) ++
        packed(numericCodes, 2)
      command(dut, numericTag)
      bytes(dut, numericPayload, numericTag)
      val numericDescriptor = descriptor(dut, stall = 2)._1
      assert(numericDescriptor == Descriptor(
        available = true, StreamStatus.Success.litValue,
        Binary32OddLatticeBlockFormat.NumericMode, 0, 5, 3, 2, 0, 4,
        numericPayload.size))
      numericCodes.indices.foreach { position =>
        assert(read(dut, numericTag, position) ==
          ((BigInt(0), numericCodes(position), BigInt(0), false)))
      }
      release(dut, numericTag)

      val mixedTag = Tag(3, 1, 8, lastBlock = true)
      val mixedCodes = Vector[BigInt](0, 1, 0, 1, 0, 1, 1)
      val bypassBits = BigInt("7fc12345", 16)
      val mixedPayload = prefix(
        Binary32OddLatticeBlockFormat.MixedMode, 8, width = 1) ++
        Vector(0x08) ++ packed(mixedCodes, 1) ++ little(bypassBits, 4)
      command(dut, mixedTag)
      bytes(dut, mixedPayload, mixedTag)
      val mixedDescriptor = descriptor(dut)._1
      assert(mixedDescriptor == Descriptor(
        available = true, StreamStatus.Success.litValue,
        Binary32OddLatticeBlockFormat.MixedMode, 0, 5, 3, 1, 1, 7,
        mixedPayload.size))
      var codeIndex = 0
      for (position <- 0 until 8) {
        val seen = read(dut, mixedTag, position)
        if (position == 3)
          assert(seen == ((BigInt(0), BigInt(0), bypassBits, true)))
        else {
          assert(seen ==
            ((BigInt(0), mixedCodes(codeIndex), BigInt(0), false)))
          codeIndex += 1
        }
      }
      release(dut, mixedTag)

      val zeroTag = Tag(4, 0, 3, lastBlock = true)
      val zeroPayload = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 3, width = 0)
      command(dut, zeroTag)
      bytes(dut, zeroPayload, zeroTag)
      val zeroDescriptor = descriptor(dut)._1
      assert(zeroDescriptor.available && zeroDescriptor.width == 0)
      assert(zeroDescriptor.numericCount == 3 && zeroDescriptor.bytes == 13)
      (0 until 3).foreach { position =>
        assert(read(dut, zeroTag, position) ==
          ((BigInt(0), BigInt(0), BigInt(0), false)))
      }
      release(dut, zeroTag)
    }
  }

  it should "reject invalid commands, modes, counts, widths, scales, and cost ties" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(8)) { dut =>
      initialize(dut)
      var id = 10

      command(dut, Tag(id, 0, 0, lastBlock = true))
      expectFailure(dut, StreamStatus.UnsupportedConfig)
      id += 1

      command(dut, Tag(id, 0, 3, lastBlock = true), errorBoundBits = 0)
      expectFailure(dut, StreamStatus.UnsupportedConfig)
      id += 1

      val modeTag = Tag(id, 0, 3, lastBlock = true)
      command(dut, modeTag)
      byte(dut, 7, frameEnd = false)
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val countTag = Tag(id, 0, 3, lastBlock = true)
      command(dut, countTag)
      byte(dut, Binary32OddLatticeBlockFormat.RawMode, frameEnd = false)
      byte(dut, 2, frameEnd = false)
      expectFailure(dut, StreamStatus.LengthMismatch)
      id += 1

      val widthTag = Tag(id, 0, 3, lastBlock = false)
      command(dut, widthTag)
      val badWidth = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 3, width = 65)
      badWidth.foreach(value => byte(dut, value, frameEnd = false))
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val scaleTag = Tag(id, 0, 3, lastBlock = true)
      command(dut, scaleTag)
      val badScale = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 3, width = 0, scale = 128)
      badScale.indices.foreach(i =>
        byte(dut, badScale(i), frameEnd = i == badScale.size - 1))
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      // Count three with one-bit codes gives candidate and raw costs of 14
      // bytes exactly. A tie must stay raw, so candidate parsing rejects it
      // before accepting any code byte.
      val tieTag = Tag(id, 0, 3, lastBlock = false)
      command(dut, tieTag)
      val costFailure = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 3, width = 1)
      costFailure.foreach(value => byte(dut, value, frameEnd = false))
      expectFailure(dut, StreamStatus.MalformedStream)
    }
  }

  it should "reject noncanonical codes, padding, bitmap cardinality, and bypasses" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(64)) { dut =>
      initialize(dut)
      var id = 30

      val widthTag = Tag(id, 0, 4, lastBlock = true)
      command(dut, widthTag)
      // Declared width two but maximum code one: the declaration is not the
      // canonical maximum-code width even though every code individually fits.
      val noncanonicalWidth = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 4, width = 2) ++
        packed(Vector[BigInt](0, 1, 0, 1), 2)
      bytes(dut, noncanonicalWidth, widthTag)
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val paddingTag = Tag(id, 0, 4, lastBlock = true)
      command(dut, paddingTag)
      // Four one-bit codes consume low four bits; bit seven is forbidden
      // terminal padding even though maximum code one makes width canonical.
      val badPadding = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 4, width = 1) ++
        Vector(0x8a)
      bytes(dut, badPadding, paddingTag)
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val noBypassTag = Tag(id, 0, 8, lastBlock = true)
      command(dut, noBypassTag)
      val noBypass = prefix(
        Binary32OddLatticeBlockFormat.MixedMode, 8, width = 1) ++ Vector(0)
      noBypass.indices.foreach(i =>
        byte(dut, noBypass(i), frameEnd = false))
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val allBypassTag = Tag(id, 0, 8, lastBlock = true)
      command(dut, allBypassTag)
      val allBypass = prefix(
        Binary32OddLatticeBlockFormat.MixedMode, 8, width = 0) ++ Vector(0xff)
      allBypass.indices.foreach(i =>
        byte(dut, allBypass(i), frameEnd = false))
      expectFailure(dut, StreamStatus.MalformedStream)
      id += 1

      val finiteTag = Tag(id, 0, 8, lastBlock = true)
      val finitePayload = prefix(
        Binary32OddLatticeBlockFormat.MixedMode, 8, width = 0) ++
        Vector(0x01) ++ little(BigInt("3f800000", 16), 4)
      command(dut, finiteTag)
      bytes(dut, finitePayload, finiteTag)
      expectFailure(dut, StreamStatus.MalformedStream)
    }
  }

  it should "enforce exact outer markers and publish nothing for a partial block" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(8)) { dut =>
      initialize(dut)

      val partialTag = Tag(50, 0, 2, lastBlock = true)
      val payload = raw(Vector(BigInt(1), BigInt(2)))
      command(dut, partialTag)
      payload.take(3).foreach(value => byte(dut, value, frameEnd = false))
      for (_ <- 0 until 20) {
        dut.io.descriptor.valid.expect(false.B)
        dut.io.read.ready.expect(false.B)
        dut.clock.step()
      }
      // An early outer end is the only in-band evidence of truncation; it is
      // rejected rather than used as a local resynchronization point.
      byte(dut, payload(3), frameEnd = true)
      expectFailure(dut, StreamStatus.ProtocolViolation)

      val startTag = Tag(51, 0, 1, lastBlock = false)
      command(dut, startTag)
      byte(dut, Binary32OddLatticeBlockFormat.RawMode,
        frameEnd = false, frameStart = true)
      expectFailure(dut, StreamStatus.ProtocolViolation)

      val countTag = Tag(52, 0, 1, lastBlock = false)
      command(dut, countTag)
      byte(dut, Binary32OddLatticeBlockFormat.RawMode,
        frameEnd = false, nBytes = 0)
      expectFailure(dut, StreamStatus.ProtocolViolation)
    }
  }

  it should "fence ownership reads and releases and recover after failure" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(8)) { dut =>
      initialize(dut)
      val tag = Tag(60, 2, 3, lastBlock = true)
      val values = Vector(BigInt(11), BigInt(22), BigInt(33))
      command(dut, tag)
      bytes(dut, raw(values), tag)

      var cycles = 0
      while (!dut.io.descriptor.valid.peek().litToBoolean && cycles < 100) {
        dut.io.read.ready.expect(false.B)
        dut.clock.step()
        cycles += 1
      }
      dut.io.descriptor.valid.expect(true.B)
      dut.io.descriptor.ready.poke(true.B)
      dut.clock.step()
      dut.io.descriptor.ready.poke(false.B)

      val wrong = tag.copy(frameId = tag.frameId + 1)
      pokeTag(wrong)(
        dut.io.read.bits.tag.frameId,
        dut.io.read.bits.tag.blockIndex,
        dut.io.read.bits.tag.itemCount,
        dut.io.read.bits.tag.lastBlock)
      dut.io.read.bits.position.poke(0.U)
      dut.io.read.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.readOut.valid.expect(false.B)

      pokeTag(tag)(
        dut.io.read.bits.tag.frameId,
        dut.io.read.bits.tag.blockIndex,
        dut.io.read.bits.tag.itemCount,
        dut.io.read.bits.tag.lastBlock)
      dut.io.read.bits.position.poke(7.U)
      dut.io.read.valid.poke(true.B)
      dut.io.read.ready.expect(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)

      pokeTag(tag)(
        dut.io.read.bits.tag.frameId,
        dut.io.read.bits.tag.blockIndex,
        dut.io.read.bits.tag.itemCount,
        dut.io.read.bits.tag.lastBlock)
      dut.io.read.bits.position.poke(1.U)
      dut.io.read.valid.poke(true.B)
      dut.clock.step()
      dut.io.read.valid.poke(false.B)
      dut.clock.step()
      dut.io.readOut.valid.expect(true.B)
      dut.io.readOut.bits.rawBits.expect(values(1).U)
      pokeTag(tag)(
        dut.io.release.bits.tag.frameId,
        dut.io.release.bits.tag.blockIndex,
        dut.io.release.bits.tag.itemCount,
        dut.io.release.bits.tag.lastBlock)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(false.B)
      dut.clock.step(2)
      dut.io.readOut.valid.expect(true.B)
      dut.io.release.ready.expect(false.B)
      dut.io.readOut.ready.poke(true.B)
      dut.clock.step()
      dut.io.readOut.ready.poke(false.B)
      dut.io.release.valid.poke(false.B)

      pokeTag(wrong)(
        dut.io.release.bits.tag.frameId,
        dut.io.release.bits.tag.blockIndex,
        dut.io.release.bits.tag.itemCount,
        dut.io.release.bits.tag.lastBlock)
      dut.io.release.valid.poke(true.B)
      dut.io.release.ready.expect(true.B)
      dut.clock.step()
      dut.io.release.valid.poke(false.B)
      dut.io.error.valid.expect(true.B)
      assert(read(dut, tag, 2)._1 == values(2))
      release(dut, tag)

      val recoveryTag = Tag(61, 0, 1, lastBlock = true)
      command(dut, recoveryTag)
      bytes(dut, raw(Vector(BigInt("80000000", 16))), recoveryTag)
      assert(descriptor(dut)._1.available)
      assert(read(dut, recoveryTag, 0)._1 == BigInt("80000000", 16))
      release(dut, recoveryTag)
      dut.io.busy.expect(false.B)
    }
  }

  it should "retire captured code and finish responses after source mutation" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(64)) { dut =>
      initialize(dut)

      val tag = Tag(70, 3, 4, lastBlock = true)
      val codes = Vector[BigInt](0, 1, 2, 3)
      val prefixBytes = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 4, width = 2)
      val codeBytes = packed(codes, width = 2)
      assert(codeBytes.size == 1)

      command(dut, tag)
      prefixBytes.foreach(value => byte(dut, value, frameEnd = false))
      byteThenMutate(
        dut, codeBytes.head, frameEnd = true, mutatedValue = 0xff)

      // The accepted reservoir word is now owned by the child. Continue
      // changing every live outer field while valid remains low; response
      // capture, validation, commit, finish, and final witnesses must use only
      // registered transaction state.
      for (cycle <- 0 until 8) {
        dut.io.in.valid.poke(false.B)
        dut.io.in.bits.data.poke(((0xa5 + cycle) & 0xff).U)
        dut.io.in.bits.nBytes.poke(0.U)
        dut.io.in.bits.frameStart.poke((cycle % 2 == 0).B)
        dut.io.in.bits.frameEnd.poke((cycle % 3 == 0).B)
        if (!dut.io.descriptor.valid.peek().litToBoolean) {
          dut.io.read.ready.expect(false.B)
          dut.clock.step()
        }
      }

      val (seen, sawError) = descriptor(dut, stall = 3)
      assert(!sawError)
      assert(seen == Descriptor(
        available = true, StreamStatus.Success.litValue,
        Binary32OddLatticeBlockFormat.NumericMode, 0, 5, 3, 2, 0, 4,
        prefixBytes.size + codeBytes.size))
      codes.indices.foreach { position =>
        assert(read(dut, tag, position) ==
          ((BigInt(0), codes(position), BigInt(0), false)))
      }
      release(dut, tag)
    }
  }

  it should "expose no partial artifact after malformed terminal padding" in {
    test(new Binary32OddLatticeBlockPayloadParserAddressed(64)) { dut =>
      initialize(dut)

      val badTag = Tag(71, 0, 4, lastBlock = true)
      val candidatePrefix = prefix(
        Binary32OddLatticeBlockFormat.NumericMode, 4, width = 1)
      command(dut, badTag)
      candidatePrefix.foreach(value => byte(dut, value, frameEnd = false))
      // Low four bits encode four valid fields, so several code commits occur.
      // Bit seven is nonzero terminal padding and must make the entire owner
      // non-readable when the captured finish acknowledgement is validated.
      byteThenMutate(dut, 0x8a, frameEnd = true, mutatedValue = 0x00)

      pokeTag(badTag)(
        dut.io.read.bits.tag.frameId,
        dut.io.read.bits.tag.blockIndex,
        dut.io.read.bits.tag.itemCount,
        dut.io.read.bits.tag.lastBlock)
      dut.io.read.bits.position.poke(0.U)
      dut.io.read.valid.poke(true.B)
      val (failed, sawError) = descriptor(dut, stall = 3)
      assert(sawError)
      assert(!failed.available)
      assert(failed.status == StreamStatus.MalformedStream.litValue)
      assert(failed.mode == 0 && failed.scale == 0 && failed.base == 0)
      assert(failed.step == 0 && failed.width == 0)
      assert(failed.bypassCount == 0 && failed.numericCount == 0)
      assert(failed.bytes == 0)
      dut.io.read.ready.expect(false.B)
      dut.io.readOut.valid.expect(false.B)
      dut.io.read.valid.poke(false.B)

      // A complete later transaction must recover cleanly and is the only
      // transaction allowed to make the private store readable.
      val recoveryTag = Tag(72, 0, 4, lastBlock = true)
      val recoveryWords = Vector(
        BigInt("deadbeef", 16), BigInt("80000000", 16),
        BigInt("7fc12345", 16), BigInt("00000001", 16))
      command(dut, recoveryTag)
      val recoveryPayload = raw(recoveryWords)
      bytes(dut, recoveryPayload, recoveryTag)
      val recovered = descriptor(dut)._1
      assert(recovered.available)
      assert(recovered.bytes == recoveryPayload.size)
      recoveryWords.indices.foreach { position =>
        assert(read(dut, recoveryTag, position)._1 == recoveryWords(position))
      }
      release(dut, recoveryTag)
    }
  }
}
