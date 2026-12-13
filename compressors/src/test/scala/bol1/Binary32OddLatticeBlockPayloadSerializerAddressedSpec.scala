/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockPayloadSerializerAddressedSpec
 *
 * - Emit exact raw stored words under independent stalls.
 * - Reject a captured malformed command without launching children or sampling a waiting
 *   command.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Independent byte-oracle and elastic-owner tests for the BOL1 payload. */
class Binary32OddLatticeBlockPayloadSerializerAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockPayloadSerializerAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )
  private final case class Candidate(
      code: BigInt,
      bypassBits: BigInt = 0,
      bypass: Boolean = false
  )
  private final case class RunResult(
      bytes: Vector[Int],
      frameEnds: Vector[Boolean],
      status: BigInt,
      committed: Boolean,
      committedBytes: BigInt,
      rawPositions: Vector[Int],
      candidatePositions: Vector[Int],
      errors: Int
  )

  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val Base = BigInt(-2)
  private val Scale = 0
  private val Step = BigInt(3)

  private def pokeTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.poke(tag.frameId.U)
    target.blockIndex.poke(tag.blockIndex.U)
    target.itemCount.poke(tag.itemCount.U)
    target.lastBlock.poke(tag.lastBlock.B)
  }

  private def widthOf(value: BigInt): Int = if (value == 0) 0 else value.bitLength

  private def le(value: BigInt, bytes: Int): Vector[Int] = {
    val mask = (BigInt(1) << (8 * bytes)) - 1
    val normalized = value & mask
    Vector.tabulate(bytes)(index => ((normalized >> (8 * index)) & 0xff).toInt)
  }

  private def packCodes(values: Vector[BigInt], width: Int): Vector[Int] = {
    require(width >= 0 && width <= 64)
    if (width == 0) {
      require(values.forall(_ == 0))
      Vector.empty
    } else {
      val out = ArrayBuffer.empty[Int]
      var reservoir = BigInt(0)
      var bits = 0
      values.foreach { value =>
        require(value >= 0 && value < (BigInt(1) << width))
        reservoir |= value << bits
        bits += width
        while (bits >= 8) {
          out += (reservoir & 0xff).toInt
          reservoir >>= 8
          bits -= 8
        }
      }
      if (bits > 0) out += (reservoir & 0xff).toInt
      out.toVector
    }
  }

  private def candidateOracle(
      mode: Int,
      values: Vector[Candidate],
      width: Int
  ): Vector[Int] = {
    val prefix = Vector(mode, values.size, width) ++
      le(Scale, 2) ++ le(Base, 8)
    val numeric = values.filterNot(_.bypass).map(_.code)
    val bitmap = if (mode == Binary32OddLatticeBlockFormat.MixedMode) {
      Vector.tabulate((values.size + 7) / 8) { byteIndex =>
        (0 until 8).foldLeft(0) { (byte, bit) =>
          val position = byteIndex * 8 + bit
          if (position < values.size && values(position).bypass)
            byte | (1 << bit)
          else byte
        }
      }
    } else Vector.empty
    val sides = values.filter(_.bypass).flatMap(value => le(value.bypassBits, 4))
    prefix ++ bitmap ++ packCodes(numeric, width) ++ sides
  }

  private def pokeCommand(
      dut: Binary32OddLatticeBlockPayloadSerializerAddressed,
      tag: Tag,
      mode: Int,
      candidates: Vector[Candidate],
      rawWords: Vector[BigInt],
      advertisedWidth: Option[Int] = None,
      advertisedStep: BigInt = Step
  ): Unit = {
    require(rawWords.size == tag.itemCount)
    require(candidates.isEmpty || candidates.size == tag.itemCount)
    val selection = dut.io.command.bits.selection
    pokeTag(selection.rawTag, tag)
    pokeTag(selection.candidateTag, tag)
    selection.rawOwnerLive.poke(true.B)
    selection.serializeAvailable.poke(true.B)
    selection.selectionStatus.poke(StreamStatus.Success)
    selection.selectedMode.poke(mode.U)
    dut.io.command.bits.errorBoundBits.poke(ErrorBoundOne.U)

    val rawBytes = BigInt(2 + 4 * tag.itemCount)
    selection.rawBlockByteCount.poke(rawBytes.U)

    if (mode == Binary32OddLatticeBlockFormat.RawMode) {
      selection.candidateOwnerLive.poke(false.B)
      selection.candidateStatus.poke(StreamStatus.ErrorBoundViolation)
      selection.scale.poke(0.S)
      selection.base.poke(0.S)
      selection.step.poke(0.U)
      selection.bitWidth.poke(0.U)
      selection.bypassCount.poke(0.U)
      selection.numericCount.poke(0.U)
      selection.bitmapByteCount.poke(0.U)
      selection.codeBitCount.poke(0.U)
      selection.codeByteCount.poke(0.U)
      selection.bypassByteCount.poke(0.U)
      selection.candidateBlockByteCount.poke(0.U)
      selection.selectedBlockByteCount.poke(rawBytes.U)
    } else {
      val bypassCount = candidates.count(_.bypass)
      val numeric = candidates.filterNot(_.bypass)
      val actualWidth = widthOf(numeric.map(_.code).max)
      val width = advertisedWidth.getOrElse(actualWidth)
      val bitmapBytes = if (bypassCount == 0) 0 else (tag.itemCount + 7) / 8
      val codeBits = numeric.size * width
      val codeBytes = (codeBits + 7) / 8
      val bypassBytes = 4 * bypassCount
      val candidateBytes = 13 + bitmapBytes + codeBytes + bypassBytes

      selection.candidateOwnerLive.poke(true.B)
      selection.candidateStatus.poke(StreamStatus.Success)
      selection.scale.poke(Scale.S(9.W))
      selection.base.poke(Base.S(64.W))
      selection.step.poke(advertisedStep.U)
      selection.bitWidth.poke(width.U)
      selection.bypassCount.poke(bypassCount.U)
      selection.numericCount.poke(numeric.size.U)
      selection.bitmapByteCount.poke(bitmapBytes.U)
      selection.codeBitCount.poke(codeBits.U)
      selection.codeByteCount.poke(codeBytes.U)
      selection.bypassByteCount.poke(bypassBytes.U)
      selection.candidateBlockByteCount.poke(candidateBytes.U)
      selection.selectedBlockByteCount.poke(candidateBytes.U)
    }
  }

  private def run(
      dut: Binary32OddLatticeBlockPayloadSerializerAddressed,
      tag: Tag,
      mode: Int,
      rawWords: Vector[BigInt],
      candidates: Vector[Candidate] = Vector.empty,
      advertisedWidth: Option[Int] = None,
      advertisedStep: BigInt = Step,
      corruptCandidateRequestOrdinal: Option[Int] = None,
      corruptCandidateCodeAtOrdinal: Option[(Int, BigInt)] = None,
      corruptCandidateValueAtOrdinal: Option[(Int, Candidate)] = None,
      stallCorruptResponseBehindCodeByte: Boolean = false
  ): RunResult = {
    dut.io.command.valid.poke(false.B)
    dut.io.rawRead.ready.poke(false.B)
    dut.io.rawReadOut.valid.poke(false.B)
    dut.io.candidateRead.ready.poke(false.B)
    dut.io.candidateReadOut.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.outcome.ready.poke(false.B)
    dut.clock.step()

    pokeCommand(
      dut, tag, mode, candidates, rawWords,
      advertisedWidth, advertisedStep)
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)

    var pendingRaw: Option[Int] = None
    var pendingCandidate: Option[(Int, Int)] = None
    var candidateRequestOrdinal = 0
    val rawPositions = ArrayBuffer.empty[Int]
    val candidatePositions = ArrayBuffer.empty[Int]
    val bytes = ArrayBuffer.empty[Int]
    val frameEnds = ArrayBuffer.empty[Boolean]
    var errors = 0
    var cycle = 0
    var outcomeStalls = 0
    var result: Option[RunResult] = None
    var stalledOutput: Option[(BigInt, BigInt, BigInt, BigInt)] = None
    var forcedCorruptResponseStalls = 0
    var corruptResponseCaptured = false
    def corruptsCandidate(ordinal: Int): Boolean =
      corruptCandidateRequestOrdinal.contains(ordinal) ||
        corruptCandidateCodeAtOrdinal.exists(_._1 == ordinal) ||
        corruptCandidateValueAtOrdinal.exists(_._1 == ordinal)
    while (result.isEmpty && cycle < 1000) {
      val requestReady = cycle % 4 != 0
      val targetResponsePending = pendingCandidate.exists { case (_, ordinal) =>
        corruptsCandidate(ordinal)
      }
      val targetRequestPresented =
        dut.io.candidateRead.valid.peek().litToBoolean &&
          corruptsCandidate(candidateRequestOrdinal)
      val codeBytePresented = dut.io.out.valid.peek().litToBoolean
      val forceCorruptResponseStall =
        stallCorruptResponseBehindCodeByte && codeBytePresented &&
          (targetRequestPresented || targetResponsePending ||
            corruptResponseCaptured) &&
          forcedCorruptResponseStalls < 3
      val releaseCorruptResponseStall =
        stallCorruptResponseBehindCodeByte && codeBytePresented &&
          (targetResponsePending || corruptResponseCaptured) &&
          forcedCorruptResponseStalls >= 3
      val outputReady = if (forceCorruptResponseStall) false
        else if (releaseCorruptResponseStall) true
        else cycle % 5 != 1
      dut.io.rawRead.ready.poke(requestReady.B)
      dut.io.candidateRead.ready.poke(requestReady.B)
      dut.io.out.ready.poke(outputReady.B)

      pendingRaw match {
        case Some(position) =>
          dut.io.rawReadOut.valid.poke(true.B)
          pokeTag(dut.io.rawReadOut.bits.tag, tag)
          dut.io.rawReadOut.bits.position.poke(position.U)
          dut.io.rawReadOut.bits.storedBits.poke(rawWords(position).U)
        case None => dut.io.rawReadOut.valid.poke(false.B)
      }

      pendingCandidate match {
        case Some((position, ordinal)) =>
          dut.io.candidateReadOut.valid.poke(true.B)
          val responseTag = if (corruptCandidateRequestOrdinal.contains(ordinal))
            tag.copy(frameId = tag.frameId ^ 1)
          else tag
          pokeTag(dut.io.candidateReadOut.bits.tag, responseTag)
          dut.io.candidateReadOut.bits.position.poke(position.U)
          val value = corruptCandidateValueAtOrdinal
            .filter(_._1 == ordinal).map(_._2)
            .getOrElse(candidates(position))
          val responseCode = corruptCandidateCodeAtOrdinal
            .filter(_._1 == ordinal).map(_._2)
            .getOrElse(value.code)
          dut.io.candidateReadOut.bits.code.poke(responseCode.U)
          dut.io.candidateReadOut.bits.bypassBits.poke(value.bypassBits.U)
          dut.io.candidateReadOut.bits.bypass.poke(value.bypass.B)
        case None => dut.io.candidateReadOut.valid.poke(false.B)
      }

      val outcomeValid = dut.io.outcome.valid.peek().litToBoolean
      val outcomeReady = outcomeValid && outcomeStalls >= 3
      dut.io.outcome.ready.poke(outcomeReady.B)
      if (outcomeValid && !outcomeReady) outcomeStalls += 1

      val rawRequestFire =
        dut.io.rawRead.valid.peek().litToBoolean && requestReady
      val rawResponseFire = pendingRaw.nonEmpty &&
        dut.io.rawReadOut.ready.peek().litToBoolean
      val candidateRequestFire =
        dut.io.candidateRead.valid.peek().litToBoolean && requestReady
      val candidateResponseFire = pendingCandidate.nonEmpty &&
        dut.io.candidateReadOut.ready.peek().litToBoolean
      if (forceCorruptResponseStall) {
        if (targetResponsePending) {
          dut.io.candidateReadOut.valid.expect(true.B)
          dut.io.candidateReadOut.ready.expect(true.B)
        }
        if (targetResponsePending || corruptResponseCaptured) {
          forcedCorruptResponseStalls += 1
        }
      }
      if (candidateResponseFire && targetResponsePending) {
        corruptResponseCaptured = true
      }
      val outputValid = dut.io.out.valid.peek().litToBoolean
      val outputFire = outputValid && outputReady

      if (outputValid) {
        val snapshot = (
          dut.io.out.bits.data.peek().litValue,
          dut.io.out.bits.nBytes.peek().litValue,
          dut.io.out.bits.frameStart.peek().litValue,
          dut.io.out.bits.frameEnd.peek().litValue)
        if (!outputReady) {
          stalledOutput.foreach(previous => assert(previous == snapshot))
          stalledOutput = Some(snapshot)
        } else stalledOutput = None
      } else {
        assert(stalledOutput.isEmpty, "pending output was retracted before transfer")
        stalledOutput = None
      }

      if (rawRequestFire) {
        val position = dut.io.rawRead.bits.position.peek().litValue.toInt
        assert(pendingRaw.isEmpty)
        assert(position >= 0 && position < rawWords.size)
        rawPositions += position
        pendingRaw = Some(position)
      }
      if (candidateRequestFire) {
        val position = dut.io.candidateRead.bits.position.peek().litValue.toInt
        assert(pendingCandidate.isEmpty)
        assert(position >= 0 && position < candidates.size)
        candidatePositions += position
        pendingCandidate = Some((position, candidateRequestOrdinal))
        candidateRequestOrdinal += 1
      }
      if (outputFire) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(false.B)
        bytes += dut.io.out.bits.data.peek().litValue.toInt
        frameEnds += dut.io.out.bits.frameEnd.peek().litToBoolean
      }
      if (dut.io.error.valid.peek().litToBoolean) errors += 1

      if (outcomeValid && outcomeReady) {
        result = Some(RunResult(
          bytes.toVector,
          frameEnds.toVector,
          dut.io.outcome.bits.status.peek().litValue,
          dut.io.outcome.bits.committed.peek().litToBoolean,
          dut.io.outcome.bits.committedByteCount.peek().litValue,
          rawPositions.toVector,
          candidatePositions.toVector,
          errors
        ))
      }

      dut.clock.step()
      if (rawResponseFire) pendingRaw = None
      if (candidateResponseFire) pendingCandidate = None
      cycle += 1
    }

    assert(cycle < 1000, "serializer did not publish an outcome")
    if (stallCorruptResponseBehindCodeByte)
      assert(forcedCorruptResponseStalls >= 3,
        "registered replay failure did not wait behind a stalled code byte")
    result.get
  }

  it should "emit exact raw stored words under independent stalls" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val tag = Tag(7, 0, 4, lastBlock = true)
      val raw = Vector(
        BigInt("00000000", 16),
        BigInt("80000000", 16),
        BigInt("7fc12345", 16),
        BigInt("ffffffff", 16))
      val result = run(
        dut, tag, Binary32OddLatticeBlockFormat.RawMode, raw)
      val expected = Vector(0, 4) ++ raw.flatMap(le(_, 4))
      assert(result.bytes == expected)
      assert(result.frameEnds == Vector.fill(expected.size - 1)(false) :+ true)
      assert(result.status == StreamStatus.Success.litValue)
      assert(result.committed)
      assert(result.committedBytes == expected.size)
      assert(result.rawPositions == Vector(0, 1, 2, 3))
      assert(result.candidatePositions.isEmpty)
      assert(result.errors == 0)
    }
  }

  it should "reject a captured malformed command without launching children or sampling a waiting command" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val capturedTag = Tag(21, 8, 4, lastBlock = false)
      val waitingTag = Tag(22, 9, 4, lastBlock = true)
      val raw = Vector.fill(4)(BigInt(0))

      dut.io.command.valid.poke(false.B)
      dut.io.rawRead.ready.poke(false.B)
      dut.io.rawReadOut.valid.poke(false.B)
      dut.io.candidateRead.ready.poke(false.B)
      dut.io.candidateReadOut.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.outcome.ready.poke(false.B)
      dut.clock.step()

      pokeCommand(
        dut,
        capturedTag,
        Binary32OddLatticeBlockFormat.RawMode,
        Vector.empty,
        raw)
      dut.io.command.bits.selection.serializeAvailable.poke(false.B)
      dut.io.command.valid.poke(true.B)
      dut.io.command.ready.expect(true.B)
      dut.clock.step()

      // Hold a different valid command at the interface while the captured
      // malformed command crosses derive/validate/dispatch. It must neither
      // be accepted nor supply the failure tag.
      pokeCommand(
        dut,
        waitingTag,
        Binary32OddLatticeBlockFormat.RawMode,
        Vector.empty,
        raw)

      var waited = 0
      var errors = 0
      while (!dut.io.outcome.valid.peek().litToBoolean && waited < 12) {
        dut.io.command.ready.expect(false.B)
        dut.io.rawRead.valid.expect(false.B)
        dut.io.candidateRead.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        if (dut.io.error.valid.peek().litToBoolean) errors += 1
        dut.clock.step()
        waited += 1
      }
      assert(waited < 12, "malformed command did not publish an outcome")

      for (_ <- 0 until 3) {
        dut.io.command.ready.expect(false.B)
        dut.io.rawRead.valid.expect(false.B)
        dut.io.candidateRead.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.outcome.bits.tag.frameId.expect(capturedTag.frameId.U)
        dut.io.outcome.bits.tag.blockIndex.expect(capturedTag.blockIndex.U)
        dut.io.outcome.bits.tag.itemCount.expect(capturedTag.itemCount.U)
        dut.io.outcome.bits.tag.lastBlock.expect(capturedTag.lastBlock.B)
        dut.io.outcome.bits.status.expect(StreamStatus.ProtocolViolation)
        dut.io.outcome.bits.committed.expect(false.B)
        dut.io.outcome.bits.committedByteCount.expect(0.U)
        if (dut.io.error.valid.peek().litToBoolean) errors += 1
        dut.clock.step()
      }
      assert(errors == 1, s"expected one error pulse, observed $errors")

      dut.io.outcome.ready.poke(true.B)
      dut.clock.step()
      dut.io.outcome.ready.poke(false.B)
      dut.io.command.valid.poke(false.B)
      dut.io.command.ready.expect(true.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "pipeline captured admission before accepting and completing waiting work" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val malformedNumericTag = Tag(23, 10, 4, lastBlock = false)
      val waitingTag = Tag(24, 11, 4, lastBlock = true)
      val malformedMixedTag = Tag(25, 12, 4, lastBlock = true)
      val raw = Vector.fill(4)(BigInt(0))
      val numeric = Vector.tabulate(4)(index => Candidate(index))
      val mixedTooLarge = Vector(
        Candidate(1),
        Candidate(0, BigInt("7fc12345", 16), bypass = true),
        Candidate(0, BigInt("80000000", 16), bypass = true),
        Candidate(0, BigInt("ffffffff", 16), bypass = true))

      def expectNoActivity(): Unit = {
        dut.io.rawRead.valid.expect(false.B)
        dut.io.candidateRead.valid.expect(false.B)
        dut.io.out.valid.expect(false.B)
      }
      def expectTag(tag: Tag): Unit = {
        dut.io.outcome.bits.tag.frameId.expect(tag.frameId.U)
        dut.io.outcome.bits.tag.blockIndex.expect(tag.blockIndex.U)
        dut.io.outcome.bits.tag.itemCount.expect(tag.itemCount.U)
        dut.io.outcome.bits.tag.lastBlock.expect(tag.lastBlock.B)
      }

      dut.io.command.valid.poke(false.B)
      dut.io.rawRead.ready.poke(false.B)
      dut.io.rawReadOut.valid.poke(false.B)
      dut.io.candidateRead.ready.poke(false.B)
      dut.io.candidateReadOut.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.outcome.ready.poke(false.B)
      dut.clock.step()

      // This count mismatch is checked only by the registered second half.
      pokeCommand(
        dut,
        malformedNumericTag,
        Binary32OddLatticeBlockFormat.NumericMode,
        numeric,
        raw)
      dut.io.command.bits.selection.numericCount.poke((numeric.size - 1).U)
      dut.io.command.valid.poke(true.B)
      dut.io.command.ready.expect(true.B)
      dut.clock.step()

      // Keep a different, valid raw command asserted until the first outcome
      // retires. The serializer must retain the malformed command's identity.
      pokeCommand(
        dut,
        waitingTag,
        Binary32OddLatticeBlockFormat.RawMode,
        Vector.empty,
        raw)

      for (_ <- 0 until 3) {
        dut.io.busy.expect(true.B)
        dut.io.command.ready.expect(false.B)
        dut.io.outcome.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        expectNoActivity()
        dut.clock.step()
      }

      for (hold <- 0 until 3) {
        dut.io.busy.expect(true.B)
        dut.io.command.ready.expect(false.B)
        dut.io.outcome.valid.expect(true.B)
        expectTag(malformedNumericTag)
        dut.io.outcome.bits.status.expect(StreamStatus.ProtocolViolation)
        dut.io.outcome.bits.committed.expect(false.B)
        dut.io.outcome.bits.committedByteCount.expect(0.U)
        dut.io.error.valid.expect((hold == 0).B)
        if (hold == 0)
          dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
        expectNoActivity()
        dut.clock.step()
      }

      dut.io.outcome.ready.poke(true.B)
      dut.clock.step()
      dut.io.outcome.ready.poke(false.B)
      dut.io.outcome.valid.expect(false.B)
      dut.io.command.ready.expect(true.B)
      dut.io.busy.expect(false.B)

      // The still-asserted waiting command now transfers and must complete.
      dut.clock.step()
      dut.io.command.valid.poke(false.B)
      val emitted = ArrayBuffer.empty[Int]
      var pendingRaw: Option[Int] = None
      var completed = false
      var cycles = 0
      while (!completed && cycles < 200) {
        dut.io.rawRead.ready.poke(true.B)
        dut.io.candidateRead.ready.poke(true.B)
        dut.io.out.ready.poke(true.B)
        dut.io.outcome.ready.poke(true.B)
        pendingRaw match {
          case Some(position) =>
            dut.io.rawReadOut.valid.poke(true.B)
            pokeTag(dut.io.rawReadOut.bits.tag, waitingTag)
            dut.io.rawReadOut.bits.position.poke(position.U)
            dut.io.rawReadOut.bits.storedBits.poke(raw(position).U)
          case None =>
            dut.io.rawReadOut.valid.poke(false.B)
        }
        dut.io.candidateReadOut.valid.poke(false.B)
        dut.io.candidateRead.valid.expect(false.B)

        val requestFire =
          dut.io.rawRead.valid.peek().litToBoolean &&
            dut.io.rawRead.ready.peek().litToBoolean
        val responseFire =
          pendingRaw.nonEmpty &&
            dut.io.rawReadOut.ready.peek().litToBoolean
        val outputFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        val outcomeFire =
          dut.io.outcome.valid.peek().litToBoolean &&
            dut.io.outcome.ready.peek().litToBoolean
        if (requestFire) {
          val position = dut.io.rawRead.bits.position.peek().litValue.toInt
          assert(pendingRaw.isEmpty)
          pendingRaw = Some(position)
        }
        if (outputFire)
          emitted += dut.io.out.bits.data.peek().litValue.toInt
        if (outcomeFire) {
          expectTag(waitingTag)
          dut.io.outcome.bits.status.expect(StreamStatus.Success)
          dut.io.outcome.bits.committed.expect(true.B)
          dut.io.outcome.bits.committedByteCount.expect(18.U)
          completed = true
        }

        dut.clock.step()
        if (responseFire) pendingRaw = None
        cycles += 1
      }
      assert(completed, "waiting command did not complete")
      assert(emitted.toVector == Vector(0, 4) ++ Vector.fill(16)(0))

      dut.io.rawRead.ready.poke(false.B)
      dut.io.candidateRead.ready.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.outcome.ready.poke(false.B)

      // Three bypass words make this internally consistent Mixed candidate
      // 27 bytes, so only the second-half strict-smaller check rejects it.
      pokeCommand(
        dut,
        malformedMixedTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        mixedTooLarge,
        raw)
      dut.io.command.valid.poke(true.B)
      dut.io.command.ready.expect(true.B)
      dut.clock.step()
      dut.io.command.valid.poke(false.B)

      for (_ <- 0 until 3) {
        dut.io.busy.expect(true.B)
        dut.io.command.ready.expect(false.B)
        dut.io.outcome.valid.expect(false.B)
        dut.io.error.valid.expect(false.B)
        expectNoActivity()
        dut.clock.step()
      }
      dut.io.outcome.valid.expect(true.B)
      expectTag(malformedMixedTag)
      dut.io.outcome.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.outcome.bits.committed.expect(false.B)
      dut.io.outcome.bits.committedByteCount.expect(0.U)
      dut.io.error.valid.expect(true.B)
      expectNoActivity()
      dut.io.outcome.ready.poke(true.B)
      dut.clock.step()
      dut.io.outcome.ready.poke(false.B)
      dut.io.command.ready.expect(true.B)
      dut.io.busy.expect(false.B)
    }
  }

  it should "emit exact numeric mixed and zero-width candidate grammars" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val numeric = Vector.tabulate(8)(index => Candidate(index))
      val numericTag = Tag(9, 3, numeric.size, lastBlock = false)
      val numericResult = run(
        dut,
        numericTag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(numeric.size)(BigInt(0)),
        numeric)
      val numericExpected = candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, numeric, width = 3)
      assert(numericResult.bytes == numericExpected)
      assert(numericResult.frameEnds.forall(!_))
      assert(numericResult.committed && numericResult.errors == 0)
      assert(numericResult.candidatePositions ==
        (Vector.range(0, 8) ++ Vector.range(0, 8)))

      val mixed = Vector(
        Candidate(0), Candidate(1),
        Candidate(0, BigInt("7fc12345", 16), bypass = true),
        Candidate(3), Candidate(4), Candidate(5), Candidate(6),
        Candidate(0, BigInt(1), bypass = true),
        Candidate(8), Candidate(9))
      val mixedTag = Tag(9, 4, mixed.size, lastBlock = true)
      val mixedResult = run(
        dut,
        mixedTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        Vector.fill(mixed.size)(BigInt(0)),
        mixed)
      val mixedExpected = candidateOracle(
        Binary32OddLatticeBlockFormat.MixedMode, mixed, width = 4)
      assert(mixedResult.bytes == mixedExpected)
      assert(mixedResult.frameEnds ==
        Vector.fill(mixedExpected.size - 1)(false) :+ true)
      assert(mixedResult.committed && mixedResult.errors == 0)
      assert(mixedResult.candidatePositions ==
        Vector.range(0, 10) ++ Vector.range(0, 10) ++ Vector.range(0, 8))

      val zeros = Vector.fill(13)(Candidate(0))
      val zeroTag = Tag(9, 5, zeros.size, lastBlock = true)
      val zeroResult = run(
        dut,
        zeroTag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(zeros.size)(BigInt(0)),
        zeros)
      val zeroExpected = candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, zeros, width = 0)
      assert(zeroResult.bytes == zeroExpected)
      assert(zeroResult.frameEnds.last)
      assert(zeroResult.candidatePositions == Vector.range(0, 13))
      assert(zeroResult.committed && zeroResult.errors == 0)
    }
  }

  it should "match the independent oracle for every strictly smaller block-64 width" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      (0 to 30).foreach { width =>
        val mask = if (width == 0) BigInt(0) else (BigInt(1) << width) - 1
        val values = Vector.tabulate(64) { position =>
          val code = if (width == 0) BigInt(0)
          else if (position == 63) BigInt(1) << (width - 1)
          else BigInt(position) & mask
          Candidate(code)
        }
        val tag = Tag(10, width, 64, lastBlock = width == 30)
        val result = run(
          dut,
          tag,
          Binary32OddLatticeBlockFormat.NumericMode,
          Vector.fill(64)(BigInt(0)),
          values)
        val expected = candidateOracle(
          Binary32OddLatticeBlockFormat.NumericMode, values, width)
        assert(expected.size < 2 + 4 * 64)
        assert(result.bytes == expected, s"width $width")
        assert(result.committed && result.committedBytes == expected.size)
        assert(result.errors == 0)
      }
    }
  }

  it should "include a last-position maximum in the canonical-width decision" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      // The last value crosses the 3-to-4-bit boundary. Success proves the
      // registered finalizer checks the last-inclusive maximum.
      val values = Vector(
        Candidate(0), Candidate(1), Candidate(7), Candidate(8))
      val tag = Tag(10, 31, values.size, lastBlock = true)
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values)
      val expected = candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, values, width = 4)
      assert(result.bytes == expected)
      assert(result.frameEnds ==
        Vector.fill(expected.size - 1)(false) :+ true)
      assert(result.committed && result.committedBytes == expected.size)
      assert(result.errors == 0)
      assert(result.candidatePositions ==
        Vector.range(0, values.size) ++ Vector.range(0, values.size))
    }
  }

  it should "reject a width that matches only the pre-last maximum" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector(
        Candidate(0), Candidate(1), Candidate(7), Candidate(8))
      val tag = Tag(10, 32, values.size, lastBlock = true)
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        advertisedWidth = Some(3))
      assert(result.bytes.isEmpty)
      assert(!result.committed)
      assert(result.committedBytes == 0)
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(result.errors == 1)
      assert(result.candidatePositions == Vector.range(0, values.size))
    }
  }

  it should "serialize zero-width and packed mixed records at block size 64" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val zeroWidth = Vector.tabulate(64) { position =>
        if (position == 63)
          Candidate(0, BigInt("7fc00001", 16), bypass = true)
        else Candidate(0)
      }
      val zeroTag = Tag(10, 64, 64, lastBlock = false)
      val zeroResult = run(
        dut,
        zeroTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        Vector.fill(64)(BigInt(0)),
        zeroWidth)
      val zeroExpected = candidateOracle(
        Binary32OddLatticeBlockFormat.MixedMode, zeroWidth, width = 0)
      assert(zeroResult.bytes == zeroExpected)
      assert(zeroResult.bytes.slice(13, 21) ==
        (Vector.fill(7)(0) :+ 0x80))
      assert(zeroResult.candidatePositions ==
        (Vector.range(0, 64) ++ Vector.range(0, 64)))
      assert(zeroResult.frameEnds.forall(!_))
      assert(zeroResult.committed)
      assert(zeroResult.committedBytes == zeroExpected.size)
      assert(zeroResult.errors == 0)

      val packed = Vector.tabulate(64) { position =>
        if (position == 63)
          Candidate(0, BigInt("80000000", 16), bypass = true)
        else Candidate(if (position == 62) 1 else 0)
      }
      val packedTag = Tag(10, 65, 64, lastBlock = true)
      val packedResult = run(
        dut,
        packedTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        Vector.fill(64)(BigInt(0)),
        packed)
      val packedExpected = candidateOracle(
        Binary32OddLatticeBlockFormat.MixedMode, packed, width = 1)
      assert(packedResult.bytes == packedExpected)
      assert(packedResult.frameEnds ==
        Vector.fill(packedExpected.size - 1)(false) :+ true)
      assert(packedResult.committed)
      assert(packedResult.committedBytes == packedExpected.size)
      assert(packedResult.errors == 0)
    }
  }

  it should "capture a corrupt replay response while holding failure behind a stalled byte" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector(Candidate(0x80), Candidate(1), Candidate(2), Candidate(3))
      val tag = Tag(12, 2, values.size, lastBlock = true)
      val corruptOrdinal = values.size + 1
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        corruptCandidateRequestOrdinal = Some(corruptOrdinal),
        stallCorruptResponseBehindCodeByte = true)
      val acceptedPrefixAndCode = candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, values, width = 8).take(14)
      assert(result.bytes == acceptedPrefixAndCode)
      assert(result.frameEnds.forall(!_))
      assert(!result.committed)
      assert(result.committedBytes == 0)
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(result.errors == 1)
      assert(result.candidatePositions ==
        (Vector.range(0, values.size) ++ Vector(0, 1)))
    }
  }

  it should "reject replay code bits above the advertised width from held validation" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector.tabulate(8)(index => Candidate(index))
      val tag = Tag(12, 3, values.size, lastBlock = true)
      val corruptOrdinal = values.size
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        corruptCandidateCodeAtOrdinal = Some((corruptOrdinal, BigInt(8))))
      val acceptedPrefix = candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, values, width = 3).take(13)
      assert(result.bytes == acceptedPrefix)
      assert(result.frameEnds.forall(!_))
      assert(!result.committed && result.committedBytes == 0)
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(result.errors == 1)
      assert(result.candidatePositions ==
        (Vector.range(0, values.size) :+ 0))
    }
  }

  it should "reject a non-terminal replay overcount before reopening the packer" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector.tabulate(8) { position =>
        if (position >= 5)
          Candidate(0, BigInt("7fc12345", 16) + position, bypass = true)
        else Candidate(if (position == 0) 0x80 else position)
      }
      val tag = Tag(12, 5, values.size, lastBlock = true)
      // Audit requests consume ordinals 0..7. During replay, position five is
      // ordinal 13: it follows the legitimate final numeric at position four
      // but is not the terminal block position.
      val corruptOrdinal = values.size + 5
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.MixedMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        corruptCandidateValueAtOrdinal =
          Some((corruptOrdinal, Candidate(0))),
        stallCorruptResponseBehindCodeByte = true)
      val acceptedPrefixBitmapAndCodes = candidateOracle(
        Binary32OddLatticeBlockFormat.MixedMode, values, width = 8).take(19)
      assert(result.bytes == acceptedPrefixBitmapAndCodes)
      assert(result.frameEnds.forall(!_))
      assert(!result.committed && result.committedBytes == 0)
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(result.errors == 1)
      assert(result.candidatePositions ==
        (Vector.range(0, values.size) ++ Vector.range(0, 6)))
    }
  }

  it should "prefer a final replay-count fault over a pending final packed byte" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector.tabulate(8) { position =>
        if (position == 7)
          Candidate(0, BigInt("7fc12345", 16), bypass = true)
        else Candidate(if (position == 0) 0x80 else position)
      }
      val tag = Tag(12, 4, values.size, lastBlock = true)
      val corruptOrdinal = 2 * values.size - 1
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.MixedMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        corruptCandidateValueAtOrdinal =
          Some((corruptOrdinal, Candidate(0))),
        stallCorruptResponseBehindCodeByte = true)
      val acceptedPrefixBitmapAndCodes = candidateOracle(
        Binary32OddLatticeBlockFormat.MixedMode, values, width = 8).take(21)
      assert(result.bytes == acceptedPrefixBitmapAndCodes)
      assert(result.frameEnds.forall(!_))
      assert(!result.committed && result.committedBytes == 0)
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(result.errors == 1)
      assert(result.candidatePositions ==
        (Vector.range(0, values.size) ++ Vector.range(0, values.size)))
    }
  }

  it should "reject a non-derived step and noncanonical retained width before bytes" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector.tabulate(6)(index => Candidate(index & 1))
      val tag0 = Tag(11, 0, values.size, lastBlock = false)
      val wrongStep = run(
        dut,
        tag0,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        advertisedStep = 5)
      assert(wrongStep.bytes.isEmpty)
      assert(!wrongStep.committed)
      assert(wrongStep.committedBytes == 0)
      assert(wrongStep.errors == 1)
      assert(wrongStep.candidatePositions.isEmpty)

      val tag1 = Tag(11, 1, values.size, lastBlock = true)
      val wrongWidth = run(
        dut,
        tag1,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        advertisedWidth = Some(3))
      assert(wrongWidth.bytes.isEmpty)
      assert(!wrongWidth.committed)
      assert(wrongWidth.committedBytes == 0)
      assert(wrongWidth.errors == 1)
      assert(wrongWidth.candidatePositions == Vector.range(0, 6))
    }
  }

  it should "abort quiescently when a later addressed response changes identity" in {
    test(new Binary32OddLatticeBlockPayloadSerializerAddressed(64)) { dut =>
      val values = Vector.tabulate(8)(index => Candidate(index))
      val tag = Tag(13, 7, values.size, lastBlock = true)
      // Requests 0..7 audit successfully. Request ordinal 8 is the first code
      // replay and is deliberately returned with a different frame identity.
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(values.size)(BigInt(0)),
        values,
        corruptCandidateRequestOrdinal = Some(8))
      assert(result.bytes == candidateOracle(
        Binary32OddLatticeBlockFormat.NumericMode, values, 3).take(13))
      assert(result.frameEnds.forall(!_))
      assert(!result.committed)
      assert(result.committedBytes == 0)
      assert(result.errors == 1)
      assert(result.candidatePositions == Vector.range(0, 8) :+ 0)
    }
  }
}
