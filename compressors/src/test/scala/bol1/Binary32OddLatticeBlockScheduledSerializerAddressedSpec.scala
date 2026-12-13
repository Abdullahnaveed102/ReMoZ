/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockScheduledSerializerAddressedSpec
 *
 * - Commit exact raw bytes before independently stalled releases.
 * - Commit exact candidate bytes before stalled release and completion.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Integration tests for serialization, commit, and independent owner cleanup. */
class Binary32OddLatticeBlockScheduledSerializerAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockScheduledSerializerAddressed"

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )
  private final case class Candidate(code: BigInt)
  private final case class Result(
      bytes: Vector[Int],
      frameEnds: Vector[Boolean],
      rawPositions: Vector[Int],
      candidatePositions: Vector[Int],
      rawReleaseCycle: Int,
      candidateReleaseCycle: Int,
      completionCycle: Int,
      finalByteCycle: Option[Int],
      failureResponseCycle: Option[Int],
      status: BigInt,
      serialized: Boolean,
      committedBytes: BigInt,
      rawReleased: Boolean,
      candidateReleased: Boolean,
      errors: Int
  )

  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val Scale = 0
  private val Base = BigInt(-2)
  private val Step = BigInt(3)

  private def pokeTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.poke(tag.frameId.U)
    target.blockIndex.poke(tag.blockIndex.U)
    target.itemCount.poke(tag.itemCount.U)
    target.lastBlock.poke(tag.lastBlock.B)
  }

  private def expectTag(target: BlockTag, tag: Tag): Unit = {
    target.frameId.expect(tag.frameId.U)
    target.blockIndex.expect(tag.blockIndex.U)
    target.itemCount.expect(tag.itemCount.U)
    target.lastBlock.expect(tag.lastBlock.B)
  }

  private def le(value: BigInt, byteCount: Int): Vector[Int] = {
    val normalized = value & ((BigInt(1) << (8 * byteCount)) - 1)
    Vector.tabulate(byteCount) { index =>
      ((normalized >> (8 * index)) & 0xff).toInt
    }
  }

  private def packCodes(values: Vector[Candidate], width: Int): Vector[Int] = {
    val output = ArrayBuffer.empty[Int]
    var reservoir = BigInt(0)
    var validBits = 0
    values.foreach { value =>
      reservoir |= value.code << validBits
      validBits += width
      while (validBits >= 8) {
        output += (reservoir & 0xff).toInt
        reservoir >>= 8
        validBits -= 8
      }
    }
    if (validBits > 0) output += (reservoir & 0xff).toInt
    output.toVector
  }

  private def pokeDecision(
      dut: Binary32OddLatticeBlockScheduledSerializerAddressed,
      tag: Tag,
      mode: Int,
      candidates: Vector[Candidate]
  ): Unit = {
    val selection = dut.io.decision.bits
    pokeTag(selection.rawTag, tag)
    pokeTag(selection.candidateTag, tag)
    selection.rawOwnerLive.poke(true.B)
    selection.candidateOwnerLive.poke(true.B)
    selection.serializeAvailable.poke(true.B)
    selection.selectionStatus.poke(StreamStatus.Success)
    selection.selectedMode.poke(mode.U)

    val rawBytes = 2 + 4 * tag.itemCount
    selection.rawBlockByteCount.poke(rawBytes.U)
    if (mode == Binary32OddLatticeBlockFormat.RawMode) {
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
      require(candidates.size == tag.itemCount && candidates.nonEmpty)
      val width = candidates.map(_.code).max.bitLength
      val codeBits = candidates.size * width
      val codeBytes = (codeBits + 7) / 8
      val candidateBytes = 13 + codeBytes
      require(candidateBytes < rawBytes)
      selection.candidateStatus.poke(StreamStatus.Success)
      selection.scale.poke(Scale.S(9.W))
      selection.base.poke(Base.S(64.W))
      selection.step.poke(Step.U)
      selection.bitWidth.poke(width.U)
      selection.bypassCount.poke(0.U)
      selection.numericCount.poke(candidates.size.U)
      selection.bitmapByteCount.poke(0.U)
      selection.codeBitCount.poke(codeBits.U)
      selection.codeByteCount.poke(codeBytes.U)
      selection.bypassByteCount.poke(0.U)
      selection.candidateBlockByteCount.poke(candidateBytes.U)
      selection.selectedBlockByteCount.poke(candidateBytes.U)
    }
    dut.io.errorBoundBits.poke(ErrorBoundOne.U)
  }

  private def run(
      dut: Binary32OddLatticeBlockScheduledSerializerAddressed,
      tag: Tag,
      mode: Int,
      rawWords: Vector[BigInt],
      candidates: Vector[Candidate] = Vector.empty,
      corruptFirstRawResponse: Boolean = false
  ): Result = {
    require(rawWords.size == tag.itemCount)
    dut.io.decision.valid.poke(false.B)
    dut.io.rawRead.ready.poke(false.B)
    dut.io.rawReadOut.valid.poke(false.B)
    dut.io.candidateRead.ready.poke(false.B)
    dut.io.candidateReadOut.valid.poke(false.B)
    dut.io.out.ready.poke(false.B)
    dut.io.rawRelease.ready.poke(false.B)
    dut.io.candidateRelease.ready.poke(false.B)
    dut.io.completion.ready.poke(false.B)
    dut.clock.step()

    pokeDecision(dut, tag, mode, candidates)
    dut.io.decision.valid.poke(true.B)
    dut.io.decision.ready.expect(true.B)
    dut.clock.step()
    dut.io.decision.valid.poke(false.B)

    var pendingRaw: Option[Int] = None
    var pendingCandidate: Option[Int] = None
    val bytes = ArrayBuffer.empty[Int]
    val frameEnds = ArrayBuffer.empty[Boolean]
    val rawPositions = ArrayBuffer.empty[Int]
    val candidatePositions = ArrayBuffer.empty[Int]
    var rawReleaseCycle = -1
    var candidateReleaseCycle = -1
    var completionCycle = -1
    var finalByteCycle: Option[Int] = None
    var failureResponseCycle: Option[Int] = None
    var rawReleaseStalls = 0
    var candidateReleaseStalls = 0
    var completionStalls = 0
    var errors = 0
    var cycle = 0
    var result: Option[Result] = None
    var stalledOutput: Option[(BigInt, Boolean)] = None
    var stalledRawRelease: Option[(BigInt, BigInt, BigInt, Boolean)] = None
    var stalledCandidateRelease: Option[(BigInt, BigInt, BigInt, Boolean)] = None
    var stalledCompletion: Option[Vector[BigInt]] = None

    while (result.isEmpty && cycle < 1000) {
      val readReady = cycle % 4 != 1
      val outputReady = cycle % 5 != 2
      dut.io.rawRead.ready.poke(readReady.B)
      dut.io.candidateRead.ready.poke(readReady.B)
      dut.io.out.ready.poke(outputReady.B)

      pendingRaw match {
        case Some(position) =>
          dut.io.rawReadOut.valid.poke(true.B)
          val responseTag = if (corruptFirstRawResponse && position == 0)
            tag.copy(frameId = tag.frameId ^ 1)
          else tag
          pokeTag(dut.io.rawReadOut.bits.tag, responseTag)
          dut.io.rawReadOut.bits.position.poke(position.U)
          dut.io.rawReadOut.bits.storedBits.poke(rawWords(position).U)
        case None => dut.io.rawReadOut.valid.poke(false.B)
      }
      pendingCandidate match {
        case Some(position) =>
          dut.io.candidateReadOut.valid.poke(true.B)
          pokeTag(dut.io.candidateReadOut.bits.tag, tag)
          dut.io.candidateReadOut.bits.position.poke(position.U)
          dut.io.candidateReadOut.bits.code.poke(candidates(position).code.U)
          dut.io.candidateReadOut.bits.bypassBits.poke(0.U)
          dut.io.candidateReadOut.bits.bypass.poke(false.B)
        case None => dut.io.candidateReadOut.valid.poke(false.B)
      }

      val rawReleaseValid = dut.io.rawRelease.valid.peek().litToBoolean
      val candidateReleaseValid =
        dut.io.candidateRelease.valid.peek().litToBoolean
      val completionValid = dut.io.completion.valid.peek().litToBoolean
      val rawReleaseReady = rawReleaseValid && rawReleaseStalls >= 2
      val candidateReleaseReady =
        candidateReleaseValid && candidateReleaseStalls >= 4
      val completionReady = completionValid && completionStalls >= 3
      dut.io.rawRelease.ready.poke(rawReleaseReady.B)
      dut.io.candidateRelease.ready.poke(candidateReleaseReady.B)
      dut.io.completion.ready.poke(completionReady.B)

      if (rawReleaseValid) {
        expectTag(dut.io.rawRelease.bits.tag, tag)
        val snapshot = (
          dut.io.rawRelease.bits.tag.frameId.peek().litValue,
          dut.io.rawRelease.bits.tag.blockIndex.peek().litValue,
          dut.io.rawRelease.bits.tag.itemCount.peek().litValue,
          dut.io.rawRelease.bits.tag.lastBlock.peek().litToBoolean)
        if (!rawReleaseReady) {
          stalledRawRelease.foreach(previous => assert(previous == snapshot))
          stalledRawRelease = Some(snapshot)
          rawReleaseStalls += 1
        }
      }
      if (candidateReleaseValid) {
        expectTag(dut.io.candidateRelease.bits.tag, tag)
        val snapshot = (
          dut.io.candidateRelease.bits.tag.frameId.peek().litValue,
          dut.io.candidateRelease.bits.tag.blockIndex.peek().litValue,
          dut.io.candidateRelease.bits.tag.itemCount.peek().litValue,
          dut.io.candidateRelease.bits.tag.lastBlock.peek().litToBoolean)
        if (!candidateReleaseReady) {
          stalledCandidateRelease.foreach(previous => assert(previous == snapshot))
          stalledCandidateRelease = Some(snapshot)
          candidateReleaseStalls += 1
        }
      }
      if (completionValid) {
        val c = dut.io.completion.bits
        expectTag(c.rawTag, tag)
        expectTag(c.candidateTag, tag)
        val snapshot = Vector(
          c.rawTag.frameId.peek().litValue,
          c.rawTag.blockIndex.peek().litValue,
          c.candidateTag.frameId.peek().litValue,
          c.candidateTag.blockIndex.peek().litValue,
          c.status.peek().litValue,
          c.serialized.peek().litValue,
          c.committedByteCount.peek().litValue,
          c.rawOwnerReleased.peek().litValue,
          c.candidateOwnerReleased.peek().litValue)
        if (!completionReady) {
          stalledCompletion.foreach(previous => assert(previous == snapshot))
          stalledCompletion = Some(snapshot)
          completionStalls += 1
        }
      }

      val rawRequestFire =
        dut.io.rawRead.valid.peek().litToBoolean && readReady
      val rawResponseFire = pendingRaw.nonEmpty &&
        dut.io.rawReadOut.ready.peek().litToBoolean
      val candidateRequestFire =
        dut.io.candidateRead.valid.peek().litToBoolean && readReady
      val candidateResponseFire = pendingCandidate.nonEmpty &&
        dut.io.candidateReadOut.ready.peek().litToBoolean
      val outputValid = dut.io.out.valid.peek().litToBoolean
      val outputFire = outputValid && outputReady

      if (outputValid) {
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(false.B)
        val snapshot = (
          dut.io.out.bits.data.peek().litValue,
          dut.io.out.bits.frameEnd.peek().litToBoolean)
        if (!outputReady) {
          stalledOutput.foreach(previous => assert(previous == snapshot))
          stalledOutput = Some(snapshot)
        } else stalledOutput = None
      } else stalledOutput = None

      if (rawRequestFire) {
        expectTag(dut.io.rawRead.bits.tag, tag)
        val position = dut.io.rawRead.bits.position.peek().litValue.toInt
        assert(pendingRaw.isEmpty)
        rawPositions += position
        pendingRaw = Some(position)
      }
      if (candidateRequestFire) {
        expectTag(dut.io.candidateRead.bits.tag, tag)
        val position = dut.io.candidateRead.bits.position.peek().litValue.toInt
        assert(pendingCandidate.isEmpty)
        candidatePositions += position
        pendingCandidate = Some(position)
      }
      if (rawResponseFire && corruptFirstRawResponse)
        failureResponseCycle = Some(cycle)
      if (outputFire) {
        bytes += dut.io.out.bits.data.peek().litValue.toInt
        frameEnds += dut.io.out.bits.frameEnd.peek().litToBoolean
        if (dut.io.out.bits.frameEnd.peek().litToBoolean)
          finalByteCycle = Some(cycle)
      }
      if (dut.io.error.valid.peek().litToBoolean) {
        errors += 1
      }
      if (rawReleaseValid && rawReleaseReady) {
        assert(rawReleaseCycle < 0)
        rawReleaseCycle = cycle
      }
      if (candidateReleaseValid && candidateReleaseReady) {
        assert(candidateReleaseCycle < 0)
        candidateReleaseCycle = cycle
      }

      if (completionValid && completionReady) {
        assert(rawReleaseCycle >= 0 && candidateReleaseCycle >= 0)
        completionCycle = cycle
        val completion = dut.io.completion.bits
        result = Some(Result(
          bytes.toVector,
          frameEnds.toVector,
          rawPositions.toVector,
          candidatePositions.toVector,
          rawReleaseCycle,
          candidateReleaseCycle,
          completionCycle,
          finalByteCycle,
          failureResponseCycle,
          completion.status.peek().litValue,
          completion.serialized.peek().litToBoolean,
          completion.committedByteCount.peek().litValue,
          completion.rawOwnerReleased.peek().litToBoolean,
          completion.candidateOwnerReleased.peek().litToBoolean,
          errors
        ))
      }

      dut.clock.step()
      if (rawResponseFire) pendingRaw = None
      if (candidateResponseFire) pendingCandidate = None
      cycle += 1
    }

    assert(result.nonEmpty, "scheduled serializer did not complete")
    dut.io.busy.expect(false.B)
    result.get
  }

  it should "commit exact raw bytes before independently stalled releases" in {
    test(new Binary32OddLatticeBlockScheduledSerializerAddressed(64)) { dut =>
      val tag = Tag(31, 5, 4, lastBlock = true)
      val raw = Vector(
        BigInt("00000000", 16), BigInt("80000000", 16),
        BigInt("7fc12345", 16), BigInt("ffffffff", 16))
      val result = run(
        dut, tag, Binary32OddLatticeBlockFormat.RawMode, raw)
      val expected = Vector(0, raw.size) ++ raw.flatMap(le(_, 4))
      assert(result.bytes == expected)
      assert(result.frameEnds ==
        Vector.fill(expected.size - 1)(false) :+ true)
      assert(result.rawPositions == Vector.range(0, raw.size))
      assert(result.candidatePositions.isEmpty)
      assert(result.status == StreamStatus.Success.litValue)
      assert(result.serialized && result.committedBytes == expected.size)
      assert(result.rawReleased && result.candidateReleased)
      assert(result.finalByteCycle.exists(_ < result.rawReleaseCycle))
      assert(result.finalByteCycle.exists(_ < result.candidateReleaseCycle))
      assert(result.completionCycle > result.rawReleaseCycle)
      assert(result.completionCycle > result.candidateReleaseCycle)
      assert(result.errors == 0)
    }
  }

  it should "commit exact candidate bytes before stalled release and completion" in {
    test(new Binary32OddLatticeBlockScheduledSerializerAddressed(64)) { dut =>
      val candidates = Vector.tabulate(8)(index => Candidate(index))
      val tag = Tag(32, 6, candidates.size, lastBlock = true)
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        Vector.fill(candidates.size)(BigInt(0)),
        candidates)
      val expected = Vector(1, candidates.size, 3) ++
        le(Scale, 2) ++ le(Base, 8) ++ packCodes(candidates, 3)
      assert(result.bytes == expected)
      assert(result.frameEnds ==
        Vector.fill(expected.size - 1)(false) :+ true)
      assert(result.rawPositions.isEmpty)
      assert(result.candidatePositions ==
        Vector.range(0, candidates.size) ++ Vector.range(0, candidates.size))
      assert(result.status == StreamStatus.Success.litValue)
      assert(result.serialized && result.committedBytes == expected.size)
      assert(result.rawReleased && result.candidateReleased)
      assert(result.finalByteCycle.exists(_ < result.rawReleaseCycle))
      assert(result.finalByteCycle.exists(_ < result.candidateReleaseCycle))
      assert(result.completionCycle > result.candidateReleaseCycle)
      assert(result.errors == 0)
    }
  }

  it should "release both owners after a quiescent addressed-read failure" in {
    test(new Binary32OddLatticeBlockScheduledSerializerAddressed(64)) { dut =>
      val tag = Tag(33, 7, 3, lastBlock = true)
      val result = run(
        dut,
        tag,
        Binary32OddLatticeBlockFormat.RawMode,
        Vector(BigInt(1), BigInt(2), BigInt(3)),
        corruptFirstRawResponse = true)
      assert(result.bytes == Vector(0, 3))
      assert(result.frameEnds.forall(!_))
      assert(result.rawPositions == Vector(0))
      assert(result.candidatePositions.isEmpty)
      assert(result.finalByteCycle.isEmpty)
      assert(result.failureResponseCycle.exists(_ < result.rawReleaseCycle))
      assert(result.failureResponseCycle.exists(_ < result.candidateReleaseCycle))
      assert(result.status == StreamStatus.ProtocolViolation.litValue)
      assert(!result.serialized && result.committedBytes == 0)
      assert(result.rawReleased && result.candidateReleased)
      assert(result.completionCycle > result.candidateReleaseCycle)
      assert(result.errors == 1)
    }
  }
}
