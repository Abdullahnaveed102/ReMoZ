/*
 * ReMoZ | bol1 | Binary32OddLatticeProofBlockSpec
 *
 * - Prove signed lossy blocks and hold every external interface under stalls.
 * - Establish the minimum after leading bypass and copy all bypass forms exactly.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * Integration tests deliberately use an unbounded-integer binary32 oracle.
  * JVM Float/Double arithmetic is not used to decide rounding or proof truth.
  */
class Binary32OddLatticeProofBlockSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeProofBlock"

  private val Mask32 = (BigInt(1) << 32) - 1

  private final case class Entry(
      scaled: BigInt,
      bypassBits: BigInt = 0,
      bypass: Boolean = false,
      rawBits: BigInt = 0
  )

  private final case class BeatDrive(
      scaled: BigInt,
      bypassBits: BigInt,
      bypass: Boolean,
      start: Boolean,
      end: Boolean,
      nSamples: Int = 1
  )

  private final case class RawReply(
      frameId: Int,
      blockIndex: Long,
      itemCount: Long,
      lastBlock: Boolean,
      position: Int,
      storedBits: BigInt
  )

  private final case class Candidate(
      code: BigInt,
      bypassBits: BigInt,
      bypass: Boolean,
      start: Boolean,
      end: Boolean
  )

  private final case class Decision(
      available: Boolean,
      status: BigInt,
      scale: BigInt,
      base: BigInt,
      step: BigInt
  )

  private final case class TransactionResult(
      decision: Decision,
      candidates: Vector[Candidate],
      rawRequestCount: Int
  )

  private final case class RneResult(bits: BigInt, classification: Int)

  private def hex(value: String): BigInt = BigInt(value, 16)

  private def roundRightRne(value: BigInt, discardBits: Int): BigInt = {
    if (discardBits <= 0) value << -discardBits
    else {
      val quotient = value >> discardBits
      val remainder = value - (quotient << discardBits)
      val halfway = BigInt(1) << (discardBits - 1)
      if (remainder > halfway ||
          (remainder == halfway && quotient.testBit(0))) quotient + 1
      else quotient
    }
  }

  /** Exact signed-64 dyadic to binary32 round-to-nearest, ties-to-even. */
  private def rne(coefficient: BigInt, scale: Int): RneResult = {
    require(coefficient >= -(BigInt(1) << 63))
    require(coefficient <= (BigInt(1) << 63) - 1)
    if (coefficient == 0) return RneResult(0, 0)

    val sign = if (coefficient < 0) BigInt(1) << 31 else BigInt(0)
    val magnitude = coefficient.abs
    var topExponent = magnitude.bitLength - 1 + scale
    if (topExponent < -126) {
      val units = roundRightRne(magnitude, -(scale + 149))
      if (units == 0) RneResult(sign, 0)
      else if (units < (BigInt(1) << 23)) RneResult(sign | units, 1)
      else RneResult(sign | (BigInt(1) << 23), 2)
    } else {
      var significand = roundRightRne(magnitude, magnitude.bitLength - 24)
      if (significand == (BigInt(1) << 24)) {
        significand >>= 1
        topExponent += 1
      }
      if (topExponent > 127)
        RneResult(sign | hex("7f800000"), 3)
      else {
        val exponent = BigInt(topExponent + 127) << 23
        RneResult(sign | exponent | (significand - (BigInt(1) << 23)), 2)
      }
    }
  }

  private def exponent(word: BigInt): Int =
    ((word & Mask32) >> 23).toInt & 0xff

  private def fraction(word: BigInt): BigInt = word & hex("7fffff")

  private def finiteNormal(word: BigInt): Boolean = {
    val exp = exponent(word)
    exp != 0 && exp != 255
  }

  /** Magnitude in exact universal binary32 units of 2^-149. */
  private def magnitudeUnits(word: BigInt): BigInt = {
    val exp = exponent(word)
    val frac = fraction(word)
    if (exp == 0) frac
    else ((BigInt(1) << 23) | frac) << (exp - 1)
  }

  private def signedUnits(word: BigInt): BigInt = {
    val magnitude = magnitudeUnits(word)
    if ((word & (BigInt(1) << 31)) != 0) -magnitude else magnitude
  }

  private def exactProof(
      original: BigInt,
      reconstructed: BigInt,
      errorBound: BigInt
  ): Boolean = {
    require(finiteNormal(original) && finiteNormal(reconstructed))
    (signedUnits(original) - signedUnits(reconstructed)).abs <=
      magnitudeUnits(errorBound)
  }

  /** Returns canonical odd coefficient and binary exponent for positive E. */
  private def decodeBound(errorBound: BigInt): (BigInt, Int) = {
    val exp = exponent(errorBound)
    require((errorBound & (BigInt(1) << 31)) == 0)
    require(exp != 255 && (errorBound & hex("7fffffff")) != 0)
    var coefficient =
      if (exp == 0) fraction(errorBound)
      else (BigInt(1) << 23) | fraction(errorBound)
    var binaryExponent = if (exp == 0) -149 else exp - 127 - 23
    val trailing = coefficient.bigInteger.getLowestSetBit
    coefficient >>= trailing
    binaryExponent += trailing
    (coefficient, binaryExponent)
  }

  private def radiusAndStep(errorBound: BigInt, scale: Int): (BigInt, BigInt) = {
    val (coefficient, qE) = decodeBound(errorBound)
    val difference = qE - scale
    val radius =
      if (difference >= 0) coefficient << difference
      else if (-difference >= 24) BigInt(0)
      else coefficient >> -difference
    require(radius >= 0 && radius < (BigInt(1) << 63))
    (radius, 2 * radius + 1)
  }

  private def numeric(value: BigInt, scale: Int): Entry = {
    val encoded = rne(value, scale)
    require(encoded.classification == 2,
      s"numeric test entry is not finite-normal: $value * 2^$scale")
    Entry(value, rawBits = encoded.bits)
  }

  private def bypass(bits: String): Entry =
    Entry(0, bypassBits = hex(bits), bypass = true)

  private def expectedCandidate(
      entries: Vector[Entry],
      errorBound: BigInt,
      scale: Int,
      blockIndex: Long,
      lastBlock: Boolean
  ): (BigInt, BigInt, Vector[Candidate]) = {
    val numericValues = entries.filterNot(_.bypass).map(_.scaled)
    val base = if (numericValues.isEmpty) BigInt(0) else numericValues.min
    val (radius, step) = radiusAndStep(errorBound, scale)
    val result = entries.zipWithIndex.map { case (entry, index) =>
      if (entry.bypass)
        Candidate(0, entry.bypassBits, bypass = true,
          start = index == 0 && blockIndex == 0,
          end = index == entries.size - 1 && lastBlock)
      else {
        val delta = entry.scaled - base
        val quotient = delta / step
        val remainder = delta % step
        val code = quotient + (if (remainder > radius) 1 else 0)
        val reconstructed = base + code * step
        val encoded = rne(reconstructed, scale)
        require(encoded.classification == 2)
        require(exactProof(entry.rawBits, encoded.bits, errorBound),
          s"test model generated an unproved position $index")
        Candidate(code, 0, bypass = false,
          start = index == 0 && blockIndex == 0,
          end = index == entries.size - 1 && lastBlock)
      }
    }
    (base, step, result)
  }

  private def signed(raw: BigInt, width: Int): BigInt =
    // chiseltest currently returns an already-signed BigInt for SInt peeks;
    // retain the explicit two's-complement branch for backend portability.
    if (raw < 0) raw
    else if (raw.testBit(width - 1)) raw - (BigInt(1) << width)
    else raw

  private def initialize(dut: Binary32OddLatticeProofBlock): Unit = {
    dut.io.command.valid.poke(false.B)
    dut.io.scaledIn.valid.poke(false.B)
    dut.io.rawRead.ready.poke(false.B)
    dut.io.rawResponse.valid.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.candidate.ready.poke(false.B)
  }

  private def snapshotDecision(
      dut: Binary32OddLatticeProofBlock
  ): Decision = Decision(
    dut.io.decision.bits.candidateAvailable.peek().litToBoolean,
    dut.io.decision.bits.selectionStatus.peek().litValue,
    signed(dut.io.decision.bits.scale.peek().litValue, 9),
    signed(dut.io.decision.bits.base.peek().litValue, 64),
    dut.io.decision.bits.step.peek().litValue
  )

  private def snapshotCandidate(
      dut: Binary32OddLatticeProofBlock
  ): Candidate = Candidate(
    dut.io.candidate.bits.code.peek().litValue,
    dut.io.candidate.bits.bypassBits.peek().litValue,
    dut.io.candidate.bits.bypass.peek().litToBoolean,
    dut.io.candidate.bits.frameStart.peek().litToBoolean,
    dut.io.candidate.bits.frameEnd.peek().litToBoolean
  )

  private def offerCommand(
      dut: Binary32OddLatticeProofBlock,
      frameId: Int,
      blockIndex: Long,
      itemCount: Long,
      lastBlock: Boolean,
      sourceAvailable: Boolean,
      sourceStatus: StreamStatus.Type,
      scale: Int,
      errorBound: BigInt
  ): Unit = {
    var wait = 0
    while (!dut.io.command.ready.peek().litToBoolean && wait < 32) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 32, "proof block did not return to command state")
    dut.io.command.bits.scaleDecision.tag.frameId.poke(frameId.U)
    dut.io.command.bits.scaleDecision.tag.blockIndex.poke(blockIndex.U)
    dut.io.command.bits.scaleDecision.tag.itemCount.poke(itemCount.U)
    dut.io.command.bits.scaleDecision.tag.lastBlock.poke(lastBlock.B)
    dut.io.command.bits.scaleDecision.candidateAvailable.poke(sourceAvailable.B)
    dut.io.command.bits.scaleDecision.selectionStatus.poke(sourceStatus)
    dut.io.command.bits.scaleDecision.scale.poke(scale.S(9.W))
    dut.io.command.bits.errorBoundBits.poke(errorBound.U(32.W))
    dut.io.command.valid.poke(true.B)
    dut.io.command.ready.expect(true.B)
    dut.clock.step()
    dut.io.command.valid.poke(false.B)
    // No same-edge turnover: accepting a command always reserves the block.
    dut.io.command.ready.expect(false.B)
  }

  private def offerBeat(
      dut: Binary32OddLatticeProofBlock,
      beat: BeatDrive,
      mustNotDecideYet: Boolean
  ): Unit = {
    dut.io.scaledIn.bits.scaledValue.poke(beat.scaled.S(64.W))
    dut.io.scaledIn.bits.bypassBits.poke(beat.bypassBits.U(32.W))
    dut.io.scaledIn.bits.bypass.poke(beat.bypass.B)
    dut.io.scaledIn.bits.nSamples.poke(beat.nSamples.U)
    dut.io.scaledIn.bits.frameStart.poke(beat.start.B)
    dut.io.scaledIn.bits.frameEnd.poke(beat.end.B)
    dut.io.scaledIn.valid.poke(true.B)
    var wait = 0
    while (!dut.io.scaledIn.ready.peek().litToBoolean && wait < 32) {
      dut.io.candidate.valid.expect(false.B)
      if (mustNotDecideYet) dut.io.decision.valid.expect(false.B)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 32, "proof block did not accept the scaled beat")
    dut.clock.step()
    dut.io.scaledIn.valid.poke(false.B)
    dut.io.candidate.valid.expect(false.B)
    if (mustNotDecideYet) dut.io.decision.valid.expect(false.B)
  }

  private def runTransaction(
      dut: Binary32OddLatticeProofBlock,
      entries: Vector[Entry],
      errorBound: BigInt,
      scale: Int = 0,
      frameId: Int = 7,
      blockIndex: Long = 0,
      lastBlock: Boolean = true,
      itemCountOverride: Option[Long] = None,
      sourceAvailable: Boolean = true,
      sourceStatus: StreamStatus.Type = StreamStatus.Success,
      sendBeats: Boolean = true,
      beatTransform: (Int, BeatDrive) => BeatDrive = (_, beat) => beat,
      rawTransform: (Int, RawReply) => RawReply = (_, reply) => reply,
      stallFirstRawRequest: Boolean = false,
      rawResponseDelay: Int = 0,
      decisionStall: Int = 2,
      candidateStall: Int = 1
  ): TransactionResult = {
    val itemCount = itemCountOverride.getOrElse(entries.size.toLong)
    offerCommand(dut, frameId, blockIndex, itemCount, lastBlock,
      sourceAvailable, sourceStatus, scale, errorBound)

    if (sendBeats) entries.zipWithIndex.foreach { case (entry, index) =>
      val normal = BeatDrive(
        entry.scaled, entry.bypassBits, entry.bypass,
        start = index == 0 && blockIndex == 0,
        end = index == entries.size - 1 && lastBlock
      )
      offerBeat(dut, beatTransform(index, normal),
        mustNotDecideYet = index != entries.size - 1)
    }

    var pending: Option[(RawReply, Int)] = None
    var rawRequests = 0
    var rawStallsRemaining = if (stallFirstRawRequest) 3 else 0
    var cycles = 0
    val timeout = math.max(2000, entries.size * 160 + 1000)

    while (!dut.io.decision.valid.peek().litToBoolean && cycles < timeout) {
      dut.io.candidate.valid.expect(false.B)
      dut.io.command.ready.expect(false.B)
      dut.io.rawResponse.valid.poke(false.B)

      pending match {
        case None =>
          if (dut.io.rawRead.valid.peek().litToBoolean &&
              rawStallsRemaining > 0) {
            val heldFrame = dut.io.rawRead.bits.tag.frameId.peek().litValue
            val heldBlock = dut.io.rawRead.bits.tag.blockIndex.peek().litValue
            val heldCount = dut.io.rawRead.bits.tag.itemCount.peek().litValue
            val heldLast = dut.io.rawRead.bits.tag.lastBlock.peek().litToBoolean
            val heldPosition = dut.io.rawRead.bits.position.peek().litValue
            dut.io.rawRead.ready.poke(false.B)
            dut.clock.step()
            dut.io.rawRead.valid.expect(true.B)
            dut.io.rawRead.bits.tag.frameId.expect(heldFrame.U)
            dut.io.rawRead.bits.tag.blockIndex.expect(heldBlock.U)
            dut.io.rawRead.bits.tag.itemCount.expect(heldCount.U)
            dut.io.rawRead.bits.tag.lastBlock.expect(heldLast.B)
            dut.io.rawRead.bits.position.expect(heldPosition.U)
            rawStallsRemaining -= 1
          } else {
            dut.io.rawRead.ready.poke(true.B)
            if (dut.io.rawRead.valid.peek().litToBoolean) {
              val position = dut.io.rawRead.bits.position.peek().litValue.toInt
              val request = RawReply(
                dut.io.rawRead.bits.tag.frameId.peek().litValue.toInt,
                dut.io.rawRead.bits.tag.blockIndex.peek().litValue.toLong,
                dut.io.rawRead.bits.tag.itemCount.peek().litValue.toLong,
                dut.io.rawRead.bits.tag.lastBlock.peek().litToBoolean,
                position,
                entries(position).rawBits
              )
              pending = Some((rawTransform(rawRequests, request),
                rawResponseDelay))
              rawRequests += 1
            }
            dut.clock.step()
          }

        case Some((reply, delay)) =>
          dut.io.rawRead.ready.poke(false.B)
          if (delay > 0) {
            pending = Some((reply, delay - 1))
            dut.clock.step()
          } else {
            dut.io.rawResponse.bits.tag.frameId.poke(reply.frameId.U)
            dut.io.rawResponse.bits.tag.blockIndex.poke(reply.blockIndex.U)
            dut.io.rawResponse.bits.tag.itemCount.poke(reply.itemCount.U)
            dut.io.rawResponse.bits.tag.lastBlock.poke(reply.lastBlock.B)
            dut.io.rawResponse.bits.position.poke(reply.position.U)
            dut.io.rawResponse.bits.storedBits.poke(reply.storedBits.U(32.W))
            dut.io.rawResponse.valid.poke(true.B)
            val accepted = dut.io.rawResponse.ready.peek().litToBoolean
            dut.clock.step()
            if (accepted) pending = None
          }
      }
      cycles += 1
    }
    assert(cycles < timeout, "proof block did not produce a decision")
    dut.io.rawRead.ready.poke(false.B)
    dut.io.rawResponse.valid.poke(false.B)

    val firstDecision = snapshotDecision(dut)
    for (_ <- 0 until decisionStall) {
      dut.io.decision.valid.expect(true.B)
      assert(snapshotDecision(dut) == firstDecision,
        "decision changed while backpressured")
      dut.io.candidate.valid.expect(false.B)
      dut.io.command.ready.expect(false.B)
      dut.clock.step()
    }

    dut.io.decision.ready.poke(true.B)
    dut.io.command.ready.expect(false.B)
    dut.clock.step()
    dut.io.decision.ready.poke(false.B)

    val candidates = Vector.newBuilder[Candidate]
    if (firstDecision.available) {
      for (_ <- entries.indices) {
        var wait = 0
        while (!dut.io.candidate.valid.peek().litToBoolean && wait < 16) {
          dut.io.command.ready.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        assert(wait < 16, "proved candidate replay stopped early")
        val held = snapshotCandidate(dut)
        dut.io.candidate.bits.nSamples.expect(1.U)
        for (_ <- 0 until candidateStall) {
          dut.io.candidate.valid.expect(true.B)
          assert(snapshotCandidate(dut) == held,
            "candidate beat changed while backpressured")
          dut.io.command.ready.expect(false.B)
          dut.clock.step()
        }
        candidates += held
        dut.io.candidate.ready.poke(true.B)
        dut.clock.step()
        dut.io.candidate.ready.poke(false.B)
      }
    }

    dut.io.candidate.valid.expect(false.B)
    dut.io.command.ready.expect(true.B)
    TransactionResult(firstDecision, candidates.result(), rawRequests)
  }

  private def verifySuccessfulCandidate(
      result: TransactionResult,
      entries: Vector[Entry],
      errorBound: BigInt,
      scale: Int,
      blockIndex: Long = 0,
      lastBlock: Boolean = true
  ): Unit = {
    val (expectedBase, expectedStep, expectedBeats) =
      expectedCandidate(entries, errorBound, scale, blockIndex, lastBlock)
    assert(result.decision.available)
    assert(result.decision.status == StreamStatus.Success.litValue)
    val hasNumeric = entries.exists(!_.bypass)
    assert(result.decision.scale == (if (hasNumeric) scale else 0))
    assert(result.decision.base == expectedBase)
    assert(result.decision.step == (if (hasNumeric) expectedStep else 1))
    assert(result.candidates == expectedBeats)

    // External inverse oracle: the encoder intentionally does not instantiate
    // the redundant checked product. Reconstruct every code here and prove the
    // binary32 result exactly against the tagged parent-owned raw artifact.
    result.candidates.zip(entries).zipWithIndex.foreach {
      case ((candidate, entry), index) =>
        if (candidate.bypass) {
          assert(candidate.code == 0)
          assert(candidate.bypassBits == entry.bypassBits)
        } else {
          assert(candidate.bypassBits == 0)
          val coefficient = expectedBase + candidate.code * expectedStep
          assert(coefficient >= -(BigInt(1) << 63) &&
            coefficient <= (BigInt(1) << 63) - 1,
            s"inverse overflow at position $index")
          val reconstructed = rne(coefficient, scale)
          assert(reconstructed.classification == 2)
          assert(exactProof(entry.rawBits, reconstructed.bits, errorBound),
            s"external exact proof failed at position $index")
        }
      }
  }

  private def verifyRejected(
      result: TransactionResult,
      status: StreamStatus.Type
  ): Unit = {
    assert(!result.decision.available)
    assert(result.decision.status == status.litValue)
    assert(result.decision.scale == 0)
    assert(result.decision.base == 0)
    assert(result.decision.step == 0)
    assert(result.candidates.isEmpty)
  }

  it should "prove signed lossy blocks and hold every external interface under stalls" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val entries = Vector(-5, -4, -2, 1, 2, 4).map(v => numeric(v, 0))
      val result = runTransaction(
        dut, entries, errorBound = hex("3f800000"),
        stallFirstRawRequest = true, rawResponseDelay = 2,
        decisionStall = 4, candidateStall = 2
      )
      verifySuccessfulCandidate(result, entries, hex("3f800000"), 0)
      assert(result.rawRequestCount == entries.size)
    }
  }

  it should "establish the minimum after leading bypass and copy all bypass forms exactly" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val mixed = Vector(
        bypass("00000000"),
        bypass("7fc12345"),
        numeric(9, 0),
        numeric(-3, 0),
        bypass("ff800000"),
        numeric(4, 0)
      )
      val mixedResult = runTransaction(
        dut, mixed, hex("3f800000"), frameId = 9, blockIndex = 0)
      verifySuccessfulCandidate(mixedResult, mixed, hex("3f800000"), 0)
      assert(mixedResult.decision.base == -3,
        "leading bypass must not seed the numeric minimum")
      assert(mixedResult.rawRequestCount == 3)

      // All-bypass remains a successful, exact-copy candidate, but current
      // policy still requires E to be valid and radius derivable.
      val allBypass = Vector(
        bypass("00000000"), bypass("80000000"),
        bypass("00000001"), bypass("7f800000"), bypass("7fc00001")
      )
      val bypassResult = runTransaction(
        dut, allBypass, hex("00000001"), frameId = 10)
      verifySuccessfulCandidate(bypassResult, allBypass, hex("00000001"), 0)
      assert(bypassResult.decision.scale == 0)
      assert(bypassResult.decision.base == 0)
      assert(bypassResult.decision.step == 1)
      assert(bypassResult.rawRequestCount == 0)

      val invalidBound = runTransaction(
        dut, allBypass, errorBound = 0, frameId = 11)
      verifyRejected(invalidBound, StreamStatus.UnsupportedConfig)
      assert(invalidBound.rawRequestCount == 0)
    }
  }

  it should "drain invalid-bound and radius-capacity streams before rejecting with strict precedence" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val entries = Vector(numeric(1, 0), numeric(2, 0), numeric(3, 0))

      // The helper asserts no decision before the final beat, proving that an
      // invalid E does not abandon the already-commanded scaled stream.
      val invalidE = runTransaction(dut, entries, errorBound = 0, frameId = 20)
      verifyRejected(invalidE, StreamStatus.UnsupportedConfig)

      // Protocol violation outranks invalid E; invalid E outranks malformed
      // candidate fields once the complete block has been drained.
      val protocolFirst = runTransaction(
        dut, entries, errorBound = 0, frameId = 21,
        beatTransform = (index, beat) =>
          if (index == 1) beat.copy(nSamples = 0) else beat)
      verifyRejected(protocolFirst, StreamStatus.ProtocolViolation)

      val unsupportedFirst = runTransaction(
        dut, entries, errorBound = 0, frameId = 22,
        beatTransform = (index, beat) =>
          if (index == 1) beat.copy(bypassBits = 1) else beat)
      verifyRejected(unsupportedFirst, StreamStatus.UnsupportedConfig)

      val malformed = runTransaction(
        dut, entries, errorBound = hex("3f000000"), frameId = 24,
        beatTransform = (index, beat) =>
          if (index == 1) beat.copy(bypassBits = 1) else beat)
      verifyRejected(malformed, StreamStatus.MalformedStream)

      // E=1 with scale=-149 requires an unrepresentable UInt63 radius.
      val minimumNormal = Vector(Entry(
        BigInt(1) << 23, rawBits = hex("00800000")))
      val capacity = runTransaction(
        dut, minimumNormal, hex("3f800000"), scale = -149, frameId = 23)
      verifyRejected(capacity, StreamStatus.CapacityExceeded)
    }
  }

  it should "reject upstream outcomes without consuming data and canonicalize every candidate field" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val entry = Vector(numeric(1, 0))
      val upstream = runTransaction(
        dut, entry, hex("3f000000"), frameId = 30,
        sourceAvailable = false,
        sourceStatus = StreamStatus.CapacityExceeded,
        sendBeats = false)
      verifyRejected(upstream, StreamStatus.CapacityExceeded)
      dut.io.scaledIn.ready.expect(false.B)

      val inconsistent = runTransaction(
        dut, entry, hex("3f000000"), frameId = 31,
        sourceAvailable = false,
        sourceStatus = StreamStatus.Success,
        sendBeats = false)
      verifyRejected(inconsistent, StreamStatus.InternalError)

      val oversized = runTransaction(
        dut, Vector.empty, hex("3f000000"), frameId = 32,
        itemCountOverride = Some(65), sendBeats = false)
      verifyRejected(oversized, StreamStatus.UnsupportedConfig)
    }
  }

  it should "enforce raw provenance and source-image identity, then recover cleanly" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val entries = Vector(numeric(1, 0), numeric(2, 0))

      val wrongPosition = runTransaction(
        dut, entries, hex("3f000000"), frameId = 40,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(position = reply.position + 1) else reply)
      verifyRejected(wrongPosition, StreamStatus.ProtocolViolation)

      val wrongTag = runTransaction(
        dut, entries, hex("3f000000"), frameId = 44,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(frameId = reply.frameId + 1) else reply)
      verifyRejected(wrongTag, StreamStatus.ProtocolViolation)

      val wrongBlockIndex = runTransaction(
        dut, entries, hex("3f000000"), frameId = 45,
        rawTransform = (request, reply) =>
          if (request == 0)
            reply.copy(blockIndex = reply.blockIndex + 1) else reply)
      verifyRejected(wrongBlockIndex, StreamStatus.ProtocolViolation)

      val wrongItemCount = runTransaction(
        dut, entries, hex("3f000000"), frameId = 46,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(itemCount = reply.itemCount + 1) else reply)
      verifyRejected(wrongItemCount, StreamStatus.ProtocolViolation)

      val wrongLastBlock = runTransaction(
        dut, entries, hex("3f000000"), frameId = 47,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(lastBlock = !reply.lastBlock) else reply)
      verifyRejected(wrongLastBlock, StreamStatus.ProtocolViolation)
      val wrongIdentity = runTransaction(
        dut, entries, hex("3f000000"), frameId = 41,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(storedBits = hex("40400000")) else reply)
      verifyRejected(wrongIdentity, StreamStatus.InternalError)

      val nonNormalRaw = runTransaction(
        dut, entries, hex("3f000000"), frameId = 42,
        rawTransform = (request, reply) =>
          if (request == 0) reply.copy(storedBits = 0) else reply)
      verifyRejected(nonNormalRaw, StreamStatus.InternalError)

      val clean = runTransaction(
        dut, entries, hex("3f000000"), frameId = 43,
        stallFirstRawRequest = true, rawResponseDelay = 3)
      verifySuccessfulCandidate(clean, entries, hex("3f000000"), 0)
    }
  }

  it should "hide partial candidate memory after a late proof failure and overwrite it on recovery" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      // The first position is proved and written. At the second, integer
      // lattice error is one, but binary32 RNE magnifies it to two (> E=1).
      val lateFailure = Vector(
        numeric(1, 0),
        Entry((BigInt(1) << 24) + 2, rawBits = hex("4b800001"))
      )
      val failed = runTransaction(
        dut, lateFailure, hex("3f800000"), frameId = 50,
        candidateStall = 3)
      verifyRejected(failed, StreamStatus.ErrorBoundViolation)
      assert(failed.rawRequestCount == 2)

      // A differently shaped block must replay only newly written entries.
      val recovery = Vector(
        numeric(-8, 0), bypass("7fc0abcd"), numeric(-2, 0), numeric(4, 0)
      )
      val recovered = runTransaction(
        dut, recovery, hex("3f800000"), frameId = 51,
        decisionStall = 3, candidateStall = 2)
      verifySuccessfulCandidate(recovered, recovery, hex("3f800000"), 0)
    }
  }

  it should "match randomized exact blocks and a mixed maximum-capacity block" in {
    test(new Binary32OddLatticeProofBlock(maxBlockSize = 64)) { dut =>
      initialize(dut)
      val random = new Random(0x50424c4bL)
      for (block <- 0 until 10) {
        val count = 1 + random.nextInt(12)
        val scale = -10 + random.nextInt(11)
        val entries = Vector.fill(count) {
          var value = BigInt(0)
          var encoded = RneResult(0, 0)
          do {
            value = BigInt(random.nextInt(1 << 22) + 1) *
              (if (random.nextBoolean()) 1 else -1)
            encoded = rne(value, scale)
          } while (encoded.classification != 2)
          Entry(value, rawBits = encoded.bits)
        }
        // E is far below one scaled integer, so radius=0 and the candidate is
        // an exact lattice image while still traversing all proof stages.
        val result = runTransaction(
          dut, entries, hex("00000001"), scale = scale,
          frameId = 60 + block, blockIndex = block % 3,
          lastBlock = block % 2 == 0,
          stallFirstRawRequest = block % 2 == 0,
          rawResponseDelay = block % 3,
          decisionStall = block % 4,
          candidateStall = block % 3)
        verifySuccessfulCandidate(
          result, entries, hex("00000001"), scale,
          blockIndex = block % 3, lastBlock = block % 2 == 0)
      }

      val full = Vector.tabulate(64) { index =>
        if (index % 13 == 0) bypass("00000000")
        else if (index % 17 == 0) bypass("7fc00001")
        else {
          val value = BigInt(index) - 31
          numeric(if (value == 0) BigInt(1) else value, 0)
        }
      }
      val fullResult = runTransaction(
        dut, full, hex("00000001"), frameId = 90,
        decisionStall = 1, candidateStall = 0)
      verifySuccessfulCandidate(fullResult, full, hex("00000001"), 0)
      assert(fullResult.candidates.size == 64)
      assert(fullResult.rawRequestCount == full.count(!_.bypass))
    }
  }
}
