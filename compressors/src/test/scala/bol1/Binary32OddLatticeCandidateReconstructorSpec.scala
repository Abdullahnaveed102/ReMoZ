/*
 * ReMoZ | bol1 | Binary32OddLatticeCandidateReconstructorSpec
 *
 * - Reconstruct mixed numeric and exact-bypass blocks atomically under stalls.
 * - Match randomized BigInt proof-like candidates and a mixed full block.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/**
  * The expected numeric words are computed with an unbounded-integer dyadic
  * oracle.  Host Float/Double arithmetic is never used to establish inverse
  * correctness or rounding behavior.
  */
class Binary32OddLatticeCandidateReconstructorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeCandidateReconstructor"

  private final case class Candidate(
      code: BigInt,
      bypassBits: BigInt = 0,
      bypass: Boolean = false,
      nSamples: Int = 1,
      start: Boolean = false,
      end: Boolean = false
  )

  private final case class Decision(
      available: Boolean,
      status: BigInt,
      frameId: Int,
      blockIndex: Long,
      itemCount: Long,
      lastBlock: Boolean
  )

  private final case class Output(
      bits: BigInt,
      nSamples: Int,
      start: Boolean,
      end: Boolean
  )

  private final case class TransactionResult(
      decision: Decision,
      outputs: Vector[Output]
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

  /** Exact signed-64 dyadic to binary32 RNE oracle. */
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
        RneResult(
          sign | exponent | (significand - (BigInt(1) << 23)),
          2
        )
      }
    }
  }

  private def initialize(
      dut: Binary32OddLatticeCandidateReconstructor
  ): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.candidate.valid.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.reconstructed.ready.poke(false.B)
  }

  private def snapshotDecision(
      dut: Binary32OddLatticeCandidateReconstructor
  ): Decision = Decision(
    dut.io.decision.bits.reconstructedAvailable.peek().litToBoolean,
    dut.io.decision.bits.reconstructionStatus.peek().litValue,
    dut.io.decision.bits.tag.frameId.peek().litValue.toInt,
    dut.io.decision.bits.tag.blockIndex.peek().litValue.toLong,
    dut.io.decision.bits.tag.itemCount.peek().litValue.toLong,
    dut.io.decision.bits.tag.lastBlock.peek().litToBoolean
  )

  private def snapshotOutput(
      dut: Binary32OddLatticeCandidateReconstructor
  ): Output = Output(
    dut.io.reconstructed.bits.samples(0).peek().litValue,
    dut.io.reconstructed.bits.nSamples.peek().litValue.toInt,
    dut.io.reconstructed.bits.frameStart.peek().litToBoolean,
    dut.io.reconstructed.bits.frameEnd.peek().litToBoolean
  )

  private def offerDescriptor(
      dut: Binary32OddLatticeCandidateReconstructor,
      frameId: Int,
      blockIndex: Long,
      itemCount: Long,
      lastBlock: Boolean,
      available: Boolean,
      sourceStatus: StreamStatus.Type,
      scale: Int,
      base: BigInt,
      step: BigInt
  ): Unit = {
    var wait = 0
    while (!dut.io.descriptor.ready.peek().litToBoolean && wait < 16) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 16, "reconstructor did not return to descriptor state")

    dut.io.descriptor.bits.tag.frameId.poke(frameId.U)
    dut.io.descriptor.bits.tag.blockIndex.poke(blockIndex.U)
    dut.io.descriptor.bits.tag.itemCount.poke(itemCount.U)
    dut.io.descriptor.bits.tag.lastBlock.poke(lastBlock.B)
    dut.io.descriptor.bits.candidateAvailable.poke(available.B)
    dut.io.descriptor.bits.selectionStatus.poke(sourceStatus)
    dut.io.descriptor.bits.scale.poke(scale.S(9.W))
    dut.io.descriptor.bits.base.poke(base.S(64.W))
    dut.io.descriptor.bits.step.poke(step.U(64.W))
    dut.io.descriptor.valid.poke(true.B)
    dut.io.descriptor.ready.expect(true.B)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)

    // A descriptor always reserves the service; retirement cannot turn over
    // to another descriptor on the same edge.
    dut.io.descriptor.ready.expect(false.B)
  }

  private def offerCandidate(
      dut: Binary32OddLatticeCandidateReconstructor,
      candidate: Candidate,
      mustNotDecideYet: Boolean
  ): Unit = {
    dut.io.candidate.bits.code.poke(candidate.code.U(64.W))
    dut.io.candidate.bits.bypassBits.poke(candidate.bypassBits.U(32.W))
    dut.io.candidate.bits.bypass.poke(candidate.bypass.B)
    dut.io.candidate.bits.nSamples.poke(candidate.nSamples.U)
    dut.io.candidate.bits.frameStart.poke(candidate.start.B)
    dut.io.candidate.bits.frameEnd.poke(candidate.end.B)
    dut.io.candidate.valid.poke(true.B)

    var wait = 0
    while (!dut.io.candidate.ready.peek().litToBoolean && wait < 128) {
      dut.io.reconstructed.valid.expect(false.B)
      if (mustNotDecideYet) dut.io.decision.valid.expect(false.B)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 128, "reconstructor stopped accepting its candidate")
    dut.clock.step()
    dut.io.candidate.valid.poke(false.B)
    dut.io.reconstructed.valid.expect(false.B)
    if (mustNotDecideYet) dut.io.decision.valid.expect(false.B)
  }

  private def runTransaction(
      dut: Binary32OddLatticeCandidateReconstructor,
      candidates: Vector[Candidate],
      scale: Int,
      base: BigInt,
      step: BigInt,
      frameId: Int = 7,
      blockIndex: Long = 0,
      lastBlock: Boolean = true,
      itemCountOverride: Option[Long] = None,
      available: Boolean = true,
      sourceStatus: StreamStatus.Type = StreamStatus.Success,
      sendCandidates: Boolean = true,
      transform: (Int, Candidate) => Candidate = (_, candidate) => candidate,
      decisionStall: Int = 2,
      outputStall: Int = 1
  ): TransactionResult = {
    val itemCount = itemCountOverride.getOrElse(candidates.size.toLong)
    offerDescriptor(
      dut, frameId, blockIndex, itemCount, lastBlock,
      available, sourceStatus, scale, base, step
    )

    if (sendCandidates) {
      candidates.zipWithIndex.foreach { case (candidate, index) =>
        val marked = candidate.copy(
          start = index == 0 && blockIndex == 0,
          end = index == candidates.size - 1 && lastBlock
        )
        offerCandidate(
          dut,
          transform(index, marked),
          mustNotDecideYet = index != candidates.size - 1
        )
      }
    }

    var wait = 0
    val timeout = math.max(256, candidates.size * 96 + 128)
    while (!dut.io.decision.valid.peek().litToBoolean && wait < timeout) {
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
      wait += 1
    }
    assert(wait < timeout, "reconstructor did not produce a decision")

    val heldDecision = snapshotDecision(dut)
    for (_ <- 0 until decisionStall) {
      dut.io.decision.valid.expect(true.B)
      assert(snapshotDecision(dut) == heldDecision,
        "decision changed while backpressured")
      dut.io.reconstructed.valid.expect(false.B)
      dut.io.descriptor.ready.expect(false.B)
      dut.clock.step()
    }

    dut.io.decision.ready.poke(true.B)
    dut.io.descriptor.ready.expect(false.B)
    dut.clock.step()
    dut.io.decision.ready.poke(false.B)

    val outputs = Vector.newBuilder[Output]
    if (heldDecision.available) {
      for (_ <- 0 until itemCount.toInt) {
        var outputWait = 0
        while (!dut.io.reconstructed.valid.peek().litToBoolean &&
            outputWait < 16) {
          dut.io.descriptor.ready.expect(false.B)
          dut.clock.step()
          outputWait += 1
        }
        assert(outputWait < 16, "reconstructed replay stopped early")
        val heldOutput = snapshotOutput(dut)
        for (_ <- 0 until outputStall) {
          dut.io.reconstructed.valid.expect(true.B)
          assert(snapshotOutput(dut) == heldOutput,
            "reconstructed sample changed while backpressured")
          dut.io.descriptor.ready.expect(false.B)
          dut.clock.step()
        }
        outputs += heldOutput
        dut.io.reconstructed.ready.poke(true.B)
        dut.clock.step()
        dut.io.reconstructed.ready.poke(false.B)
      }
    }

    dut.io.reconstructed.valid.expect(false.B)
    dut.io.descriptor.ready.expect(true.B)
    TransactionResult(heldDecision, outputs.result())
  }

  private def expectedWords(
      candidates: Vector[Candidate],
      scale: Int,
      base: BigInt,
      step: BigInt
  ): Vector[BigInt] = candidates.map { candidate =>
    if (candidate.bypass) candidate.bypassBits
    else {
      val product = candidate.code * step
      require(product <= (BigInt(1) << 63) - 1)
      val coefficient = base + product
      val converted = rne(coefficient, scale)
      require(converted.classification == 2)
      converted.bits
    }
  }

  private def verifySuccess(
      result: TransactionResult,
      expected: Vector[BigInt],
      frameId: Int,
      blockIndex: Long,
      lastBlock: Boolean
  ): Unit = {
    assert(result.decision.available)
    assert(result.decision.status == StreamStatus.Success.litValue)
    assert(result.decision.frameId == frameId)
    assert(result.decision.blockIndex == blockIndex)
    assert(result.decision.itemCount == expected.size)
    assert(result.decision.lastBlock == lastBlock)
    assert(result.outputs.map(_.bits) == expected)
    result.outputs.zipWithIndex.foreach { case (output, index) =>
      assert(output.nSamples == 1)
      assert(output.start == (index == 0 && blockIndex == 0))
      assert(output.end == (index == expected.size - 1 && lastBlock))
    }
  }

  private def verifyRejected(
      result: TransactionResult,
      status: StreamStatus.Type
  ): Unit = {
    assert(!result.decision.available)
    assert(result.decision.status == status.litValue)
    assert(result.outputs.isEmpty)
  }

  it should "reconstruct mixed numeric and exact-bypass blocks atomically under stalls" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val candidates = Vector(
          Candidate(0), Candidate(1),
          Candidate(0, hex("7fc12345"), bypass = true),
          Candidate(3), Candidate(0, hex("80000000"), bypass = true)
        )
        val result = runTransaction(
          dut, candidates, scale = 0, base = -5, step = 3,
          frameId = 11, decisionStall = 5, outputStall = 3
        )
        verifySuccess(
          result, expectedWords(candidates, 0, -5, 3),
          frameId = 11, blockIndex = 0, lastBlock = true
        )
    }
  }

  it should "match randomized BigInt proof-like candidates and a mixed full block" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val random = new Random(0x5245434f4eL)
        for (block <- 0 until 12) {
          val count = 1 + random.nextInt(12)
          val scale = -20 + random.nextInt(21)
          val base = BigInt(random.nextInt(2000001) - 1000000)
          val step = BigInt(2 * random.nextInt(31) + 1)
          val candidates = Vector.fill(count) {
            Candidate(BigInt(random.nextInt(2001)))
          }
          val blockIndex = (block % 4).toLong
          val lastBlock = block % 3 != 0
          val frameId = 30 + block
          val result = runTransaction(
            dut, candidates, scale, base, step,
            frameId, blockIndex, lastBlock,
            decisionStall = block % 4, outputStall = block % 3
          )
          verifySuccess(
            result, expectedWords(candidates, scale, base, step),
            frameId, blockIndex, lastBlock
          )
        }

        val full = Vector.tabulate(64) { index =>
          if (index % 13 == 0)
            Candidate(0, hex("00000001"), bypass = true)
          else if (index % 17 == 0)
            Candidate(0, hex("ff800000"), bypass = true)
          else Candidate(BigInt(index * 7))
        }
        val fullResult = runTransaction(
          dut, full, scale = -8, base = -4096, step = 9,
          frameId = 50, decisionStall = 1, outputStall = 0
        )
        verifySuccess(
          fullResult, expectedWords(full, -8, -4096, 9),
          frameId = 50, blockIndex = 0, lastBlock = true
        )
    }
  }

  it should "reject unavailable or inconsistent descriptors without consuming candidate input" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)

        dut.io.candidate.valid.poke(true.B)
        dut.io.candidate.bits.code.poke(0.U)
        dut.io.candidate.bits.bypassBits.poke(0.U)
        dut.io.candidate.bits.bypass.poke(false.B)
        dut.io.candidate.bits.nSamples.poke(1.U)
        dut.io.candidate.bits.frameStart.poke(true.B)
        dut.io.candidate.bits.frameEnd.poke(true.B)

        val upstream = runTransaction(
          dut, Vector.empty, 0, 0, 0,
          frameId = 60, itemCountOverride = Some(3),
          available = false,
          sourceStatus = StreamStatus.CapacityExceeded,
          sendCandidates = false
        )
        verifyRejected(upstream, StreamStatus.CapacityExceeded)
        dut.io.candidate.ready.expect(false.B)

        val inconsistent = runTransaction(
          dut, Vector.empty, 0, 0, 0,
          frameId = 61, itemCountOverride = Some(3),
          available = false, sourceStatus = StreamStatus.Success,
          sendCandidates = false
        )
        verifyRejected(inconsistent, StreamStatus.InternalError)
        dut.io.candidate.ready.expect(false.B)

        val oversized = runTransaction(
          dut, Vector.empty, 0, 0, 1,
          frameId = 62, itemCountOverride = Some(65),
          sendCandidates = false
        )
        verifyRejected(oversized, StreamStatus.UnsupportedConfig)
        dut.io.candidate.ready.expect(false.B)

        val unsupportedScale = runTransaction(
          dut, Vector.empty, 128, 0, 1,
          frameId = 64, itemCountOverride = Some(2),
          sendCandidates = false
        )
        verifyRejected(unsupportedScale, StreamStatus.UnsupportedConfig)
        dut.io.candidate.ready.expect(false.B)
        dut.io.candidate.valid.poke(false.B)

        val recoveryCandidates = Vector(Candidate(0), Candidate(1))
        val recovery = runTransaction(
          dut, recoveryCandidates, 0, 1, 3, frameId = 63
        )
        verifySuccess(
          recovery, expectedWords(recoveryCandidates, 0, 1, 3),
          frameId = 63, blockIndex = 0, lastBlock = true
        )
    }
  }

  it should "drain malformed candidate fields, expose no partial block, and recover" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val clean = Vector(Candidate(0), Candidate(1), Candidate(2))

        val bypassCode = runTransaction(
          dut, clean, 0, 1, 2, frameId = 70,
          transform = (index, candidate) =>
            if (index == 1)
              candidate.copy(code = 1, bypassBits = hex("7fc00001"),
                bypass = true)
            else candidate
        )
        verifyRejected(bypassCode, StreamStatus.MalformedStream)

        val finiteBypass = runTransaction(
          dut, clean, 0, 1, 2, frameId = 71,
          transform = (index, candidate) =>
            if (index == 1)
              candidate.copy(code = 0, bypassBits = hex("3f800000"),
                bypass = true)
            else candidate
        )
        verifyRejected(finiteBypass, StreamStatus.MalformedStream)

        val numericSideBits = runTransaction(
          dut, clean, 0, 1, 2, frameId = 72,
          transform = (index, candidate) =>
            if (index == 2) candidate.copy(bypassBits = 1)
            else candidate
        )
        verifyRejected(numericSideBits, StreamStatus.MalformedStream)

        val recovered = runTransaction(
          dut, clean, 0, -2, 5, frameId = 73,
          decisionStall = 3, outputStall = 2
        )
        verifySuccess(
          recovered, expectedWords(clean, 0, -2, 5),
          frameId = 73, blockIndex = 0, lastBlock = true
        )
    }
  }

  it should "require canonical all-bypass metadata and a positive odd numeric step" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val allBypass = Vector(
          Candidate(0, hex("00000000"), bypass = true),
          Candidate(0, hex("80000001"), bypass = true),
          Candidate(0, hex("7f800000"), bypass = true),
          Candidate(0, hex("ffc01234"), bypass = true)
        )
        val exact = runTransaction(
          dut, allBypass, scale = 0, base = 0, step = 1,
          frameId = 80
        )
        verifySuccess(
          exact, allBypass.map(_.bypassBits),
          frameId = 80, blockIndex = 0, lastBlock = true
        )

        val nonCanonicalBypass = runTransaction(
          dut, allBypass, scale = 1, base = 0, step = 1,
          frameId = 81
        )
        verifyRejected(nonCanonicalBypass, StreamStatus.MalformedStream)

        val numeric = Vector(
          Candidate(0, hex("7fc00000"), bypass = true),
          Candidate(0), Candidate(1)
        )
        val unsupported = runTransaction(
          dut, numeric, scale = 0, base = 1, step = 0,
          frameId = 82
        )
        verifyRejected(unsupported, StreamStatus.MalformedStream)

        val evenStep = runTransaction(
          dut, numeric, scale = 0, base = 1, step = 2,
          frameId = 83
        )
        verifyRejected(evenStep, StreamStatus.MalformedStream)
    }
  }

  it should "enforce every marker and let protocol errors outrank a drained arithmetic failure" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)
        val candidates = Vector(Candidate(0), Candidate(1), Candidate(2))

        val badCount = runTransaction(
          dut, candidates, 0, 1, 2, frameId = 90,
          transform = (index, candidate) =>
            if (index == 1) candidate.copy(nSamples = 0) else candidate
        )
        verifyRejected(badCount, StreamStatus.ProtocolViolation)

        val badMarkers = runTransaction(
          dut, candidates, 0, 1, 2, frameId = 91,
          transform = (index, candidate) =>
            if (index == 0) candidate.copy(start = false)
            else if (index == 2) candidate.copy(end = false)
            else candidate
        )
        verifyRejected(badMarkers, StreamStatus.ProtocolViolation)

        // Step zero fails at position zero. The reconstructor still drains
        // positions one and two, where a wrong final marker must win.
        val precedence = runTransaction(
          dut, candidates, 0, 1, 0, frameId = 92,
          transform = (index, candidate) =>
            if (index == 2) candidate.copy(end = false) else candidate
        )
        verifyRejected(precedence, StreamStatus.ProtocolViolation)
    }
  }

  it should "contain product overflow and non-normal RNE failures after partial writes" in {
    test(new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64)) {
      dut =>
        initialize(dut)

        val productOverflow = runTransaction(
          dut, Vector(Candidate(BigInt(1) << 63), Candidate(0)),
          scale = 0, base = 0, step = 1, frameId = 100
        )
        verifyRejected(productOverflow, StreamStatus.ArithmeticOverflow)

        val sumOverflow = runTransaction(
          dut, Vector(Candidate(0), Candidate(1), Candidate(0)),
          scale = 0, base = (BigInt(1) << 63) - 1,
          step = 1, frameId = 101
        )
        verifyRejected(sumOverflow, StreamStatus.ArithmeticOverflow)

        // The first word is successfully buffered. The second produces a
        // subnormal and must reject the entire block without output leakage.
        val nonNormal = runTransaction(
          dut, Vector(Candidate(BigInt(1) << 23), Candidate(1), Candidate(2)),
          scale = -149, base = 0, step = 1, frameId = 102
        )
        verifyRejected(nonNormal, StreamStatus.MalformedStream)

        val infinity = runTransaction(
          dut, Vector(Candidate(0)), scale = 127,
          base = (BigInt(1) << 63) - 1, step = 1, frameId = 103
        )
        verifyRejected(infinity, StreamStatus.MalformedStream)

        val recoveryCandidates = Vector(Candidate(0), Candidate(2))
        val recovery = runTransaction(
          dut, recoveryCandidates, scale = -4,
          base = 32, step = 7, frameId = 104
        )
        verifySuccess(
          recovery, expectedWords(recoveryCandidates, -4, 32, 7),
          frameId = 104, blockIndex = 0, lastBlock = true
        )
    }
  }
}
