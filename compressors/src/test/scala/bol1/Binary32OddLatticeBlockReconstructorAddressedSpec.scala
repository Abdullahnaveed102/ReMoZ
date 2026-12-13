/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockReconstructorAddressedSpec
 *
 * - Retain and replay a raw block atomically under every backpressure boundary.
 * - Reconstruct a canonical numeric block with checked arithmetic and exact markers.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import modularhwcomp.formats.binary32oddlattice.Binary32OddLatticeBlockFormat
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * End-to-end ownership tests for the addressed inverse boundary.
  *
  * The driver deliberately models an independently stalled parsed-block store:
  * requests and responses handshake separately, every response is fully tagged,
  * and release may be withheld after reconstruction. This locks block atomicity
  * in addition to arithmetic correctness.
  */
class Binary32OddLatticeBlockReconstructorAddressedSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Binary32OddLatticeBlockReconstructorAddressed"

  private val MaxBlockSize = 64
  private val One = BigInt("3f800000", 16)
  private val Four = BigInt("40800000", 16)
  private val Seven = BigInt("40e00000", 16)
  private val Ten = BigInt("41200000", 16)
  private val Thirteen = BigInt("41500000", 16)
  private val Sixteen = BigInt("41800000", 16)
  private val QuietNaN = BigInt("7fc12345", 16)

  private final case class Tag(
      frameId: Int,
      blockIndex: Long,
      itemCount: Int,
      lastBlock: Boolean
  )

  private final case class Descriptor(
      tag: Tag,
      available: Boolean,
      status: StreamStatus.Type,
      mode: Int,
      scale: Int = 0,
      base: BigInt = 0,
      step: BigInt = 0,
      bitWidth: Int = 0,
      bypassCount: Int = 0,
      numericCount: Int = 0,
      byteCount: BigInt = 0
  )

  private final case class Response(
      rawBits: BigInt = 0,
      code: BigInt = 0,
      bypassBits: BigInt = 0,
      bypass: Boolean = false,
      tagOverride: Option[Tag] = None,
      positionOverride: Option[Int] = None
  )

  private final case class Sample(
      bits: BigInt,
      nSamples: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  private def rawBytes(count: Int): BigInt = 2 + 4 * count

  private def candidateBytes(
      count: Int,
      bypassCount: Int,
      width: Int
  ): BigInt = {
    val bitmapBytes = if (bypassCount == 0) 0 else (count + 7) / 8
    val numericCount = count - bypassCount
    13 + bitmapBytes + (numericCount * width + 7) / 8 + 4 * bypassCount
  }

  private def rawDescriptor(tag: Tag): Descriptor = Descriptor(
    tag = tag,
    available = true,
    status = StreamStatus.Success,
    mode = Binary32OddLatticeBlockFormat.RawMode,
    byteCount = rawBytes(tag.itemCount)
  )

  private def candidateDescriptor(
      tag: Tag,
      mode: Int,
      scale: Int,
      base: BigInt,
      step: BigInt,
      width: Int,
      bypassCount: Int
  ): Descriptor = Descriptor(
    tag = tag,
    available = true,
    status = StreamStatus.Success,
    mode = mode,
    scale = scale,
    base = base,
    step = step,
    bitWidth = width,
    bypassCount = bypassCount,
    numericCount = tag.itemCount - bypassCount,
    byteCount = candidateBytes(tag.itemCount, bypassCount, width)
  )

  private def initialize(
      dut: Binary32OddLatticeBlockReconstructorAddressed
  ): Unit = {
    dut.io.descriptor.valid.poke(false.B)
    dut.io.read.ready.poke(false.B)
    dut.io.readOut.valid.poke(false.B)
    dut.io.release.ready.poke(false.B)
    dut.io.decision.ready.poke(false.B)
    dut.io.reconstructed.ready.poke(false.B)
  }

  private def pokeTag(bundle: BlockTag, tag: Tag): Unit = {
    bundle.frameId.poke(tag.frameId.U)
    bundle.blockIndex.poke(tag.blockIndex.U)
    bundle.itemCount.poke(tag.itemCount.U)
    bundle.lastBlock.poke(tag.lastBlock.B)
  }

  private def expectTag(bundle: BlockTag, tag: Tag): Unit = {
    bundle.frameId.expect(tag.frameId.U)
    bundle.blockIndex.expect(tag.blockIndex.U)
    bundle.itemCount.expect(tag.itemCount.U)
    bundle.lastBlock.expect(tag.lastBlock.B)
  }

  private def offerDescriptor(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      descriptor: Descriptor
  ): Unit = {
    var wait = 0
    while (!dut.io.descriptor.ready.peek().litToBoolean && wait < 64) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 64, "addressed reconstructor did not return to idle")

    pokeTag(dut.io.descriptor.bits.tag, descriptor.tag)
    dut.io.descriptor.bits.artifactAvailable.poke(descriptor.available.B)
    dut.io.descriptor.bits.parseStatus.poke(descriptor.status)
    dut.io.descriptor.bits.mode.poke(descriptor.mode.U)
    dut.io.descriptor.bits.scale.poke(descriptor.scale.S(9.W))
    dut.io.descriptor.bits.base.poke(descriptor.base.S(64.W))
    dut.io.descriptor.bits.step.poke(descriptor.step.U(64.W))
    dut.io.descriptor.bits.bitWidth.poke(descriptor.bitWidth.U)
    dut.io.descriptor.bits.bypassCount.poke(descriptor.bypassCount.U)
    dut.io.descriptor.bits.numericCount.poke(descriptor.numericCount.U)
    dut.io.descriptor.bits.parsedBlockByteCount.poke(descriptor.byteCount.U)
    dut.io.descriptor.valid.poke(true.B)
    dut.io.descriptor.ready.expect(true.B)
    dut.clock.step()
    dut.io.descriptor.valid.poke(false.B)
    dut.io.descriptor.ready.expect(false.B)
  }

  private def acceptReadRequest(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      position: Int,
      stall: Int = 0
  ): Unit = {
    var wait = 0
    while (!dut.io.read.valid.peek().litToBoolean && wait < 4096) {
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 4096, s"missing addressed request for position $position")
    expectTag(dut.io.read.bits.tag, tag)
    dut.io.read.bits.position.expect(position.U)
    for (_ <- 0 until stall) {
      dut.io.read.valid.expect(true.B)
      expectTag(dut.io.read.bits.tag, tag)
      dut.io.read.bits.position.expect(position.U)
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.read.ready.poke(true.B)
    dut.clock.step()
    dut.io.read.ready.poke(false.B)
  }

  /** Returns the diagnostic pulse observed immediately after response capture. */
  private def sendReadResponse(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      position: Int,
      response: Response,
      stall: Int = 0
  ): Option[BigInt] = {
    val responseTag = response.tagOverride.getOrElse(tag)
    val responsePosition = response.positionOverride.getOrElse(position)
    pokeTag(dut.io.readOut.bits.tag, responseTag)
    dut.io.readOut.bits.position.poke(responsePosition.U)
    dut.io.readOut.bits.rawBits.poke(response.rawBits.U(32.W))
    dut.io.readOut.bits.code.poke(response.code.U(64.W))
    dut.io.readOut.bits.bypassBits.poke(response.bypassBits.U(32.W))
    dut.io.readOut.bits.bypass.poke(response.bypass.B)
    dut.io.readOut.valid.poke(false.B)

    // The producer models response latency by waiting before asserting valid.
    // Once valid is asserted, the response is transferred exactly once.
    for (_ <- 0 until stall) {
      dut.io.readOut.ready.expect(true.B)
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.readOut.valid.poke(true.B)
    var wait = 0
    while (!dut.io.readOut.ready.peek().litToBoolean && wait < 64) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 64, "addressed response was not accepted")
    dut.clock.step()
    dut.io.readOut.valid.poke(false.B)
    if (dut.io.error.valid.peek().litToBoolean)
      Some(dut.io.error.bits.peek().litValue)
    else None
  }

  private def serve(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      position: Int,
      response: Response,
      requestStall: Int = 0,
      responseStall: Int = 0
  ): Option[BigInt] = {
    acceptReadRequest(dut, tag, position, requestStall)
    sendReadResponse(dut, tag, position, response, responseStall)
  }

  /** Accepts either an immediate field-error pulse or the registered terminal
    * aggregate-error pulse emitted one cycle after the final response capture.
    */
  private def observeAggregateError(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      immediate: Option[BigInt]
  ): Option[BigInt] = immediate.orElse {
    dut.clock.step()
    if (dut.io.error.valid.peek().litToBoolean)
      Some(dut.io.error.bits.peek().litValue)
    else None
  }

  private def acceptDecision(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      available: Boolean,
      status: StreamStatus.Type,
      stall: Int = 0
  ): Unit = {
    var wait = 0
    while (!dut.io.decision.valid.peek().litToBoolean && wait < 8192) {
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
      wait += 1
    }
    assert(wait < 8192, "addressed reconstructor did not publish a decision")
    expectTag(dut.io.decision.bits.tag, tag)
    dut.io.decision.bits.reconstructedAvailable.expect(available.B)
    dut.io.decision.bits.reconstructionStatus.expect(status)
    for (_ <- 0 until stall) {
      dut.io.decision.valid.expect(true.B)
      expectTag(dut.io.decision.bits.tag, tag)
      dut.io.decision.bits.reconstructedAvailable.expect(available.B)
      dut.io.decision.bits.reconstructionStatus.expect(status)
      dut.io.reconstructed.valid.expect(false.B)
      dut.clock.step()
    }
    dut.io.decision.ready.poke(true.B)
    dut.clock.step()
    dut.io.decision.ready.poke(false.B)
  }

  private def snapshotSample(
      dut: Binary32OddLatticeBlockReconstructorAddressed
  ): Sample = Sample(
    dut.io.reconstructed.bits.samples(0).peek().litValue,
    dut.io.reconstructed.bits.nSamples.peek().litValue.toInt,
    dut.io.reconstructed.bits.frameStart.peek().litToBoolean,
    dut.io.reconstructed.bits.frameEnd.peek().litToBoolean
  )

  private def collectSamples(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      expected: Vector[BigInt],
      stall: Int = 0
  ): Unit = {
    expected.zipWithIndex.foreach { case (word, position) =>
      var wait = 0
      while (!dut.io.reconstructed.valid.peek().litToBoolean && wait < 256) {
        dut.io.release.valid.expect(false.B)
        dut.clock.step()
        wait += 1
      }
      assert(wait < 256, s"missing reconstructed position $position")
      val held = snapshotSample(dut)
      assert(held.bits == word)
      assert(held.nSamples == 1)
      assert(held.frameStart == (tag.blockIndex == 0 && position == 0))
      assert(held.frameEnd ==
        (tag.lastBlock && position == expected.size - 1))
      for (_ <- 0 until stall) {
        dut.io.reconstructed.valid.expect(true.B)
        assert(snapshotSample(dut) == held, "sample changed while stalled")
        dut.io.release.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.reconstructed.ready.poke(true.B)
      dut.clock.step()
      dut.io.reconstructed.ready.poke(false.B)
    }
    dut.io.reconstructed.valid.expect(false.B)
  }

  private def acceptRelease(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      stall: Int = 0
  ): Unit = {
    var wait = 0
    while (!dut.io.release.valid.peek().litToBoolean && wait < 128) {
      dut.clock.step()
      wait += 1
    }
    assert(wait < 128, "owned descriptor was not released")
    expectTag(dut.io.release.bits.tag, tag)
    for (_ <- 0 until stall) {
      dut.io.release.valid.expect(true.B)
      expectTag(dut.io.release.bits.tag, tag)
      dut.io.descriptor.ready.expect(false.B)
      dut.clock.step()
    }
    dut.io.release.ready.poke(true.B)
    dut.clock.step()
    dut.io.release.ready.poke(false.B)
    dut.io.release.valid.expect(false.B)
    dut.io.descriptor.ready.expect(true.B)
  }

  private def completeRawOne(
      dut: Binary32OddLatticeBlockReconstructorAddressed,
      tag: Tag,
      word: BigInt
  ): Unit = {
    offerDescriptor(dut, rawDescriptor(tag))
    assert(serve(dut, tag, 0, Response(rawBits = word)).isEmpty)
    acceptDecision(dut, tag, available = true, StreamStatus.Success)
    collectSamples(dut, tag, Vector(word))
    acceptRelease(dut, tag)
  }

  it should "retain and replay a raw block atomically under every backpressure boundary" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)
      val tag = Tag(7, 0, 4, lastBlock = true)
      val words = Vector(BigInt(0), BigInt("80000000", 16), QuietNaN, Four)

      offerDescriptor(dut, rawDescriptor(tag))
      dut.io.error.valid.expect(false.B)
      words.zipWithIndex.foreach { case (word, position) =>
        assert(serve(
          dut, tag, position, Response(rawBits = word),
          requestStall = position % 2,
          responseStall = (position + 1) % 2
        ).isEmpty)
        dut.io.reconstructed.valid.expect(false.B)
        if (position != words.size - 1) dut.io.decision.valid.expect(false.B)
      }

      acceptDecision(
        dut, tag, available = true, StreamStatus.Success, stall = 3)
      collectSamples(dut, tag, words, stall = 2)
      acceptRelease(dut, tag, stall = 3)
      dut.io.busy.expect(false.B)
    }
  }

  it should "reconstruct a canonical numeric block with checked arithmetic and exact markers" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)
      val tag = Tag(9, 2, 4, lastBlock = false)
      val descriptor = candidateDescriptor(
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        scale = 0,
        base = 1,
        step = 3,
        width = 2,
        bypassCount = 0
      )
      val codes = Vector(0, 1, 2, 3)

      offerDescriptor(dut, descriptor)
      codes.zipWithIndex.foreach { case (code, position) =>
        assert(serve(dut, tag, position, Response(code = code)).isEmpty)
        dut.io.reconstructed.valid.expect(false.B)
      }
      acceptDecision(
        dut, tag, available = true, StreamStatus.Success, stall = 2)
      collectSamples(dut, tag, Vector(One, Four, Seven, Ten), stall = 1)
      acceptRelease(dut, tag, stall = 2)
    }
  }

  it should "join a mixed candidate in source order and copy exact bypass words" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)
      val tag = Tag(12, 0, 8, lastBlock = true)
      val descriptor = candidateDescriptor(
        tag,
        Binary32OddLatticeBlockFormat.MixedMode,
        scale = 0,
        base = 1,
        step = 3,
        width = 3,
        bypassCount = 2
      )
      val responses = Vector(
        Response(bypassBits = 0, bypass = true),
        Response(code = 0),
        Response(code = 1),
        Response(bypassBits = QuietNaN, bypass = true),
        Response(code = 2),
        Response(code = 3),
        Response(code = 4),
        Response(code = 5)
      )
      val expected = Vector(
        BigInt(0), One, Four, QuietNaN, Seven, Ten, Thirteen, Sixteen)

      offerDescriptor(dut, descriptor)
      responses.zipWithIndex.foreach { case (response, position) =>
        assert(serve(
          dut, tag, position, response,
          requestStall = if (position % 3 == 0) 1 else 0
        ).isEmpty)
      }
      acceptDecision(
        dut, tag, available = true, StreamStatus.Success, stall = 1)
      collectSamples(dut, tag, expected, stall = 2)
      acceptRelease(dut, tag, stall = 1)
    }
  }

  it should "validate only the registered descriptor after acceptance" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)
      val tag = Tag(19, 0, 1, lastBlock = true)
      offerDescriptor(dut, rawDescriptor(tag))

      pokeTag(dut.io.descriptor.bits.tag, tag.copy(frameId = 63))
      dut.io.descriptor.bits.artifactAvailable.poke(false.B)
      dut.io.descriptor.bits.parseStatus.poke(StreamStatus.MalformedStream)
      dut.io.descriptor.bits.mode.poke(99.U)
      dut.io.descriptor.bits.scale.poke(1.S(9.W))
      dut.io.descriptor.bits.parsedBlockByteCount.poke(0.U)

      for (_ <- 0 until 3) {
        dut.io.error.valid.expect(false.B)
        dut.io.read.valid.expect(false.B)
        dut.io.decision.valid.expect(false.B)
        dut.io.release.valid.expect(false.B)
        dut.clock.step()
      }

      dut.io.error.valid.expect(false.B)
      acceptReadRequest(dut, tag, 0)
      assert(sendReadResponse(dut, tag, 0, Response(rawBits = Four)).isEmpty)
      acceptDecision(dut, tag, available = true, StreamStatus.Success)
      collectSamples(dut, tag, Vector(Four))
      acceptRelease(dut, tag)
    }
  }

  it should "propagate canonical unavailable outcomes and reject malformed descriptors" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)

      val unavailableTag = Tag(20, 4, 5, lastBlock = false)
      val unavailable = Descriptor(
        unavailableTag,
        available = false,
        status = StreamStatus.MalformedStream,
        mode = 0
      )
      offerDescriptor(dut, unavailable)
      dut.io.error.valid.expect(false.B)
      acceptDecision(
        dut, unavailableTag, available = false, StreamStatus.MalformedStream,
        stall = 2)
      dut.io.read.valid.expect(false.B)
      dut.io.release.valid.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)

      val malformedUnavailableTag = Tag(21, 0, 2, lastBlock = true)
      val malformedUnavailable = Descriptor(
        malformedUnavailableTag,
        available = false,
        status = StreamStatus.MalformedStream,
        mode = 99)
      offerDescriptor(dut, malformedUnavailable)
      for (_ <- 0 until 3) {
        dut.io.error.valid.expect(false.B)
        dut.io.read.valid.expect(false.B)
        dut.io.decision.valid.expect(false.B)
        dut.io.release.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      acceptDecision(
        dut, malformedUnavailableTag, available = false,
        StreamStatus.ProtocolViolation, stall = 1)
      dut.io.read.valid.expect(false.B)
      dut.io.release.valid.expect(false.B)
      dut.io.descriptor.ready.expect(true.B)

      val malformedTag = Tag(22, 0, 2, lastBlock = true)
      val malformed = rawDescriptor(malformedTag).copy(scale = 1)
      offerDescriptor(dut, malformed)
      for (_ <- 0 until 3) {
        dut.io.error.valid.expect(false.B)
        dut.io.read.valid.expect(false.B)
        dut.io.decision.valid.expect(false.B)
        dut.io.release.valid.expect(false.B)
        dut.clock.step()
      }
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.read.valid.expect(false.B)
      acceptDecision(
        dut, malformedTag, available = false,
        StreamStatus.ProtocolViolation, stall = 1)
      acceptRelease(dut, malformedTag, stall = 2)

      completeRawOne(dut, Tag(23, 0, 1, lastBlock = true), Seven)
    }
  }

  it should "report a canonical child arithmetic failure and retain ownership" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)
      val tag = Tag(24, 0, 4, lastBlock = true)
      val descriptor = candidateDescriptor(
        tag,
        Binary32OddLatticeBlockFormat.NumericMode,
        scale = 0,
        base = (BigInt(1) << 63) - 1,
        step = 1,
        width = 1,
        bypassCount = 0)

      offerDescriptor(dut, descriptor)
      Vector(0, 1, 0, 0).zipWithIndex.foreach { case (code, position) =>
        assert(serve(dut, tag, position, Response(code = code)).isEmpty)
      }

      var wait = 0
      var sawDiagnostic = false
      while (!dut.io.decision.valid.peek().litToBoolean && wait < 8192) {
        if (dut.io.error.valid.peek().litToBoolean) {
          dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
          sawDiagnostic = true
        }
        dut.io.reconstructed.valid.expect(false.B)
        dut.clock.step()
        wait += 1
      }
      assert(wait < 8192, "child failure did not publish a parent decision")
      if (dut.io.error.valid.peek().litToBoolean) {
        dut.io.error.bits.expect(StreamStatus.ArithmeticOverflow)
        sawDiagnostic = true
      }
      assert(sawDiagnostic, "child failure did not pulse the parent diagnostic")
      acceptDecision(
        dut, tag, available = false, StreamStatus.ArithmeticOverflow)
      dut.io.reconstructed.valid.expect(false.B)
      acceptRelease(dut, tag, stall = 2)
    }
  }

  it should "contain bad addressed identities and noncanonical response fields without losing ownership" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)

      def rejectRaw(tag: Tag, response: Response): Unit = {
        offerDescriptor(dut, rawDescriptor(tag))
        val error = serve(dut, tag, 0, response)
        assert(error.contains(StreamStatus.ProtocolViolation.litValue))
        acceptDecision(
          dut, tag, available = false, StreamStatus.ProtocolViolation)
        dut.io.reconstructed.valid.expect(false.B)
        acceptRelease(dut, tag, stall = 1)
      }

      val first = Tag(30, 0, 1, lastBlock = true)
      rejectRaw(first, Response(
        rawBits = One,
        tagOverride = Some(first.copy(frameId = first.frameId + 1))))
      rejectRaw(
        Tag(31, 0, 1, lastBlock = true),
        Response(rawBits = One, positionOverride = Some(1)))
      rejectRaw(
        Tag(32, 0, 1, lastBlock = true),
        Response(rawBits = One, code = 1))

      val mixedTag = Tag(33, 0, 8, lastBlock = true)
      val mixed = candidateDescriptor(
        mixedTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        scale = 0,
        base = 1,
        step = 3,
        width = 3,
        bypassCount = 2
      )
      offerDescriptor(dut, mixed)
      val error = serve(
        dut,
        mixedTag,
        0,
        Response(bypassBits = One, bypass = true)
      )
      assert(error.contains(StreamStatus.ProtocolViolation.litValue))
      acceptDecision(
        dut, mixedTag, available = false, StreamStatus.ProtocolViolation)
      acceptRelease(dut, mixedTag, stall = 1)

      completeRawOne(dut, Tag(34, 0, 1, lastBlock = true), Ten)
    }
  }

  it should "reject aggregate maximum-width and bypass-count mismatches after the final read" in {
    test(new Binary32OddLatticeBlockReconstructorAddressed(MaxBlockSize)) { dut =>
      initialize(dut)

      val widthTag = Tag(40, 0, 4, lastBlock = true)
      val widthDescriptor = candidateDescriptor(
        widthTag,
        Binary32OddLatticeBlockFormat.NumericMode,
        scale = 0,
        base = 1,
        step = 3,
        width = 2,
        bypassCount = 0
      )
      offerDescriptor(dut, widthDescriptor)
      Vector(0, 1, 1, 1).zipWithIndex.foreach { case (code, position) =>
        val error = serve(dut, widthTag, position, Response(code = code))
        if (position == widthTag.itemCount - 1)
          assert(observeAggregateError(dut, error).contains(
            StreamStatus.ProtocolViolation.litValue))
        else assert(error.isEmpty)
      }
      acceptDecision(
        dut, widthTag, available = false, StreamStatus.ProtocolViolation)
      acceptRelease(dut, widthTag, stall = 2)

      val bypassTag = Tag(41, 0, 8, lastBlock = true)
      val bypassDescriptor = candidateDescriptor(
        bypassTag,
        Binary32OddLatticeBlockFormat.MixedMode,
        scale = 0,
        base = 1,
        step = 3,
        width = 3,
        bypassCount = 2
      )
      val responses = Vector(
        Response(bypassBits = 0, bypass = true),
        Response(code = 0),
        Response(code = 1),
        Response(code = 2),
        Response(code = 3),
        Response(code = 4),
        Response(code = 5),
        Response(code = 6)
      )
      offerDescriptor(dut, bypassDescriptor)
      responses.zipWithIndex.foreach { case (response, position) =>
        val error = serve(dut, bypassTag, position, response)
        if (position == bypassTag.itemCount - 1)
          assert(observeAggregateError(dut, error).contains(
            StreamStatus.ProtocolViolation.litValue))
        else assert(error.isEmpty)
      }
      acceptDecision(
        dut, bypassTag, available = false, StreamStatus.ProtocolViolation)
      acceptRelease(dut, bypassTag, stall = 2)

      completeRawOne(dut, Tag(42, 0, 1, lastBlock = true), Thirteen)
    }
  }
}
