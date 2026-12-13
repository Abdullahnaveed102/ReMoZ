/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameRoundTripSpec
 *
 * - Round-trip three oracle-frozen modes through a shallow elastic byte link.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util.{Decoupled, DecoupledIO, Queue}
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only complete-frame composition with a deliberately shallow byte FIFO. */
final class Binary32OddLatticeFrameRoundTripHarness(
    val maxBlockSize: Int = 64,
    val queueDepth: Int = 2
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 64)
  require(queueDepth >= 1)

  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(
      new Binary32OddLatticeFrameCompressionConfig(maxBlockSize)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, 32)))
    val reconstructed = Decoupled(new SampleBeat(1, 32))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))

    // Randomly gating this signal models transport-side byte stalls after the
    // FIFO. The two probes expose both Decoupled boundaries read-only so the
    // test can prove token stability without bypassing either endpoint.
    val linkEnable = Input(Bool())
    val compressorByteValid = Output(Bool())
    val compressorByteReady = Output(Bool())
    val compressorByteBits = Output(new ByteBeat(1))
    val queuedByteValid = Output(Bool())
    val queuedByteReady = Output(Bool())
    val queuedByteBits = Output(new ByteBeat(1))
  })

  val compressor = Module(
    new Binary32OddLatticeFrameCompressor(maxBlockSize = maxBlockSize))
  val decompressor = Module(
    new Binary32OddLatticeFrameDecompressor(maxBlockSize = maxBlockSize))
  val encodedQueue = Module(
    new Queue(new ByteBeat(1), queueDepth, pipe = false, flow = false))

  compressor.io.cfg <> io.compressorCfg
  compressor.io.in <> io.in
  io.compressorResult <> compressor.io.result

  encodedQueue.io.enq <> compressor.io.out
  decompressor.io.in.valid := encodedQueue.io.deq.valid && io.linkEnable
  decompressor.io.in.bits := encodedQueue.io.deq.bits
  encodedQueue.io.deq.ready := decompressor.io.in.ready && io.linkEnable

  decompressor.io.cfg <> io.decompressorCfg
  io.reconstructed <> decompressor.io.out
  io.decompressorResult <> decompressor.io.result

  io.compressorByteValid := compressor.io.out.valid
  io.compressorByteReady := compressor.io.out.ready
  io.compressorByteBits := compressor.io.out.bits
  io.queuedByteValid := encodedQueue.io.deq.valid
  io.queuedByteReady := encodedQueue.io.deq.ready
  io.queuedByteBits := encodedQueue.io.deq.bits
}

/**
  * Complete BOL1 forward/inverse integration against independent software
  * block oracles. The three blocks deliberately cover lossy numeric lattice
  * reconstruction, an exact NaN side bypass, and strict raw-on-cost-tie.
  */
class Binary32OddLatticeFrameRoundTripSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "connected Binary32OddLattice frame round trip"

  private final case class ByteToken(
      value: Int,
      nBytes: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )
  private final case class SampleToken(
      bits: BigInt,
      nSamples: Int,
      frameStart: Boolean,
      frameEnd: Boolean
  )
  private final case class ResultToken(
      frameId: Int,
      status: BigInt,
      sourceId: Int,
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt,
      blockCount: BigInt
  )

  private val BlockSize = 8
  private val FrameId = 0x7301
  private val ErrorBoundOne = BigInt("3f800000", 16)
  private val One = BigInt("3f800000", 16)
  private val Two = BigInt("40000000", 16)
  private val Three = BigInt("40400000", 16)
  private val Four = BigInt("40800000", 16)
  private val Five = BigInt("40a00000", 16)
  private val Six = BigInt("40c00000", 16)
  private val Seven = BigInt("40e00000", 16)
  private val Eight = BigInt("41000000", 16)
  private val LargeTieValue = BigInt("4a400004", 16) // exactly 3*2^20+1
  private val QuietNaN = BigInt("7fc00001", 16)

  // Frozen by binary32_odd_lattice_block_format.py with E=1.0.
  private val LossySource =
    Vector(One, Two, Three, Four, Five, Six, Seven, Eight)
  private val LossyReconstructed =
    Vector(One, One, Four, Four, Four, Seven, Seven, Seven)
  private val LossyPayload = Vector(
    0x01, 0x08, 0x02, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x50, 0xa9
  )

  private val MixedSource = Vector(One, QuietNaN) ++ Vector.fill(6)(One)
  private val MixedReconstructed = MixedSource
  private val MixedPayload = Vector(
    0x02, 0x08, 0x00, 0x00, 0x00,
    0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
    0x02,
    0x01, 0x00, 0xc0, 0x7f
  )

  // The candidate has width 21: 13+ceil(8*21/8)=34 equals raw 2+4*8,
  // so the strict selector must serialize this exact raw record.
  private val TieSource = Vector(One, LargeTieValue) ++ Vector.fill(6)(One)
  private val TieReconstructed = TieSource
  private val TieRawPayload = Vector(
    0x00, 0x08,
    0x00, 0x00, 0x80, 0x3f,
    0x04, 0x00, 0x40, 0x4a,
    0x00, 0x00, 0x80, 0x3f,
    0x00, 0x00, 0x80, 0x3f,
    0x00, 0x00, 0x80, 0x3f,
    0x00, 0x00, 0x80, 0x3f,
    0x00, 0x00, 0x80, 0x3f,
    0x00, 0x00, 0x80, 0x3f
  )

  private val SourceWords = LossySource ++ MixedSource ++ TieSource
  private val ExpectedWords =
    LossyReconstructed ++ MixedReconstructed ++ TieReconstructed

  private def little(value: BigInt, byteCount: Int): Vector[Int] =
    Vector.tabulate(byteCount)(index =>
      ((value >> (8 * index)) & 0xff).toInt)

  private val Header =
    Vector('B'.toInt, 'O'.toInt, 'L'.toInt, '1'.toInt,
      32, BlockSize, 0, 0) ++
      little(ErrorBoundOne, 4) ++ little(SourceWords.size, 8)
  private val ExpectedBytes =
    Header ++ LossyPayload ++ MixedPayload ++ TieRawPayload

  private def pokeFrameCommand(
      target: FrameCommand,
      inputCountKnown: Boolean,
      inputCount: Int,
      sourceCount: Int
  ): Unit = {
    target.contractVersion.poke(ProtocolVersion.current.U)
    target.frameId.poke(FrameId.U)
    target.inputCountKnown.poke(inputCountKnown.B)
    target.inputItemCount.poke(inputCount.U)
    target.sourceCountKnown.poke(true.B)
    target.sourceItemCount.poke(sourceCount.U)
    target.elementBits.poke(32.U)
    target.signedData.poke(false.B)
    target.flags.poke(0.U)
  }

  private def pokeCompressionConfig(
      dut: Binary32OddLatticeFrameRoundTripHarness
  ): Unit = {
    pokeFrameCommand(
      dut.io.compressorCfg.bits.frame,
      inputCountKnown = true,
      inputCount = SourceWords.size,
      sourceCount = SourceWords.size)
    dut.io.compressorCfg.bits.blockSize.poke(BlockSize.U)
    dut.io.compressorCfg.bits.errorBoundBits.poke(ErrorBoundOne.U)
  }

  private def pokeDecompressionConfig(
      dut: Binary32OddLatticeFrameRoundTripHarness
  ): Unit = pokeFrameCommand(
    dut.io.decompressorCfg.bits,
    inputCountKnown = true,
    inputCount = ExpectedBytes.size,
    sourceCount = SourceWords.size)

  private def byteToken(
      valid: Boolean,
      bits: ByteBeat
  ): Option[ByteToken] = if (!valid) None else Some(ByteToken(
    bits.data.peek().litValue.toInt,
    bits.nBytes.peek().litValue.toInt,
    bits.frameStart.peek().litToBoolean,
    bits.frameEnd.peek().litToBoolean))

  private def sampleToken(
      dut: Binary32OddLatticeFrameRoundTripHarness
  ): SampleToken = SampleToken(
    dut.io.reconstructed.bits.samples(0).peek().litValue,
    dut.io.reconstructed.bits.nSamples.peek().litValue.toInt,
    dut.io.reconstructed.bits.frameStart.peek().litToBoolean,
    dut.io.reconstructed.bits.frameEnd.peek().litToBoolean)

  private def resultToken(port: DecoupledIO[FrameResult]): ResultToken =
    ResultToken(
      port.bits.frameId.peek().litValue.toInt,
      port.bits.status.peek().litValue,
      port.bits.sourceId.peek().litValue.toInt,
      port.bits.inputItems.peek().litValue,
      port.bits.outputItems(0).peek().litValue,
      port.bits.outputBytes(0).peek().litValue,
      port.bits.blockCount.peek().litValue)

  private def initialize(
      dut: Binary32OddLatticeFrameRoundTripHarness
  ): Unit = {
    dut.io.compressorCfg.valid.poke(false.B)
    dut.io.decompressorCfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.samples(0).poke(0.U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.reconstructed.ready.poke(false.B)
    dut.io.compressorResult.ready.poke(false.B)
    dut.io.decompressorResult.ready.poke(false.B)
    dut.io.linkEnable.poke(false.B)
    dut.clock.step()
  }

  private def offerConfigurations(
      dut: Binary32OddLatticeFrameRoundTripHarness,
      producerDelay: Int
  ): Unit = {
    pokeCompressionConfig(dut)
    pokeDecompressionConfig(dut)
    for (_ <- 0 until producerDelay) {
      dut.io.compressorCfg.ready.expect(true.B)
      dut.io.decompressorCfg.ready.expect(true.B)
      dut.clock.step()
    }

    dut.io.compressorCfg.valid.poke(true.B)
    dut.io.decompressorCfg.valid.poke(true.B)
    dut.io.compressorCfg.ready.expect(true.B)
    dut.io.decompressorCfg.ready.expect(true.B)
    dut.clock.step()
    dut.io.compressorCfg.valid.poke(false.B)
    dut.io.decompressorCfg.valid.poke(false.B)
  }

  private def expectCompressorResult(result: ResultToken): Unit = {
    assert(result.frameId == FrameId)
    assert(result.status == StreamStatus.Success.litValue)
    assert(result.sourceId == 740)
    assert(result.inputItems == SourceWords.size)
    assert(result.outputItems == ExpectedBytes.size)
    assert(result.outputBytes == ExpectedBytes.size)
    assert(result.blockCount == 3)
  }

  private def expectDecompressorResult(result: ResultToken): Unit = {
    assert(result.frameId == FrameId)
    assert(result.status == StreamStatus.Success.litValue)
    assert(result.sourceId == 741)
    assert(result.inputItems == ExpectedBytes.size)
    assert(result.outputItems == ExpectedWords.size)
    assert(result.outputBytes == 0)
    assert(result.blockCount == 3)
  }

  it should "round-trip three oracle-frozen modes through a shallow elastic byte link" in {
    test(new Binary32OddLatticeFrameRoundTripHarness(
      maxBlockSize = 64, queueDepth = 2))
        .withAnnotations(Seq(
          VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0")))) { dut =>
      initialize(dut)
      offerConfigurations(dut, producerDelay = 3)

      val random = new Random(0x424f4c315254334cL)
      val encoded = ArrayBuffer.empty[ByteToken]
      val reconstructed = ArrayBuffer.empty[SampleToken]
      var inputIndex = 0
      var holdingInput = false
      var compressorResult: Option[ResultToken] = None
      var decompressorResult: Option[ResultToken] = None
      var heldCompressorByte: Option[ByteToken] = None
      var heldQueuedByte: Option[ByteToken] = None
      var heldOutput: Option[SampleToken] = None
      var heldCompressorResult: Option[ResultToken] = None
      var heldDecompressorResult: Option[ResultToken] = None
      var compressorResultValidCycles = 0
      var decompressorResultValidCycles = 0
      var sawInputBackpressure = false
      var sawCompressorByteBackpressure = false
      var sawQueuedByteBackpressure = false
      var sawOutputBackpressure = false
      var sawCompressorResultBackpressure = false
      var sawDecompressorResultBackpressure = false
      var cycles = 0

      while ((compressorResult.isEmpty || decompressorResult.isEmpty) &&
          cycles < 500000) {
        if (!holdingInput && inputIndex < SourceWords.size &&
            (cycles % 11 == 10 || random.nextInt(4) != 0)) {
          holdingInput = true
        }
        if (holdingInput) {
          dut.io.in.bits.samples(0).poke(SourceWords(inputIndex).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((inputIndex == 0).B)
          dut.io.in.bits.frameEnd.poke(
            (inputIndex + 1 == SourceWords.size).B)
        }
        dut.io.in.valid.poke(holdingInput.B)

        val queuedValidBefore = dut.io.queuedByteValid.peek().litToBoolean
        val linkEnable = if (queuedValidBefore && !sawQueuedByteBackpressure)
          false
        else cycles % 13 == 12 || random.nextInt(4) != 0
        dut.io.linkEnable.poke(linkEnable.B)

        val outputValidBefore = dut.io.reconstructed.valid.peek().litToBoolean
        val outputReady = if (outputValidBefore && !sawOutputBackpressure)
          false
        else cycles % 17 == 16 || random.nextInt(3) != 0
        dut.io.reconstructed.ready.poke(outputReady.B)

        val compressorResultValid =
          dut.io.compressorResult.valid.peek().litToBoolean
        if (compressorResultValid) compressorResultValidCycles += 1
        val compressorResultReady = compressorResultValid &&
          compressorResultValidCycles > 3 &&
          (compressorResultValidCycles >= 8 || random.nextBoolean())
        dut.io.compressorResult.ready.poke(compressorResultReady.B)

        val decompressorResultValid =
          dut.io.decompressorResult.valid.peek().litToBoolean
        if (decompressorResultValid) decompressorResultValidCycles += 1
        val decompressorResultReady = decompressorResultValid &&
          decompressorResultValidCycles > 4 &&
          (decompressorResultValidCycles >= 9 || random.nextBoolean())
        dut.io.decompressorResult.ready.poke(decompressorResultReady.B)

        val inputFire = holdingInput && dut.io.in.ready.peek().litToBoolean

        val compressorByteValid =
          dut.io.compressorByteValid.peek().litToBoolean
        val compressorByte = byteToken(
          compressorByteValid, dut.io.compressorByteBits)
        heldCompressorByte.foreach { expected =>
          assert(compressorByte.contains(expected),
            "compressor byte token changed or valid dropped under backpressure")
        }
        val compressorByteReady =
          dut.io.compressorByteReady.peek().litToBoolean

        val queuedByteValid = dut.io.queuedByteValid.peek().litToBoolean
        val queuedByte = byteToken(queuedByteValid, dut.io.queuedByteBits)
        heldQueuedByte.foreach { expected =>
          assert(queuedByte.contains(expected),
            "queued byte token changed or valid dropped under backpressure")
        }
        val queuedByteReady = dut.io.queuedByteReady.peek().litToBoolean
        val queuedByteFire = queuedByteValid && queuedByteReady

        val outputValid = dut.io.reconstructed.valid.peek().litToBoolean
        val output = if (outputValid) Some(sampleToken(dut)) else None
        heldOutput.foreach { expected =>
          assert(output.contains(expected),
            "reconstructed token changed or valid dropped under backpressure")
        }
        val outputFire = outputValid && outputReady

        val currentCompressorResult = if (compressorResultValid)
          Some(resultToken(dut.io.compressorResult)) else None
        heldCompressorResult.foreach { expected =>
          assert(currentCompressorResult.contains(expected),
            "compressor FrameResult changed or valid dropped under backpressure")
        }
        val compressorResultFire =
          compressorResultValid && compressorResultReady

        val currentDecompressorResult = if (decompressorResultValid)
          Some(resultToken(dut.io.decompressorResult)) else None
        heldDecompressorResult.foreach { expected =>
          assert(currentDecompressorResult.contains(expected),
            "decompressor FrameResult changed or valid dropped under backpressure")
        }
        val decompressorResultFire =
          decompressorResultValid && decompressorResultReady

        if (holdingInput && !inputFire) sawInputBackpressure = true
        if (compressorByteValid && !compressorByteReady) {
          sawCompressorByteBackpressure = true
          heldCompressorByte = compressorByte
        } else heldCompressorByte = None
        if (queuedByteValid && !queuedByteReady) {
          sawQueuedByteBackpressure = true
          heldQueuedByte = queuedByte
        } else heldQueuedByte = None
        if (outputValid && !outputReady) {
          sawOutputBackpressure = true
          heldOutput = output
        } else heldOutput = None
        if (compressorResultValid && !compressorResultReady) {
          sawCompressorResultBackpressure = true
          heldCompressorResult = currentCompressorResult
        } else heldCompressorResult = None
        if (decompressorResultValid && !decompressorResultReady) {
          sawDecompressorResultBackpressure = true
          heldDecompressorResult = currentDecompressorResult
        } else heldDecompressorResult = None

        if (inputFire) {
          inputIndex += 1
          holdingInput = false
        }
        if (queuedByteFire) encoded += queuedByte.get
        if (outputFire) reconstructed += output.get
        if (compressorResultFire)
          compressorResult = currentCompressorResult
        if (decompressorResultFire)
          decompressorResult = currentDecompressorResult

        dut.clock.step()
        cycles += 1
      }

      assert(cycles < 500000, "connected frame round trip did not terminate")
      assert(inputIndex == SourceWords.size)
      assert(encoded.map(_.value).toVector == ExpectedBytes)
      encoded.zipWithIndex.foreach { case (token, index) =>
        assert(token.nBytes == 1)
        assert(token.frameStart == (index == 0))
        assert(token.frameEnd == (index + 1 == ExpectedBytes.size))
      }
      assert(reconstructed.map(_.bits).toVector == ExpectedWords)
      reconstructed.zipWithIndex.foreach { case (token, index) =>
        assert(token.nSamples == 1)
        assert(token.frameStart == (index == 0))
        assert(token.frameEnd == (index + 1 == ExpectedWords.size))
      }

      // Explicit mode and semantic checks make accidental all-raw success
      // impossible: block zero is lossy numeric, block one mixed, block two raw.
      assert(ExpectedBytes(Header.size) == 0x01)
      assert(ExpectedBytes(Header.size + LossyPayload.size) == 0x02)
      assert(ExpectedBytes(
        Header.size + LossyPayload.size + MixedPayload.size) == 0x00)
      assert(LossySource != LossyReconstructed)
      assert(reconstructed(1).bits == One && LossySource(1) == Two)
      assert(reconstructed(BlockSize + 1).bits == QuietNaN)
      assert(reconstructed(2 * BlockSize + 1).bits == LargeTieValue)

      expectCompressorResult(compressorResult.get)
      expectDecompressorResult(decompressorResult.get)
      assert(sawInputBackpressure)
      assert(sawCompressorByteBackpressure)
      assert(sawQueuedByteBackpressure)
      assert(sawOutputBackpressure)
      assert(sawCompressorResultBackpressure)
      assert(sawDecompressorResultBackpressure)

      dut.io.in.valid.poke(false.B)
      dut.io.reconstructed.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)
      dut.io.linkEnable.poke(false.B)
      dut.io.compressorCfg.ready.expect(true.B)
      dut.io.decompressorCfg.ready.expect(true.B)
    }
  }
}
