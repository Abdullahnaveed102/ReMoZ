/*
 * ReMoZ | peh | PredictiveEscapeHuffmanIntegerProfilesSpec
 *
 * Complete-pair evidence for the PEH1 integer profiles beyond routed UInt16.
 * - Definitions: PredictiveEscapeHuffmanIntegerProfileHarness.
 */

package modularhwcomp.pipelines.predictiveescapehuffman

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import modularhwcomp.testutil.PredictiveEscapeGolden
import modularhwcomp.testutil.ProtocolTestUtils.pokeSampleBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Small complete addressed PEH1 pair parameterized at elaboration time. */
class PredictiveEscapeHuffmanIntegerProfileHarness(
    sampleBits: Int,
    signedData: Boolean
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(
      new PredictiveEscapeCodecConfig(16, sampleBits)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  private val compressor = Module(
    new PredictiveEscapeHuffmanCompressorAddressed(
      sampleBits = sampleBits,
      signedData = signedData,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      outBytes = 1,
      useExplicitBlockRam = false,
      mapperQuotientBitsPerCycle = 2,
      registerArtifactCodebookWrites = true,
      overlapArtifactHistogramWithMapping = true
    ))
  private val decompressor = Module(
    new PredictiveEscapeHuffmanDecompressorAddressed(
      sampleBits = sampleBits,
      signedData = signedData,
      maxFrameSamples = 16,
      maxCodeEntries = 16,
      maxCodeBits = 15,
      inBytes = 1,
      useExplicitBlockRam = false
    ))

  compressor.io.cfg <> io.compressorCfg
  compressor.io.in <> io.in
  decompressor.io.cfg <> io.decompressorCfg
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

private final case class PredictiveEscapeIntegerTestProfile(
    name: String,
    bits: Int,
    signed: Boolean,
    hostSamples: Vector[BigInt]
)

/**
  * Complete-pair evidence for the PEH1 integer profiles beyond routed UInt16.
  *
  * Signed profiles are compared in their numeric domain and converted only at
  * the hardware boundary. This prevents bit-pattern equality from hiding an
  * incorrect signed predictor or residual decision. Every profile exercises
  * restart anchors, predictable values, escapes, independent stalls, and the
  * independent bounded-error reconstruction model.
  */
class PredictiveEscapeHuffmanIntegerProfilesSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the additional PEH1 integer profiles"

  private val profiles = Seq(
    PredictiveEscapeIntegerTestProfile(
      "UInt8",
      8,
      signed = false,
      Vector.fill(4)(Vector(100, 101, 102, 103)).flatten.map(BigInt(_))
    ),
    PredictiveEscapeIntegerTestProfile(
      "SInt8",
      8,
      signed = true,
      Vector.fill(4)(Vector(-10, -9, -8, -7)).flatten.map(BigInt(_))
    ),
    PredictiveEscapeIntegerTestProfile(
      "SInt16",
      16,
      signed = true,
      Vector(-32768, -32767, -32766, -1, 0, 1, 2, 32767).map(BigInt(_))
    ),
    PredictiveEscapeIntegerTestProfile(
      "UInt32",
      32,
      signed = false,
      Vector(
        BigInt(0), BigInt(1), BigInt(2), BigInt(3),
        BigInt("ffffffff", 16), BigInt("fffffffe", 16),
        BigInt("fffffffd", 16), BigInt("80000000", 16))
    ),
    PredictiveEscapeIntegerTestProfile(
      "SInt32",
      32,
      signed = true,
      Vector(
        BigInt(-2147483648L), BigInt(-2147483647L),
        BigInt(-2147483646L), BigInt(-1),
        BigInt(0), BigInt(1), BigInt(2), BigInt(2147483647L))
    )
  )

  private val errorBound = BigInt(1)
  private val restartInterval = 4

  profiles.foreach { profile =>
    it should s"preserve the ${profile.name} PEH1 error contract under stalls" in {
      test(new PredictiveEscapeHuffmanIntegerProfileHarness(
        sampleBits = profile.bits,
        signedData = profile.signed
      )).withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0"))
      )) { dut =>
        val sourceBits = profile.hostSamples.map(
          PredictiveEscapeGolden.bitPattern(_, profile.bits))
        val expectedHost = PredictiveEscapeGolden.encode(
          profile.hostSamples,
          profile.bits,
          profile.signed,
          errorBound,
          restartInterval).map(_.reconstructed).toVector
        val expectedBits = expectedHost.map(
          PredictiveEscapeGolden.bitPattern(_, profile.bits))
        val random = new Random(
          0x50454800L + profile.bits + (if (profile.signed) 1 else 0))
        val frameId = 130 + profile.bits + (if (profile.signed) 1 else 0)

        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.compressorResult.ready.poke(false.B)
        dut.io.decompressorResult.ready.poke(false.B)

        dut.io.compressorCfg.bits.frame.contractVersion.poke(
          ProtocolVersion.current.U)
        dut.io.compressorCfg.bits.frame.frameId.poke(frameId.U)
        dut.io.compressorCfg.bits.frame.inputCountKnown.poke(true.B)
        dut.io.compressorCfg.bits.frame.inputItemCount.poke(sourceBits.size.U)
        dut.io.compressorCfg.bits.frame.sourceCountKnown.poke(true.B)
        dut.io.compressorCfg.bits.frame.sourceItemCount.poke(sourceBits.size.U)
        dut.io.compressorCfg.bits.frame.elementBits.poke(profile.bits.U)
        dut.io.compressorCfg.bits.frame.signedData.poke(profile.signed.B)
        dut.io.compressorCfg.bits.frame.flags.poke(0.U)
        dut.io.compressorCfg.bits.errorBound.poke(errorBound.U)
        dut.io.compressorCfg.bits.restartInterval.poke(restartInterval.U)

        dut.io.decompressorCfg.bits.contractVersion.poke(
          ProtocolVersion.current.U)
        dut.io.decompressorCfg.bits.frameId.poke(frameId.U)
        dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
        dut.io.decompressorCfg.bits.inputItemCount.poke(0.U)
        dut.io.decompressorCfg.bits.sourceCountKnown.poke(true.B)
        dut.io.decompressorCfg.bits.sourceItemCount.poke(sourceBits.size.U)
        dut.io.decompressorCfg.bits.elementBits.poke(profile.bits.U)
        dut.io.decompressorCfg.bits.signedData.poke(profile.signed.B)
        dut.io.decompressorCfg.bits.flags.poke(0.U)

        while (!dut.io.compressorCfg.ready.peek().litToBoolean ||
            !dut.io.decompressorCfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.compressorCfg.valid.poke(true.B)
        dut.io.decompressorCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressorCfg.valid.poke(false.B)
        dut.io.decompressorCfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var inputIndex = 0
        var holding = false
        var compressorSeen = false
        var decompressorSeen = false
        var cycles = 0
        while ((!compressorSeen || !decompressorSeen) && cycles < 300000) {
          if (!holding && inputIndex < sourceBits.size &&
              random.nextInt(3) != 0) holding = true
          if (holding) {
            pokeSampleBeat(
              dut.io.in.bits,
              sourceBits(inputIndex),
              start = inputIndex == 0,
              end = inputIndex == sourceBits.size - 1)
            dut.io.in.valid.poke(true.B)
          } else dut.io.in.valid.poke(false.B)

          dut.io.out.ready.poke((random.nextInt(4) != 0).B)
          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          val outputFire = dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
          if (outputFire)
            observed += dut.io.out.bits.samples(0).peek().litValue
          if (dut.io.compressorResult.valid.peek().litToBoolean) {
            dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
            compressorSeen = true
          }
          if (dut.io.decompressorResult.valid.peek().litToBoolean) {
            dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
            decompressorSeen = true
          }

          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            holding = false
          }
          cycles += 1
        }

        assert(cycles < 300000, profile.name + " PEH1 pair timed out")
        assert(inputIndex == sourceBits.size)
        assert(observed.toVector == expectedBits)
        profile.hostSamples.zip(expectedHost).foreach {
          case (source, decoded) =>
            assert((source - decoded).abs <= errorBound)
        }
      }
    }
  }
}
