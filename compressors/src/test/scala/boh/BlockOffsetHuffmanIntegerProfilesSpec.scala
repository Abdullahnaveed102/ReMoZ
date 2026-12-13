/*
 * ReMoZ | boh | BlockOffsetHuffmanIntegerProfilesSpec
 *
 * Production-shaped BOH1 pair parameterized only at elaboration time.
 * - Definitions: BlockOffsetHuffmanProfileHarness.
 */

package modularhwcomp.pipelines.blockoffsethuffman

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.pokeSampleBeat
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Production-shaped BOH1 pair parameterized only at elaboration time. */
class BlockOffsetHuffmanProfileHarness(
    sampleBits: Int,
    signedData: Boolean
) extends Module {
  val io = IO(new Bundle {
    val compressCfg = Flipped(Decoupled(
      new BlockOffsetHuffmanCodecConfig(4)))
    val decompressCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressResult = Decoupled(new FrameResult(1))
    val decompressResult = Decoupled(new FrameResult(1))
  })

  private val compressor = Module(new BlockOffsetHuffmanCompressor(
    sampleBits = sampleBits,
    maxFrameSamples = 16,
    maxBlockSize = 4,
    maxLeaves = 8,
    maxCodeBits = 8,
    outBytes = 4,
    signedData = signedData,
    useExplicitBlockRam = true,
    useParentTableConverter = true
  ))
  private val decompressor = Module(new BlockOffsetHuffmanDecompressor(
    sampleBits = sampleBits,
    maxFrameSamples = 16,
    maxBlockSize = 4,
    maxLeaves = 8,
    maxCodeBits = 8,
    inBytes = 4,
    signedData = signedData,
    useExplicitBlockRam = true
  ))

  compressor.io.cfg <> io.compressCfg
  compressor.io.in <> io.in
  decompressor.io.cfg <> io.decompressCfg
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressResult <> compressor.io.result
  io.decompressResult <> decompressor.io.result
}

/**
  * Complete-pair evidence for BOH1 integer release profiles that are not
  * represented by the routed UInt16 configuration.
  *
  * Every case exercises multiple compressed blocks, exact reconstruction, frame
  * markers, byte transport, and independent source/sink stalls. Signed cases
  * deliberately use negative two's-complement values so a nominal width-only
  * test cannot accidentally stand in for signed numeric behavior.
  */
private final case class BlockOffsetHuffmanTestProfile(
    name: String,
    bits: Int,
    signed: Boolean,
    samples: Vector[BigInt]
)

class BlockOffsetHuffmanIntegerProfilesSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the additional BOH1 integer profiles"

  private val profiles = Seq(
    BlockOffsetHuffmanTestProfile(
      "UInt8",
      8,
      signed = false,
      Vector.fill(4)(Vector(0xc8, 0xc9, 0xc8, 0xc9)).flatten.map(BigInt(_))
    ),
    BlockOffsetHuffmanTestProfile(
      "SInt8",
      8,
      signed = true,
      Vector.fill(4)(Vector(0xfe, 0xff, 0xfe, 0xff)).flatten.map(BigInt(_))
    ),
    BlockOffsetHuffmanTestProfile(
      "SInt16",
      16,
      signed = true,
      Vector(0xfffe, 0xffff, 0xfffe, 0xffff, 0xfffc, 0xfffd, 0xfffc, 0xfffd)
        .map(BigInt(_))
    ),
    BlockOffsetHuffmanTestProfile(
      "UInt32",
      32,
      signed = false,
      Vector(
        BigInt("ffffff00", 16), BigInt("ffffff01", 16),
        BigInt("ffffff00", 16), BigInt("ffffff01", 16),
        BigInt("7fffff00", 16), BigInt("7fffff01", 16),
        BigInt("7fffff00", 16), BigInt("7fffff01", 16))
    ),
    BlockOffsetHuffmanTestProfile(
      "SInt32",
      32,
      signed = true,
      Vector(
        BigInt("fffffffe", 16), BigInt("ffffffff", 16),
        BigInt("fffffffe", 16), BigInt("ffffffff", 16),
        BigInt("fffffffc", 16), BigInt("fffffffd", 16),
        BigInt("fffffffc", 16), BigInt("fffffffd", 16))
    )
  )

  profiles.foreach { profile =>
    it should s"round-trip the ${profile.name} compressed profile under stalls" in {
      test(new BlockOffsetHuffmanProfileHarness(
        sampleBits = profile.bits,
        signedData = profile.signed
      )).withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq(
          "--output-split", "0", "--output-split-cfuncs", "0"))
      )) { dut =>
        val random = new Random(
          0x424f4800L + profile.bits + (if (profile.signed) 1 else 0))
        val frameId = 110 + profile.bits + (if (profile.signed) 1 else 0)

        dut.io.compressCfg.valid.poke(false.B)
        dut.io.decompressCfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.compressResult.ready.poke(false.B)
        dut.io.decompressResult.ready.poke(false.B)

        dut.io.compressCfg.bits.frame.contractVersion.poke(
          ProtocolVersion.current.U)
        dut.io.compressCfg.bits.frame.frameId.poke(frameId.U)
        dut.io.compressCfg.bits.frame.inputCountKnown.poke(true.B)
        dut.io.compressCfg.bits.frame.inputItemCount.poke(
          profile.samples.size.U)
        dut.io.compressCfg.bits.frame.sourceCountKnown.poke(true.B)
        dut.io.compressCfg.bits.frame.sourceItemCount.poke(
          profile.samples.size.U)
        dut.io.compressCfg.bits.frame.elementBits.poke(profile.bits.U)
        dut.io.compressCfg.bits.frame.signedData.poke(profile.signed.B)
        dut.io.compressCfg.bits.frame.flags.poke(0.U)
        dut.io.compressCfg.bits.blockSize.poke(4.U)

        dut.io.decompressCfg.bits.contractVersion.poke(
          ProtocolVersion.current.U)
        dut.io.decompressCfg.bits.frameId.poke(frameId.U)
        dut.io.decompressCfg.bits.inputCountKnown.poke(false.B)
        dut.io.decompressCfg.bits.inputItemCount.poke(0.U)
        dut.io.decompressCfg.bits.sourceCountKnown.poke(true.B)
        dut.io.decompressCfg.bits.sourceItemCount.poke(profile.samples.size.U)
        dut.io.decompressCfg.bits.elementBits.poke(profile.bits.U)
        dut.io.decompressCfg.bits.signedData.poke(profile.signed.B)
        dut.io.decompressCfg.bits.flags.poke(0.U)

        while (!dut.io.compressCfg.ready.peek().litToBoolean ||
            !dut.io.decompressCfg.ready.peek().litToBoolean) dut.clock.step()
        dut.io.compressCfg.valid.poke(true.B)
        dut.io.decompressCfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.compressCfg.valid.poke(false.B)
        dut.io.decompressCfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var inputIndex = 0
        var holding = false
        var compressorSeen = false
        var decompressorSeen = false
        var cycles = 0
        while ((!compressorSeen || !decompressorSeen) && cycles < 100000) {
          if (!holding && inputIndex < profile.samples.size &&
              random.nextInt(3) != 0) holding = true
          if (holding) {
            pokeSampleBeat(
              dut.io.in.bits,
              profile.samples(inputIndex),
              start = inputIndex == 0,
              end = inputIndex == profile.samples.size - 1)
            dut.io.in.valid.poke(true.B)
          } else dut.io.in.valid.poke(false.B)

          dut.io.out.ready.poke((random.nextInt(4) != 0).B)
          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          val outputFire = dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
          if (outputFire) {
            dut.io.out.bits.nSamples.expect(1.U)
            observed += dut.io.out.bits.samples(0).peek().litValue
          }
          if (dut.io.compressResult.valid.peek().litToBoolean) {
            dut.io.compressResult.bits.status.expect(StreamStatus.Success)
            dut.io.compressResult.bits.blockCount.expect(((profile.samples.size + 3) / 4).U)
            compressorSeen = true
          }
          if (dut.io.decompressResult.valid.peek().litToBoolean) {
            dut.io.decompressResult.bits.status.expect(StreamStatus.Success)
            dut.io.decompressResult.bits.blockCount.expect(((profile.samples.size + 3) / 4).U)
            decompressorSeen = true
          }

          dut.clock.step()
          if (inputFire) {
            inputIndex += 1
            holding = false
          }
          cycles += 1
        }

        assert(cycles < 100000, profile.name + " BOH1 pair timed out")
        assert(inputIndex == profile.samples.size)
        assert(observed.toVector == profile.samples)
      }
    }
  }
}
