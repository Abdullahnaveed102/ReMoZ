/*
 * ReMoZ | szp | SzpSimpleIntRoundTripSpec
 *
 * - Round-trip repeated frames within the exact rational error bound.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Direct hardware compressor-to-decompressor composition with no test byte model. */
class SzpSimpleIntRoundTripHarness(
    sampleBits: Int,
    maxBlockSize: Int = 8,
    useSequentialMagnitudePacking: Boolean = false,
    useIterativeRational: Boolean = false,
    rationalDividerQuotientBitsPerCycle: Int = 1,
    useShiftReservoirUnpacking: Boolean = false,
    useShiftSignMagnitudeExpansion: Boolean = false,
    useSequentialSignUnpacking: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val compressorCfg = Flipped(Decoupled(new SzpCodecConfig(maxBlockSize)))
    val decompressorCfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val compressorResult = Decoupled(new FrameResult(1))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new SzpSimpleIntCompressor(
    sampleBits,
    maxBlockSize,
    outBytes = 4,
    useSequentialMagnitudePacker = useSequentialMagnitudePacking,
    useIterativeRationalQuantizer = useIterativeRational,
    useSequentialBitWidthDetector = useSequentialMagnitudePacking,
    rationalDividerQuotientBitsPerCycle = rationalDividerQuotientBitsPerCycle
  ))
  val decompressor = Module(new SzpSimpleIntDecompressor(
    sampleBits,
    maxBlockSize,
    inBytes = 4,
    useSequentialMagnitudeUnpacker =
      useSequentialMagnitudePacking && !useShiftReservoirUnpacking,
    useIterativeRationalDequantizer = useIterativeRational,
    rationalDividerQuotientBitsPerCycle = rationalDividerQuotientBitsPerCycle,
    useShiftReservoirMagnitudeUnpacker = useShiftReservoirUnpacking,
    useShiftSignMagnitudeExpander = useShiftSignMagnitudeExpansion,
    useSequentialSignUnpacker = useSequentialSignUnpacking
  ))
  compressor.io.cfg <> io.compressorCfg
  decompressor.io.cfg <> io.decompressorCfg
  compressor.io.in <> io.in
  decompressor.io.in <> compressor.io.out
  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** Repeated-frame randomized-stall validation of the complete hardware pair. */
class SzpSimpleIntRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete SZp hardware codec pair"

  it should "round-trip repeated frames within the exact rational error bound" in {
    Seq(16, 32).foreach { bits =>
      test(new SzpSimpleIntRoundTripHarness(
        bits,
        useSequentialMagnitudePacking = true,
        useIterativeRational = true,
        rationalDividerQuotientBitsPerCycle = 2,
        useShiftReservoirUnpacking = true,
        useShiftSignMagnitudeExpansion = true,
        useSequentialSignUnpacking = true
      )) { dut =>
        val frames = if (bits == 16) Seq(
          Seq[BigInt](10), Seq[BigInt](10, 10, 11, 300, 290, 65535))
        else Seq(Seq[BigInt](1000000),
          Seq[BigInt](1000000, 999999, 123456, 700000000))
        val random = new Random(0x535a5052L + bits)

        frames.zipWithIndex.foreach { case (values, frameIndex) =>
          val frameId = 70 + frameIndex
          dut.io.compressorCfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
          dut.io.compressorCfg.bits.frame.frameId.poke(frameId.U)
          dut.io.compressorCfg.bits.frame.inputCountKnown.poke(true.B)
          dut.io.compressorCfg.bits.frame.inputItemCount.poke(values.size.U)
          dut.io.compressorCfg.bits.frame.sourceCountKnown.poke(true.B)
          dut.io.compressorCfg.bits.frame.sourceItemCount.poke(values.size.U)
          dut.io.compressorCfg.bits.frame.elementBits.poke(bits.U)
          dut.io.compressorCfg.bits.frame.signedData.poke(false.B)
          dut.io.compressorCfg.bits.frame.flags.poke(0.U)
          dut.io.compressorCfg.bits.blockSize.poke(3.U)
          dut.io.compressorCfg.bits.errNumer.poke(3.U)
          dut.io.compressorCfg.bits.errDenom.poke(2.U)

          dut.io.decompressorCfg.bits.contractVersion.poke(ProtocolVersion.current.U)
          dut.io.decompressorCfg.bits.frameId.poke(frameId.U)
          dut.io.decompressorCfg.bits.inputCountKnown.poke(false.B)
          dut.io.decompressorCfg.bits.inputItemCount.poke(0.U)
          dut.io.decompressorCfg.bits.sourceCountKnown.poke(true.B)
          dut.io.decompressorCfg.bits.sourceItemCount.poke(values.size.U)
          dut.io.decompressorCfg.bits.elementBits.poke(bits.U)
          dut.io.decompressorCfg.bits.signedData.poke(false.B)
          dut.io.decompressorCfg.bits.flags.poke(0.U)
          dut.io.compressorCfg.valid.poke(true.B)
          dut.io.decompressorCfg.valid.poke(true.B)
          dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(false.B)
          dut.io.compressorResult.ready.poke(false.B)
          dut.io.decompressorResult.ready.poke(false.B)

          var compCfgDone = false
          var decompCfgDone = false
          while (!compCfgDone || !decompCfgDone) {
            compCfgDone ||= dut.io.compressorCfg.ready.peek().litToBoolean
            decompCfgDone ||= dut.io.decompressorCfg.ready.peek().litToBoolean
            dut.clock.step()
            if (compCfgDone) dut.io.compressorCfg.valid.poke(false.B)
            if (decompCfgDone) dut.io.decompressorCfg.valid.poke(false.B)
          }

          val observed = ArrayBuffer.empty[BigInt]
          var sent = 0
          var compDone = false
          var decompDone = false
          var cycles = 0
          while (!decompDone && cycles < 15000) {
            if (sent < values.size) {
              dut.io.in.bits.samples(0).poke(values(sent).U)
              dut.io.in.bits.nSamples.poke(1.U)
              dut.io.in.bits.frameStart.poke((sent == 0).B)
              dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
              dut.io.in.valid.poke(true.B)
            } else dut.io.in.valid.poke(false.B)
            dut.io.out.ready.poke(random.nextBoolean().B)
            dut.io.compressorResult.ready.poke(true.B)
            dut.io.decompressorResult.ready.poke(true.B)
            val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
            if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean)
              observed += dut.io.out.bits.samples(0).peek().litValue
            if (dut.io.compressorResult.valid.peek().litToBoolean) {
              dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
              compDone = true
            }
            if (dut.io.decompressorResult.valid.peek().litToBoolean) {
              dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
              decompDone = true
            }
            dut.clock.step()
            if (inFire) sent += 1
            cycles += 1
          }
          assert(cycles < 15000 && compDone && decompDone)
          assert(observed.size == values.size)
          values.zip(observed).foreach { case (source, decoded) =>
            assert(decoded <= source && source - decoded <= 2)
          }
        }
      }
    }
  }
}
