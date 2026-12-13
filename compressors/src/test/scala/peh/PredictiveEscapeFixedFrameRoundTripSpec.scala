/*
 * ReMoZ | peh | PredictiveEscapeFixedFrameRoundTripSpec
 *
 * - Preserve the error bound through randomized source, record, and sink stalls.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding.{
  FixedWidthDenseSideFramePacker,
  FixedWidthDenseSideFrameUnpacker
}
import modularhwcomp.protocol._
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Full semantic/storage/fixed-width PEH1 composition before byte formatting. */
class PredictiveEscapeFixedFrameHarness(
    sampleBits: Int,
    signedData: Boolean,
    maxFrameSamples: Int
) extends Module {
  private val metadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val packedGate = Input(Bool())
    val replayGate = Input(Bool())
    val error = Output(Bool())
  })

  private val mapper = Module(new PredictiveEscapeMapper(
    sampleBits, signedData, maxFrameSamples))
  private val writer = Module(new PredictiveEscapeFrameWriter(
    sampleBits, signedData, maxFrameSamples))
  private val packer = Module(new FixedWidthDenseSideFramePacker(
    7, sampleBits, maxFrameSamples, maxFrameSamples,
    frameIdBits = 16, metadataBits = metadataBits))
  private val unpacker = Module(new FixedWidthDenseSideFrameUnpacker(
    7, sampleBits, maxFrameSamples, maxFrameSamples,
    frameIdBits = 16, metadataBits = metadataBits))
  private val reader = Module(new PredictiveEscapeFrameReader(
    sampleBits, signedData, maxFrameSamples))
  private val reconstructor = Module(new PredictiveEscapeReconstructor(
    sampleBits, signedData, maxFrameSamples))

  // The mapper and collector must observe exactly the same command. The atomic
  // fork prevents either branch from accepting the command independently.
  mapper.io.config.bits := io.config.bits
  writer.io.config.bits := io.config.bits
  mapper.io.config.valid := io.config.valid && writer.io.config.ready
  writer.io.config.valid := io.config.valid && mapper.io.config.ready
  io.config.ready := mapper.io.config.ready && writer.io.config.ready

  mapper.io.in <> io.in
  writer.io.in <> mapper.io.out
  packer.io.in <> writer.io.out

  unpacker.io.in.valid := packer.io.out.valid && io.packedGate
  unpacker.io.in.bits := packer.io.out.bits
  packer.io.out.ready := unpacker.io.in.ready && io.packedGate

  reader.io.in.valid := unpacker.io.out.valid && io.replayGate
  reader.io.in.bits := unpacker.io.out.bits
  unpacker.io.out.ready := reader.io.in.ready && io.replayGate

  reconstructor.io.config <> reader.io.config
  reconstructor.io.in <> reader.io.out
  io.out <> reconstructor.io.out

  io.error := mapper.io.error.valid || writer.io.error.valid ||
    packer.io.error.valid || unpacker.io.error.valid ||
    reader.io.error.valid || reconstructor.io.error.valid
}

class PredictiveEscapeFixedFrameRoundTripSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PEH1 fixed-width stored-frame composition"

  it should "preserve the error bound through randomized source, record, and sink stalls" in {
    val random = new Random(0x50454846)
    val samples = Vector.tabulate(33) { index =>
      if (index % 11 == 0) BigInt(random.nextInt(65536))
      else BigInt((28000 + index * 13 + random.nextInt(11) - 5) & 0xffff)
    }
    val errorBound = BigInt(3)
    val restartInterval = 8
    val expected = PredictiveEscapeGolden.encode(
      samples,
      bits = 16,
      signed = false,
      errorBound,
      restartInterval
    )

    test(new PredictiveEscapeFixedFrameHarness(
      16, signedData = false, maxFrameSamples = 64
    )) { dut =>
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(23.U)
      dut.io.config.bits.sampleCount.poke(samples.size.U)
      dut.io.config.bits.errorBound.poke(errorBound.U)
      dut.io.config.bits.restartInterval.poke(restartInterval.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.packedGate.poke(false.B)
      dut.io.replayGate.poke(false.B)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < samples.size && cycles < 20000) {
        if (!holding && sent < samples.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.samples(0).poke(samples(sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.packedGate.poke(random.nextBoolean().B)
        dut.io.replayGate.poke(random.nextBoolean().B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect(expected(received).reconstructed.U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == samples.size - 1).B)
        }
        dut.io.error.expect(false.B)

        dut.clock.step()
        if (inputFire) {
          sent += 1
          holding = false
        }
        if (outputFire) received += 1
        cycles += 1
      }

      assert(cycles < 20000)
      assert(sent == samples.size)
      assert(received == samples.size)
      samples.zip(expected).foreach { case (original, atom) =>
        assert((original - atom.reconstructed).abs <= errorBound)
      }
    }
  }
}
