/*
 * ReMoZ | peh | PredictiveEscapeSemanticRoundTripSpec
 *
 * - Retain bounded reconstructed feedback through all stream stalls.
 */

package modularhwcomp.families.predictiveescapehuffman

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding.{DenseSideJoiner, DenseSideSplitter}
import modularhwcomp.protocol._
import modularhwcomp.testutil.PredictiveEscapeGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** PEH1 semantic composition with independently stalled dense and side paths. */
class PredictiveEscapeSemanticHarness(
    sampleBits: Int,
    signedData: Boolean,
    maxFrameSamples: Int
) extends Module {
  val io = IO(new Bundle {
    val config = Flipped(Decoupled(
      new PredictiveEscapeConfig(maxFrameSamples, sampleBits)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val denseGate = Input(Bool())
    val sideGate = Input(Bool())
    val error = Output(Bool())
  })

  private val mapper = Module(new PredictiveEscapeMapper(
    sampleBits, signedData, maxFrameSamples))
  private val splitter = Module(new DenseSideSplitter(7, sampleBits))
  private val denseQueue = Module(new Queue(
    new DenseSideDenseBeat(7), entries = 4))
  private val sideQueue = Module(new Queue(
    new DenseSideValue(sampleBits), entries = 4))
  private val joiner = Module(new DenseSideJoiner(7, sampleBits))
  private val reconstructor = Module(new PredictiveEscapeReconstructor(
    sampleBits, signedData, maxFrameSamples))

  mapper.io.config.bits := io.config.bits
  reconstructor.io.config.bits := io.config.bits
  mapper.io.config.valid := io.config.valid && reconstructor.io.config.ready
  reconstructor.io.config.valid := io.config.valid && mapper.io.config.ready
  io.config.ready := mapper.io.config.ready && reconstructor.io.config.ready

  mapper.io.in <> io.in
  splitter.io.in <> mapper.io.out
  denseQueue.io.enq <> splitter.io.dense
  sideQueue.io.enq <> splitter.io.side

  joiner.io.dense.valid := denseQueue.io.deq.valid && io.denseGate
  joiner.io.dense.bits := denseQueue.io.deq.bits
  denseQueue.io.deq.ready := joiner.io.dense.ready && io.denseGate
  joiner.io.side.valid := sideQueue.io.deq.valid && io.sideGate
  joiner.io.side.bits := sideQueue.io.deq.bits
  sideQueue.io.deq.ready := joiner.io.side.ready && io.sideGate

  reconstructor.io.in <> joiner.io.out
  io.out <> reconstructor.io.out
  io.error := mapper.io.error.valid || splitter.io.error.valid ||
    reconstructor.io.error.valid
}

class PredictiveEscapeSemanticRoundTripSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "PEH1 semantic composition"

  it should "retain bounded reconstructed feedback through all stream stalls" in {
    val random = new Random(0x50454852)
    val samples = Vector.tabulate(129) { index =>
      if (index % 31 == 0) BigInt(random.nextInt(65536))
      else BigInt((30000 + index * 7 + random.nextInt(7) - 3) & 0xffff)
    }
    val errorBound = BigInt(3)
    val restartInterval = 16
    val expected = PredictiveEscapeGolden.encode(
      samples, 16, signed = false, errorBound, restartInterval)

    test(new PredictiveEscapeSemanticHarness(
      16, signedData = false, maxFrameSamples = 256)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.denseGate.poke(false.B)
      dut.io.sideGate.poke(false.B)
      dut.io.config.valid.poke(true.B)
      dut.io.config.bits.frameId.poke(17.U)
      dut.io.config.bits.sampleCount.poke(samples.size.U)
      dut.io.config.bits.errorBound.poke(errorBound.U)
      dut.io.config.bits.restartInterval.poke(restartInterval.U)
      dut.io.config.ready.expect(true.B)
      dut.clock.step()
      dut.io.config.valid.poke(false.B)

      var sent = 0
      var received = 0
      var holding = false
      var cycles = 0
      while (received < samples.size && cycles < 20000) {
        if (!holding && sent < samples.size && random.nextBoolean()) holding = true
        if (holding) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.samples(0).poke(samples(sent).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.denseGate.poke(random.nextBoolean().B)
        dut.io.sideGate.poke(random.nextBoolean().B)
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (dut.io.out.valid.peek().litToBoolean) {
          dut.io.out.bits.samples(0).expect(expected(received).reconstructed.U)
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == samples.size - 1).B)
        }
        dut.io.error.expect(false.B)

        dut.clock.step()
        if (inFire) { sent += 1; holding = false }
        if (outFire) received += 1
        cycles += 1
      }

      assert(cycles < 20000)
      assert(sent == samples.size)
      assert(received == samples.size)
      samples.zip(expected).foreach { case (original, atom) =>
        assert((original - atom.reconstructed).abs <= errorBound)
        if (atom.side.nonEmpty) assert(original == atom.reconstructed)
      }
    }
  }
}
