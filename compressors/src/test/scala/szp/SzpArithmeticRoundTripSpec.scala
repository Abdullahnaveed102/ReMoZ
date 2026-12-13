/*
 * ReMoZ | szp | SzpArithmeticRoundTripSpec
 *
 * - Round-trip repeated 16- and 32-bit frames within the rational bound.
 */

package modularhwcomp.families.szp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.families.szp.{SzpSignMagnitudeJoiner, SzpSignMagnitudeSplitter}
import modularhwcomp.families.szp.{SzpQuantizedDeltaDecoder, SzpQuantizedDeltaEncoder}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of all six paired SZp arithmetic modules. */
class SzpArithmeticRoundTripHarness(sampleBits: Int) extends Module {
  val io = IO(new Bundle {
    val cfg   = Flipped(Decoupled(new SzpRationalConfig))
    val in    = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out   = Decoupled(new SampleBeat(1, sampleBits))
    val error = Output(Bool())
  })

  val quant = Module(new SzpRationalQuantizer(sampleBits))
  val delta = Module(new SzpQuantizedDeltaEncoder)
  val split = Module(new SzpSignMagnitudeSplitter)
  val join = Module(new SzpSignMagnitudeJoiner)
  val deltaInverse = Module(new SzpQuantizedDeltaDecoder)
  val dequant = Module(new SzpRationalDequantizer(sampleBits))

  val bothCfgReady = quant.io.cfg.ready && dequant.io.cfg.ready
  io.cfg.ready := bothCfgReady
  quant.io.cfg.valid := io.cfg.valid && dequant.io.cfg.ready
  dequant.io.cfg.valid := io.cfg.valid && quant.io.cfg.ready
  quant.io.cfg.bits := io.cfg.bits
  dequant.io.cfg.bits := io.cfg.bits

  quant.io.in <> io.in
  delta.io.in <> quant.io.out
  split.io.in <> delta.io.out
  join.io.in <> split.io.out
  deltaInverse.io.in <> join.io.out
  dequant.io.in <> deltaInverse.io.out
  io.out <> dequant.io.out
  io.error := quant.io.error.valid || split.io.error.valid || join.io.error.valid ||
    deltaInverse.io.error.valid || dequant.io.error.valid
}

/** Randomized-stall proof that the arithmetic composition preserves its bound. */
class SzpArithmeticRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the composed SZp arithmetic slice"

  it should "round-trip repeated 16- and 32-bit frames within the rational bound" in {
    Seq(16, 32).foreach { bits =>
      test(new SzpArithmeticRoundTripHarness(bits)) { dut =>
        val max = (BigInt(1) << bits) - 1
        val frames = Seq(
          Seq[BigInt](0, 1, 2, 9, 8, 100, 99),
          Seq[BigInt](max.min(100000), 77, 77, 5)
        )
        val random = new Random(0x535a5000L + bits)

        frames.zipWithIndex.foreach { case (values, frameIndex) =>
          dut.io.cfg.bits.frameId.poke((40 + frameIndex).U)
          dut.io.cfg.bits.errNumer.poke(3.U)
          dut.io.cfg.bits.errDenom.poke(2.U)
          dut.io.cfg.valid.poke(true.B)
          dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(false.B)
          while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)

          val observed = ArrayBuffer.empty[BigInt]
          var sent = 0
          var holding = false
          var cycles = 0
          while (observed.size < values.size && cycles < 2000) {
            if (!holding && sent < values.size && random.nextBoolean()) holding = true
            if (holding) {
              dut.io.in.bits.samples(0).poke(values(sent).U)
              dut.io.in.bits.nSamples.poke(1.U)
              dut.io.in.bits.frameStart.poke((sent == 0).B)
              dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
              dut.io.in.valid.poke(true.B)
            } else dut.io.in.valid.poke(false.B)
            dut.io.out.ready.poke(random.nextBoolean().B)

            val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
            val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
            if (outFire) observed += dut.io.out.bits.samples(0).peek().litValue
            dut.io.error.expect(false.B)
            dut.clock.step()
            if (inFire) { sent += 1; holding = false }
            cycles += 1
          }
          assert(cycles < 2000)
          assert(observed.size == values.size)
          values.zip(observed).foreach { case (source, decoded) =>
            assert(decoded <= source)
            assert(source - decoded <= 2, s"source=$source decoded=$decoded")
          }
        }
      }
    }
  }
}
