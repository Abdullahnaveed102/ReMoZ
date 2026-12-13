/*
 * ReMoZ | zfp | ZfpTransformRoundTripSpec
 *
 * - Round-trip repeated full and partial frames with independent stalls.
 */

package modularhwcomp.families.zfp

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.{BlockSample, SampleBeat}
import modularhwcomp.testutil.ZfpGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of the complete spatial-block transform boundary. */
class ZfpTransformRoundTripHarness extends Module {
  val io = IO(new Bundle {
    val in  = Flipped(Decoupled(new BlockSample(32)))
    val out = Decoupled(new SampleBeat(1, 32))
  })

  val collector = Module(new ZfpBlockCollector)
  val forward = Module(new ZfpReversibleLorenzoTransform)
  val inverse = Module(new ZfpInverseReversibleLorenzoTransform)
  val expander = Module(new ZfpBlockExpander)

  collector.io.in <> io.in
  forward.io.in <> collector.io.out
  inverse.io.in <> forward.io.out
  expander.io.in <> inverse.io.out
  io.out <> expander.io.out
}

/** Stresses partial padding, repeated frames, overflow, and every ready/valid edge. */
class ZfpTransformRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "zfp collector/transform/inverse/expander composition"

  private case class Frame(frameId: Int, values: Seq[BigInt])
  private case class Input(
      frameId: Int,
      blockIndex: Int,
      value: BigInt,
      blockStart: Boolean,
      blockEnd: Boolean,
      frameStart: Boolean,
      frameEnd: Boolean
  )

  it should "round-trip repeated full and partial frames with independent stalls" in {
    test(new ZfpTransformRoundTripHarness) { dut =>
      val random = new Random(0x2f0b10c)
      val frames = Seq(
        Frame(61, Seq[BigInt](1)),
        Frame(62, Seq[BigInt](10, 20)),
        Frame(63, Seq[BigInt](BigInt("ffffffff", 16), 0, 1)),
        Frame(64, Seq[BigInt](
          BigInt("80000000", 16), BigInt("7fffffff", 16), 0,
          BigInt("ffffffff", 16), 100, 99, 98, 97, 42
        )),
        Frame(65, Seq.fill(37)(BigInt(random.nextInt()) & ZfpGolden.Mask32))
      )
      val inputs = frames.flatMap { frame =>
        frame.values.zipWithIndex.map { case (value, index) =>
          Input(
            frame.frameId,
            index / 4,
            value,
            blockStart = index % 4 == 0,
            blockEnd = index % 4 == 3 || index == frame.values.size - 1,
            frameStart = index == 0,
            frameEnd = index == frame.values.size - 1
          )
        }
      }
      val expected = frames.flatMap { frame =>
        frame.values.zipWithIndex.map { case (value, index) =>
          (ZfpGolden.u32(value), index == 0, index == frame.values.size - 1)
        }
      }
      val observed = ArrayBuffer.empty[(BigInt, Boolean, Boolean)]
      var inputIndex = 0
      var holding = false
      var cycles = 0

      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      while (observed.size < expected.size && cycles < 20000) {
        if (!holding && inputIndex < inputs.size && random.nextBoolean()) holding = true
        if (holding) {
          val input = inputs(inputIndex)
          dut.io.in.bits.sample.poke(input.value.U)
          dut.io.in.bits.frameId.poke(input.frameId.U)
          dut.io.in.bits.blockIndex.poke(input.blockIndex.U)
          dut.io.in.bits.blockStart.poke(input.blockStart.B)
          dut.io.in.bits.blockEnd.poke(input.blockEnd.B)
          dut.io.in.bits.frameStart.poke(input.frameStart.B)
          dut.io.in.bits.frameEnd.poke(input.frameEnd.B)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean

        if (outFire) {
          dut.io.out.bits.nSamples.expect(1.U)
          observed += ((
            dut.io.out.bits.samples(0).peek().litValue,
            dut.io.out.bits.frameStart.peek().litToBoolean,
            dut.io.out.bits.frameEnd.peek().litToBoolean
          ))
        }

        dut.clock.step()
        if (inFire) {
          inputIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 20000, "zfp transform composition did not drain")
      assert(inputIndex == inputs.size)
      assert(observed.toSeq == expected)
    }
  }
}
