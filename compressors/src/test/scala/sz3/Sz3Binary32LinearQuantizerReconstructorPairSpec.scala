/*
 * ReMoZ | sz3 | Sz3Binary32LinearQuantizerReconstructorPairSpec
 *
 * - Reproduce every forward candidate and exact raw escape.
 * - Remain connected over randomized finite source and prediction values.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private final class Sz3Binary32QuantizationPairResult extends Bundle {
  val quantIndex = UInt(16.W)
  val unpredictable = Bool()
  val forwardReconstructedBits = UInt(32.W)
  val inverseReconstructedBits = UInt(32.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

/** Test-only direct wiring proof for the reciprocal quantization services. */
private final class Sz3Binary32LinearQuantizationPairHarness extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3Binary32QuantizerConfig))
    val in = Flipped(Decoupled(new Sz3Binary32PredictionResult))
    val out = Decoupled(new Sz3Binary32QuantizationPairResult)
  })

  private val forward = Module(new Sz3Binary32LinearQuantizer)
  private val inverse = Module(new Sz3Binary32LinearReconstructor)
  private val predictedReg = Reg(UInt(32.W))
  private val forwardBitsReg = Reg(UInt(32.W))
  private val indexReg = Reg(UInt(16.W))
  private val rawReg = RegInit(false.B)

  // An atomic configuration fork prevents either child from observing a frame
  // configuration unless the other child accepts the same record that cycle.
  io.cfg.ready := forward.io.cfg.ready && inverse.io.cfg.ready
  forward.io.cfg.valid := io.cfg.valid && inverse.io.cfg.ready
  inverse.io.cfg.valid := io.cfg.valid && forward.io.cfg.ready
  forward.io.cfg.bits := io.cfg.bits
  inverse.io.cfg.bits := io.cfg.bits

  forward.io.in <> io.in
  when(io.in.fire) { predictedReg := io.in.bits.predictedBits }

  inverse.io.in.valid := forward.io.out.valid
  forward.io.out.ready := inverse.io.in.ready
  inverse.io.in.bits.quantIndex := forward.io.out.bits.quantIndex
  inverse.io.in.bits.predictedBits := predictedReg
  inverse.io.in.bits.unpredictableBits :=
    forward.io.out.bits.unpredictableBits
  inverse.io.in.bits.arithmeticExceptionFlags :=
    forward.io.out.bits.arithmeticExceptionFlags
  inverse.io.in.bits.isValid := forward.io.out.bits.isValid
  inverse.io.in.bits.status := forward.io.out.bits.status
  inverse.io.in.bits.frameStart := forward.io.out.bits.frameStart
  inverse.io.in.bits.frameEnd := forward.io.out.bits.frameEnd
  when(forward.io.out.fire) {
    forwardBitsReg := forward.io.out.bits.reconstructedBits
    indexReg := forward.io.out.bits.quantIndex
    rawReg := forward.io.out.bits.unpredictable
  }

  io.out.valid := inverse.io.out.valid
  inverse.io.out.ready := io.out.ready
  io.out.bits.quantIndex := indexReg
  io.out.bits.unpredictable := rawReg
  io.out.bits.forwardReconstructedBits := forwardBitsReg
  io.out.bits.inverseReconstructedBits :=
    inverse.io.out.bits.reconstructedBits
  io.out.bits.frameStart := inverse.io.out.bits.frameStart
  io.out.bits.frameEnd := inverse.io.out.bits.frameEnd

  when(forward.io.cfgError.valid || inverse.io.cfgError.valid ||
      inverse.io.error.valid) {
    assert(false.B, "legal pair-harness traffic must not produce an error")
  }
}

class Sz3Binary32LinearQuantizerReconstructorPairSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SZ3 binary32 linear quantizer/reconstructor pair"

  private def bits(value: Float): Long =
    java.lang.Float.floatToRawIntBits(value).toLong & 0xffffffffL

  private def transact(
      dut: Sz3Binary32LinearQuantizationPairHarness,
      original: Long,
      predicted: Long,
      bound: Long
  ): (Int, Boolean) = {
    dut.io.cfg.valid.poke(true.B)
    dut.io.cfg.bits.frameId.poke(19.U)
    dut.io.cfg.bits.errorBoundBits.poke(bound.U)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.originalBits.poke(original.U)
    dut.io.in.bits.predictedBits.poke(predicted.U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.bits.status.poke(modularhwcomp.protocol.StreamStatus.Success)
    dut.io.in.bits.frameStart.poke(true.B)
    dut.io.in.bits.frameEnd.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var cycles = 0
    while (!dut.io.out.valid.peek().litToBoolean && cycles < 400) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 400, "quantization round trip timed out")
    val forward = dut.io.out.bits.forwardReconstructedBits.peek()
      .litValue.longValue
    val inverse = dut.io.out.bits.inverseReconstructedBits.peek()
      .litValue.longValue
    assert(inverse == forward,
      f"inverse 0x$inverse%08x != forward 0x$forward%08x")
    val result = (
      dut.io.out.bits.quantIndex.peek().litValue.toInt,
      dut.io.out.bits.unpredictable.peek().litToBoolean
    )
    dut.clock.step()
    result
  }

  it should "reproduce every forward candidate and exact raw escape" in {
    test(new Sz3Binary32LinearQuantizationPairHarness) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val examples = Vector(
        (bits(12.25f), bits(10.0f), bits(0.5f)),
        (bits(-12.25f), bits(-10.0f), bits(0.5f)),
        (bits(10.0f), bits(10.0f), bits(1.0f)),
        (0x7fc12345L, bits(1.0f), bits(0.25f)),
        (0xff800000L, bits(1.0f), bits(0.25f)),
        (0x80000000L, 0L, bits(0.25f)),
        (0x00000001L, 0L, 0x00000001L)
      )
      examples.foreach { case (original, predicted, bound) =>
        transact(dut, original, predicted, bound)
      }
    }
  }

  it should "remain connected over randomized finite source and prediction values" in {
    test(new Sz3Binary32LinearQuantizationPairHarness) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      val random = new Random(0x533350414952L)
      val bounds = Vector(0.125f, 0.5f, 1.0f, 16.0f).map(bits)
      for (_ <- 0 until 80) {
        val original = bits((random.nextFloat() - 0.5f) * 100000.0f)
        val predicted = bits((random.nextFloat() - 0.5f) * 100000.0f)
        transact(dut, original, predicted,
          bounds(random.nextInt(bounds.size)))
      }
    }
  }
}
