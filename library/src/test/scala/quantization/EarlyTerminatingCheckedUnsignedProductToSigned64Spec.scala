/*
 * ReMoZ | quantization | EarlyTerminatingCheckedUnsignedProductToSigned64Spec
 *
 * - Use exactly max one or code bit length iterations.
 * - Preserve exact limit, overflow, and unsupported results.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

private final class CheckedProductABResult extends Bundle {
  val fixed = new CheckedUnsignedProductToSigned64Result
  val early = new CheckedUnsignedProductToSigned64Result
}

/**
  * Test-only lockstep shell.  The early result is deliberately backpressured
  * until the fixed-64 baseline finishes, proving that the optimized service
  * retains its response while both arithmetic results are compared atomically.
  */
private final class CheckedProductABHarness extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new CheckedUnsignedProductToSigned64Request))
    val out = Decoupled(new CheckedProductABResult)
  })

  private val fixed = Module(new IterativeCheckedUnsignedProductToSigned64)
  private val early =
    Module(new EarlyTerminatingCheckedUnsignedProductToSigned64)

  io.in.ready := fixed.io.in.ready && early.io.in.ready
  fixed.io.in.valid := io.in.valid && early.io.in.ready
  early.io.in.valid := io.in.valid && fixed.io.in.ready
  fixed.io.in.bits := io.in.bits
  early.io.in.bits := io.in.bits

  io.out.valid := fixed.io.out.valid && early.io.out.valid
  io.out.bits.fixed := fixed.io.out.bits
  io.out.bits.early := early.io.out.bits
  fixed.io.out.ready := io.out.ready && early.io.out.valid
  early.io.out.ready := io.out.ready && fixed.io.out.valid
}

class EarlyTerminatingCheckedUnsignedProductToSigned64Spec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "EarlyTerminatingCheckedUnsignedProductToSigned64"

  import CheckedUnsignedProductToSigned64Oracle._

  private def initialize(
      dut: EarlyTerminatingCheckedUnsignedProductToSigned64
  ): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.base.poke(0.S)
    dut.io.in.bits.code.poke(0.U)
    dut.io.in.bits.step.poke(1.U)
    dut.io.out.ready.poke(false.B)
  }

  private def expectedPostHandshakeClocks(
      code: BigInt,
      step: BigInt
  ): Int =
    if (step == 0) 0 else math.max(1, code.bitLength) + 1

  private def submitAndAwait(
      dut: EarlyTerminatingCheckedUnsignedProductToSigned64,
      base: BigInt,
      code: BigInt,
      step: BigInt
  ): (Result, Int) = {
    val expected = evaluate(base, code, step)
    dut.io.out.ready.poke(false.B)
    dut.io.in.valid.poke(true.B)
    dut.io.in.bits.base.poke(base.S(64.W))
    dut.io.in.bits.code.poke(code.U(64.W))
    dut.io.in.bits.step.poke(step.U(64.W))
    dut.io.in.ready.expect(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var clocks = 0
    while (!dut.io.out.valid.peek().litToBoolean) {
      assert(clocks < 66, s"response timeout for code=$code step=$step")
      dut.clock.step()
      clocks += 1
    }

    assert(clocks == expectedPostHandshakeClocks(code, step),
      s"code=$code step=$step clocks=$clocks")
    dut.io.out.bits.success.expect(expected.success.B)
    dut.io.out.bits.value.expect(expected.value.S(64.W))
    assert(dut.io.out.bits.status.peek().litValue == expected.status)
    dut.io.in.ready.expect(false.B)
    (expected, clocks)
  }

  private def retire(
      dut: EarlyTerminatingCheckedUnsignedProductToSigned64
  ): Unit = {
    dut.io.out.ready.poke(true.B)
    dut.clock.step()
    dut.io.out.valid.expect(false.B)
    dut.io.in.ready.expect(true.B)
    dut.io.out.ready.poke(false.B)
  }

  private def transact(
      dut: EarlyTerminatingCheckedUnsignedProductToSigned64,
      base: BigInt,
      code: BigInt,
      step: BigInt
  ): Result = {
    val (result, _) = submitAndAwait(dut, base, code, step)
    retire(dut)
    result
  }

  it should "use exactly max one or code bit length iterations" in {
    test(new EarlyTerminatingCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val codes = Seq(
        BigInt(0),
        BigInt(1),
        BigInt(2),
        BigInt(3),
        BigInt(4),
        BigInt(255),
        BigInt(256),
        BigInt(1) << 62,
        BigInt(1) << 63,
        MaximumUInt64
      )
      codes.foreach { code =>
        val (_, clocks) = submitAndAwait(dut, -17, code, 1)
        assert(clocks == math.max(1, code.bitLength) + 1)
        retire(dut)
      }
    }
  }

  it should "preserve exact limit, overflow, and unsupported results" in {
    test(new EarlyTerminatingCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val cases = Seq(
        (BigInt(0), BigInt(0), BigInt(1)),
        (MinimumSigned64, BigInt(0), MaximumUInt64),
        (MaximumSigned64, BigInt(0), MaximumUInt64),
        (BigInt(-5), BigInt(2), BigInt(3)),
        (BigInt(0), MaximumSigned64, BigInt(1)),
        (BigInt(1), MaximumSigned64, BigInt(1)),
        (MaximumSigned64 - 7, BigInt(7), BigInt(1)),
        (MaximumSigned64 - 7, BigInt(8), BigInt(1)),
        (BigInt(0), BigInt(1), BigInt(1) << 63),
        (BigInt(0), MaximumUInt64, MaximumUInt64),
        (BigInt(77), MaximumUInt64, BigInt(0))
      )
      cases.foreach { case (base, code, step) =>
        assert(transact(dut, base, code, step) == evaluate(base, code, step))
      }
    }
  }

  it should "hold an early result stable and prohibit same-edge turnover" in {
    test(new EarlyTerminatingCheckedUnsignedProductToSigned64) { dut =>
      initialize(dut)
      val (expected, clocks) = submitAndAwait(dut, -11, 9, 7)
      assert(clocks == 5)
      for (cycle <- 0 until 7) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.success.expect(expected.success.B)
        dut.io.out.bits.value.expect(expected.value.S(64.W))
        dut.io.out.bits.status.expect(StreamStatus.Success)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.base.poke((cycle - 3).S(64.W))
        dut.io.in.bits.code.poke((cycle + 1).U)
        dut.io.in.bits.step.poke((cycle + 2).U)
        dut.io.in.ready.expect(false.B)
        dut.clock.step()
      }

      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(false.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.in.ready.expect(true.B)
      dut.io.out.ready.poke(false.B)

      // The request held throughout retirement is accepted only now.
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      var guard = 0
      while (!dut.io.out.valid.peek().litToBoolean) {
        assert(guard < 66)
        dut.clock.step()
        guard += 1
      }
      dut.io.out.bits.status.expect(StreamStatus.Success)
    }
  }

  it should "match the fixed baseline and BigInt oracle on randomized requests" in {
    test(new CheckedProductABHarness) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.in.bits.base.poke(0.S)
      dut.io.in.bits.code.poke(0.U)
      dut.io.in.bits.step.poke(1.U)
      dut.io.out.ready.poke(false.B)

      val random = new Random(0x4541524c59L)
      val edgeCases = Vector(
        (MinimumSigned64, BigInt(0), MaximumUInt64),
        (MaximumSigned64, BigInt(0), MaximumUInt64),
        (BigInt(0), MaximumSigned64, BigInt(1)),
        (BigInt(0), MaximumSigned64 + 1, BigInt(1)),
        (BigInt(-1), MaximumSigned64, BigInt(1)),
        (BigInt(0), MaximumUInt64, MaximumUInt64),
        (BigInt(1), BigInt(1), BigInt(0))
      )
      val randomCases = Vector.fill(192) {
        val base = BigInt(random.nextLong())
        val code =
          if (random.nextBoolean()) BigInt(20, random)
          else BigInt(64, random)
        val step =
          if (random.nextInt(16) == 0) BigInt(0)
          else BigInt(64, random) | 1
        (base, code, step)
      }

      (edgeCases ++ randomCases).foreach { case (base, code, step) =>
        val expected = evaluate(base, code, step)
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.base.poke(base.S(64.W))
        dut.io.in.bits.code.poke(code.U(64.W))
        dut.io.in.bits.step.poke(step.U(64.W))
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)

        var guard = 0
        while (!dut.io.out.valid.peek().litToBoolean) {
          assert(guard < 66, s"A/B timeout for base=$base code=$code step=$step")
          dut.clock.step()
          guard += 1
        }

        Seq(dut.io.out.bits.fixed, dut.io.out.bits.early).foreach { result =>
          result.success.expect(expected.success.B)
          result.value.expect(expected.value.S(64.W))
          assert(result.status.peek().litValue == expected.status)
        }

        // Keep both results reserved for two extra clocks before atomic retire.
        dut.clock.step(2)
        dut.io.out.valid.expect(true.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
        dut.io.out.valid.expect(false.B)
        dut.io.in.ready.expect(true.B)
      }
    }
  }
}
