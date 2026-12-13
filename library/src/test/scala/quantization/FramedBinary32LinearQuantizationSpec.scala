/*
 * ReMoZ | quantization | FramedBinary32LinearQuantizationSpec
 *
 * - Match all official MGARD indices under output stalls.
 * - Match all official MGARD dequantized coefficients.
 */

package modularhwcomp.quantization

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import java.nio.{ByteBuffer, ByteOrder}
import modularhwcomp.testutil.Mgard64Reference
import modularhwcomp.testutil.ReadyValidFrameLifecycleMonitor
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Full upstream MGARD vectors, stalls, framing, and rejection checks. */
class FramedBinary32LinearQuantizationSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val quantum = BigInt("3895cbed", 16)

  private def words32(fileName: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(
      Mgard64Reference.bytes(fileName)).order(ByteOrder.LITTLE_ENDIAN)
    (0 until 64).map(_ => BigInt(bytes.getInt() & 0xffffffffL))
  }

  private def words64(fileName: String): IndexedSeq[BigInt] = {
    val bytes = ByteBuffer.wrap(
      Mgard64Reference.bytes(fileName)).order(ByteOrder.LITTLE_ENDIAN)
    val mask = (BigInt(1) << 64) - 1
    (0 until 64).map(_ => BigInt(bytes.getLong()) & mask)
  }

  behavior of "framed binary32 linear quantization"

  it should "match all official MGARD indices under output stalls" in {
    val input = words32("multilevel_coefficients_fp32.bin")
    val expected = words64("quantized_i64.bin")
    test(new FramedBinary32LinearQuantizerRna(64))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.bits.quantumBits.poke(quantum.U)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[BigInt]
        var stalledValidClocks = 0
        def await(where: String)(p: => Boolean): Unit = {
          var ticks = 0
          while (!p && ticks < 256) { dut.clock.step(); ticks += 1 }
          assert(p, s"no $where after $ticks clocks")
        }
        input.indices.foreach { index =>
          dut.io.out.ready.poke(false.B)
          await("input readiness")(dut.io.in.ready.peek().litToBoolean)
          dut.io.in.bits.samples(0).poke(input(index).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 63).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          await("valid output")(dut.io.out.valid.peek().litToBoolean)
          def checkHeld(): Unit = {
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.codes(0).expect(expected(index).U)
            dut.io.out.bits.nCodes.expect(1.U)
            dut.io.out.bits.frameStart.expect((index == 0).B)
            dut.io.out.bits.frameEnd.expect((index == 63).B)
          }
          // Stall an actually valid result, including the first and last beat.
          for (_ <- 0 until (1 + index % 4)) {
            checkHeld(); dut.clock.step(); stalledValidClocks += 1
          }
          checkHeld()
          dut.io.out.ready.poke(true.B)
          observed += dut.io.out.bits.codes(0).peek().litValue
          dut.clock.step()
        }
        assert(observed.toIndexedSeq == expected && stalledValidClocks == 160)
      }
  }

  it should "match all official MGARD dequantized coefficients" in {
    val input = words64("quantized_i64.bin")
    val expected = words32("dequantized_coefficients_fp32.bin")
    test(new FramedBinary32LinearDequantizerRne(64))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.bits.quantumBits.poke(quantum.U)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        input.indices.foreach { index =>
          while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
          dut.io.in.bits.codes(0).poke(input(index).U)
          dut.io.in.bits.nCodes.poke(1.U)
          dut.io.in.bits.frameStart.poke((index == 0).B)
          dut.io.in.bits.frameEnd.poke((index == 63).B)
          dut.io.in.valid.poke(true.B)
          dut.clock.step()
          dut.io.in.valid.poke(false.B)
          while (!dut.io.out.valid.peek().litToBoolean) dut.clock.step()
          dut.io.out.bits.samples(0).expect(expected(index).U)
          dut.io.out.bits.frameStart.expect((index == 0).B)
          dut.io.out.bits.frameEnd.expect((index == 63).B)
          dut.clock.step()
        }
      }
  }

  it should "reject an invalid quantum and malformed coefficient frame" in {
    test(new FramedBinary32LinearQuantizerRna(4)) { dut =>
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.cfg.bits.quantumBits.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.UnsupportedConfig)
      dut.io.cfg.bits.quantumBits.poke(quantum.U)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.bits.samples(0).poke(BigInt("3f800000", 16).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(false.B)
      dut.io.in.bits.frameEnd.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(
        modularhwcomp.protocol.StreamStatus.ProtocolViolation)
    }
  }

  it should "obey the shared frame lifecycle across stalls and reset epochs" in {
    test(new FramedBinary32LinearQuantizerRna(2)) { dut =>
      val lifecycle = new ReadyValidFrameLifecycleMonitor(
        "framed binary32 linear quantizer output")

      def outputPayload: BigInt =
        (dut.io.out.bits.codes(0).peek().litValue << 4) |
          (dut.io.out.bits.nCodes.peek().litValue << 2) |
          (if (dut.io.out.bits.frameStart.peek().litToBoolean) 2 else 0) |
          (if (dut.io.out.bits.frameEnd.peek().litToBoolean) 1 else 0)

      def tick(reset: Boolean = false): Unit = {
        lifecycle.observe(
          valid = dut.io.out.valid.peek().litToBoolean,
          ready = dut.io.out.ready.peek().litToBoolean,
          payload = outputPayload,
          items = dut.io.out.bits.nCodes.peek().litValue.toInt,
          frameStart = dut.io.out.bits.frameStart.peek().litToBoolean,
          frameEnd = dut.io.out.bits.frameEnd.peek().litToBoolean,
          reset = reset)
        dut.clock.step()
      }

      def configure(): Unit = {
        while (!dut.io.cfg.ready.peek().litToBoolean) tick()
        dut.io.cfg.bits.quantumBits.poke(BigInt("3f800000", 16).U)
        dut.io.cfg.valid.poke(true.B)
        tick()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(value: BigInt, start: Boolean, end: Boolean): Unit = {
        while (!dut.io.in.ready.peek().litToBoolean) tick()
        dut.io.in.bits.samples(0).poke(value.U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.valid.poke(true.B)
        tick()
        dut.io.in.valid.poke(false.B)
      }

      def awaitOutput(): Unit = {
        var cycles = 0
        while (!dut.io.out.valid.peek().litToBoolean && cycles < 200) {
          tick()
          cycles += 1
        }
        assert(cycles < 200, "monitored framed quantizer did not respond")
      }

      def acceptOutput(stallCycles: Int): Unit = {
        awaitOutput()
        (0 until stallCycles).foreach(_ => tick())
        dut.io.out.ready.poke(true.B)
        tick()
        dut.io.out.ready.poke(false.B)
      }

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      configure()
      send(BigInt("3f800000", 16), start = true, end = false)
      acceptOutput(stallCycles = 3)
      send(BigInt("40000000", 16), start = false, end = true)
      acceptOutput(stallCycles = 2)

      // Accept the first result of another frame, then abandon that frame at
      // reset; the next epoch must not inherit its framing reservation.
      configure()
      send(BigInt("40400000", 16), start = true, end = false)
      acceptOutput(stallCycles = 1)
      dut.reset.poke(true.B)
      tick(reset = true)
      dut.reset.poke(false.B)
      tick()

      lifecycle.requireDrained()
      assert(lifecycle.transferCount == 3)
      assert(lifecycle.frameCount == 1)
      assert(lifecycle.itemCount == 3)
      assert(lifecycle.resetCount == 1)
    }
  }
}
