/*
 * ReMoZ | qsm | QuantizedSparseMapSimpleIntDecompressorSpec
 *
 * - Decode all modes under stalls with maximum absolute error one.
 * - Complete a valid header-only empty frame.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chiseltest._
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Decodes independent QSM1 bytes and checks the advertised error contract. */
class QuantizedSparseMapSimpleIntDecompressorSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "QuantizedSparseMapSimpleIntDecompressor"

  private val original = (0 until 16).map(_ % 10) ++
    Seq.tabulate(16)(index => if (index == 11) 255 else 0) ++ Seq(254)
  private val bytes = Seq(
    'Q', 'S', 'M', '1', 8, 16, 0, 0,
    1, 0, 0, 0, 33, 0, 0, 0, 0, 0, 0, 0,
    1, 16, 2, 0x50, 0xa9, 0x0f, 0x95,
    2, 16, 7, 0x00, 0x08, 0x55,
    0, 1, 0xfe
  )

  it should "decode all modes under stalls with maximum absolute error one" in {
    test(new QuantizedSparseMapSimpleIntDecompressor(
      sampleBits = 8,
      maxBlockSize = 16,
      inBytes = 4,
      parallelLanes = 4
    )) { dut =>
      val beats = bytes.grouped(4).toSeq
      val observed = ArrayBuffer.empty[Int]
      val random = new Random(0x44454331)

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 87, bytes.size, original.size,
        elementBits = 8, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      var beatIndex = 0
      var holding = false
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 30000) {
        if (!holding && beatIndex < beats.size && random.nextBoolean()) {
          holding = true
        }
        if (holding) {
          val beat = beats(beatIndex)
          val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
            case (packed, (value, lane)) =>
              packed | (BigInt(value) << (8 * lane))
          }
          pokeByteBeat(dut.io.in.bits, data, beat.size,
            start = beatIndex == 0, end = beatIndex == beats.size - 1)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.samples(0).peek().litValue.toInt
        }
        dut.clock.step()
        if (inputFire) {
          beatIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 30000)
      assert(beatIndex == beats.size)
      assert(observed.size == original.size)
      assert(original.zip(observed).map { case (a, b) => math.abs(a - b) }.max == 1)
      assert(original.zip(observed).forall { case (a, b) => math.abs(a - b) <= 1 })
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(bytes.size.U)
      dut.io.result.bits.outputItems(0).expect(original.size.U)
      dut.io.result.bits.blockCount.expect(3.U)
    }
  }

  it should "complete a valid header-only empty frame" in {
    test(new QuantizedSparseMapSimpleIntDecompressor(
      sampleBits = 8, maxBlockSize = 16, inBytes = 4, parallelLanes = 4
    )) { dut =>
      val empty = Seq(
        'Q', 'S', 'M', '1', 8, 16, 0, 0,
        1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0
      )
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)
      pokeCommand(dut.io.cfg.bits, 88, empty.size, 0,
        elementBits = 8, signed = false)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val beats = empty.grouped(4).toSeq
      beats.zipWithIndex.foreach { case (beat, index) =>
        val data = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (packed, (value, lane)) =>
            packed | (BigInt(value) << (8 * lane))
        }
        pokeByteBeat(dut.io.in.bits, data, beat.size,
          start = index == 0, end = index == beats.size - 1)
        dut.io.in.valid.poke(true.B)
        while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 1000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 1000)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(0.U)
      dut.io.result.bits.blockCount.expect(0.U)
      dut.io.out.valid.expect(false.B)
    }
  }
}
