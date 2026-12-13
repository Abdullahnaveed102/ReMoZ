/*
 * ReMoZ | quantization | BlockStepRoundTripSpec
 *
 * - Remain within floor(step/2) through fixed-width packing.
 */

package modularhwcomp.quantization

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding.{FixedWidthBlockPacker, FixedWidthBlockUnpacker}
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only graph proving the quantizer pair composes through the shared fixed-width path. */
class BlockStepRoundTripHarness(sampleBits: Int = 16, maxBlockSize: Int = 4) extends Module {
  val io = IO(new Bundle {
    val quantizerCfg   = Flipped(Decoupled(new BlockStepConfig))
    val dequantizerCfg = Flipped(Decoupled(new BlockStepConfig))
    val in             = Flipped(Decoupled(new MinMaxBlock(maxBlockSize, sampleBits)))
    val out            = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
  })

  val quantizer = Module(new BlockStepQuantizer(sampleBits, maxBlockSize))
  val packer = Module(new FixedWidthBlockPacker(sampleBits, maxBlockSize))
  val unpacker = Module(new FixedWidthBlockUnpacker(sampleBits, maxBlockSize))
  val dequantizer = Module(new BlockStepDequantizer(sampleBits, maxBlockSize))

  quantizer.io.cfg <> io.quantizerCfg
  dequantizer.io.cfg <> io.dequantizerCfg
  quantizer.io.in <> io.in
  packer.io.in <> quantizer.io.out
  unpacker.io.in <> packer.io.out
  dequantizer.io.in <> unpacker.io.out
  io.out <> dequantizer.io.out
}

/** Stresses stalls, partial blocks, and the promised absolute error bound. */
class BlockStepRoundTripSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "paired block-step quantization"

  it should "remain within floor(step/2) through fixed-width packing" in {
    test(new BlockStepRoundTripHarness(sampleBits = 16, maxBlockSize = 4)) { dut =>
      val step = 4
      val blocks = Seq(
        Seq[BigInt](10, 11, 12, 17),
        Seq[BigInt](65534, 65535),
        Seq[BigInt](77, 77, 77)
      )
      val random = new Random(0x51e0)
      val observed = ArrayBuffer.empty[Seq[BigInt]]

      dut.io.quantizerCfg.bits.frameId.poke(31.U)
      dut.io.quantizerCfg.bits.quantStep.poke(step.U)
      dut.io.dequantizerCfg.bits.frameId.poke(31.U)
      dut.io.dequantizerCfg.bits.quantStep.poke(step.U)
      dut.io.quantizerCfg.valid.poke(true.B)
      dut.io.dequantizerCfg.valid.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.quantizerCfg.valid.poke(false.B)
      dut.io.dequantizerCfg.valid.poke(false.B)

      var sendIndex = 0
      var holding = false
      var cycles = 0
      while (observed.size < blocks.size && cycles < 1000) {
        if (!holding && sendIndex < blocks.size && random.nextBoolean()) holding = true
        if (holding) {
          val values = blocks(sendIndex)
          dut.io.in.bits.tag.frameId.poke(31.U)
          dut.io.in.bits.tag.blockIndex.poke(sendIndex.U)
          dut.io.in.bits.tag.itemCount.poke(values.size.U)
          dut.io.in.bits.tag.lastBlock.poke((sendIndex == blocks.size - 1).B)
          for (index <- 0 until 4) {
            dut.io.in.bits.samples(index).poke(if (index < values.size) values(index).U else 65535.U)
          }
          dut.io.in.bits.min.poke(values.min.U)
          dut.io.in.bits.max.poke(values.max.U)
          dut.io.in.valid.poke(true.B)
        } else {
          dut.io.in.valid.poke(false.B)
        }

        dut.io.out.ready.poke(random.nextBoolean().B)
        val inFire = dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean
        val outFire = dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean
        if (outFire) {
          val count = dut.io.out.bits.tag.itemCount.peek().litValue.toInt
          observed += (0 until count).map(index => dut.io.out.bits.samples(index).peek().litValue)
        }

        dut.clock.step()
        if (inFire) {
          sendIndex += 1
          holding = false
        }
        cycles += 1
      }

      assert(cycles < 1000)
      assert(sendIndex == blocks.size)
      assert(observed.size == blocks.size)
      blocks.zip(observed).foreach { case (original, reconstructed) =>
        original.zip(reconstructed).foreach { case (source, decoded) =>
          assert((source - decoded).abs <= step / 2,
            s"source=$source decoded=$decoded step=$step")
        }
      }
      dut.io.quantizerCfg.ready.expect(true.B)
      dut.io.dequantizerCfg.ready.expect(true.B)
    }
  }
}
