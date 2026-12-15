/*
 * ReMoZ | characterization | MissingPublicTypeCharacterizationSpec
 *
 * - Decode all 64 delta lanes and hold the exact full-range UInt16 result.
 * - Retain frame commands and exact partial-byte completion counts.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import modularhwcomp.coding._
import modularhwcomp.infrastructure._
import modularhwcomp.protocol._
import modularhwcomp.quantization._
import modularhwcomp.testutil.ProtocolTestUtils._
import org.scalatest.flatspec.AnyFlatSpec

/**
  * Exercises the exact UInt16/64-lane profiles used by the missing-ten matrix.
  * Independent scalar arithmetic and packing models check full/partial blocks,
  * boundary lanes, canonical padding, and retained output under backpressure.
  * Existing core suites retain their malformed-input and datatype coverage.
  */
class MissingPublicTypeCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the missing-ten E02 selected profiles"

  private def waitFor(signal: Bool, clock: Clock, limit: Int = 4000): Unit = {
    var n = 0
    while (!signal.peek().litToBoolean && n < limit) { clock.step(); n += 1 }
    assert(n < limit, "bounded operation did not complete")
  }
  private def tag(t: BlockTag, count: Int, index: Int = 0): Unit = {
    t.frameId.poke(17.U); t.blockIndex.poke(index.U)
    t.itemCount.poke(count.U); t.lastBlock.poke(true.B)
  }
  private def samples(b: SampleBlock, values: Seq[Int]): Unit = {
    tag(b.tag, values.size)
    b.samples.indices.foreach(i => b.samples(i).poke(values.lift(i).getOrElse(0).U))
  }
  private def offsets(b: OffsetBlock, values: Seq[Int], base: Int, width: Int): Unit = {
    tag(b.tag, values.size); b.base.poke(base.U); b.bitWidth.poke(width.U)
    b.offsets.indices.foreach(i => b.offsets(i).poke(values.lift(i).getOrElse(0).U))
  }

  it should "decode all 64 delta lanes and hold the exact full-range UInt16 result" in {
    test(new BlockDeltaZigZagDecoder(16, 64, false)) { d =>
      val values = (0 until 64).map(i => if (i % 3 == 0) 0 else if (i % 3 == 1) 65535 else 123)
      val codes = Seq(0) ++ values.sliding(2).map { pair =>
        val delta = pair(1) - pair(0); if (delta >= 0) delta * 2 else -delta * 2 - 1
      }.toSeq
      d.io.out.ready.poke(false.B); offsets(d.io.in.bits, codes, values.head, 17)
      d.io.in.valid.poke(true.B); d.clock.step(); d.io.in.valid.poke(false.B)
      waitFor(d.io.out.valid, d.clock)
      for (_ <- 0 until 4) {
        d.io.error.valid.expect(false.B); d.io.out.valid.expect(true.B)
        values.indices.foreach(i => d.io.out.bits.samples(i).expect(values(i).U))
        d.io.out.bits.tag.itemCount.expect(64.U); d.clock.step()
      }
      d.io.out.ready.poke(true.B); d.clock.step(); d.io.in.ready.expect(true.B)
    }
  }

  it should "retain frame commands and exact partial-byte completion counts" in {
    test(new FramePassThrough(4, 1)) { d =>
      d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B); d.io.result.ready.poke(false.B)
      pokeCommand(d.io.cfg.bits, frameId = 17, inputItems = 7, sourceItems = 7)
      d.io.cfg.valid.poke(true.B); d.clock.step(); d.io.cfg.valid.poke(false.B)
      Seq((BigInt("76543210", 16), 4, true, false), (BigInt("00fedcba", 16), 3, false, true))
        .foreach { case (data, count, first, last) =>
          pokeByteBeat(d.io.in.bits, data, count, first, last)
          d.io.in.valid.poke(true.B); d.io.out.ready.poke(false.B)
          d.clock.step(3); d.io.out.bits.data.expect(data.U); d.io.in.ready.expect(false.B)
          d.io.out.ready.poke(true.B); d.clock.step(); d.io.in.valid.poke(false.B)
        }
      d.io.result.valid.expect(true.B); d.io.result.bits.inputItems.expect(7.U)
      d.io.result.bits.outputBytes(0).expect(7.U); d.clock.step(3)
      d.io.result.valid.expect(true.B); d.io.cfg.ready.expect(false.B)
      d.io.result.ready.poke(true.B); d.clock.step(); d.io.cfg.ready.expect(true.B)
    }
  }

  it should "expand a non-byte-aligned MSB payload and discard final padding" in {
    test(new MsbByteToEntropyBit(131072)) { d =>
      d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B)
      d.io.cfg.bits.frameId.poke(17.U); d.io.cfg.bits.bitCount.poke(13.U)
      d.io.cfg.valid.poke(true.B); d.clock.step(); d.io.cfg.valid.poke(false.B)
      val bytes = Seq(0xa6, 0xf7)
      bytes.zipWithIndex.foreach { case (value, index) =>
        waitFor(d.io.in.ready, d.clock)
        pokeByteBeat(d.io.in.bits, value, 1, index == 0, index == 1)
        d.io.in.valid.poke(true.B); d.clock.step(); d.io.in.valid.poke(false.B)
        val count = if (index == 0) 8 else 5
        for (bit <- 0 until count) {
          d.io.out.ready.poke(false.B); waitFor(d.io.out.valid, d.clock)
          d.io.out.bits.bit.expect((((value >> (7 - bit)) & 1) != 0).B)
          d.clock.step(2); d.io.out.valid.expect(true.B)
          d.io.out.bits.frameStart.expect((index == 0 && bit == 0).B)
          d.io.out.bits.frameEnd.expect((index == 1 && bit == 4).B)
          d.io.out.ready.poke(true.B); d.clock.step()
        }
      }
      d.io.out.valid.expect(false.B); d.io.cfg.ready.expect(true.B); d.io.error.valid.expect(false.B)
    }
  }

  it should "pack all 1024 payload bits and then reuse the zero-width path" in {
    test(new SerialFixedWidthBlockPacker(16, 64)) { d =>
      d.clock.setTimeout(5000); d.io.out.ready.poke(false.B)
      Seq((0 until 64).map(i => (i * 1049) & 65535) -> 16, Seq.fill(3)(0) -> 0)
        .foreach { case (values, width) =>
          offsets(d.io.in.bits, values, 9, width); d.io.in.valid.poke(true.B)
          waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
          waitFor(d.io.out.valid, d.clock)
          val payload = values.zipWithIndex.foldLeft(BigInt(0)) { case (a, (v, i)) => a | (BigInt(v) << (width * i)) }
          for (_ <- 0 until 3) {
            d.io.out.bits.payload.expect(payload.U); d.io.out.bits.nBits.expect((values.size * width).U)
            d.io.out.bits.nBytes.expect(((values.size * width + 7) / 8).U); d.clock.step()
          }
          d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
        }
    }
  }

  it should "quantize the selected 64-lane profile against independent integer division" in {
    test(new ZeroAnchorBlockQuantizer(16, 64, 8)) { d =>
      d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B)
      for (error <- Seq(1, 32767)) {
        waitFor(d.io.cfg.ready, d.clock)
        d.io.cfg.bits.frameId.poke(17.U); d.io.cfg.bits.errorBound.poke(error.U)
        d.io.cfg.valid.poke(true.B); d.clock.step(); d.io.cfg.valid.poke(false.B)
        val values = (0 until 64).map(i => if (i == 63) 65535 else i * 991)
        samples(d.io.in.bits, values); d.io.in.valid.poke(true.B)
        waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
        waitFor(d.io.out.valid, d.clock)
        val expected = values.map(v => (v + error) / (2 * error + 1))
        for (_ <- 0 until 3) {
          d.io.out.bits.base.expect(0.U)
          d.io.out.bits.bitWidth.expect(BigInt(expected.max).bitLength.U)
          expected.indices.foreach(i => d.io.out.bits.offsets(i).expect(expected(i).U)); d.clock.step()
        }
        d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
      }
    }
  }

  it should "dequantize both full and partial blocks with exact saturation" in {
    test(new ZeroAnchorBlockDequantizer(16, 64, 8)) { d =>
      d.io.in.valid.poke(false.B); d.io.out.ready.poke(false.B)
      for ((error, count) <- Seq(1 -> 64, 32767 -> 3)) {
        waitFor(d.io.cfg.ready, d.clock)
        d.io.cfg.bits.frameId.poke(17.U); d.io.cfg.bits.errorBound.poke(error.U)
        d.io.cfg.valid.poke(true.B); d.clock.step(); d.io.cfg.valid.poke(false.B)
        val codes = (0 until count).map(i => if (i == count - 1) 65535 else i)
        offsets(d.io.in.bits, codes, 0, 16); d.io.in.valid.poke(true.B)
        waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
        waitFor(d.io.out.valid, d.clock)
        for (_ <- 0 until 3) {
          codes.indices.foreach(i => d.io.out.bits.samples(i).expect(math.min(65535L, codes(i).toLong * (2 * error + 1)).U))
          d.io.out.bits.tag.itemCount.expect(count.U); d.clock.step()
        }
        d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
      }
    }
  }

  it should "compact all 64 bitmap positions and canonicalize inactive values" in {
    test(new ZeroBitmapCompactor(16, 64)) { d =>
      d.io.out.ready.poke(false.B)
      for (count <- Seq(64, 3, 1)) {
        val values = (0 until count).map(i => if (i == count - 1 || i % 5 == 0) i + 1 else 0)
        samples(d.io.in.bits, values); d.io.in.valid.poke(true.B)
        waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
        waitFor(d.io.out.valid, d.clock)
        val compact = values.filter(_ != 0)
        val bitmap = values.indices.filter(values(_) != 0).foldLeft(BigInt(0))((b, i) => b.setBit(i))
        for (_ <- 0 until 3) {
          d.io.out.bits.bitmap.expect(bitmap.U); d.io.out.bits.valueCount.expect(compact.size.U)
          (0 until 64).foreach(i => d.io.out.bits.values(i).expect(compact.lift(i).getOrElse(0).U)); d.clock.step()
        }
        d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
      }
    }
  }

  it should "select sparse and raw modes at the production block size" in {
    test(new ZeroBitmapSplitter(16, 64)) { d =>
      d.io.out.ready.poke(false.B)
      for (sparse <- Seq(true, false)) {
        val values = (0 until 64).map(i => if (sparse && i != 63) 0 else i + 1)
        samples(d.io.in.bits, values); d.io.in.valid.poke(true.B)
        waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
        waitFor(d.io.out.valid, d.clock)
        val encoded = if (sparse) values.filter(_ != 0) else values
        for (_ <- 0 until 3) {
          d.io.out.bits.raw.expect((!sparse).B); d.io.out.bits.valueCount.expect(encoded.size.U)
          d.io.out.bits.bitmap.expect((if (sparse) BigInt(1) << 63 else BigInt(0)).U)
          encoded.indices.foreach(i => d.io.out.bits.values(i).expect(encoded(i).U)); d.clock.step()
        }
        d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
      }
    }
  }

  it should "join raw and sparse records including the final bitmap position" in {
    test(new ZeroBitmapJoiner(16, 64)) { d =>
      d.io.out.ready.poke(false.B)
      for (raw <- Seq(false, true)) {
        val values = if (raw) (0 until 64).map(_ + 1) else Seq(19, 65535)
        tag(d.io.in.bits.tag, 64); d.io.in.bits.raw.poke(raw.B)
        d.io.in.bits.bitmap.poke((if (raw) BigInt(0) else (BigInt(1) << 63) | 1).U)
        d.io.in.bits.valueCount.poke(values.size.U)
        (0 until 64).foreach(i => d.io.in.bits.values(i).poke(values.lift(i).getOrElse(0).U))
        d.io.in.valid.poke(true.B); waitFor(d.io.in.ready, d.clock); d.clock.step(); d.io.in.valid.poke(false.B)
        waitFor(d.io.out.valid, d.clock)
        for (_ <- 0 until 3) {
          (0 until 64).foreach { i =>
            val expected = if (raw) i + 1 else if (i == 0) 19 else if (i == 63) 65535 else 0
            d.io.out.bits.samples(i).expect(expected.U)
          }; d.clock.step()
        }
        d.io.out.ready.poke(true.B); d.clock.step(); d.io.out.ready.poke(false.B)
      }
    }
  }
}

/** Black-box memory is tested with Verilator at the routed depth and width. */
class ExplicitBlockRamRegisteredBoundarySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the explicit RAM characterization boundary"

  it should "preserve three-edge reads and two-edge writes at both depth boundaries" in {
    test(new ExplicitBlockRam1R1WRegisteredBoundary(4096, 32))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        d.io.readEnable.poke(false.B); d.io.readAddress.poke(0.U)
        d.io.writeEnable.poke(false.B); d.io.writeAddress.poke(0.U); d.io.writeData.poke(0.U)
        Seq(0 -> BigInt("12345678", 16), 4095 -> BigInt("fedcba98", 16)).foreach {
          case (address, value) =>
            d.io.writeEnable.poke(true.B); d.io.writeAddress.poke(address.U); d.io.writeData.poke(value.U)
            d.clock.step(); d.io.writeEnable.poke(false.B); d.clock.step()
        }
        d.io.readEnable.poke(true.B); d.io.readAddress.poke(0.U)
        d.clock.step(); d.io.readValid.expect(false.B)
        d.io.readAddress.poke(4095.U); d.clock.step(); d.io.readValid.expect(false.B)
        d.io.readEnable.poke(false.B); d.clock.step()
        d.io.readValid.expect(true.B); d.io.readData.expect(BigInt("12345678", 16).U)
        d.clock.step(); d.io.readValid.expect(true.B); d.io.readData.expect(BigInt("fedcba98", 16).U)
        d.clock.step(3); d.io.readValid.expect(false.B); d.io.readData.expect(BigInt("fedcba98", 16).U)

        // Read and write issue together at different addresses; reread confirms
        // the registered write committed without perturbing the parallel read.
        d.io.readEnable.poke(true.B); d.io.readAddress.poke(0.U)
        d.io.writeEnable.poke(true.B); d.io.writeAddress.poke(2048.U); d.io.writeData.poke(0xabc.U)
        d.clock.step(); d.io.readEnable.poke(false.B); d.io.writeEnable.poke(false.B)
        d.clock.step(2); d.io.readValid.expect(true.B); d.io.readData.expect(BigInt("12345678", 16).U)
        d.io.readEnable.poke(true.B); d.io.readAddress.poke(2048.U)
        d.clock.step(); d.io.readEnable.poke(false.B); d.clock.step(2)
        d.io.readValid.expect(true.B); d.io.readData.expect(0xabc.U)
      }
  }
}
