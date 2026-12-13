/*
 * ReMoZ | shared / qualification | IntegerInverseTerminalHoldSpec
 *
 * - Hold QSM's rejected result and accept the next native frame.
 * - Hold ZXI1's rejected result and accept the next native frame.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import modularhwcomp.pipelines.quantizedsparsemap.QuantizedSparseMapSimpleIntDecompressor
import modularhwcomp.pipelines.szx.SzxSimpleIntDecompressor
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import org.scalatest.flatspec.AnyFlatSpec

/** Count accepted transfers at the pins, including the edge that rejects a bad
  * header. The terminal bundle must remain unchanged until its consumer accepts
  * it. Each immediately following command reuses the same, unreset instance.
  */
class IntegerInverseTerminalHoldSpec extends AnyFlatSpec with ChiselScalatestTester {
  private def exercise(clock: Clock, cfg: DecoupledIO[FrameCommand],
      in: DecoupledIO[ByteBeat], out: DecoupledIO[SampleBeat],
      result: DecoupledIO[FrameResult], sid: Int, hex: String): Unit = {
    val reference = hex.grouped(2).map(Integer.parseInt(_, 16)).toVector
    cfg.valid.poke(false.B); in.valid.poke(false.B)
    out.ready.poke(true.B); result.ready.poke(false.B)
    for (firstWidth <- 1 to 4; malformed <- Seq(true, false)) {
      val id = 2 * firstWidth + (if (malformed) 0 else 1)
      val bytes = if (malformed) reference.updated(0, reference(0) ^ 255) else reference
      cfg.ready.expect(true.B); pokeCommand(cfg.bits, id, bytes.size, 1, elementBits = 16, signed = false)
      cfg.valid.poke(true.B); clock.step(); cfg.valid.poke(false.B)
      var accepted = 0; var emitted = 0; var cycles = 0
      while (!result.valid.peek().litToBoolean && cycles < 2000) {
        val width = math.min(if (accepted == 0) firstWidth else 1 + accepted % 4, bytes.size - accepted)
        in.valid.poke((width > 0).B)
        if (width > 0) {
          val word = (0 until width).foldLeft(BigInt(0))((a, i) => a | (BigInt(bytes(accepted+i)) << (8*i)))
          pokeByteBeat(in.bits, word, width, start = accepted == 0, end = accepted + width == bytes.size)
        }
        if (width > 0 && in.ready.peek().litToBoolean) accepted += width
        if (out.valid.peek().litToBoolean) {
          assert(!malformed && emitted == 0)
          out.bits.samples(0).expect(65535.U); out.bits.nSamples.expect(1.U)
          out.bits.frameStart.expect(true.B); out.bits.frameEnd.expect(true.B); emitted += 1
        }
        clock.step(); cycles += 1
      }
      assert(cycles < 2000 && (if (malformed) emitted == 0 else emitted == 1 && accepted == bytes.size))
      in.valid.poke(false.B)
      for (_ <- 0 until 5) {
        result.valid.expect(true.B); cfg.ready.expect(false.B); in.ready.expect(false.B); out.valid.expect(false.B)
        result.bits.frameId.expect(id.U); result.bits.sourceId.expect(sid.U)
        result.bits.status.expect(if (malformed) StreamStatus.MalformedStream else StreamStatus.Success)
        result.bits.inputItems.expect(accepted.U); result.bits.outputItems(0).expect(emitted.U)
        result.bits.outputBytes(0).expect(0.U); result.bits.blockCount.expect(emitted.U)
        clock.step()
      }
      result.ready.poke(true.B); clock.step(); result.ready.poke(false.B)
      result.valid.expect(false.B)
    }
  }

  it should "hold QSM's rejected result and accept the next native frame" in {
    // Independent native encoder: UInt16 65535, block 64, absolute error 7.
    test(new QuantizedSparseMapSimpleIntDecompressor(16,64,4,8)) { d =>
      exercise(d.clock,d.io.cfg,d.io.in,d.io.out,d.io.result,701,"51534d31104000000700000001000000000000000001ffff")
    }
  }
  it should "hold ZXI1's rejected result and accept the next native frame" in {
    // Independent native encoder: UInt16 65535, block 64, quantization step 7.
    test(new SzxSimpleIntDecompressor(16,64,4)) { d =>
      exercise(d.clock,d.io.cfg,d.io.in,d.io.out,d.io.result,201,"5a5849311007000000400000000000000001000000000000000001ffff0000")
    }
  }
}
