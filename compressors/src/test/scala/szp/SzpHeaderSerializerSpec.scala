/*
 * ReMoZ | szp | SzpHeaderSerializerSpec
 *
 * - Emit exact little-endian fields while inputs arrive independently.
 */

package modularhwcomp.formats.szp

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ProtocolVersion
import modularhwcomp.testutil.SzpSimpleIntGolden
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Confirms the exact 14-byte field order and q0/header frame markers. */
class SzpHeaderSerializerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzpHeaderSerializer"

  private def driveConfig(dut: SzpHeaderSerializer, sourceCount: Int): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(5.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(sourceCount.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(sourceCount.U)
    dut.io.cfg.bits.frame.elementBits.poke(16.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(4.U)
    dut.io.cfg.bits.errNumer.poke("h01020304".U)
    dut.io.cfg.bits.errDenom.poke("h11223344".U)
  }

  it should "emit exact little-endian fields while inputs arrive independently" in {
    test(new SzpHeaderSerializer(8)) { dut =>
      driveConfig(dut, sourceCount = 3)
      dut.io.cfg.valid.poke(true.B)
      dut.io.first.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.clock.step(2)

      dut.io.first.bits.codes(0).poke("h10203040".U)
      dut.io.first.bits.nCodes.poke(1.U)
      dut.io.first.bits.frameStart.poke(true.B)
      dut.io.first.bits.frameEnd.poke(false.B)
      dut.io.first.valid.poke(true.B)
      dut.clock.step()
      dut.io.first.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      dut.io.out.ready.poke(true.B)
      while (observed.size < 14) {
        if (dut.io.out.valid.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
          dut.io.out.bits.frameStart.expect((observed.size == 1).B)
          dut.io.out.bits.frameEnd.expect(false.B)
        }
        dut.clock.step()
      }
      val expected = Seq(16, 4) ++
        SzpSimpleIntGolden.u32le(BigInt("01020304", 16)) ++
        SzpSimpleIntGolden.u32le(BigInt("11223344", 16)) ++
        SzpSimpleIntGolden.u32le(BigInt("10203040", 16))
      assert(observed.toSeq == expected)
    }
  }
}
