/*
 * ReMoZ | characterization | DenseSideJoinerQualificationHarnessSpec
 *
 * - Preserve dense-only and side-consuming transfers under stalls.
 */

package modularhwcomp.characterization

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Checks that registered OOC boundaries preserve the public joiner semantics. */
class DenseSideJoinerQualificationHarnessSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "DenseSideJoinerQualificationHarness"

  it should "preserve dense-only and side-consuming transfers under stalls" in {
    test(new DenseSideJoinerQualificationHarness(7, 16)) { dut =>
      dut.io.dense.valid.poke(false.B)
      dut.io.side.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      // A dense-only atom must not consume side data and must emit canonical zero.
      dut.io.dense.bits.data.poke(64.U)
      dut.io.dense.bits.needsSide.poke(false.B)
      dut.io.dense.bits.frameStart.poke(true.B)
      dut.io.dense.bits.frameEnd.poke(false.B)
      dut.io.dense.valid.poke(true.B)
      dut.clock.step()
      dut.io.dense.valid.poke(false.B)
      dut.clock.step()

      dut.io.out.ready.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.denseData.expect(64.U)
      dut.io.out.bits.needsSide.expect(false.B)
      dut.io.out.bits.sideData.expect(0.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.clock.step(2)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.denseData.expect(64.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()

      // A side-requiring atom must consume the matching queued side value once.
      dut.io.dense.bits.data.poke(0.U)
      dut.io.dense.bits.needsSide.poke(true.B)
      dut.io.dense.bits.frameStart.poke(false.B)
      dut.io.dense.bits.frameEnd.poke(true.B)
      dut.io.side.bits.data.poke(0xbeef.U)
      dut.io.dense.valid.poke(true.B)
      dut.io.side.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.dense.valid.poke(false.B)
      dut.io.side.valid.poke(false.B)
      dut.clock.step()

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.denseData.expect(0.U)
      dut.io.out.bits.needsSide.expect(true.B)
      dut.io.out.bits.sideData.expect(0xbeef.U)
      dut.io.out.bits.frameStart.expect(false.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.sideData.expect(0xbeef.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }
}
