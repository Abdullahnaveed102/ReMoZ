/*
 * ReMoZ | experiments | R85ElasticAlpFaultSpec
 *
 * - Retire earlier words before an outer-invalid token and admit a fresh reciprocal
 *   frame.
 * - Retain a nonterminal dictionary-failure token without prematurely closing decoder
 *   configuration.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.families.alp._
import org.scalatest.flatspec.AnyFlatSpec

/** Fault tokens are tested while other records occupy the streamed pipeline. */
class R85ElasticAlpFaultSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "streamed ALP fault retirement with occupied stages"

  private def configure(port: AlpFp32RowGroupSelection): Unit = {
    port.schemeRd.poke(true.B)
    port.factor.poke(0.U)
    port.exponent.poke(0.U)
    port.rightBitWidth.poke(23.U)
    port.leftBitWidth.poke(1.U)
    port.dictionarySize.poke(2.U)
    port.sampledValues.poke(32.U)
    port.isValid.poke(true.B)
    for (i <- 0 until 8) port.dictionary(i).poke((if (i < 2) i else 0).U)
  }
  private def snapshot(port: AlpFp32RecoveredValue): Vector[BigInt] =
    Vector(port.storedBits.peek().litValue, port.frameStart.peek().litValue,
      port.frameEnd.peek().litValue, port.isValid.peek().litValue)

  it should "retire earlier words before an outer-invalid token and admit a fresh reciprocal frame" in {
    test(new R85AlpScheduleProbe("streamed")).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
      configure(dut.io.cfg.bits)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val words = Vector(BigInt(17), (BigInt(1) << 23) | 7919)
      var inserted = 0
      var cycles = 0
      var held = Option.empty[Vector[BigInt]]
      while (inserted < 3 && cycles < 40) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.storedBits.poke((if (inserted < 2) words(inserted) else BigInt(0x12345678)).U)
        dut.io.in.bits.frameStart.poke((inserted == 0).B)
        dut.io.in.bits.frameEnd.poke(false.B)
        dut.io.in.bits.isValid.poke((inserted < 2).B)
        val valid = dut.io.out.valid.peekBoolean()
        held.foreach(previous => assert(valid && snapshot(dut.io.out.bits) == previous))
        held = if (valid) Some(snapshot(dut.io.out.bits)) else None
        val accepted = dut.io.in.ready.peekBoolean()
        dut.clock.step()
        if (accepted) inserted += 1
        cycles += 1
      }
      assert(inserted == 3, "fault and earlier records must coexist before output is released")
      dut.io.in.valid.poke(false.B)
      while (!dut.io.out.valid.peekBoolean() && cycles < 60) { dut.clock.step(); cycles += 1 }
      dut.io.out.valid.expect(true.B)
      val first = snapshot(dut.io.out.bits)
      for (_ <- 0 until 7) {
        dut.io.cfg.ready.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        assert(snapshot(dut.io.out.bits) == first)
        dut.clock.step()
      }
      var retired = 0
      cycles = 0
      held = None
      while (retired < 3 && cycles < 80) {
        val ready = cycles % 4 == 3
        dut.io.out.ready.poke(ready.B)
        dut.io.cfg.ready.expect(false.B)
        val valid = dut.io.out.valid.peekBoolean()
        held.foreach(previous => assert(valid && snapshot(dut.io.out.bits) == previous))
        held = if (valid && !ready) Some(snapshot(dut.io.out.bits)) else None
        if (valid && ready) {
          if (retired < 2) {
            dut.io.out.bits.storedBits.expect(words(retired).U)
            dut.io.out.bits.isValid.expect(true.B)
            dut.io.out.bits.frameStart.expect((retired == 0).B)
            dut.io.out.bits.frameEnd.expect(false.B)
          } else {
            assert(snapshot(dut.io.out.bits) == Vector.fill(4)(BigInt(0)),
              "outer-invalid reciprocal token must retire as the canonical all-zero record")
          }
          retired += 1
        }
        dut.clock.step()
        cycles += 1
      }
      assert(retired == 3)
      dut.io.out.ready.poke(false.B)
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
      configure(dut.io.cfg.bits)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      val fresh = (BigInt(1) << 23) | 41
      dut.io.in.bits.storedBits.poke(fresh.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.bits.isValid.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      cycles = 0
      while (!dut.io.out.valid.peekBoolean() && cycles < 30) { dut.clock.step(); cycles += 1 }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(fresh.U)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.cfg.ready.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
      println("R85_ALP_OCCUPIED_FAULT|path=reciprocal|fault=outer-invalid|earlier_records=2|fault_records=1|fresh_frames=1|status=PASS")
    }
  }

  it should "retain a nonterminal dictionary-failure token without prematurely closing decoder configuration" in {
    test(new AlpFp32SelectedValueDecoder(useStreamedRdBoundary = true))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()
      dut.io.cfg.ready.expect(true.B)
      configure(dut.io.cfg.bits)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      def record(index: Int, right: Int, side: Int, miss: Boolean,
          start: Boolean, end: Boolean): Unit = {
        dut.io.in.bits.schemeRd.poke(true.B)
        dut.io.in.bits.encodedBits.poke(0.U)
        dut.io.in.bits.rightBits.poke(right.U)
        dut.io.in.bits.dictionaryIndex.poke(index.U)
        dut.io.in.bits.needsSide.poke(miss.B)
        dut.io.in.bits.sideBits.poke(side.U)
        dut.io.in.bits.frameStart.poke(start.B)
        dut.io.in.bits.frameEnd.poke(end.B)
        dut.io.in.bits.isValid.poke(true.B)
      }
      // First hit, then an outer-canonical miss with the wrong dictionary
      // sentinel. The dictionary child rejects it; the frame remains open.
      for (i <- 0 until 2) {
        if (i == 0) record(0, 17, 0, false, true, false)
        else record(1, 23, 3, true, false, false)
        dut.io.in.valid.poke(true.B)
        var wait = 0
        while (!dut.io.in.ready.peekBoolean() && wait < 20) { dut.clock.step(); wait += 1 }
        dut.io.in.ready.expect(true.B)
        dut.io.cfg.ready.expect(false.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      var wait = 0
      while (!dut.io.out.valid.peekBoolean() && wait < 20) { dut.clock.step(); wait += 1 }
      dut.io.out.valid.expect(true.B)
      val first = snapshot(dut.io.out.bits)
      record(1, 29, 0, false, false, true)
      dut.io.in.valid.poke(true.B)
      for (_ <- 0 until 5) {
        dut.io.cfg.ready.expect(false.B)
        dut.io.in.ready.expect(false.B)
        dut.io.out.valid.expect(true.B)
        assert(snapshot(dut.io.out.bits) == first)
        dut.clock.step()
      }
      dut.io.out.bits.storedBits.expect(17.U)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(false.B)
      dut.io.out.ready.poke(true.B)
      val finalAccepted = dut.io.in.ready.peekBoolean()
      dut.clock.step()
      dut.io.out.ready.poke(false.B)
      if (!finalAccepted) {
        wait = 0
        while (!dut.io.in.ready.peekBoolean() && wait < 20) {
          dut.io.cfg.ready.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        dut.io.in.ready.expect(true.B)
        dut.clock.step()
      }
      dut.io.in.valid.poke(false.B)
      // Two occupied tokens remain: the internal dictionary failure and the
      // actual final hit. Configuration stays blocked until the final retires.
      for (i <- 0 until 2) {
        wait = 0
        while (!dut.io.out.valid.peekBoolean() && wait < 20) {
          dut.io.cfg.ready.expect(false.B)
          dut.clock.step()
          wait += 1
        }
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.storedBits.expect((if (i == 0) BigInt(0) else (BigInt(1) << 23) | 29).U)
        dut.io.out.bits.isValid.expect((i == 1).B)
        dut.io.out.bits.frameStart.expect(false.B)
        dut.io.out.bits.frameEnd.expect((i == 1).B)
        val held = snapshot(dut.io.out.bits)
        for (_ <- 0 until 4) {
          dut.io.cfg.ready.expect(false.B)
          dut.io.out.valid.expect(true.B)
          assert(snapshot(dut.io.out.bits) == held)
          dut.clock.step()
        }
        dut.io.out.ready.poke(true.B)
        dut.clock.step()
        dut.io.out.ready.poke(false.B)
      }
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
      configure(dut.io.cfg.bits)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      record(1, 47, 0, false, true, true)
      dut.io.in.valid.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      wait = 0
      while (!dut.io.out.valid.peekBoolean() && wait < 20) { dut.clock.step(); wait += 1 }
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.storedBits.expect(((BigInt(1) << 23) | 47).U)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.cfg.ready.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
      dut.io.cfg.ready.expect(true.B)
      println("R85_ALP_OCCUPIED_FAULT|path=decoder|fault=internal-dictionary-sentinel|earlier_records=1|fault_records=1|later_final_records=1|fresh_frames=1|status=PASS")
    }
  }
}
