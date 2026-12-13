/*
 * ReMoZ | experiments | R85AlpStreamedProtocolSpec
 *
 * Real reciprocal children; taps only observe accepted transactions.
 * - Definitions: R85AlpScheduleProbe.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.families.alp._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.collection.mutable.ArrayBuffer

/** Real reciprocal children; taps only observe accepted transactions. */
class R85AlpScheduleProbe(variant: String) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new AlpFp32RowGroupSelection))
    val cfgError = Output(Bool())
    val in = Flipped(Decoupled(new AlpFp32SelectionSample))
    val out = Decoupled(new AlpFp32RecoveredValue)
    val encodedFire = Output(Bool())
    val encoded = Output(new AlpFp32SelectedValue)
  })
  val encoder = Module(new AlpFp32SelectedValueEncoder(
    usePipelinedArithmetic = true, useFusedRdBoundary = variant == "fused",
    useStreamedRdBoundary = variant == "streamed"))
  val decoder = Module(new AlpFp32SelectedValueDecoder(
    useFusedRdBoundary = variant == "fused", useStreamedRdBoundary = variant == "streamed"))
  io.cfg.ready := encoder.io.cfg.ready && decoder.io.cfg.ready
  encoder.io.cfg.valid := io.cfg.valid && decoder.io.cfg.ready
  decoder.io.cfg.valid := io.cfg.valid && encoder.io.cfg.ready
  encoder.io.cfg.bits := io.cfg.bits
  decoder.io.cfg.bits := io.cfg.bits
  io.cfgError := encoder.io.cfgError || decoder.io.cfgError
  encoder.io.in <> io.in
  decoder.io.in <> encoder.io.out
  io.out <> decoder.io.out
  io.encodedFire := encoder.io.out.fire
  io.encoded := encoder.io.out.bits
}

class R85AlpStreamedProtocolSpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "ALP reciprocal transaction scheduling"

  private def configure(dut: R85AlpScheduleProbe): Unit = {
    dut.io.cfg.ready.expect(true.B)
    dut.io.cfg.bits.schemeRd.poke(true.B)
    dut.io.cfg.bits.factor.poke(0.U); dut.io.cfg.bits.exponent.poke(0.U)
    dut.io.cfg.bits.rightBitWidth.poke(23.U); dut.io.cfg.bits.leftBitWidth.poke(1.U)
    dut.io.cfg.bits.dictionarySize.poke(2.U); dut.io.cfg.bits.sampledValues.poke(32.U)
    dut.io.cfg.bits.isValid.poke(true.B)
    for (i <- 0 until 8) dut.io.cfg.bits.dictionary(i).poke((if (i < 2) i else 0).U)
    dut.io.cfg.valid.poke(true.B); dut.clock.step(); dut.io.cfg.valid.poke(false.B)
  }

  for (variant <- Vector("modular", "streamed", "fused")) {
    it should s"preserve concurrent records, terminal retirement and reset ($variant)" in {
      test(new R85AlpScheduleProbe(variant)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B); dut.clock.step()
        val count = 96
        val words = Vector.tabulate(count)(i => (BigInt(i % 4) << 23) | BigInt(i * 7919 + 17))
        for (stalled <- Vector(false, true)) {
          configure(dut)
          var sent = 0; var received = 0; var encoded = 0; var cycle = 0
          val acceptCycles = ArrayBuffer.empty[Int]
          val encodeCycles = ArrayBuffer.empty[Int]
          val outputCycles = ArrayBuffer.empty[Int]
          var held: Option[Vector[BigInt]] = None
          while (received < count && cycle < 3000) {
            dut.io.in.valid.poke((sent < count).B)
            if (sent < count) {
              dut.io.in.bits.storedBits.poke(words(sent).U)
              dut.io.in.bits.frameStart.poke((sent == 0).B)
              dut.io.in.bits.frameEnd.poke((sent == count - 1).B)
              dut.io.in.bits.isValid.poke(true.B)
            }
            val ready = !stalled || (cycle >= 11 && cycle % 9 < 5)
            dut.io.out.ready.poke(ready.B)
            val valid = dut.io.out.valid.peekBoolean()
            val payload = dut.io.out.bits.elements.values.map(_.peek().litValue).toVector
            held.foreach(previous => assert(valid && previous == payload))
            held = if (valid && !ready) Some(payload) else None
            if (sent == count && received < count) {
              dut.io.in.ready.expect(false.B)
              dut.io.cfg.ready.expect(false.B)
            }
            val inputFire = sent < count && dut.io.in.ready.peekBoolean()
            if (inputFire) { acceptCycles += cycle; sent += 1 }
            if (dut.io.encodedFire.peekBoolean()) {
              val word = words(encoded)
              val key = (word >> 23).toInt
              dut.io.encoded.schemeRd.expect(true.B)
              dut.io.encoded.rightBits.expect((word & ((BigInt(1) << 23) - 1)).U)
              dut.io.encoded.dictionaryIndex.expect((if (key < 2) key else 2).U)
              dut.io.encoded.needsSide.expect((key >= 2).B)
              dut.io.encoded.sideBits.expect((if (key >= 2) key else 0).U)
              dut.io.encoded.frameStart.expect((encoded == 0).B)
              dut.io.encoded.frameEnd.expect((encoded == count - 1).B)
              dut.io.encoded.isValid.expect(true.B)
              encodeCycles += cycle; encoded += 1
            }
            if (valid && ready) {
              dut.io.out.bits.storedBits.expect(words(received).U)
              dut.io.out.bits.frameStart.expect((received == 0).B)
              dut.io.out.bits.frameEnd.expect((received == count - 1).B)
              dut.io.out.bits.isValid.expect(true.B)
              outputCycles += cycle; received += 1
            }
            dut.clock.step(); cycle += 1
          }
          dut.io.in.valid.poke(false.B)
          sent shouldBe count; encoded shouldBe count; received shouldBe count
          dut.io.cfg.ready.expect(true.B); dut.io.out.valid.expect(false.B)
          val gaps = acceptCycles.sliding(2).map(pair => pair(1) - pair(0)).toVector
          if (variant == "streamed" && !stalled) gaps.distinct shouldBe Vector(1)
          println(s"R85_ALP_SCHEDULE|variant=$variant|stalls=$stalled|records=$count|cycles=$cycle|first_input=${acceptCycles.head}|last_input=${acceptCycles.last}|first_encoded=${encodeCycles.head}|last_encoded=${encodeCycles.last}|first_output=${outputCycles.head}|last_output=${outputCycles.last}|min_gap=${gaps.min}|max_gap=${gaps.max}|status=PASS")
        }

        // Reset with multiple accepted transactions retained under backpressure.
        configure(dut)
        dut.io.out.ready.poke(false.B)
        val retainedCount = if (variant == "streamed") 3 else 2
        var inserted = 0; var attempts = 0
        while (inserted < retainedCount && attempts < 40) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.storedBits.poke(words(inserted).U)
          dut.io.in.bits.frameStart.poke((inserted == 0).B)
          dut.io.in.bits.frameEnd.poke(false.B); dut.io.in.bits.isValid.poke(true.B)
          if (dut.io.in.ready.peekBoolean()) inserted += 1
          dut.clock.step(); attempts += 1
        }
        inserted shouldBe retainedCount
        dut.io.in.valid.poke(false.B)
        dut.reset.poke(true.B); dut.clock.step(2); dut.reset.poke(false.B); dut.clock.step()
        dut.io.out.valid.expect(false.B); dut.io.cfg.ready.expect(true.B)
        configure(dut)
        dut.io.in.valid.poke(true.B); dut.io.in.bits.storedBits.poke(words.last.U)
        dut.io.in.bits.frameStart.poke(true.B); dut.io.in.bits.frameEnd.poke(true.B)
        dut.io.in.bits.isValid.poke(true.B); dut.io.in.ready.expect(true.B)
        dut.clock.step(); dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(true.B)
        var wait = 0
        while (!dut.io.out.valid.peekBoolean() && wait < 30) { dut.clock.step(); wait += 1 }
        dut.io.out.valid.expect(true.B); dut.io.out.bits.storedBits.expect(words.last.U)
        dut.io.out.bits.frameStart.expect(true.B); dut.io.out.bits.frameEnd.expect(true.B)
        dut.clock.step(); dut.io.cfg.ready.expect(true.B); dut.io.out.valid.expect(false.B)
        println(s"R85_ALP_RESET|variant=$variant|status=PASS")
      }
    }
  }
}
