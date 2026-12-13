/*
 * ReMoZ | experiments | R85AlpBoundarySpec
 *
 * Check ALP dictionary hits, misses and sentinel values.
 * - Compare the emitted records with an independent model.
 */

package modularhwcomp.experiments

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.families.alp._
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** Independent stored-bit oracle; no hardware implementation helper is used. */
class R85AlpBoundarySpec extends AnyFlatSpec with ChiselScalatestTester with Matchers {
  behavior of "matched ALP modular/fused stored-bit boundary"

  private def cfg(port: AlpFp32RowGroupSelection, cut: Int, keys: Vector[Int]): Unit = {
    port.schemeRd.poke(true.B)
    port.factor.poke(0.U); port.exponent.poke(0.U)
    port.rightBitWidth.poke(cut.U)
    port.leftBitWidth.poke((if (keys.size <= 2) 1 else if (keys.size <= 4) 2 else 3).U)
    port.dictionarySize.poke(keys.size.U)
    port.sampledValues.poke(32.U); port.isValid.poke(true.B)
    for (i <- 0 until 8) port.dictionary(i).poke(keys.lift(i).getOrElse(0).U)
  }

  private val configurations = for {
    cut <- Vector(16, 23, 28, 31)
    count <- Vector(1, 2, 4, 8) if count <= (1 << (32 - cut))
  } yield (cut, Vector.tabulate(count)(identity))

  for (variant <- Vector("modular", "streamed", "fused")) {
    val fused = variant == "fused"
    val streamed = variant == "streamed"
    it should s"encode hits and misses with canonical records and stalls (variant=$variant)" in {
      test(new AlpFp32SelectedValueEncoder(usePipelinedArithmetic = true,
        useFusedRdBoundary = fused, useStreamedRdBoundary = streamed)).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
        dut.clock.step()
        var cases = 0
        for ((cut, keys) <- configurations) {
          cfg(dut.io.cfg.bits, cut, keys)
          dut.io.cfg.ready.expect(true.B); dut.io.cfg.valid.poke(true.B)
          dut.clock.step(); dut.io.cfg.valid.poke(false.B)
          val keyMask = (1 << (32 - cut)) - 1
          val values = Vector.tabulate(24) { i =>
            val key = (if (i % 3 == 0) keys.size else i % keys.size) & keyMask
            (BigInt(key) << cut) | ((BigInt(i) * 7919 + 17) & ((BigInt(1) << cut) - 1))
          }
          for ((word, i) <- values.zipWithIndex) {
            dut.io.in.ready.expect(true.B)
            dut.io.in.bits.storedBits.poke(word.U)
            dut.io.in.bits.frameStart.poke((i == 0).B)
            dut.io.in.bits.frameEnd.poke((i == values.size - 1).B)
            dut.io.in.bits.isValid.poke(true.B); dut.io.in.valid.poke(true.B)
            dut.clock.step(); dut.io.in.valid.poke(false.B)
            var waited = 0
            while (!dut.io.out.valid.peek().litToBoolean && waited < 20) {
              dut.clock.step(); waited += 1
            }
            dut.io.out.valid.expect(true.B)
            val key = (word >> cut).toInt
            val hit = keys.indexOf(key)
            dut.io.out.bits.schemeRd.expect(true.B)
            dut.io.out.bits.encodedBits.expect(0.U)
            dut.io.out.bits.rightBits.expect((word & ((BigInt(1) << cut) - 1)).U)
            dut.io.out.bits.dictionaryIndex.expect((if (hit >= 0) hit else keys.size & 7).U)
            dut.io.out.bits.needsSide.expect((hit < 0).B)
            dut.io.out.bits.sideBits.expect((if (hit < 0) BigInt(key) else BigInt(0)).U)
            dut.io.out.bits.frameStart.expect((i == 0).B)
            dut.io.out.bits.frameEnd.expect((i == values.size - 1).B)
            dut.io.out.bits.isValid.expect(true.B)
            val held = dut.io.out.bits.elements.values.map(_.peek().litValue).toVector
            dut.clock.step(3)
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.elements.values.map(_.peek().litValue).toVector shouldBe held
            dut.io.out.ready.poke(true.B); dut.clock.step(); dut.io.out.ready.poke(false.B)
            cases += 1
          }
        }
        println(s"R85_ALP_BOUNDARY|direction=encoder|variant=$variant|cases=$cases|status=PASS")
      }
    }

    it should s"decode hits, misses and invalid sentinels without losing framing (variant=$variant)" in {
      test(new AlpFp32SelectedValueDecoder(useFusedRdBoundary = fused, useStreamedRdBoundary = streamed))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
        dut.clock.step()
        var cases = 0
        for ((cut, keys) <- configurations; malformed <- Vector(false, true)) {
          cfg(dut.io.cfg.bits, cut, keys)
          dut.io.cfg.ready.expect(true.B); dut.io.cfg.valid.poke(true.B)
          dut.clock.step(); dut.io.cfg.valid.poke(false.B)
          for (i <- 0 until 12) {
            val keyMask = (1 << (32 - cut)) - 1
            val key = (if (i % 3 == 0) keys.size else i % keys.size) & keyMask
            val hit = keys.indexOf(key)
            val right = (BigInt(i) * 7919 + 17) & ((BigInt(1) << cut) - 1)
            val bad = malformed && i % 3 == 0
            dut.io.in.ready.expect(true.B)
            dut.io.in.bits.schemeRd.poke(true.B); dut.io.in.bits.encodedBits.poke(0.U)
            dut.io.in.bits.rightBits.poke(right.U)
            dut.io.in.bits.dictionaryIndex.poke((if (bad) 7 else if (hit >= 0) hit else keys.size & 7).U)
            dut.io.in.bits.needsSide.poke((hit < 0).B)
            dut.io.in.bits.sideBits.poke((if (hit < 0) key else 0).U)
            dut.io.in.bits.frameStart.poke((i == 0).B); dut.io.in.bits.frameEnd.poke((i == 11).B)
            dut.io.in.bits.isValid.poke(true.B); dut.io.in.valid.poke(true.B)
            dut.clock.step(); dut.io.in.valid.poke(false.B)
            var waited = 0
            while (!dut.io.out.valid.peek().litToBoolean && waited < 20) {
              dut.clock.step(); waited += 1
            }
            dut.io.out.valid.expect(true.B)
            val canonicalIndex = if (hit >= 0) hit else keys.size & 7
            val valid = !bad || canonicalIndex == 7
            dut.io.out.bits.isValid.expect(valid.B)
            dut.io.out.bits.storedBits.expect((if (valid) (BigInt(key) << cut) | right else BigInt(0)).U)
            dut.io.out.bits.frameStart.expect((i == 0).B); dut.io.out.bits.frameEnd.expect((i == 11).B)
            val held = dut.io.out.bits.elements.values.map(_.peek().litValue).toVector
            dut.clock.step(4)
            dut.io.out.bits.elements.values.map(_.peek().litValue).toVector shouldBe held
            dut.io.out.ready.poke(true.B); dut.clock.step(); dut.io.out.ready.poke(false.B)
            cases += 1
          }
        }
        println(s"R85_ALP_BOUNDARY|direction=decoder|variant=$variant|cases=$cases|status=PASS")
      }
    }

    it should s"match canonical rejection predicates and full-dictionary sentinels (variant=$variant)" in {
      test(new AlpFp32SelectedValueDecoder(useFusedRdBoundary = fused, useStreamedRdBoundary = streamed))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B); dut.io.in.valid.poke(false.B); dut.io.out.ready.poke(false.B)
        dut.clock.step()
        final case class Probe(name: String, keys: Vector[Int] = Vector(0, 1), index: Int = 2,
            side: BigInt = BigInt(3), needsSide: Boolean = true, right: BigInt = BigInt(0x12345),
            encoded: BigInt = BigInt(0), scheme: Boolean = true, inputValid: Boolean = true,
            start: Boolean = true, accepted: Boolean = false, preservesMarkers: Boolean = true,
            recoveredKey: Int = 0)
        val probes = Vector(
          Probe("canonical-miss", accepted = true, recoveredKey = 3),
          Probe("canonical-hit", index = 1, side = 0, needsSide = false, accepted = true, recoveredKey = 1),
          Probe("duplicate-side-key", side = 1),
          Probe("left-width-overflow", side = 16),
          Probe("wrong-miss-sentinel", index = 1),
          Probe("out-of-range-hit", index = 7, side = 0, needsSide = false),
          Probe("right-width-overflow", right = BigInt(1) << 28, preservesMarkers = false),
          Probe("side-storage-overflow", side = BigInt(1) << 16, preservesMarkers = false),
          Probe("hit-with-side-data", index = 1, side = 1, needsSide = false, preservesMarkers = false),
          Probe("rd-with-decimal-field", encoded = 1, preservesMarkers = false),
          Probe("scheme-mismatch", scheme = false, preservesMarkers = false),
          Probe("invalid-input-record", inputValid = false, preservesMarkers = false),
          Probe("missing-frame-start", start = false, preservesMarkers = false),
          Probe("full-dictionary-miss", keys = (0 until 8).toVector, index = 0, side = 9,
            accepted = true, recoveredKey = 9),
          Probe("full-dictionary-duplicate-side", keys = (0 until 8).toVector, index = 0, side = 7),
          Probe("full-dictionary-wrong-sentinel", keys = (0 until 8).toVector, index = 7, side = 9),
          Probe("full-dictionary-hit", keys = (0 until 8).toVector, index = 7, side = 0,
            needsSide = false, accepted = true, recoveredKey = 7))
        for (probe <- probes) {
          cfg(dut.io.cfg.bits, 28, probe.keys)
          dut.io.cfg.ready.expect(true.B); dut.io.cfg.valid.poke(true.B)
          dut.clock.step(); dut.io.cfg.valid.poke(false.B)
          dut.io.in.ready.expect(true.B)
          dut.io.in.bits.schemeRd.poke(probe.scheme.B)
          dut.io.in.bits.encodedBits.poke(probe.encoded.U)
          dut.io.in.bits.rightBits.poke(probe.right.U)
          dut.io.in.bits.dictionaryIndex.poke(probe.index.U)
          dut.io.in.bits.needsSide.poke(probe.needsSide.B)
          dut.io.in.bits.sideBits.poke(probe.side.U)
          dut.io.in.bits.frameStart.poke(probe.start.B); dut.io.in.bits.frameEnd.poke(true.B)
          dut.io.in.bits.isValid.poke(probe.inputValid.B); dut.io.in.valid.poke(true.B)
          dut.clock.step(); dut.io.in.valid.poke(false.B)
          var waited = 0
          while (!dut.io.out.valid.peek().litToBoolean && waited < 20) { dut.clock.step(); waited += 1 }
          withClue(probe.name + ": ") {
            dut.io.out.valid.expect(true.B)
            dut.io.out.bits.isValid.expect(probe.accepted.B)
            dut.io.out.bits.storedBits.expect((if (probe.accepted)
              (BigInt(probe.recoveredKey) << 28) | probe.right else BigInt(0)).U)
            // The unchanged outer shape gate canonicalizes the entire invalid
            // record; later dictionary/join failures retain the input markers.
            dut.io.out.bits.frameStart.expect(probe.preservesMarkers.B)
            dut.io.out.bits.frameEnd.expect(probe.preservesMarkers.B)
            val held = dut.io.out.bits.elements.values.map(_.peek().litValue).toVector
            dut.clock.step(4); dut.io.out.valid.expect(true.B)
            dut.io.out.bits.elements.values.map(_.peek().litValue).toVector shouldBe held
          }
          dut.io.out.ready.poke(true.B); dut.clock.step(); dut.io.out.ready.poke(false.B)
        }
        println(s"R85_ALP_NEGATIVE|variant=$variant|cases=${probes.size}|status=PASS")
      }
    }
  }
}
