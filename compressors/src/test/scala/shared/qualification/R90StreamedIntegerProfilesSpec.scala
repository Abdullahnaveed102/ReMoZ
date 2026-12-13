/*
 * ReMoZ | shared / qualification | R90StreamedIntegerProfilesSpec
 *
 * Check streamed integer profiles with 64-sample blocks.
 * - Compare encoder bytes with independent reference data.
 * - Drive the inverse from reference bytes, not the encoder under test.
 */

package modularhwcomp.pipelines.qualification

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.pipelines.blockdeltapack._
import modularhwcomp.pipelines.sparsemap._
import modularhwcomp.pipelines.quantizedsparsemap._
import modularhwcomp.pipelines.szx._
import modularhwcomp.protocol._
import modularhwcomp.testutil._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand, pokeSampleBeat, pokeByteBeat}
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

/** Current exact 64-sample production block graphs, not legacy 8-block harnesses.
  * Encoder bytes and inverse bytes are independently generated, so matched
  * forward/inverse mistakes cannot pass through a shared roundtrip alone.
  */
trait R90SampleByteDriver extends AnyFlatSpec with ChiselScalatestTester {
  protected val annotations = Seq(VerilatorBackendAnnotation)
  protected val integers = Seq("uint8", "sint8", "sint16", "uint32", "sint32")
  protected def values(bits: Int, count: Int): Vector[BigInt] = {
    val max = (BigInt(1) << bits) - 1
    val sign = BigInt(1) << (bits - 1)
    val edge = Vector(BigInt(0), max, sign, sign - 1, BigInt(1), max - 1,
      BigInt(0), BigInt(0), BigInt(17), BigInt(18), BigInt(17))
    Vector.tabulate(count)(i => if (i % 64 < 32) BigInt(0) else edge(i % edge.size))
  }
  protected def reset(clock: Clock, rst: Reset): Unit = {
    rst.asInstanceOf[Bool].poke(true.B); clock.step(3); rst.asInstanceOf[Bool].poke(false.B); clock.step(2)
  }
  protected def byteSnapshot(b: ByteBeat): Seq[BigInt] = Seq(b.data.peek().litValue,
    b.nBytes.peek().litValue, b.frameStart.peek().litValue, b.frameEnd.peek().litValue)
  protected def sampleSnapshot(b: SampleBeat): Seq[BigInt] = Seq(b.samples(0).peek().litValue,
    b.nSamples.peek().litValue, b.frameStart.peek().litValue, b.frameEnd.peek().litValue)
  protected def resultSnapshot(b: FrameResult): Seq[BigInt] = Seq(b.frameId.peek().litValue,
    b.status.peek().litValue, b.inputItems.peek().litValue,
    b.outputItems(0).peek().litValue, b.outputBytes(0).peek().litValue, b.blockCount.peek().litValue)
  protected def command(clock: Clock, valid: Bool, ready: Bool, configure: () => Unit): Unit = {
    configure(); valid.poke(true.B)
    var cycles = 0
    while (!ready.peekBoolean() && cycles < 10000) { clock.step(); cycles += 1 }
    assert(cycles < 10000, "configuration was not accepted")
    clock.step(); valid.poke(false.B)
  }
  protected def runEncode(clock: Clock, rst: Reset, cfgValid: Bool, cfgReady: Bool,
      in: DecoupledIO[SampleBeat], out: DecoupledIO[ByteBeat], result: DecoupledIO[FrameResult],
      configure: () => Unit, samples: Vector[BigInt], expected: Seq[Int], abortFirst: Boolean,
      expectedBlocks: Int = -1): Unit = {
    clock.setTimeout(0)
    cfgValid.poke(false.B); in.valid.poke(false.B); out.ready.poke(false.B); result.ready.poke(false.B)
    if (abortFirst) {
      command(clock, cfgValid, cfgReady, configure)
      pokeSampleBeat(in.bits, samples.head, start = true, end = false)
      in.valid.poke(true.B)
      var c = 0
      while (!in.ready.peekBoolean() && c < 10000) { clock.step(); c += 1 }
      assert(c < 10000); clock.step(); in.valid.poke(false.B)
      reset(clock, rst)
      out.valid.expect(false.B); result.valid.expect(false.B)
    }
    command(clock, cfgValid, cfgReady, configure)
    val observed = ArrayBuffer.empty[Int]
    var ended = false
    var i = 0; var c = 0; var held: Option[Seq[BigInt]] = None; var holding = false
    while (!result.valid.peekBoolean() && c < 1000000) {
      if (!holding && i < samples.size && c % 5 != 0) holding = true
      val offer = holding
      in.valid.poke(offer.B)
      if (i < samples.size) pokeSampleBeat(in.bits, samples(i), i == 0, i + 1 == samples.size)
      val ready = c % 7 != 0 && c % 7 != 1
      out.ready.poke(ready.B)
      val fire = offer && in.ready.peekBoolean()
      held.foreach(v => { out.valid.expect(true.B); assert(byteSnapshot(out.bits) == v) })
      if (out.valid.peekBoolean()) {
        if (ready) {
          assert(!ended, "encoder emitted bytes after frameEnd")
          out.bits.frameStart.expect(observed.isEmpty.B)
          val data = out.bits.data.peek().litValue
          val n = out.bits.nBytes.peek().litValue.toInt
          assert(n >= 1 && n <= out.bits.data.getWidth / 8, "invalid encoder nBytes")
          (0 until n).foreach(l => observed += ((data >> (8 * l)) & 255).toInt)
          ended = out.bits.frameEnd.peekBoolean()
          held = None
        } else held = Some(byteSnapshot(out.bits))
      }
      clock.step(); if (fire) { i += 1; holding = false }; c += 1
    }
    assert(c < 1000000 && i == samples.size && ended, "encoder timeout/count/framing mismatch")
    assert(observed.toVector == expected, "encoder bytes differ from independent model")
    result.bits.status.expect(StreamStatus.Success)
    result.bits.inputItems.expect(samples.size.U)
    result.bits.outputBytes(0).expect(expected.size.U)
    result.bits.blockCount.expect((if (expectedBlocks < 0) (samples.size + 63) / 64 else expectedBlocks).U)
    val heldResult = resultSnapshot(result.bits)
    clock.step(5); result.valid.expect(true.B)
    assert(resultSnapshot(result.bits) == heldResult, "result changed under backpressure")
    in.valid.poke(false.B); result.ready.poke(true.B); clock.step(); result.ready.poke(false.B)
  }
  protected def runDecode(clock: Clock, rst: Reset, cfg: DecoupledIO[FrameCommand],
      in: DecoupledIO[ByteBeat], out: DecoupledIO[SampleBeat], result: DecoupledIO[FrameResult],
      bits: Int, signed: Boolean, bytes: Seq[Int], expected: Seq[BigInt], abortFirst: Boolean,
      frameId: Int = 902): Unit = {
    clock.setTimeout(0)
    cfg.valid.poke(false.B); in.valid.poke(false.B); out.ready.poke(false.B); result.ready.poke(false.B)
    def configure(): Unit = pokeCommand(cfg.bits, frameId, bytes.size, expected.size, bits, signed)
    val beats = bytes.grouped(in.bits.data.getWidth / 8).toVector
    def poke(index: Int, forceNoEnd: Boolean = false): Unit = {
      val b = beats(index)
      val packed = b.zipWithIndex.foldLeft(BigInt(0)) { case (p, (v, lane)) => p | (BigInt(v) << (8 * lane)) }
      pokeByteBeat(in.bits, packed, b.size, index == 0, !forceNoEnd && index + 1 == beats.size)
    }
    if (abortFirst) {
      command(clock, cfg.valid, cfg.ready, () => configure())
      poke(0, true); in.valid.poke(true.B)
      var c = 0
      while (!in.ready.peekBoolean() && c < 10000) { clock.step(); c += 1 }
      assert(c < 10000); clock.step(); in.valid.poke(false.B)
      reset(clock, rst); out.valid.expect(false.B); result.valid.expect(false.B)
    }
    command(clock, cfg.valid, cfg.ready, () => configure())
    val observed = ArrayBuffer.empty[BigInt]
    var i = 0; var c = 0; var held: Option[Seq[BigInt]] = None; var holding = false
    while (!result.valid.peekBoolean() && c < 1000000) {
      if (!holding && i < beats.size && c % 5 != 0) holding = true
      val offer = holding
      in.valid.poke(offer.B); if (i < beats.size) poke(i)
      val ready = c % 7 > 1; out.ready.poke(ready.B)
      val fire = offer && in.ready.peekBoolean()
      held.foreach(v => { out.valid.expect(true.B); assert(sampleSnapshot(out.bits) == v) })
      if (out.valid.peekBoolean()) {
        if (ready) {
          out.bits.nSamples.expect(1.U)
          out.bits.frameStart.expect(observed.isEmpty.B)
          out.bits.frameEnd.expect((observed.size + 1 == expected.size).B)
          observed += out.bits.samples(0).peek().litValue; held = None
        } else held = Some(sampleSnapshot(out.bits))
      }
      clock.step(); if (fire) { i += 1; holding = false }; c += 1
    }
    assert(c < 1000000 && i == beats.size, "decoder timeout/count mismatch")
    assert(observed.toVector == expected, "decoder differs from independently reconstructed samples")
    result.bits.status.expect(StreamStatus.Success)
    result.bits.outputItems(0).expect(expected.size.U)
    val heldResult = resultSnapshot(result.bits)
    clock.step(5); result.valid.expect(true.B)
    assert(resultSnapshot(result.bits) == heldResult)
    in.valid.poke(false.B); result.ready.poke(true.B); clock.step(); result.ready.poke(false.B)
  }
}

class R90StreamedIntegerProfilesSpec extends R90SampleByteDriver {
  behavior of "R90 streamed integer independent-oracle gates"
  for (codec <- Seq("bdp", "spm", "qsm", "zxi1"); dtype <-
      (if (codec == "qsm" || codec == "zxi1") Seq("uint8", "uint32") else integers)) {
    it should s"qualify $codec $dtype encoder and inverse at the exact production block capacity" in {
      val format = R90DatatypeProfiles.format(dtype)
      val bits = format.storageBits; val signed = dtype.startsWith("sint")
      val counts = Seq(129, 4096)
      val inputs = counts.map(values(bits, _))
      val model = inputs.map { v => codec match {
        case "bdp" => BlockDeltaPackGolden.header(bits, 64, v.size, signed) ++
          v.grouped(64).flatMap { block =>
            // The older oracle's sliding(2) indexes a singleton tail as a pair.
            // BDP1's independent singleton format is count=1,width=0,anchor.
            if (block.size == 1) Seq(1, 0) ++ (0 until bits / 8).map(
              lane => ((block.head >> (8 * lane)) & 255).toInt)
            else BlockDeltaPackGolden.block(block, bits, signed)
          }
        case "spm" => SparseMapGolden.compress(v, bits, 64, signed)
        case "qsm" => QuantizedSparseMapGolden.compress(v, bits, 64, 1)
        case "zxi1" => SzxSimpleIntGolden.compress(v, bits, 64, BigInt(3))
      }}
      val reconstructed = inputs.map { v => codec match {
        case "qsm" => QuantizedSparseMapGolden.reconstructAdaptive(v, bits, 64, 1)
        case "zxi1" => SzxSimpleIntGolden.reconstruct(v, bits, 64, BigInt(3))
        case _ => v
      }}
      codec match {
        case "bdp" => test(new BlockDeltaPackCompressor(bits, 64, 4, signed)).withAnnotations(annotations) { dut =>
          inputs.zip(model).zipWithIndex.foreach { case ((v, b), index) =>
            runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready, dut.io.in, dut.io.out, dut.io.result,
              () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.blockSize.poke(64.U) }, v, b, index == 0)
          }
        }
        case "spm" => test(new SparseMapSimpleIntCompressor(bits, 64, 4)).withAnnotations(annotations) { dut =>
          inputs.zip(model).zipWithIndex.foreach { case ((v, b), index) =>
            runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready, dut.io.in, dut.io.out, dut.io.result,
              () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.blockSize.poke(64.U) }, v, b, index == 0)
          }
        }
        case "qsm" => test(new QuantizedSparseMapSimpleIntCompressor(bits, 64, 4, 8)).withAnnotations(annotations) { dut =>
          inputs.zip(model).zipWithIndex.foreach { case ((v, b), index) =>
            runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready, dut.io.in, dut.io.out, dut.io.result,
              () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.blockSize.poke(64.U); dut.io.cfg.bits.errorBound.poke(1.U) }, v, b, index == 0)
          }
        }
        case "zxi1" => test(new SzxSimpleIntCompressor(bits, 64, 4, dividerEnableEarlyExit = true)).withAnnotations(annotations) { dut =>
          inputs.zip(model).zipWithIndex.foreach { case ((v, b), index) =>
            runEncode(dut.clock, dut.reset, dut.io.cfg.valid, dut.io.cfg.ready, dut.io.in, dut.io.out, dut.io.result,
              () => { pokeCommand(dut.io.cfg.bits.frame, 901, v.size, v.size, bits, signed); dut.io.cfg.bits.blockSize.poke(64.U); dut.io.cfg.bits.quantStep.poke(3.U) }, v, b, index == 0)
          }
        }
      }
      codec match {
        case "bdp" => test(new BlockDeltaPackDecompressor(bits, 64, 4, signed)).withAnnotations(annotations) { dut =>
          model.zip(reconstructed).zipWithIndex.foreach { case ((b, v), index) => runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, signed, b, v, index == 0) }
        }
        case "spm" => test(new SparseMapSimpleIntDecompressor(bits, 64, 4)).withAnnotations(annotations) { dut =>
          model.zip(reconstructed).zipWithIndex.foreach { case ((b, v), index) => runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, signed, b, v, index == 0) }
        }
        case "qsm" => test(new QuantizedSparseMapSimpleIntDecompressor(bits, 64, 4, 4)).withAnnotations(annotations) { dut =>
          model.zip(reconstructed).zipWithIndex.foreach { case ((b, v), index) => runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, signed, b, v, index == 0) }
        }
        case "zxi1" => test(new SzxSimpleIntDecompressor(bits, 64, 4)).withAnnotations(annotations) { dut =>
          model.zip(reconstructed).zipWithIndex.foreach { case ((b, v), index) => runDecode(dut.clock, dut.reset, dut.io.cfg, dut.io.in, dut.io.out, dut.io.result, bits, signed, b, v, index == 0) }
        }
      }
      reconstructed.zip(inputs).foreach { case (decoded, source) =>
        decoded.zip(source).foreach { case (r, s) => assert((r - s).abs <= (if (codec == "qsm" || codec == "zxi1") 1 else 0)) }
      }
      R90Evidence.qualify(codec, dtype, getClass.getName,
        Seq(codec match { case "bdp" => "BlockDeltaPackGolden"; case "spm" => "SparseMapGolden"; case "qsm" => "QuantizedSparseMapGolden"; case _ => "SzxSimpleIntGolden" }), counts,
        Seq("64-sample exact production block graph; independently encoded inverse bytes; stalls; in-flight reset; repeated frames; full-range bit patterns", "4096 tested samples are a streamed frame, not a frame-store capacity"))
    }
  }
}
