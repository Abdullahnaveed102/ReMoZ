/*
 * ReMoZ | characterization | MatchedModulePerformanceSpec
 *
 * - Separate pipelined FP32 add latency from stream acceptance intervals.
 * - Separate pipelined FP32 multiply latency from stream acceptance intervals.
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.coding.{Uleb128Decoder, Uleb128Encoder}
import modularhwcomp.infrastructure.{ElasticBuffer, SynchronousScalarFifo}
import modularhwcomp.prediction.{DeltaDecoder, DeltaEncoder}
import modularhwcomp.protocol.{ByteBeat, CodeBeat, SampleBeat}
import modularhwcomp.quantization._
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** Exact constructors shared by the service tests and independent RTL export.
  * These are the same public tops/parameters as the retained R26 OOC cases.
  * No wrapper, queue, configuration constant, or optimization is introduced.
  */
object MatchedPerformanceProfiles {
  val root = Paths.get(System.getProperty("user.dir")).getParent.resolve(
    sys.env.getOrElse("MODULAR_MATCHED_PERFORMANCE_OUTPUT",
      "evaluation/results/r70_matched_module_characterization_20261004"))
  def add() = new Binary32AddSubRne
  def mul() = new Binary32MulRne
  def iterativeMul() = new Binary32MulRneIterative
  def divide() = new IterativeUnsignedDivider(32)
  def elastic() = new ElasticBuffer(UInt(256.W), 2, true)
  def fifo() = new SynchronousScalarFifo(64, 32, 3, true)
  def pack() = new BytePacker(4)
  def unpack() = new ByteUnpacker(4)
  def lebEncode() = new Uleb128Encoder(33)
  def lebDecode() = new Uleb128Decoder(33)
  def deltaEncode() = new DeltaEncoder(32)
  def deltaDecode() = new DeltaDecoder(32)
  val profiles: Seq[(String, () => Module)] = Seq(
    "binary32_add_sub_rne" -> (() => add()),
    "binary32_mul_rne" -> (() => mul()),
    "binary32_mul_rne_iterative" -> (() => iterativeMul()),
    "iterative_unsigned_divider_32" -> (() => divide()),
    "closure_elastic_buffer_256" -> (() => elastic()),
    "synchronous_scalar_fifo_64x32" -> (() => fifo()),
    "closure_byte_packer_4" -> (() => pack()),
    "closure_byte_unpacker_4" -> (() => unpack()),
    "closure_uleb128_encoder_33" -> (() => lebEncode()),
    "closure_uleb128_decoder_33" -> (() => lebDecode()),
    "closure_delta_encoder_32" -> (() => deltaEncode()),
    "closure_delta_decoder_32" -> (() => deltaDecode()))
}

/** Fresh production-style emission is compared byte-for-byte with routed RTL. */
object EmitMatchedPerformanceProfiles extends App {
  MatchedPerformanceProfiles.profiles.foreach { case (id, gen) =>
    (new chisel3.stage.ChiselStage).emitVerilog(gen(),
      Array("--target-dir", MatchedPerformanceProfiles.root.resolve("emitted").resolve(id).toString))
  }
}

/** Characterize finite deterministic streams, not inferred universal throughput.
  * Time zero is the first driven cycle after reset; transfers occur at rising
  * edges. Latency is output-edge minus first input-edge (zero for combinational
  * paths); batch cycles include both first/last transfer edges. Inter-acceptance
  * intervals are measured separately from single-request latency. Every output
  * is checked, including frame markers, and stalled output bits must be stable.
  */
class MatchedModulePerformanceSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "R70 exact-profile module performance"

  private val rows = ArrayBuffer.empty[String]
  private val header = Seq("physical_case", "scenario", "useful_unit", "useful_count",
    "input_transfers", "output_transfers", "first_input_edge", "last_input_edge",
    "first_output_valid_edge", "first_output_edge", "last_output_edge",
    "first_output_latency_cycles", "batch_cycles", "drain_after_last_input_cycles",
    "input_gap_min", "input_gap_max", "input_gap_mean", "output_gap_min",
    "output_gap_max", "output_gap_mean", "interior_output_gap_mean",
    "input_backpressure_cycles", "output_blocked_cycles", "useful_units_per_cycle",
    "input_edges", "output_edges").mkString(",")
  private val scenarios = Seq(("single", 1, false), ("continuous64", 64, false),
    ("continuous256", 256, false), ("sink_stall256", 256, true))
  private def fp(v: Float): BigInt = BigInt(java.lang.Float.floatToRawIntBits(v).toLong & 0xffffffffL)
  private def word(v: BigInt, width: Int): BigInt = v & ((BigInt(1) << width) - 1)
  private def csv(value: Any): String = "\"" + value.toString.replace("\"", "\"\"") + "\""
  private def writeRows(): Unit = {
    Files.createDirectories(MatchedPerformanceProfiles.root)
    Files.write(MatchedPerformanceProfiles.root.resolve("measured_cycles.csv"),
      (header + "\n" + rows.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))
  }
  private def gaps(edges: Seq[Int]): Seq[Int] = edges.sliding(2).collect {
    case Seq(a, b) => b - a
  }.toSeq
  private def mean(xs: Seq[Int]): String = if (xs.isEmpty) "" else f"${xs.sum.toDouble / xs.size}%.9f"
  private def snapshot(data: Data): Seq[BigInt] = data match {
    case r: Record => r.elements.values.toSeq.flatMap(snapshot)
    case v: Vec[_] => v.toSeq.flatMap(x => snapshot(x))
    case u: UInt => Seq(u.peek().litValue)
    case s: SInt => Seq(s.peek().litValue)
    case other => throw new IllegalArgumentException(s"Unsupported measured leaf $other")
  }

  /** Independent input/output cardinalities cover packers and variable coding.
    * Input drivers use the accepted-input index and therefore hold values while
    * stalled. Warm-up/drain stay in batch rates; interior gaps discard 8 outputs
    * at each end and remain explicitly workload-conditioned observations.
    */
  private def measure[I <: Data, O <: Data](dut: Module, in: DecoupledIO[I], out: DecoupledIO[O],
      id: String, scenario: String, inCount: Int, outCount: Int, useful: Int, unit: String,
      stalls: Boolean)(drive: Int => Unit)(check: Int => Unit)(extraCheck: => Unit = ()): Unit = {
    in.valid.poke(false.B); out.ready.poke(false.B)
    dut.reset.poke(true.B); dut.clock.step(2); dut.reset.poke(false.B)
    val inputs = ArrayBuffer.empty[Int]; val outputs = ArrayBuffer.empty[Int]
    var cycle = 0; var firstValid = -1; var inBlocked = 0; var outBlocked = 0
    var retained: Option[Seq[BigInt]] = None
    while (outputs.size < outCount && cycle < 40000) {
      val haveInput = inputs.size < inCount
      in.valid.poke(haveInput.B)
      if (haveInput) drive(inputs.size)
      val ready = !stalls || !(cycle % 7 == 4 || cycle % 7 == 5)
      out.ready.poke(ready.B)
      val inputFire = haveInput && in.ready.peekBoolean()
      val valid = out.valid.peekBoolean()
      retained.foreach { previous =>
        assert(valid, s"$id lost output valid under backpressure")
        assert(snapshot(out.bits) == previous, s"$id changed stalled output")
      }
      if (valid) {
        if (firstValid < 0) firstValid = cycle
        check(outputs.size)
      }
      if (haveInput && !in.ready.peekBoolean()) inBlocked += 1
      if (valid && !ready) outBlocked += 1
      retained = if (valid && !ready) Some(snapshot(out.bits)) else None
      extraCheck
      if (inputFire) inputs += cycle
      if (valid && ready) outputs += cycle
      dut.clock.step(); cycle += 1
    }
    assert(inputs.size == inCount && outputs.size == outCount, s"$id/$scenario incomplete")
    in.valid.poke(false.B); out.ready.poke(true.B)
    dut.clock.step(2)
    out.valid.expect(false.B)
    val ig = gaps(inputs.toSeq); val og = gaps(outputs.toSeq)
    val interior = if (outputs.size > 18) gaps(outputs.drop(8).dropRight(8).toSeq) else Seq.empty[Int]
    val batch = outputs.last - inputs.head + 1
    rows += Seq(id, scenario, unit, useful, inCount, outCount, inputs.head, inputs.last,
      firstValid, outputs.head, outputs.last, outputs.head - inputs.head, batch,
      outputs.last - inputs.last, ig.minOption.getOrElse(""), ig.maxOption.getOrElse(""), mean(ig),
      og.minOption.getOrElse(""), og.maxOption.getOrElse(""), mean(og), mean(interior),
      inBlocked, outBlocked, f"${useful.toDouble / batch}%.12f",
      inputs.mkString(";"), outputs.mkString(";")).map(csv).mkString(",")
    writeRows()
  }

  it should "separate pipelined FP32 add latency from stream acceptance intervals" in {
    test(MatchedPerformanceProfiles.add()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.in, d.io.out, "binary32_add_sub_rne", s, n, n, n, "operation", stall) { i =>
          d.io.in.bits.lhsBits.poke(fp((i % 29).toFloat).U)
          d.io.in.bits.rhsBits.poke(fp(0.5f).U); d.io.in.bits.subtract.poke(false.B)
        } { i => d.io.out.bits.storedBits.expect(fp((i % 29).toFloat + 0.5f).U)
          d.io.out.bits.exceptionFlags.expect(0.U) }()
      }
    }
  }
  it should "separate pipelined FP32 multiply latency from stream acceptance intervals" in {
    test(MatchedPerformanceProfiles.mul()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.in, d.io.out, "binary32_mul_rne", s, n, n, n, "operation", stall) { i =>
          d.io.in.bits.lhsBits.poke(fp((i % 29 + 1).toFloat).U); d.io.in.bits.rhsBits.poke(fp(0.5f).U)
        } { i => d.io.out.bits.storedBits.expect(fp((i % 29 + 1).toFloat * 0.5f).U)
          d.io.out.bits.exceptionFlags.expect(0.U) }()
      }
    }
  }
  it should "measure the exact iterative FP32 multiply alternative" in {
    test(MatchedPerformanceProfiles.iterativeMul()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.in, d.io.out, "binary32_mul_rne_iterative", s, n, n, n, "operation", stall) { i =>
          d.io.in.bits.lhsBits.poke(fp((i % 29 + 1).toFloat).U); d.io.in.bits.rhsBits.poke(fp(0.5f).U)
        } { i => d.io.out.bits.storedBits.expect(fp((i % 29 + 1).toFloat * 0.5f).U)
          d.io.out.bits.exceptionFlags.expect(0.U) }()
      }
    }
  }
  it should "measure exact UInt32 division with multiple quotient and remainder values" in {
    test(MatchedPerformanceProfiles.divide()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.in, d.io.out, "iterative_unsigned_divider_32", s, n, n, n, "operation", stall) { i =>
          d.io.in.bits.dividend.poke((1000 + i * 97).U); d.io.in.bits.divisor.poke(7.U)
        } { i => d.io.out.bits.quotient.expect(((1000 + i * 97) / 7).U)
          d.io.out.bits.remainder.expect(((1000 + i * 97) % 7).U) } {
          d.io.error.valid.expect(false.B)
        }
      }
    }
  }
  it should "measure a ready-isolating two-entry UInt256 elastic buffer" in {
    test(MatchedPerformanceProfiles.elastic()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.in, d.io.out, "closure_elastic_buffer_256", s, n, n, n, "word256", stall) { i =>
          d.io.in.bits.poke(((BigInt(i + 1) << 192) | BigInt(97 * i)).U)
        } { i => d.io.out.bits.expect(((BigInt(i + 1) << 192) | BigInt(97 * i)).U) }()
      }
    }
  }
  it should "measure simultaneous streaming through the retained 64x32 explicit-memory FIFO" in {
    test(MatchedPerformanceProfiles.fifo()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        measure(d, d.io.enq, d.io.deq, "synchronous_scalar_fifo_64x32", s, n, n, n, "word32", stall) { i =>
          d.io.enq.bits.poke((BigInt("a5000000", 16) + i).U)
        } { i => d.io.deq.bits.expect((BigInt("a5000000", 16) + i).U) }()
        d.io.count.expect(0.U)
      }
    }
  }
  private def byteDrive(port: ByteBeat, value: BigInt, count: Int, start: Boolean, end: Boolean): Unit = {
    port.data.poke(value.U); port.nBytes.poke(count.U)
    port.frameStart.poke(start.B); port.frameEnd.poke(end.B)
  }
  private def byteCheck(port: ByteBeat, value: BigInt, count: Int, start: Boolean, end: Boolean): Unit = {
    port.data.expect(value.U); port.nBytes.expect(count.U)
    port.frameStart.expect(start.B); port.frameEnd.expect(end.B)
  }
  it should "measure scalar-byte packing with exact byte counts and partial tail" in {
    test(MatchedPerformanceProfiles.pack()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        val bytes = if (n == 1) 3 else n + 3
        val expected = (0 until bytes).grouped(4).map(_.toVector).toVector
        measure(d, d.io.in, d.io.out, "closure_byte_packer_4", s, bytes, expected.size, bytes, "byte", stall) { i =>
          byteDrive(d.io.in.bits, i & 255, 1, i == 0, i == bytes - 1)
        } { i => val g = expected(i); val packed = g.zipWithIndex.map { case (v, j) => BigInt(v & 255) << (8 * j) }.sum
          byteCheck(d.io.out.bits, packed, g.size, i == 0, i == expected.size - 1) }()
      }
    }
  }
  it should "measure four-byte unpacking including replacement and partial final beat" in {
    test(MatchedPerformanceProfiles.unpack()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        val bytes = if (n == 1) 3 else n + 3
        val groups = (0 until bytes).grouped(4).map(_.toVector).toVector
        measure(d, d.io.in, d.io.out, "closure_byte_unpacker_4", s, groups.size, bytes, bytes, "byte", stall) { i =>
          val g = groups(i); val packed = g.zipWithIndex.map { case (v, j) => BigInt(v & 255) << (8 * j) }.sum
          byteDrive(d.io.in.bits, packed, g.size, i == 0, i == groups.size - 1)
        } { i => byteCheck(d.io.out.bits, i & 255, 1, i == 0, i == bytes - 1) }()
      }
    }
  }
  private def codes(n: Int): Vector[BigInt] = Vector.tabulate(n) { i =>
    Vector(BigInt(i & 127), BigInt(16384 + i), (BigInt(1) << 32) + i)(i % 3)
  }
  private def leb(value: BigInt): Vector[Int] = {
    val out = ArrayBuffer.empty[Int]; var remaining = value
    do { val low = (remaining & 127).toInt; remaining >>= 7
      out += (low | (if (remaining > 0) 128 else 0)) } while (remaining > 0)
    out.toVector
  }
  private def codeDrive(port: CodeBeat, value: BigInt, start: Boolean, end: Boolean): Unit = {
    port.codes(0).poke(value.U); port.nCodes.poke(1.U)
    port.frameStart.poke(start.B); port.frameEnd.poke(end.B)
  }
  it should "measure workload-dependent ULEB encoding without claiming one universal II" in {
    test(MatchedPerformanceProfiles.lebEncode()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        val values = codes(n); val bytes = values.flatMap(leb)
        measure(d, d.io.in, d.io.out, "closure_uleb128_encoder_33", s, n, bytes.size, n, "code33", stall) { i =>
          codeDrive(d.io.in.bits, values(i), i == 0, i == n - 1)
        } { i => byteCheck(d.io.out.bits, bytes(i), 1, i == 0, i == bytes.size - 1) }()
      }
    }
  }
  it should "measure workload-dependent ULEB decoding with an independent byte encoder" in {
    test(MatchedPerformanceProfiles.lebDecode()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) =>
        val values = codes(n); val bytes = values.flatMap(leb)
        measure(d, d.io.in, d.io.out, "closure_uleb128_decoder_33", s, bytes.size, n, n, "code33", stall) { i =>
          byteDrive(d.io.in.bits, bytes(i), 1, i == 0, i == bytes.size - 1)
        } { i => d.io.out.bits.codes(0).expect(values(i).U); d.io.out.bits.nCodes.expect(1.U)
          d.io.out.bits.frameStart.expect((i == 0).B); d.io.out.bits.frameEnd.expect((i == n - 1).B) } {
          d.io.error.valid.expect(false.B)
        }
      }
    }
  }
  private def samples(n: Int): Vector[BigInt] = Vector.tabulate(n)(i => BigInt((i * 37) % 997 - 498))
  private def deltas(xs: Vector[BigInt]): Vector[BigInt] = xs.indices.map(i => if (i == 0) xs(i) else xs(i) - xs(i - 1)).toVector
  private def sampleDrive(port: SampleBeat, value: BigInt, start: Boolean, end: Boolean): Unit = {
    port.samples(0).poke(word(value, 32).U); port.nSamples.poke(1.U)
    port.frameStart.poke(start.B); port.frameEnd.poke(end.B)
  }
  it should "measure the signed delta predictor under continuous and stalled traffic" in {
    test(MatchedPerformanceProfiles.deltaEncode()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) => val values = samples(n); val expected = deltas(values)
        measure(d, d.io.in, d.io.out, "closure_delta_encoder_32", s, n, n, n, "sample32", stall) { i =>
          sampleDrive(d.io.in.bits, values(i), i == 0, i == n - 1)
        } { i => d.io.out.bits.codes(0).expect(word(expected(i), 33).U); d.io.out.bits.nCodes.expect(1.U)
          d.io.out.bits.frameStart.expect((i == 0).B); d.io.out.bits.frameEnd.expect((i == n - 1).B) }()
      }
    }
  }
  it should "measure the same-cycle signed delta inverse without inventing internal latency" in {
    test(MatchedPerformanceProfiles.deltaDecode()).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
      scenarios.foreach { case (s, n, stall) => val values = samples(n); val encoded = deltas(values)
        measure(d, d.io.in, d.io.out, "closure_delta_decoder_32", s, n, n, n, "sample32", stall) { i =>
          codeDrive(d.io.in.bits, word(encoded(i), 33), i == 0, i == n - 1)
        } { i => d.io.out.bits.samples(0).expect(word(values(i), 32).U); d.io.out.bits.nSamples.expect(1.U)
          d.io.out.bits.frameStart.expect((i == 0).B); d.io.out.bits.frameEnd.expect((i == n - 1).B) }()
      }
    }
  }
}
