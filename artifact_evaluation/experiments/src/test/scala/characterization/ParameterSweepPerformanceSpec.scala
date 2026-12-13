/*
 * ReMoZ | characterization | ParameterSweepPerformanceSpec
 *
 * A bounded parameter study of six existing public primitives, not six new library
 * modules.
 * - Methods: pack, unpack, elastic.
 */

package modularhwcomp.characterization

import chisel3._
import chisel3.util.DecoupledIO
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.adapters.{BytePacker, ByteUnpacker}
import modularhwcomp.coding.{Uleb128Decoder, Uleb128Encoder}
import modularhwcomp.infrastructure.{ElasticBuffer, SynchronousScalarFifo}
import modularhwcomp.protocol.{ByteBeat, CodeBeat}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable.ArrayBuffer

/** A bounded parameter study of six existing public primitives, not six new
  * library modules. Tests and production RTL emission share the constructors.
  * Width/depth choices are explicit; no wrapper silently changes the datapath.
  */
object ParameterSweepProfiles {
  case class Profile(id: String, kind: String, parameters: Map[String, String],
      usefulUnit: String, usefulBits: Int, retainedBaseline: String = "") {
    def int(key: String): Int = parameters(key).toInt
    def bool(key: String): Boolean = parameters(key).toBoolean
    def json: String = {
      val params = parameters.toSeq.sortBy(_._1).map { case (k, v) =>
        s"\"$k\":$v"
      }.mkString(",")
      s"""{"profile_id":"$id","module_type":"$kind","parameters":{$params},"useful_unit":"$usefulUnit","useful_bits":$usefulBits,"retained_baseline_case":"$retainedBaseline","top":"$kind","rtl_directory":"emitted/$id"}"""
    }
  }
  val root = Paths.get(System.getProperty("user.dir")).getParent.resolve(
    sys.env.getOrElse("MODULAR_PARAMETER_SWEEP_OUTPUT",
      "evaluation/results/r71_parameter_sweep_20261004"))
  val packProfiles = Seq(1, 4, 8).map(w => Profile(s"byte_packer_$w", "BytePacker",
    Map("outBytes" -> w.toString), "byte", 8,
    if (w == 4) "closure_byte_packer_4" else ""))
  val unpackProfiles = Seq(1, 4, 8).map(w => Profile(s"byte_unpacker_$w", "ByteUnpacker",
    Map("inBytes" -> w.toString), "byte", 8,
    if (w == 4) "closure_byte_unpacker_4" else ""))
  val elasticProfiles = Seq((32, 2, true), (256, 2, true), (256, 8, true), (256, 2, false)).map {
    case (bits, depth, isolate) => Profile(s"elastic_${bits}_${depth}_${if (isolate) "isolated" else "pipelined"}",
      "ElasticBuffer", Map("dataBits" -> bits.toString, "entries" -> depth.toString,
        "isolateReady" -> isolate.toString), "record", bits,
      if (bits == 256 && depth == 2 && isolate) "closure_elastic_buffer_256" else "")
  }
  val fifoProfiles = Seq((16, 3), (64, 3), (512, 3), (64, 2)).map { case (depth, response) =>
    Profile(s"fifo_${depth}x32_response$response", "SynchronousScalarFifo",
      Map("entries" -> depth.toString, "dataBits" -> "32", "responseDepth" -> response.toString,
        "useExplicitBlockRam" -> "true"), "word", 32,
      if (depth == 64 && response == 3) "synchronous_scalar_fifo_64x32" else "")
  }
  val encodeProfiles = Seq(8, 16, 33).map(w => Profile(s"uleb128_encoder_$w", "Uleb128Encoder",
    Map("codeBits" -> w.toString), "code", w,
    if (w == 33) "closure_uleb128_encoder_33" else ""))
  val decodeProfiles = Seq(8, 16, 33).map(w => Profile(s"uleb128_decoder_$w", "Uleb128Decoder",
    Map("codeBits" -> w.toString), "code", w,
    if (w == 33) "closure_uleb128_decoder_33" else ""))
  val profiles = packProfiles ++ unpackProfiles ++ elasticProfiles ++ fifoProfiles ++ encodeProfiles ++ decodeProfiles
  def pack(p: Profile) = new BytePacker(p.int("outBytes"))
  def unpack(p: Profile) = new ByteUnpacker(p.int("inBytes"))
  def elastic(p: Profile) = new ElasticBuffer(UInt(p.int("dataBits").W), p.int("entries"), p.bool("isolateReady"))
  def fifo(p: Profile) = new SynchronousScalarFifo(p.int("entries"), p.int("dataBits"),
    p.int("responseDepth"), p.bool("useExplicitBlockRam"))
  def encode(p: Profile) = new Uleb128Encoder(p.int("codeBits"))
  def decode(p: Profile) = new Uleb128Decoder(p.int("codeBits"))
  def generate(p: Profile): Module = p.kind match {
    case "BytePacker" => pack(p)
    case "ByteUnpacker" => unpack(p)
    case "ElasticBuffer" => elastic(p)
    case "SynchronousScalarFifo" => fifo(p)
    case "Uleb128Encoder" => encode(p)
    case "Uleb128Decoder" => decode(p)
  }
  def publishProfiles(): Unit = {
    Files.createDirectories(root)
    val json = """{"schema_version":1,"experiment":"R71 parameter sweep","new_public_modules":0,"clock_conversion":"cycles are measured; MHz conversion is conditional on exact-profile routed timing","profiles":[""" +
      profiles.map(_.json).mkString(",\n") + "]}\n"
    Files.write(root.resolve("profiles.json"), json.getBytes(StandardCharsets.UTF_8))
  }
}

/** Emit exact tested constructor parameters for fresh OOC characterization.
  * Simulation and synthesis emitters intentionally use their normal respective
  * lowering paths. Source/constructor correspondence is recorded; simulator
  * instrumentation is not falsely claimed to be byte-identical synthesis RTL.
  */
object EmitParameterSweepProfiles extends App {
  ParameterSweepProfiles.publishProfiles()
  ParameterSweepProfiles.profiles.foreach { p =>
    (new chisel3.stage.ChiselStage).emitVerilog(ParameterSweepProfiles.generate(p),
      Array("--target-dir", ParameterSweepProfiles.root.resolve("emitted").resolve(p.id).toString))
  }
}

/** Six finite traffic regimes separate latency, continuous transfer intervals,
  * finite-batch throughput, source bubbles, sink backpressure, and fill/drain.
  * Every output is checked against a software oracle, including canonical
  * partial-byte lanes and frame markers. Raw per-cycle ready/valid/payload
  * traces make all performance counters auditable without rerunning simulation.
  */
class ParameterSweepPerformanceSpec extends AnyFlatSpec with ChiselScalatestTester {
  import ParameterSweepProfiles._
  behavior of "R71 existing-module parameter sweeps"
  private val rows = ArrayBuffer.empty[String]
  private val scenarios = Seq("single", "continuous64", "continuous256", "sink_stall256",
    "source_bubbles256", "fill_drain")
  private val header = Seq("profile_id", "scenario", "workload", "useful_unit", "useful_bits",
    "useful_count", "input_transfers", "output_transfers", "first_input_edge", "last_input_edge",
    "first_output_valid_edge", "first_output_edge", "last_output_edge", "first_output_latency_cycles",
    "batch_cycles", "drain_after_last_input_cycles", "input_gap_min", "input_gap_max", "input_gap_mean",
    "output_gap_min", "output_gap_max", "output_gap_mean", "interior_output_gap_mean",
    "input_backpressure_cycles", "output_blocked_cycles", "source_idle_cycles", "sink_not_ready_cycles",
    "useful_units_per_cycle", "useful_bits_per_cycle", "input_edges", "output_edges", "trace_file").mkString(",")
  private def csv(x: Any): String = "\"" + x.toString.replace("\"", "\"\"") + "\""
  private def gaps(xs: Seq[Int]): Seq[Int] = xs.sliding(2).collect { case Seq(a, b) => b - a }.toSeq
  private def avg(xs: Seq[Int]): String = if (xs.isEmpty) "" else f"${xs.sum.toDouble / xs.size}%.9f"
  private def snapshot(d: Data): Seq[BigInt] = d match {
    case r: Record => r.elements.values.toSeq.flatMap(snapshot)
    case v: Vec[_] => v.toSeq.flatMap(snapshot)
    case u: UInt => Seq(u.peek().litValue)
    case s: SInt => Seq(s.peek().litValue)
    case other => throw new IllegalArgumentException(s"unsupported trace leaf: $other")
  }
  private def leafNames(d: Data, prefix: String = ""): Seq[String] = d match {
    case r: Record => r.elements.toSeq.flatMap { case (name, leaf) => leafNames(leaf, if (prefix.isEmpty) name else s"$prefix.$name") }
    case v: Vec[_] => v.toSeq.zipWithIndex.flatMap { case (leaf, i) => leafNames(leaf, s"$prefix[$i]") }
    case _ => Seq(if (prefix.isEmpty) "value" else prefix)
  }
  private def count(p: Profile, scenario: String): Int = scenario match {
    case "single" => 1
    case "continuous64" => 64
    case "fill_drain" => math.max(256, p.parameters.getOrElse("entries", "16").toInt * 2 + 17)
    case _ => 256
  }
  private def heldCycles(p: Profile): Int = p.parameters.getOrElse("entries", "16").toInt + 8
  private def writeRows(): Unit = {
    publishProfiles()
    Files.write(root.resolve("measured_cycles.csv"),
      (header + "\n" + rows.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))
  }

  private def measure[I <: Data, O <: Data](d: Module, in: DecoupledIO[I], out: DecoupledIO[O],
      p: Profile, scenario: String, workload: String, inCount: Int, outCount: Int, useful: Int)
      (drive: Int => Unit)(check: Int => Unit)(extra: => Unit = ()): Unit = {
    in.valid.poke(false.B); out.ready.poke(false.B)
    d.reset.poke(true.B); d.clock.step(2); d.reset.poke(false.B)
    val schemaPath = root.resolve("traces").resolve(p.id).resolve("io_schema.json")
    Files.createDirectories(schemaPath.getParent)
    val schema = s"""{"input":[${leafNames(in.bits).map(csv).mkString(",")}],"output":[${leafNames(out.bits).map(csv).mkString(",")}]}\n"""
    Files.write(schemaPath, schema.getBytes(StandardCharsets.UTF_8))
    val inputs = ArrayBuffer.empty[Int]; val outputs = ArrayBuffer.empty[Int]
    val trace = ArrayBuffer("edge,input_valid,input_ready,output_valid,output_ready,input_index,output_index,input_payload,output_payload,phase")
    var cycle = 0; var firstValid = -1; var inputBlocked = 0; var outputBlocked = 0
    var sourceIdle = 0; var sinkIdle = 0; var offered = false
    var heldOut: Option[Seq[BigInt]] = None; var heldIn: Option[Seq[BigInt]] = None
    while (outputs.size < outCount && cycle < 100000) {
      if (!offered && inputs.size < inCount && (scenario != "source_bubbles256" || cycle % 5 < 3)) offered = true
      in.valid.poke(offered.B)
      if (offered) drive(inputs.size)
      val ready = scenario match {
        case "sink_stall256" => !(cycle % 7 == 4 || cycle % 7 == 5)
        case "fill_drain" => cycle >= heldCycles(p)
        case _ => true
      }
      out.ready.poke(ready.B)
      val inReady = in.ready.peekBoolean(); val valid = out.valid.peekBoolean()
      val inPayload = if (offered) snapshot(in.bits) else Seq.empty
      val outPayload = if (valid) snapshot(out.bits) else Seq.empty
      heldIn.foreach(x => assert(offered && x == inPayload, s"${p.id}: source violated stalled-input stability"))
      heldOut.foreach(x => assert(valid && x == outPayload, s"${p.id}: stalled output changed or disappeared"))
      if (valid) {
        assert(outputs.size < outCount, s"${p.id}: unexpected output")
        if (firstValid < 0) firstValid = cycle
        check(outputs.size)
      }
      extra
      trace += Seq(cycle, offered, inReady, valid, ready, inputs.size, outputs.size,
        inPayload.map(_.toString(16)).mkString(";"), outPayload.map(_.toString(16)).mkString(";"), "workload").map(csv).mkString(",")
      if (offered && !inReady) inputBlocked += 1
      if (valid && !ready) outputBlocked += 1
      if (!offered && inputs.size < inCount) sourceIdle += 1
      if (!ready) sinkIdle += 1
      heldIn = if (offered && !inReady) Some(inPayload) else None
      heldOut = if (valid && !ready) Some(outPayload) else None
      if (offered && inReady) { inputs += cycle; offered = false }
      if (valid && ready) outputs += cycle
      d.clock.step(); cycle += 1
    }
    assert(inputs.size == inCount && outputs.size == outCount, s"${p.id}/$scenario incomplete")
    in.valid.poke(false.B); out.ready.poke(true.B)
    // Check every drain edge: a delayed surplus output must not be consumed
    // invisibly by a multi-cycle step followed by just one final assertion.
    for (_ <- 0 until 4) {
      out.valid.expect(false.B); extra
      trace += Seq(cycle, false, in.ready.peekBoolean(), false, true, inputs.size, outputs.size,
        "", "", "drain").map(csv).mkString(",")
      d.clock.step(); cycle += 1
    }
    val ig = gaps(inputs.toSeq); val og = gaps(outputs.toSeq)
    val interior = if (outputs.size > 18) gaps(outputs.drop(8).dropRight(8).toSeq) else Seq.empty[Int]
    val batch = outputs.last - inputs.head + 1
    val traceFile = s"traces/${p.id}/$scenario.csv"
    Files.createDirectories(root.resolve(traceFile).getParent)
    Files.write(root.resolve(traceFile), (trace.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))
    rows += Seq(p.id, scenario, workload, p.usefulUnit, p.usefulBits, useful, inCount, outCount,
      inputs.head, inputs.last, firstValid, outputs.head, outputs.last, outputs.head - inputs.head,
      batch, outputs.last - inputs.last, ig.minOption.getOrElse(""), ig.maxOption.getOrElse(""), avg(ig),
      og.minOption.getOrElse(""), og.maxOption.getOrElse(""), avg(og), avg(interior),
      inputBlocked, outputBlocked, sourceIdle, sinkIdle, f"${useful.toDouble / batch}%.12f",
      f"${useful.toDouble * p.usefulBits / batch}%.12f", inputs.mkString(";"), outputs.mkString(";"), traceFile).map(csv).mkString(",")
    writeRows()
  }
  private def byteDrive(b: ByteBeat, value: BigInt, n: Int, start: Boolean, end: Boolean): Unit = {
    b.data.poke(value.U); b.nBytes.poke(n.U); b.frameStart.poke(start.B); b.frameEnd.poke(end.B)
  }
  private def byteCheck(b: ByteBeat, value: BigInt, n: Int, start: Boolean, end: Boolean): Unit = {
    b.data.expect(value.U); b.nBytes.expect(n.U); b.frameStart.expect(start.B); b.frameEnd.expect(end.B)
  }
  private def bytes(n: Int): Vector[Int] = Vector.tabulate(n)(i => (i * 97 + 41) & 255)
  private def packed(g: Seq[Int]): BigInt = g.zipWithIndex.map { case (v, lane) => BigInt(v) << (8 * lane) }.sum
  private def codeDrive(b: CodeBeat, value: BigInt, start: Boolean, end: Boolean): Unit = {
    b.codes(0).poke(value.U); b.nCodes.poke(1.U); b.frameStart.poke(start.B); b.frameEnd.poke(end.B)
  }
  private def leb(value: BigInt): Vector[Int] = {
    val encoded = ArrayBuffer.empty[Int]; var left = value
    do { val payload = (left & 127).toInt; left >>= 7
      encoded += (payload | (if (left > 0) 128 else 0)) } while (left > 0)
    encoded.toVector
  }
  private def codes(n: Int, width: Int): Vector[BigInt] = {
    val max = (BigInt(1) << width) - 1
    Vector.tabulate(n)(i => Vector(BigInt(i & 127), BigInt(128 + (i & 127)), max - i % 17)(i % 3))
  }

  packProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(pack(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        scenarios.foreach { s =>
          val n = count(p, s); val values = bytes(if (n == 1) 1 else n + 3)
          val groups = values.grouped(p.int("outBytes")).toVector
          measure(d, d.io.in, d.io.out, p, s, "scalar byte frame; common byte sequence across widths; canonical partial tail",
            values.size, groups.size, values.size) { i => byteDrive(d.io.in.bits, values(i), 1, i == 0, i == values.size - 1) } {
            i => byteCheck(d.io.out.bits, packed(groups(i)), groups(i).size, i == 0, i == groups.size - 1)
          }()
        }
      }
    }
  }
  unpackProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(unpack(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        scenarios.foreach { s =>
          val n = count(p, s); val values = bytes(if (n == 1) 1 else n + 3)
          val groups = values.grouped(p.int("inBytes")).toVector
          measure(d, d.io.in, d.io.out, p, s, "packed byte frame; common byte sequence across widths; canonical partial tail",
            groups.size, values.size, values.size) { i => byteDrive(d.io.in.bits, packed(groups(i)), groups(i).size, i == 0, i == groups.size - 1) } {
            i => byteCheck(d.io.out.bits, values(i), 1, i == 0, i == values.size - 1)
          }()
        }
      }
    }
  }
  elasticProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(elastic(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        def value(i: Int): BigInt = ((BigInt(i + 1) << (p.usefulBits - 8)) | BigInt(97 * i)) & ((BigInt(1) << p.usefulBits) - 1)
        scenarios.foreach { s => val n = count(p, s)
          measure(d, d.io.in, d.io.out, p, s, "fixed-width records; edge-identical offer policy; data width explicitly reported", n, n, n) {
            i => d.io.in.bits.poke(value(i).U)
          } { i => d.io.out.bits.expect(value(i).U) }()
        }
      }
    }
  }
  fifoProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(fifo(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        scenarios.foreach { s => val n = count(p, s)
          measure(d, d.io.enq, d.io.deq, p, s, "UInt32 FIFO words; fill_drain alone exceeds depth twice; explicit 1R1W memory", n, n, n) {
            i => d.io.enq.bits.poke((BigInt("a5000000", 16) + i).U)
          } { i => d.io.deq.bits.expect((BigInt("a5000000", 16) + i).U) } {
            assert(d.io.count.peek().litValue <= p.int("entries"))
          }
          d.io.count.expect(0.U)
        }
      }
    }
  }
  encodeProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(encode(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        (scenarios :+ "shared_range256").foreach { s => val n = count(p, s)
          val values = codes(n, if (s == "shared_range256") 8 else p.usefulBits); val encoded = values.flatMap(leb)
          val workload = if (s == "shared_range256") "identical UInt8-range values across code widths; 1-byte/2-byte canonical codes" else
            "alternating 1-byte,2-byte,max-width ULEB codes; workload changes explicitly with code width"
          measure(d, d.io.in, d.io.out, p, s, workload, n, encoded.size, n) {
            i => codeDrive(d.io.in.bits, values(i), i == 0, i == n - 1)
          } { i => byteCheck(d.io.out.bits, encoded(i), 1, i == 0, i == encoded.size - 1) }()
        }
      }
    }
  }
  decodeProfiles.foreach { p =>
    it should s"measure and verify ${p.id} across all six traffic regimes" in {
      test(decode(p)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        (scenarios :+ "shared_range256").foreach { s => val n = count(p, s)
          val values = codes(n, if (s == "shared_range256") 8 else p.usefulBits); val encoded = values.flatMap(leb)
          val workload = if (s == "shared_range256") "identical UInt8-range values across code widths; independently generated 1-byte/2-byte canonical codes" else
            "alternating 1-byte,2-byte,max-width ULEB codes; independently generated canonical bytes"
          measure(d, d.io.in, d.io.out, p, s, workload, encoded.size, n, n) {
            i => byteDrive(d.io.in.bits, encoded(i), 1, i == 0, i == encoded.size - 1)
          } { i => d.io.out.bits.codes(0).expect(values(i).U); d.io.out.bits.nCodes.expect(1.U)
            d.io.out.bits.frameStart.expect((i == 0).B); d.io.out.bits.frameEnd.expect((i == n - 1).B)
          } { d.io.error.valid.expect(false.B) }
        }
      }
    }
  }
}
