/*
 * ReMoZ | experiments | R85InterfaceEvolutionSpec
 *
 * Exercise both connection methods after an interface change.
 * - Reject stale declarations during elaboration.
 * - Check lane order against observed transfers during simulation.
 */

package modularhwcomp.experiments.r85

import chisel3._
import chisel3.stage.ChiselStage
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol._
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec
import java.nio.file.{Files, Paths}
import java.nio.charset.StandardCharsets
import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer

class R85InterfaceEvolutionSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "R85 shared provider interface evolution"
  private def elaborate(method: String, consumer: R85Consumer, scenario: String,
      fault: String): (Int, Int) = {
    var counts = (0, 0)
    val root = Files.createDirectories(Paths.get("build/r85_interface_evolution/elaboration"))
    (new ChiselStage).emitChirrtl({
      val dut = new R85EvolutionComposition(method, consumer, scenario, fault)
      counts = dut.checkedCounts
      dut
    }, Array("--target-dir", Files.createTempDirectory(root, "elaborate-").toString))
    counts
  }
  private def causes(error: Throwable): String = {
    val messages = ArrayBuffer.empty[String]
    var current = Option(error)
    while (current.nonEmpty) {
      messages += Option(current.get.getMessage).getOrElse(current.get.getClass.getSimpleName)
      current = Option(current.get.getCause)
    }
    messages.mkString(" / ").replace('|', '/')
  }

  for (method <- R85Study.methods; consumer <- R85Study.consumers) {
    for (scenario <- R85Study.positiveCases) {
      it should s"accept $method ${consumer.id} $scenario" in {
        val counts = elaborate(method, consumer, scenario, "none")
        val expected = if (scenario == "explicit-migration-adapter") (3, 8) else (2, 6)
        assert(counts == expected)
        println(s"R85_POSITIVE|method=$method|consumer=${consumer.id}|scenario=$scenario" +
          s"|edges=${counts._1}|endpoints=${counts._2}|accepted=true")
      }
      it should s"preserve complete codec bytes samples and framing for $method ${consumer.id} $scenario" in {
        test(new R85EvolutionComposition(method, consumer, scenario))
            .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          initialize(dut)
          for (schedule <- 0 to 1; (fixture, samples) <- fixtures(consumer)) {
            val frameId = 113 + schedule * 16 + fixtures(consumer).map(_._1).indexOf(fixture)
            val expected = oracle(samples, consumer)
            configure(dut, samples.size, expected.size, frameId)
            val row = runFrame(dut, fixture, samples, expected, schedule, frameId)
            println(row)
          }
        }
      }
    }
    for (fault <- R85Study.staticFaults) {
      it should s"reject $method ${consumer.id} $fault at elaboration" in {
        val reason = causes(intercept[Exception] {
          elaborate(method, consumer, "semantic-new-new", fault)
        })
        val expected = if (method == "como") fault match {
          case "stale-layout" => "physical payload shape mismatch"
          case "stale-semantic" => "record"
          case "stale-owner-declaration" => "physical module contract mismatch"
        } else fault match {
          case "stale-layout" => "physical shape mismatch"
          case "stale-semantic" => "semantic mismatch"
          case "stale-owner-declaration" => "stale provider declaration"
        }
        assert(reason.toLowerCase.contains(expected), s"unexpected rejection: $reason")
        println(s"R85_STATIC|method=$method|consumer=${consumer.id}|fault=$fault" +
          s"|rejected=true|phase=elaboration|reason=$reason")
      }
    }
    it should s"detect actual mislabeled lane behavior with a runtime oracle for $method ${consumer.id}" in {
      // Both descriptors agree and both static checkers accept this module.
      val counts = elaborate(method, consumer, "semantic-new-new", "declared-high-behaves-low")
      assert(counts == (2, 6))
      test(new R85EvolutionComposition(method, consumer, "semantic-new-new", "declared-high-behaves-low"))
          .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        val samples = fixtures(consumer).find(_._1 == "partial").get._2
        val expected = oracle(samples, consumer)
        configure(dut, samples.size, expected.size, 233)
        val failure = intercept[org.scalatest.exceptions.TestFailedException] {
          runFrame(dut, "partial", samples, expected, 1, 233)
        }
        assert(causes(failure).contains("independent transport lane oracle"))
        println(s"R85_RUNTIME|method=$method|consumer=${consumer.id}" +
          "|fault=declared-high-behaves-low|static_accepted=true|runtime_rejected=true|oracle=transport-lane-placement")
      }
    }
  }

  private def fixtures(c: R85Consumer): Vector[(String, Vector[BigInt])] = {
    val mask = (BigInt(1) << c.bits) - 1
    val unsigned = Vector("zero" -> Vector.fill(32)(BigInt(0)),
      "sparse" -> Vector.tabulate(32)(i => if (i % 13 == 0) mask - i else BigInt(0)),
      "dense" -> Vector.tabulate(32)(i => (mask - i * 17) & mask),
      "partial" -> Vector.tabulate(19)(i => if (i % 4 == 0) BigInt(i + 1) else BigInt(0)))
    if (!c.signed) unsigned else {
      val extremes = Vector[BigInt](BigInt(Int.MinValue), -100000, -129, -1, 0, 1, 127, 128, BigInt(Int.MaxValue))
      Vector("zero" -> Vector.fill(32)(BigInt(0)),
        "sparse" -> Vector.tabulate(32)(i => if (i % 13 == 0) extremes(i % extremes.size) else BigInt(0)),
        "dense" -> Vector.tabulate(32)(i => extremes(i % extremes.size)),
        "partial" -> Vector.tabulate(19)(i => BigInt(i * 29 - 263)))
    }
  }
  private def oracle(values: Vector[BigInt], c: R85Consumer): Vector[Int] = {
    if (!c.signed) SparseMapGolden.compress(values, c.bits, 16).toVector
    else values.flatMap { value =>
      var remaining = if (value >= 0) value * 2 else -value * 2 - 1
      val encoded = ArrayBuffer.empty[Int]
      do {
        val next = (remaining & 127).toInt
        remaining >>= 7
        encoded += (next | (if (remaining > 0) 128 else 0))
      } while (remaining > 0)
      encoded.toVector
    }
  }
  private def initialize(d: R85EvolutionComposition): Unit = {
    d.io.forwardCfg.valid.poke(false.B)
    d.io.inverseCfg.valid.poke(false.B)
    d.io.in.valid.poke(false.B)
    d.io.out.ready.poke(false.B)
    d.io.forwardResult.ready.poke(false.B)
    d.io.inverseResult.ready.poke(false.B)
    d.clock.step()
  }
  private def command(c: FrameCommand, items: Int, source: Int, bits: Int,
      frame: Int, signed: Boolean): Unit = {
    c.contractVersion.poke(1.U)
    c.frameId.poke(frame.U)
    c.inputCountKnown.poke(true.B)
    c.inputItemCount.poke(items.U)
    c.sourceCountKnown.poke(true.B)
    c.sourceItemCount.poke(source.U)
    c.elementBits.poke(bits.U)
    c.signedData.poke(signed.B)
    c.flags.poke(0.U)
  }
  private def configure(d: R85EvolutionComposition, count: Int, bytes: Int, frame: Int): Unit = {
    command(d.io.forwardCfg.bits.frame, count, count, d.consumer.bits, frame, d.consumer.signed)
    d.io.forwardCfg.bits.blockSize.poke(16.U)
    command(d.io.inverseCfg.bits, bytes, count, d.consumer.bits, frame, d.consumer.signed)
    var forward = false
    var inverse = false
    var cycles = 0
    while ((!forward || !inverse) && cycles < 100) {
      d.io.forwardCfg.valid.poke((!forward).B)
      d.io.inverseCfg.valid.poke((!inverse).B)
      val f = !forward && d.io.forwardCfg.ready.peek().litToBoolean
      val i = !inverse && d.io.inverseCfg.ready.peek().litToBoolean
      d.clock.step()
      forward ||= f
      inverse ||= i
      cycles += 1
    }
    assert(forward && inverse, "command deadlock")
    d.io.forwardCfg.valid.poke(false.B)
    d.io.inverseCfg.valid.poke(false.B)
  }
  private def packed(values: Vector[Int]): BigInt = values.zipWithIndex.foldLeft(BigInt(0)) {
    case (word, (value, lane)) => word | (BigInt(value) << (8 * lane))
  }
  private def reversed(word: BigInt, bus: Int): BigInt = (0 until bus).foldLeft(BigInt(0)) {
    case (result, lane) => result | (((word >> (8 * lane)) & 255) << (8 * (bus - 1 - lane)))
  }
  private def sample(value: SampleBeat): Vector[BigInt] = Vector(value.samples(0).peek().litValue,
    value.nSamples.peek().litValue, value.frameStart.peek().litValue, value.frameEnd.peek().litValue)
  private def result(value: FrameResult): Vector[BigInt] = Vector(value.frameId.peek().litValue,
    value.status.peek().litValue, value.sourceId.peek().litValue, value.inputItems.peek().litValue,
    value.outputItems(0).peek().litValue, value.outputBytes(0).peek().litValue, value.blockCount.peek().litValue)
  private def runFrame(d: R85EvolutionComposition, fixture: String, values: Vector[BigInt],
      expected: Vector[Int], schedule: Int, frame: Int): String = {
    val chunks = expected.grouped(d.consumer.bus).map(_.toVector).toVector
    val words = ArrayBuffer.empty[BigInt]
    val trace = ArrayBuffer.empty[String]
    val counts = Array.fill(3)(0)
    var index = 0
    var presenting = false
    var cycles = 0
    var heldOut = Option.empty[Vector[BigInt]]
    var heldF = Option.empty[Vector[BigInt]]
    var heldI = Option.empty[Vector[BigInt]]
    val heldTransport = Array.fill[Option[BigInt]](2)(None)
    val mask = (BigInt(1) << d.consumer.bits) - 1
    while ((words.size < values.size || !d.io.forwardResult.valid.peek().litToBoolean ||
        !d.io.inverseResult.valid.peek().litToBoolean) && cycles < 70000) {
      if (!presenting && index < values.size && (schedule == 0 || cycles % 7 != 1)) presenting = true
      d.io.in.valid.poke(presenting.B)
      if (index < values.size) {
        d.io.in.bits.samples(0).poke((values(index) & mask).U)
        d.io.in.bits.nSamples.poke(1.U)
        d.io.in.bits.frameStart.poke((index == 0).B)
        d.io.in.bits.frameEnd.poke((index + 1 == values.size).B)
      }
      val ready = schedule == 0 || (cycles % 13 >= 5 && !(cycles >= 20 && cycles < 71))
      d.io.out.ready.poke(ready.B)
      for (t <- 0 until 2) {
        val valid = d.io.transportValid(t).peek().litToBoolean
        val canAdvance = d.io.transportReady(t).peek().litToBoolean
        val payload = d.io.transportPayload(t).peek().litValue
        heldTransport(t).foreach(previous => assert(valid && payload == previous,
          "transport record changed under backpressure"))
        heldTransport(t) = if (valid && !canAdvance) Some(payload) else None
      }
      Vector(d.io.encoded, d.io.transported, d.io.received).zipWithIndex.foreach { case (tap, t) =>
        if (tap.valid.peek().litToBoolean) {
          assert(counts(t) < chunks.size, "unexpected extra encoded transfer")
          val chunk = chunks(counts(t))
          val low = packed(chunk)
          val correct = if (t == 1 && d.txRevision.high) reversed(low, d.consumer.bus) else low
          assert(tap.bits.data.peek().litValue == correct,
            if (t == 1) "independent transport lane oracle mismatch" else "independent encoded-byte oracle mismatch")
          tap.bits.nBytes.expect(chunk.size.U)
          tap.bits.frameStart.expect((counts(t) == 0).B)
          tap.bits.frameEnd.expect((counts(t) + 1 == chunks.size).B)
          if (t == 1) {
            d.io.transportFrameId.expect(frame.U)
            d.io.transportSchemaVersion.expect((if (d.txRevision.nested) 2 else 0).U)
          }
          if (t == 2) {
            d.io.receivedFrameId.expect(frame.U)
            d.io.receivedSchemaVersion.expect((if (d.rxRevision.nested) 2 else 0).U)
          }
          trace += s"b:$t:$cycles:${counts(t)}:$correct:${chunk.size}"
          counts(t) += 1
        }
      }
      val valid = d.io.out.valid.peek().litToBoolean
      heldOut.foreach(previous => assert(valid && sample(d.io.out.bits) == previous,
        "sample changed under backpressure"))
      if (valid && ready) {
        d.io.out.bits.nSamples.expect(1.U)
        d.io.out.bits.frameStart.expect(words.isEmpty.B)
        d.io.out.bits.frameEnd.expect((words.size + 1 == values.size).B)
        val value = d.io.out.bits.samples(0).peek().litValue
        assert(value == (values(words.size) & mask), "independent inverse oracle mismatch")
        words += value
        trace += s"o:$cycles:$value"
      }
      heldOut = if (valid && !ready) Some(sample(d.io.out.bits)) else None
      heldF.foreach(previous => assert(d.io.forwardResult.valid.peek().litToBoolean && result(d.io.forwardResult.bits) == previous))
      heldI.foreach(previous => assert(d.io.inverseResult.valid.peek().litToBoolean && result(d.io.inverseResult.bits) == previous))
      if (d.io.forwardResult.valid.peek().litToBoolean) heldF = Some(result(d.io.forwardResult.bits))
      if (d.io.inverseResult.valid.peek().litToBoolean) heldI = Some(result(d.io.inverseResult.bits))
      val accepted = presenting && d.io.in.ready.peek().litToBoolean
      if (accepted) trace += s"i:$cycles:$index"
      d.clock.step()
      if (accepted) { index += 1; presenting = false }
      cycles += 1
    }
    d.io.in.valid.poke(false.B)
    assert(cycles < 70000 && index == values.size, "complete codec did not finish")
    assert(counts.forall(_ == chunks.size), "missing encoded transfers")
    assert(words.toVector == values.map(_ & mask))
    d.io.forwardResult.bits.status.expect(StreamStatus.Success)
    d.io.inverseResult.bits.status.expect(StreamStatus.Success)
    d.io.forwardResult.bits.frameId.expect(frame.U)
    d.io.inverseResult.bits.frameId.expect(frame.U)
    d.io.forwardResult.bits.inputItems.expect(values.size.U)
    d.io.forwardResult.bits.outputItems(0).expect(expected.size.U)
    d.io.forwardResult.bits.outputBytes(0).expect(expected.size.U)
    d.io.inverseResult.bits.inputItems.expect(expected.size.U)
    d.io.inverseResult.bits.outputItems(0).expect(values.size.U)
    val f = result(d.io.forwardResult.bits)
    val i = result(d.io.inverseResult.bits)
    for (_ <- 0 until 7) {
      d.io.out.valid.expect(false.B)
      d.io.forwardResult.valid.expect(true.B)
      d.io.inverseResult.valid.expect(true.B)
      assert(result(d.io.forwardResult.bits) == f && result(d.io.inverseResult.bits) == i)
      d.clock.step()
    }
    d.io.forwardResult.ready.poke(true.B)
    d.clock.step()
    d.io.forwardResult.ready.poke(false.B)
    for (_ <- 0 until 3) { d.io.inverseResult.valid.expect(true.B); d.clock.step() }
    d.io.inverseResult.ready.poke(true.B)
    d.clock.step()
    d.io.inverseResult.ready.poke(false.B)
    d.clock.step(2)
    d.io.forwardResult.valid.expect(false.B)
    d.io.inverseResult.valid.expect(false.B)
    val hash = MessageDigest.getInstance("SHA-256").digest(trace.mkString("\n").getBytes(StandardCharsets.UTF_8))
      .map(b => f"${b & 255}%02x").mkString
    s"R85_FRAME|method=${d.method}|consumer=${d.consumer.id}|scenario=${d.scenario}|fixture=$fixture" +
      s"|schedule=$schedule|samples=${values.size}|bytes=${expected.size}|cycles=$cycles" +
      s"|trace_sha256=$hash|bytes_exact=true|inverse_exact=true|frame_metadata_exact=true|stable_under_stalls=true"
  }
}
