/*
 * ReMoZ | experiments | R84MethodologyBaselineSpec
 *
 * Compare the two interface checkers on the same hardware.
 * - Elaborate valid configurations and reject isolated wiring faults.
 * - Compare encoded bytes and reconstructed samples under stalls.
 */

package modularhwcomp.experiments.r84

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

/** Predefined comparison, not a user study. Shared tests exercise both complete
  * production cores; static descriptors do not replace runtime byte/value tests.
  */
class R84MethodologyBaselineSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "R84 matched typed composition"

  private def elaborate(method: String, profile: R84Profile, fault: String): (Int, Int) = {
    var counts = (0, 0)
    val scratch = Files.createDirectories(Paths.get("build/r84_methodology/elaboration"))
    (new ChiselStage).emitChirrtl({
      val design = new R84MatchedComposition(method, profile, fault)
      counts = design.checkedCounts
      design
    }, Array("--target-dir", Files.createTempDirectory(scratch, "r84-elaborate-").toString))
    counts
  }
  private def causes(error: Throwable): String = {
    val messages = ArrayBuffer.empty[String]
    var current = Option(error)
    while (current.nonEmpty) {
      messages += Option(current.get.getMessage).getOrElse(current.get.getClass.getSimpleName)
      current = Option(current.get.getCause)
    }
    messages.mkString(" / ")
  }

  for (method <- R84Profiles.methods; profile <- R84Profiles.all) {
    it should s"accept actual ${method} ${profile.id} positive composition" in {
      val counts = elaborate(method, profile, "none")
      assert(counts == (5, 16))
      println(s"R84_PROFILE|method=$method|profile=${profile.id}|edges=${counts._1}|endpoints=${counts._2}")
    }
    for (fault <- R84Profiles.faults) {
      it should s"reject actual $method ${profile.id} fault $fault" in {
        val error = intercept[Exception] { elaborate(method, profile, fault) }
        val reason = causes(error).toLowerCase
        val expected = if (method == "structured-chisel") fault match {
          case "grammar" | "numeric" | "boundary" | "ordering" => "semantic mismatch"
          case "physical-width" | "config-shape" => "physical shape mismatch"
          case "owner" => "wrong owner"
          case "duplicate" => "duplicate endpoint consumption"
          case "unaccounted" => "unaccounted advertised endpoint"
        } else fault match {
          case "grammar" => "encoded format mismatch"
          case "numeric" => "adapter"
          case "boundary" => "boundary"
          case "ordering" => "ordering"
          case "physical-width" | "config-shape" => "physical payload shape mismatch"
          case "owner" => "claimed module instance"
          case "duplicate" => "already accounted"
          case "unaccounted" => "unaccounted physical contract endpoints"
        }
        assert(reason.contains(expected), s"unrelated rejection for $fault: $reason")
        println(s"R84_STATIC|method=$method|profile=${profile.id}|fault=$fault|rejected=true")
      }
    }
    it should s"preserve oracle bytes inverse values and stalls for $method ${profile.id}" in {
      test(new R84MatchedComposition(method, profile)).withAnnotations(Seq(VerilatorBackendAnnotation)) { d =>
        d.io.forwardCfg.valid.poke(false.B)
        d.io.inverseCfg.valid.poke(false.B)
        d.io.in.valid.poke(false.B)
        d.io.out.ready.poke(false.B)
        d.io.forwardResult.ready.poke(false.B)
        d.io.inverseResult.ready.poke(false.B)
        d.clock.step()
        val mask = (BigInt(1) << profile.sampleBits) - 1
        val fixtures = Vector(
          "zero" -> Vector.fill(32)(BigInt(0)),
          "sparse" -> Vector.tabulate(32)(i => if (i % 13 == 0) mask - i else BigInt(0)),
          "dense" -> Vector.tabulate(32)(i => (mask - i * 17) & mask),
          "mixed" -> (Vector.fill(16)(BigInt(0)) ++ Vector.tabulate(16)(i => mask - i)),
          "partial" -> Vector.tabulate(19)(i => if (i % 4 == 0) BigInt(i + 1) else BigInt(0)))
        var frame = 0
        for (schedule <- 0 to 1; (fixture, values) <- fixtures) {
          frame += 1
          val expected = SparseMapGolden.compress(values, profile.sampleBits, 16).toVector
          configure(d.io.forwardCfg.bits.frame, values.size, expected.size, profile.sampleBits, frame, true)
          d.io.forwardCfg.bits.blockSize.poke(16.U)
          configure(d.io.inverseCfg.bits, values.size, expected.size, profile.sampleBits, frame, false)
          sendCommands(d)
          runFrame(d, fixture, values, expected, schedule, frame)
        }
        println(s"R84_DYNAMIC|method=$method|profile=${profile.id}|oracle_rejected=true")
      }
    }
  }

  private def configure(c: FrameCommand, count: Int, bytes: Int, bits: Int,
      frame: Int, forward: Boolean): Unit = {
    c.contractVersion.poke(1.U); c.frameId.poke(frame.U)
    c.inputCountKnown.poke(true.B); c.inputItemCount.poke((if (forward) count else bytes).U)
    c.sourceCountKnown.poke(true.B); c.sourceItemCount.poke(count.U)
    c.elementBits.poke(bits.U); c.signedData.poke(false.B); c.flags.poke(0.U)
  }
  private def sendCommands(d: R84MatchedComposition): Unit = {
    var forward = false; var inverse = false; var cycles = 0
    while ((!forward || !inverse) && cycles < 100) {
      d.io.forwardCfg.valid.poke((!forward).B)
      d.io.inverseCfg.valid.poke((!inverse).B)
      val f = !forward && d.io.forwardCfg.ready.peek().litToBoolean
      val i = !inverse && d.io.inverseCfg.ready.peek().litToBoolean
      d.clock.step(); forward ||= f; inverse ||= i; cycles += 1
    }
    assert(forward && inverse, "command deadlock")
    d.io.forwardCfg.valid.poke(false.B); d.io.inverseCfg.valid.poke(false.B)
  }
  private def sampleSnapshot(value: SampleBeat): Vector[BigInt] = Vector(
    value.samples(0).peek().litValue, value.nSamples.peek().litValue,
    value.frameStart.peek().litValue, value.frameEnd.peek().litValue)
  private def resultSnapshot(value: FrameResult): Vector[BigInt] = Vector(
    value.frameId.peek().litValue, value.status.peek().litValue, value.sourceId.peek().litValue,
    value.inputItems.peek().litValue, value.outputItems(0).peek().litValue,
    value.outputBytes(0).peek().litValue, value.blockCount.peek().litValue)

  private def runFrame(d: R84MatchedComposition, fixture: String, values: Vector[BigInt],
      expected: Vector[Int], schedule: Int, frame: Int): Unit = {
    val bytes = ArrayBuffer.empty[Int]
    val packed = ArrayBuffer.empty[Int]
    val words = ArrayBuffer.empty[BigInt]
    val trace = ArrayBuffer.empty[String]
    var index = 0; var presenting = false; var cycles = 0
    var heldOut = Option.empty[Vector[BigInt]]
    var heldF = Option.empty[Vector[BigInt]]
    var heldI = Option.empty[Vector[BigInt]]
    while ((words.size < values.size || !d.io.forwardResult.valid.peek().litToBoolean ||
        !d.io.inverseResult.valid.peek().litToBoolean) && cycles < 70000) {
      if (!presenting && index < values.size && (schedule == 0 || cycles % 7 != 1)) presenting = true
      d.io.in.valid.poke(presenting.B)
      if (index < values.size) {
        d.io.in.bits.samples(0).poke(values(index).U); d.io.in.bits.nSamples.poke(1.U)
        d.io.in.bits.frameStart.poke((index == 0).B)
        d.io.in.bits.frameEnd.poke((index + 1 == values.size).B)
      }
      val ready = schedule == 0 || (cycles % 13 >= 5 && !(cycles >= 100 && cycles < 211))
      d.io.out.ready.poke(ready.B)
      if (d.io.encoded.valid.peek().litToBoolean) {
        d.io.encoded.bits.nBytes.expect(1.U)
        d.io.encoded.bits.frameStart.expect(bytes.isEmpty.B)
        d.io.encoded.bits.frameEnd.expect((bytes.size + 1 == expected.size).B)
        val value = d.io.encoded.bits.data.peek().litValue.toInt
        bytes += value; trace += s"e:$cycles:$value"
      }
      if (d.io.packed.valid.peek().litToBoolean) {
        val count = d.io.packed.bits.nBytes.peek().litValue.toInt
        val value = d.io.packed.bits.data.peek().litValue
        assert(count >= 1 && count <= d.profile.busBytes)
        assert((value >> (8 * count)) == 0)
        d.io.packed.bits.frameStart.expect(packed.isEmpty.B)
        d.io.packed.bits.frameEnd.expect((packed.size + count == expected.size).B)
        (0 until count).foreach(lane => packed += ((value >> (8 * lane)) & 255).toInt)
        trace += s"p:$cycles:$count:$value"
      }
      val valid = d.io.out.valid.peek().litToBoolean
      heldOut.foreach(previous => assert(valid && sampleSnapshot(d.io.out.bits) == previous,
        "sample changed while stalled"))
      if (valid && ready) {
        d.io.out.bits.nSamples.expect(1.U)
        d.io.out.bits.frameStart.expect(words.isEmpty.B)
        d.io.out.bits.frameEnd.expect((words.size + 1 == values.size).B)
        val value = d.io.out.bits.samples(0).peek().litValue
        words += value; trace += s"o:$cycles:$value"
      }
      heldOut = if (valid && !ready) Some(sampleSnapshot(d.io.out.bits)) else None
      heldF.foreach(previous => assert(d.io.forwardResult.valid.peek().litToBoolean &&
        resultSnapshot(d.io.forwardResult.bits) == previous))
      heldI.foreach(previous => assert(d.io.inverseResult.valid.peek().litToBoolean &&
        resultSnapshot(d.io.inverseResult.bits) == previous))
      if (d.io.forwardResult.valid.peek().litToBoolean) heldF = Some(resultSnapshot(d.io.forwardResult.bits))
      if (d.io.inverseResult.valid.peek().litToBoolean) heldI = Some(resultSnapshot(d.io.inverseResult.bits))
      val accepted = presenting && d.io.in.ready.peek().litToBoolean
      if (accepted) trace += s"i:$cycles:$index"
      d.clock.step()
      if (accepted) { index += 1; presenting = false }
      cycles += 1
    }
    d.io.in.valid.poke(false.B)
    assert(cycles < 70000 && index == values.size)
    assert(bytes.toVector == expected && packed.toVector == expected, "encoded-byte oracle mismatch")
    assert(words.toVector == values, "inverse oracle mismatch")
    // Negative runtime control: semantic metadata cannot validate value contents.
    intercept[org.scalatest.exceptions.TestFailedException] {
      assert(bytes.toVector == expected.updated(0, expected.head ^ 1), "deliberately corrupted byte oracle")
    }
    d.io.forwardResult.bits.status.expect(StreamStatus.Success)
    d.io.inverseResult.bits.status.expect(StreamStatus.Success)
    d.io.forwardResult.bits.frameId.expect(frame.U); d.io.inverseResult.bits.frameId.expect(frame.U)
    d.io.forwardResult.bits.inputItems.expect(values.size.U)
    d.io.forwardResult.bits.outputItems(0).expect(expected.size.U)
    d.io.forwardResult.bits.outputBytes(0).expect(expected.size.U)
    d.io.inverseResult.bits.inputItems.expect(expected.size.U)
    d.io.inverseResult.bits.outputItems(0).expect(values.size.U)
    d.io.inverseResult.bits.outputBytes(0).expect(0.U)
    d.io.forwardResult.bits.blockCount.expect(((values.size + 15) / 16).U)
    d.io.inverseResult.bits.blockCount.expect(((values.size + 15) / 16).U)
    val f = resultSnapshot(d.io.forwardResult.bits)
    val i = resultSnapshot(d.io.inverseResult.bits)
    for (_ <- 0 until 7) {
      d.io.out.valid.expect(false.B)
      d.io.forwardResult.valid.expect(true.B); d.io.inverseResult.valid.expect(true.B)
      assert(resultSnapshot(d.io.forwardResult.bits) == f && resultSnapshot(d.io.inverseResult.bits) == i)
      d.clock.step()
    }
    d.io.forwardResult.ready.poke(true.B); d.clock.step(); d.io.forwardResult.ready.poke(false.B)
    for (_ <- 0 until 3) { d.io.forwardResult.valid.expect(false.B); d.io.inverseResult.valid.expect(true.B); d.clock.step() }
    d.io.inverseResult.ready.poke(true.B); d.clock.step(); d.io.inverseResult.ready.poke(false.B)
    d.clock.step(2)
    d.io.forwardResult.valid.expect(false.B); d.io.inverseResult.valid.expect(false.B)
    val hash = MessageDigest.getInstance("SHA-256").digest(trace.mkString("\n").getBytes(StandardCharsets.UTF_8))
      .map(b => f"${b & 255}%02x").mkString
    println(s"R84_FRAME|method=${d.method}|profile=${d.profile.id}|fixture=$fixture|schedule=$schedule" +
      s"|samples=${values.size}|bytes=${expected.size}|cycles=$cycles|trace_sha256=$hash|bytes_exact=true|inverse_exact=true")
  }
}
