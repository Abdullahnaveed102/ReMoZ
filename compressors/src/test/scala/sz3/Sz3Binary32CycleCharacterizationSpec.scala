/*
 * ReMoZ | sz3 | Sz3Binary32CycleCharacterizationSpec
 *
 * - Measure selected production frames and invert each exactly.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import java.security.MessageDigest
import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._

/**
  * Gated cycle characterization of the production-depth numeric binary32 SZ3
  * staged compressor and inverse.
  *
  * The suite is excluded from ordinary regression unless
  * RUN_SZ3_BINARY32_CYCLE_CHARACTERIZATION=1. It continuously offers inputs
  * and keeps every output ready so measured gaps belong to the selected
  * architecture rather than randomized testbench backpressure. The inverse
  * consumes the exact bytes observed from the forward path and must reproduce
  * the independent binary32 traversal oracle bit for bit.
  *
  * Reported rates are intentionally left to the Python runner, which joins
  * these integer cycle counts to the qualified 300.030 MHz physical clock.
  * This is a one-frame-in-flight measurement, not a one-sample-per-cycle or
  * externally compatible SZ3 file claim.
  */
class Sz3Binary32CycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production binary32 SZ3 staged pair"

  private val Enabled =
    sys.env.get("RUN_SZ3_BINARY32_CYCLE_CHARACTERIZATION").contains("1")
  private val DatasetCases = sys.env.get("SZ3_BINARY32_DATASET_CASES")
  private val DatasetOutputDir =
    sys.env.get("SZ3_BINARY32_DATASET_OUTPUT_DIR").map(Paths.get(_))
  private val DatasetMode = DatasetCases.nonEmpty
  private val MaxSamples = 4096
  private val MaxCodeEntries = 16
  private val MaxCodeBits = 16
  private val MaxStagedBytes = 32768
  private val CycleLimit = 2000000
  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0", "--output-split-cfuncs", "0"))
  )

  private final case class Frame(
      name: String,
      frameId: Int,
      errorBoundBits: Long,
      samples: Vector[Long],
      sourceSha256: Option[String] = None)
  private final case class Timing(
      configToFirstInputCycles: Int,
      configToLastInputCycles: Int,
      configToFirstOutputCycles: Int,
      configToLastOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int,
      inputStallCycles: Int)
  private final case class Encoded(
      frame: Frame,
      reconstructed: Vector[Long],
      raw: Vector[Long],
      bytes: Vector[Int],
      timing: Timing)
  private final case class Decoded(
      timing: Timing,
      maxAbsError: Double,
      observed: Vector[Long],
      finiteSampleCount: Int,
      nonfiniteSampleCount: Int,
      changedFiniteSampleCount: Int,
      nonfiniteExactCount: Int)

  private def bits(value: Float): Long =
    Sz3Binary32TraversalOracle.bits(value)
  private def float(word: Long): Float =
    Sz3Binary32TraversalOracle.float(word)
  private def finite(word: Long): Boolean =
    ((word >>> 23) & 0xffL) != 0xffL
  private def littleEndian(word: Long, count: Int): Vector[Int] =
    Vector.tabulate(count)(index => ((word >>> (8 * index)) & 0xffL).toInt)

  private def sha256(payload: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(payload)
      .map(byte => f"${byte & 0xff}%02x").mkString

  private def wordPayload(words: Vector[Long]): Array[Byte] =
    words.flatMap(word => littleEndian(word, 4)).map(_.toByte).toArray

  private def loadDatasetFrames(path: String): Vector[Frame] = {
    val manifest = Paths.get(path)
    require(Files.isRegularFile(manifest),
      "dataset case manifest is not a regular file: " + manifest)
    val lines = Files.readAllLines(manifest, StandardCharsets.UTF_8).asScala
      .toVector.filter(_.nonEmpty)
    val expectedHeader =
      "case_id\tframe_id\terror_bound_bits_hex\tdata_path\tdata_sha256"
    require(lines.nonEmpty && lines.head == expectedHeader,
      "dataset case manifest has an unexpected header")
    val parsed = lines.tail.map { line =>
      val fields = line.split("\\t", -1)
      require(fields.length == 5,
        "dataset case manifest row must contain five fields")
      val name = fields(0)
      require(name.matches("[a-z0-9_]+"),
        "dataset case_id must match [a-z0-9_]+: " + name)
      val frameIdText = fields(1).stripPrefix("0x")
      val frameId = Integer.parseUnsignedInt(frameIdText, 16)
      require(frameId >= 0 && frameId <= 0xffff,
        name + ": frame_id does not fit the protocol")
      val errorText = fields(2).stripPrefix("0x")
      val errorBits = java.lang.Long.parseUnsignedLong(errorText, 16)
      require(errorText.matches("[0-9a-fA-F]{8}") &&
        errorBits <= 0xffffffffL,
        name + ": error bound must be one 32-bit hexadecimal word")
      val dataPath = Paths.get(fields(3))
      require(Files.isRegularFile(dataPath),
        name + ": data_path is not a regular file")
      val payload = Files.readAllBytes(dataPath)
      require(payload.length == 4 * MaxSamples,
        name + ": dataset frame must contain exactly 4096 binary32 samples")
      val declaredSha = fields(4).toLowerCase
      require(declaredSha.matches("[0-9a-f]{64}"),
        name + ": data_sha256 is malformed")
      require(sha256(payload) == declaredSha,
        name + ": dataset payload hash mismatch")
      val samples = payload.grouped(4).map { bytes =>
        (bytes(0).toLong & 0xffL) |
          ((bytes(1).toLong & 0xffL) << 8) |
          ((bytes(2).toLong & 0xffL) << 16) |
          ((bytes(3).toLong & 0xffL) << 24)
      }.toVector
      Frame(name, frameId, errorBits, samples, Some(declaredSha))
    }
    require(parsed.nonEmpty, "dataset case manifest contains no cases")
    require(parsed.map(_.name).distinct.size == parsed.size,
      "dataset case manifest contains duplicate case_id values")
    require(parsed.map(_.frameId).distinct.size == parsed.size,
      "dataset case manifest contains duplicate frame_id values")
    parsed
  }

  private val syntheticFrames = Vector(
    Frame(
      "constant_zero_4096",
      0x5300,
      bits(0.25f),
      Vector.fill(MaxSamples)(bits(0.0f))
    ),
    Frame(
      "smooth_ramp_4096",
      0x5301,
      bits(0.25f),
      // A smooth trend plus a small deterministic ripple is deliberately not
      // aligned to the 2*errorBound reconstruction lattice. It therefore
      // measures genuine bounded-lossy reconstruction rather than only an
      // exactly representable ramp.
      Vector.tabulate(MaxSamples) { index =>
        val trend = ((index % 256).toFloat - 128.0f) * 0.1f
        val ripple = ((index % 7).toFloat - 3.0f) * 0.03f
        bits(trend + ripple)
      }
    ),
    Frame(
      "mixed_raw_special_4096",
      0x5302,
      bits(0.125f),
      Vector.tabulate(MaxSamples) { index =>
        val patterns = Vector(
          0x7fc12345L,
          0x7f800000L,
          0xff800000L,
          0x00000001L,
          0x80000001L,
          0x80000000L,
          bits(1.0f),
          bits(-1.0f)
        )
        patterns(index % patterns.size)
      }
    )
  )
  private val frames = DatasetCases.map(loadDatasetFrames).getOrElse(
    syntheticFrames)

  private def initializeForward(
      dut: Sz3Binary32SampleToStagedCompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
  }

  private def encode(
      dut: Sz3Binary32SampleToStagedCompressor,
      frame: Frame): Encoded = {
    val oracle =
      Sz3Binary32TraversalOracle(
        frame.samples, frame.errorBoundBits, MaxCodeEntries - 1)
    dut.io.cfg.bits.frameId.poke(frame.frameId.U)
    dut.io.cfg.bits.sampleCount.poke(frame.samples.size.U)
    dut.io.cfg.bits.errorBoundBits.poke(frame.errorBoundBits.U)
    dut.io.cfg.valid.poke(true.B)
    var configWait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && configWait < 100) {
      dut.clock.step()
      configWait += 1
    }
    assert(configWait < 100, frame.name + ": forward config timeout")
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val bytes = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInput = -1
    var lastInput = -1
    var firstOutput = -1
    var lastOutput = -1
    var resultCycle = -1
    var inputStalls = 0
    var reportedBytes = -1
    while (resultCycle < 0 && elapsed < CycleLimit) {
      val cycle = elapsed + 1
      val offer = sent < frame.samples.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(frame.samples(sent).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent + 1 == frame.samples.size).B)
      }
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (offer && !inputFire) inputStalls += 1
      if (inputFire) {
        if (firstInput < 0) firstInput = cycle
        lastInput = cycle
      }
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(frame.frameId.U)
        dut.io.info.bits.sampleCount.expect(frame.samples.size.U)
        reportedBytes =
          dut.io.info.bits.stagedByteCount.peek().litValue.toInt
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.frameEnd.expect((bytes.size + 1 == reportedBytes).B)
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect(bytes.isEmpty.B)
        if (firstOutput < 0) firstOutput = cycle
        lastOutput = cycle
        bytes += dut.io.out.bits.data.peek().litValue.toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(frame.samples.size.U)
        dut.io.result.bits.outputItems(0).expect(bytes.size.U)
        dut.io.result.bits.outputBytes(0).expect(bytes.size.U)
        resultCycle = cycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, frame.name + ": forward result timeout")
    assert(sent == frame.samples.size)
    assert(reportedBytes == bytes.size)
    assert(bytes.nonEmpty)
    assert(bytes.lastOption.nonEmpty)

    val rawCount = bytes.slice(57, 65).zipWithIndex
      .map { case (byte, index) => byte.toLong << (8 * index) }.sum
    assert(rawCount == oracle.raw.size,
      frame.name + ": raw count differs from independent oracle")
    assert(bytes.slice(65, 65 + 4 * oracle.raw.size).toVector ==
      oracle.raw.flatMap(word => littleEndian(word, 4)),
      frame.name + ": raw payload differs from independent oracle")

    Encoded(
      frame,
      oracle.reconstructed,
      oracle.raw,
      bytes.toVector,
      Timing(
        firstInput,
        lastInput,
        firstOutput,
        lastOutput,
        resultCycle,
        lastInput - firstInput + 1,
        lastOutput - firstOutput + 1,
        inputStalls
      )
    )
  }

  private def initializeInverse(
      dut: Sz3Binary32StagedToSampleDecompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.info.ready.poke(true.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
  }

  private def decode(
      dut: Sz3Binary32StagedToSampleDecompressor,
      encoded: Encoded): Decoded = {
    val frame = encoded.frame
    dut.io.cfg.bits.frameId.poke(frame.frameId.U)
    dut.io.cfg.bits.stagedByteCount.poke(encoded.bytes.size.U)
    dut.io.cfg.valid.poke(true.B)
    var configWait = 0
    while (!dut.io.cfg.ready.peek().litToBoolean && configWait < 100) {
      dut.clock.step()
      configWait += 1
    }
    assert(configWait < 100, frame.name + ": inverse config timeout")
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val observed = ArrayBuffer.empty[Long]
    var sent = 0
    var elapsed = 0
    var firstInput = -1
    var lastInput = -1
    var firstOutput = -1
    var lastOutput = -1
    var resultCycle = -1
    var inputStalls = 0
    var infoSeen = false
    while (resultCycle < 0 && elapsed < CycleLimit) {
      val cycle = elapsed + 1
      val offer = sent < encoded.bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(encoded.bytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent + 1 == encoded.bytes.size).B)
      }
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (offer && !inputFire) inputStalls += 1
      if (inputFire) {
        if (firstInput < 0) firstInput = cycle
        lastInput = cycle
      }
      if (dut.io.info.valid.peek().litToBoolean) {
        dut.io.info.bits.frameId.expect(frame.frameId.U)
        dut.io.info.bits.sampleCount.expect(frame.samples.size.U)
        dut.io.info.bits.errorBoundBits.expect(frame.errorBoundBits.U)
        infoSeen = true
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size + 1 == frame.samples.size).B)
        if (firstOutput < 0) firstOutput = cycle
        lastOutput = cycle
        observed += dut.io.out.bits.samples(0).peek().litValue.toLong
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(frame.samples.size.U)
        dut.io.result.bits.outputBytes(0).expect((4 * frame.samples.size).U)
        resultCycle = cycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, frame.name + ": inverse result timeout")
    assert(sent == encoded.bytes.size)
    assert(infoSeen)
    assert(observed.toVector == encoded.reconstructed,
      frame.name + ": inverse differs from independent oracle")

    var maxError = 0.0
    var finiteCount = 0
    var nonfiniteCount = 0
    var changedFiniteCount = 0
    var nonfiniteExactCount = 0
    observed.zip(frame.samples).foreach { case (actual, original) =>
      if (finite(original)) {
        finiteCount += 1
        if (actual != original) changedFiniteCount += 1
        val error =
          Math.abs(float(actual).toDouble - float(original).toDouble)
        maxError = Math.max(maxError, error)
        assert(error <= float(frame.errorBoundBits).toDouble,
          frame.name + ": absolute error exceeds configured bound")
      } else {
        nonfiniteCount += 1
        assert(actual == original,
          frame.name + ": nonfinite raw escape changed stored bits")
        nonfiniteExactCount += 1
      }
    }

    Decoded(
      Timing(
        firstInput,
        lastInput,
        firstOutput,
        lastOutput,
        resultCycle,
        lastInput - firstInput + 1,
        lastOutput - firstOutput + 1,
        inputStalls
      ),
      maxError,
      observed.toVector,
      finiteCount,
      nonfiniteCount,
      changedFiniteCount,
      nonfiniteExactCount
    )
  }

  it should "measure selected production frames and invert each exactly" in {
    assume(Enabled,
      "run through run_sz3_binary32_cycle_characterization.py")
    require(DatasetMode == DatasetOutputDir.nonEmpty,
      "dataset case and output-directory variables must be supplied together")
    if (DatasetMode) {
      frames.foreach { frame =>
        val oracle =
          Sz3Binary32TraversalOracle(frame.samples, frame.errorBoundBits)
        println("SZ3_BINARY32_DATASET_PREFLIGHT" +
          "|name=" + frame.name +
          "|distinct_index_count=" + oracle.indices.distinct.size)
      }
    }

    val encoded = ArrayBuffer.empty[Encoded]
    test(new Sz3Binary32SampleToStagedCompressor(
      maxSamples = MaxSamples,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      maxStagedBytes = MaxStagedBytes
    )).withAnnotations(annotations) { dut =>
      initializeForward(dut)
      frames.foreach(frame => encoded += encode(dut, frame))
    }

    val decoded = ArrayBuffer.empty[Decoded]
    test(new Sz3Binary32StagedToSampleDecompressor(
      maxSamples = MaxSamples,
      maxCodeEntries = MaxCodeEntries,
      maxCodeBits = MaxCodeBits,
      maxStagedBytes = MaxStagedBytes,
      useRegisteredDecodedDescriptorHandoff = true
    )).withAnnotations(annotations) { dut =>
      initializeInverse(dut)
      encoded.foreach(frame => decoded += decode(dut, frame))
    }

    encoded.zip(decoded).foreach { case (forward, inverse) =>
      val f = forward.timing
      val i = inverse.timing
      val marker = if (DatasetMode)
        "SZ3_BINARY32_DATASET_RESULT" else "SZ3_BINARY32_CYCLE_RESULT"
      val artifactFields = if (DatasetMode) {
        val outputDir = DatasetOutputDir.get
        Files.createDirectories(outputDir)
        val sourcePayload = wordPayload(forward.frame.samples)
        val stagedPayload = forward.bytes.map(_.toByte).toArray
        val reconstructedPayload = wordPayload(inverse.observed)
        val sourceHash = sha256(sourcePayload)
        require(forward.frame.sourceSha256.contains(sourceHash),
          forward.frame.name + ": source hash changed inside the test")
        val stagedName = forward.frame.name + ".staged.bin"
        val reconstructedName =
          forward.frame.name + ".reconstructed.f32"
        Files.write(outputDir.resolve(stagedName), stagedPayload)
        Files.write(outputDir.resolve(reconstructedName), reconstructedPayload)
        "|source_sha256=" + sourceHash +
          "|staged_sha256=" + sha256(stagedPayload) +
          "|reconstructed_sha256=" + sha256(reconstructedPayload) +
          "|staged_artifact=" + stagedName +
          "|reconstructed_artifact=" + reconstructedName +
          "|finite_sample_count=" + inverse.finiteSampleCount +
          "|nonfinite_sample_count=" + inverse.nonfiniteSampleCount +
          "|changed_finite_sample_count=" + inverse.changedFiniteSampleCount +
          "|nonfinite_exact_count=" + inverse.nonfiniteExactCount
      } else ""
      println(
        marker +
          "|name=" + forward.frame.name +
          "|sample_count=" + forward.frame.samples.size +
          "|source_bytes=" + (4 * forward.frame.samples.size) +
          "|staged_bytes=" + forward.bytes.size +
          "|raw_count=" + forward.raw.size +
          "|error_bound_bits_hex=" +
            f"${forward.frame.errorBoundBits}%08x" +
          "|max_abs_error=" + inverse.maxAbsError +
          "|compressor_config_to_first_input_cycles=" +
            f.configToFirstInputCycles +
          "|compressor_config_to_last_input_cycles=" +
            f.configToLastInputCycles +
          "|compressor_config_to_first_output_cycles=" +
            f.configToFirstOutputCycles +
          "|compressor_config_to_last_output_cycles=" +
            f.configToLastOutputCycles +
          "|compressor_config_to_result_cycles=" +
            f.configToResultCycles +
          "|compressor_input_span_cycles=" + f.inputSpanCycles +
          "|compressor_output_span_cycles=" + f.outputSpanCycles +
          "|compressor_input_stall_cycles=" + f.inputStallCycles +
          "|inverse_config_to_first_input_cycles=" +
            i.configToFirstInputCycles +
          "|inverse_config_to_last_input_cycles=" +
            i.configToLastInputCycles +
          "|inverse_config_to_first_output_cycles=" +
            i.configToFirstOutputCycles +
          "|inverse_config_to_last_output_cycles=" +
            i.configToLastOutputCycles +
          "|inverse_config_to_result_cycles=" +
            i.configToResultCycles +
          "|inverse_input_span_cycles=" + i.inputSpanCycles +
          "|inverse_output_span_cycles=" + i.outputSpanCycles +
          "|inverse_input_stall_cycles=" + i.inputStallCycles +
          artifactFields
      )
    }
  }
}
