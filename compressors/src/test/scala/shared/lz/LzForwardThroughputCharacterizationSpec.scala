/*
 * ReMoZ | shared / lz | LzForwardThroughputCharacterizationSpec
 *
 * - Compare II=3 recipes with the legacy II=4 baseline.
 */

package modularhwcomp.pipelines.lz

import chisel3._
import chiseltest._
import modularhwcomp.pipelines.lz4.Lz4SimpleIntCompressor
import modularhwcomp.pipelines.snappy.SnappySimpleIntCompressor
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.{Lz4Golden, ProtocolTestUtils, SnappyGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Measures complete production-storage LZ4 and Snappy forward paths with the
  * direct-hash and timing-safe registered-hash II=3 candidate schedules.
  *
  * All source, candidate, metadata, format, and container stores use their
  * scalable RAM recipes. Inputs remain continuously valid while data remains,
  * and both output/result ready stay asserted. Every produced file is decoded
  * by an independent software model before its cycle result is published.
  */
class LzForwardThroughputCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production shared-LZ forward recipes"

  private val MaxFrameBytes = 4096
  private val TokenLiteralBytes = 8
  private val TableEntries = 4096

  private case class Workload(
      label: String,
      bytes: Vector[Int]
  )

  private case class Measurement(
      outputBytes: Int,
      tokenCount: BigInt,
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )

  private case class Recipe(
      label: String,
      registeredHashAddress: Boolean,
      responseCaptureOverlap: Boolean,
      frameIdOffset: Int
  )

  private val recipes = Seq(
    Recipe("registered_hash_chained_ii3", true, true, 0),
    Recipe("registered_hash_legacy_ii4", true, false, 10),
    Recipe("direct_hash_ii3", false, false, 20)
  )

  private val lz4Reference = mutable.Map.empty[String, Vector[Int]]
  private val snappyReference = mutable.Map.empty[String, Vector[Int]]

  private def workloads: Seq[Workload] = {
    val random = new Random(0x4c5a2026L)
    val pseudoRandom =
      Vector.fill(MaxFrameBytes)(random.nextInt(256))
    val repetitive =
      Vector.tabulate(MaxFrameBytes)(index => "abcd"(index & 3).toInt)
    val mixedPrefix =
      Vector.fill(MaxFrameBytes / 2)(random.nextInt(256))
    Seq(
      Workload("pseudo_random_4096", pseudoRandom),
      Workload("repetitive_4096", repetitive),
      Workload("mixed_repeat_4096", mixedPrefix ++ mixedPrefix)
    )
  }

  private def initializeLz4(
      dut: Lz4SimpleIntCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def initializeSnappy(
      dut: SnappySimpleIntCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configure(
      dut: Lz4SimpleIntCompressor,
      frameId: Int,
      sourceBytes: Int
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, sourceBytes, sourceBytes, elementBits = 8)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def configure(
      dut: SnappySimpleIntCompressor,
      frameId: Int,
      sourceBytes: Int
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      dut.io.cfg.bits, frameId, sourceBytes, sourceBytes, elementBits = 8)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def captureLz4(
      dut: Lz4SimpleIntCompressor,
      frameId: Int,
      source: Vector[Int]
  ): (Vector[Int], Measurement) = {
    configure(dut, frameId, source.size)

    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    var tokenCount = BigInt(0)

    while (resultCycle < 0 && elapsed < 200000) {
      val transferCycle = elapsed + 1
      val offer = sent < source.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, source(sent), 1,
          start = sent == 0, end = sent == source.size - 1)
      }

      val inputFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.out.valid.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        assert(count >= 1 && count <= 4)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        (0 until count).foreach { lane =>
          output += ((data >> (8 * lane)) & 0xff).toInt
        }
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(source.size.U)
        dut.io.result.bits.outputBytes(0).expect(output.size.U)
        tokenCount = dut.io.result.bits.blockCount.peek().litValue
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0 && sent == source.size)
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(output.take(4) == Vector('L', '4', 'I', '1').map(_.toInt))
    assert(Lz4Golden.decodeBlock(output.drop(24).toVector, source.size) == source)

    output.toVector -> Measurement(
      outputBytes = output.size,
      tokenCount = tokenCount,
      configToFirstOutputCycles = firstOutputCycle,
      configToResultCycles = resultCycle,
      inputSpanCycles = lastInputCycle - firstInputCycle + 1,
      outputSpanCycles = lastOutputCycle - firstOutputCycle + 1
    )
  }

  private def snappyPayload(file: Seq[Int]): Vector[Int] = {
    assert(file.take(4) == Vector('S', 'N', 'I', '1').map(_.toInt))
    val payloadBytes = (0 until 8).foldLeft(BigInt(0)) {
      case (value, index) =>
        value | (BigInt(file(16 + index) & 0xff) << (8 * index))
    }.toInt
    assert(file.size == 24 + payloadBytes)
    file.drop(24).toVector
  }

  private def captureSnappy(
      dut: SnappySimpleIntCompressor,
      frameId: Int,
      source: Vector[Int]
  ): (Vector[Int], Measurement) = {
    configure(dut, frameId, source.size)

    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1
    var tokenCount = BigInt(0)

    while (resultCycle < 0 && elapsed < 200000) {
      val transferCycle = elapsed + 1
      val offer = sent < source.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, source(sent), 1,
          start = sent == 0, end = sent == source.size - 1)
      }

      val inputFire =
        offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.out.valid.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        assert(count >= 1 && count <= 4)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        (0 until count).foreach { lane =>
          output += ((data >> (8 * lane)) & 0xff).toInt
        }
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(source.size.U)
        dut.io.result.bits.outputBytes(0).expect(output.size.U)
        tokenCount = dut.io.result.bits.blockCount.peek().litValue
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0 && sent == source.size)
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(SnappyGolden.decodeRaw(snappyPayload(output.toVector)) == source)

    output.toVector -> Measurement(
      outputBytes = output.size,
      tokenCount = tokenCount,
      configToFirstOutputCycles = firstOutputCycle,
      configToResultCycles = resultCycle,
      inputSpanCycles = lastInputCycle - firstInputCycle + 1,
      outputSpanCycles = lastOutputCycle - firstOutputCycle + 1
    )
  }

  private def printMeasurement(
      codec: String,
      recipe: String,
      workload: Workload,
      measurement: Measurement
  ): Unit = {
    println(
      "LZ_THROUGHPUT_RESULT|" +
        s"codec=$codec|recipe=$recipe|workload=${workload.label}|" +
        s"source_bytes=${workload.bytes.size}|" +
        s"output_bytes=${measurement.outputBytes}|" +
        s"token_count=${measurement.tokenCount}|" +
        s"config_to_first_output_cycles=" +
        s"${measurement.configToFirstOutputCycles}|" +
        s"config_to_result_cycles=${measurement.configToResultCycles}|" +
        s"input_span_cycles=${measurement.inputSpanCycles}|" +
        s"output_span_cycles=${measurement.outputSpanCycles}"
    )
  }

  private def lz4Recipe(
      useRegisteredHashAddress: Boolean,
      useResponseCaptureOverlap: Boolean
  ): Lz4SimpleIntCompressor =
    new Lz4SimpleIntCompressor(
      maxFrameBytes = MaxFrameBytes,
      tokenLiteralBytes = TokenLiteralBytes,
      tableEntries = TableEntries,
      outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useDirectTokenBlockSerializer = true,
      useBlockRamFormatStorage = true,
      useRegisteredCandidateHashAddress = useRegisteredHashAddress,
      useCandidateResponseCaptureOverlap = useResponseCaptureOverlap
    )

  private def snappyRecipe(
      useRegisteredHashAddress: Boolean,
      useResponseCaptureOverlap: Boolean
  ): SnappySimpleIntCompressor =
    new SnappySimpleIntCompressor(
      MaxFrameBytes, TokenLiteralBytes, TableEntries, outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useRegisteredCandidateHashAddress = useRegisteredHashAddress,
      useCandidateResponseCaptureOverlap = useResponseCaptureOverlap
    )

  it should "compare II=3 recipes with the legacy II=4 baseline" in {
    assume(
      sys.env.get("RUN_LZ_THROUGHPUT_CHARACTERIZATION").contains("1"),
      "run through scripts/run_lz_throughput_characterization.py"
    )

    recipes.foreach { recipe =>
      test(lz4Recipe(
        recipe.registeredHashAddress,
        recipe.responseCaptureOverlap
      ))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initializeLz4(dut)
        workloads.zipWithIndex.foreach { case (workload, index) =>
          val (file, measurement) =
            captureLz4(
              dut, 600 + index + recipe.frameIdOffset,
              workload.bytes)
          if (recipe.label == "registered_hash_chained_ii3")
            lz4Reference(workload.label) = file
          else assert(file == lz4Reference(workload.label))
          printMeasurement("lz4", recipe.label, workload, measurement)
        }
      }
    }

    recipes.foreach { recipe =>
      test(snappyRecipe(
        recipe.registeredHashAddress,
        recipe.responseCaptureOverlap
      ))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initializeSnappy(dut)
        workloads.zipWithIndex.foreach { case (workload, index) =>
          val (file, measurement) =
            captureSnappy(
              dut, 700 + index + recipe.frameIdOffset,
              workload.bytes)
          if (recipe.label == "registered_hash_chained_ii3")
            snappyReference(workload.label) = file
          else assert(file == snappyReference(workload.label))
          printMeasurement("snappy", recipe.label, workload, measurement)
        }
      }
    }
  }
}
