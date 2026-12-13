/*
 * ReMoZ | shared / lz | LzInverseCycleCharacterizationSpec
 *
 * - Measure matched selected-compressor files exactly.
 * - Compare matched complete inverses with and without shared prefetch.
 */

package modularhwcomp.pipelines.lz

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.pipelines.lz4.{
  Lz4SimpleIntCompressor,
  Lz4SimpleIntDecompressor
}
import modularhwcomp.pipelines.snappy.{
  SnappySimpleIntCompressor,
  SnappySimpleIntDecompressor
}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.{
  Lz4Golden, ProtocolTestUtils, RepresentativeFrameData, SnappyGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Gated complete-frame characterization of the selected production-depth
  * LZ4 and Snappy compressor/inverse pairs.
  *
  * Every measured file is first emitted by its selected 4-KiB hardware
  * compressor and checked by an independent software decoder. The matching
  * all-BRAM hardware inverse must then reproduce all source bytes exactly.
  * Thus the cycle counts include the real family parser, shared history replay,
  * overlap behavior, and production retained-storage schedule.
  */
class LzInverseCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected production shared-LZ inverse recipes"

  private val MaxFrameBytes = 4096
  private val TokenLiteralBytes = 8
  private val TableEntries = 4096
  private val SourceBytes = sys.env.get("LZ_INVERSE_CYCLE_SOURCE_BYTES")
    .map(_.toInt).getOrElse(MaxFrameBytes)
  require(SourceBytes >= 4 && SourceBytes <= MaxFrameBytes)
  private val CycleLimit = sys.env.get("LZ_INVERSE_CYCLE_LIMIT")
    .map(_.toInt).getOrElse(500000)
  require(CycleLimit >= 1000)
  private val WorkloadLimit = sys.env.get("LZ_INVERSE_CYCLE_WORKLOAD_LIMIT")
    .map(_.toInt).getOrElse(3)
  require(WorkloadLimit >= 1 && WorkloadLimit <= 3)
  private val DatasetPath = sys.env.get("LZ_DATASET_PATH")
  private val DatasetChunkIndices = sys.env.get("LZ_DATASET_CHUNK_INDICES")
  require(
    DatasetPath.isDefined == DatasetChunkIndices.isDefined,
    "LZ_DATASET_PATH and LZ_DATASET_CHUNK_INDICES must be set together")
  private val DatasetChunkBytes = sys.env.get("LZ_DATASET_CHUNK_BYTES")
    .map(_.toInt).getOrElse(MaxFrameBytes)
  require(DatasetChunkBytes >= 4 && DatasetChunkBytes <= MaxFrameBytes)
  private val DatasetBatchWarmup =
    sys.env.get("LZ_DATASET_BATCH_WARMUP").contains("1")
  require(!DatasetBatchWarmup || DatasetPath.isDefined)

  private final case class Workload(
      label: String,
      bytes: Vector[Int],
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartByte: Long = 0L,
      isFinalChunk: Boolean = false
  )
  private val BatchWarmup = Workload(
    "unmeasured_dataset_batch_warmup",
    Vector.tabulate(16)(index => (index * 17) & 0xff))
  private final case class Encoded(
      workload: Workload,
      file: Vector[Int],
      tokenCount: BigInt,
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )
  private final case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )

  private def workloads: Seq[Workload] = {
    DatasetPath match {
      case Some(path) =>
        val indices = RepresentativeFrameData.parseChunkIndices(
          DatasetChunkIndices.get)
        RepresentativeFrameData.loadByteChunks(
          path, DatasetChunkBytes, indices).map { chunk =>
          Workload(
            s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
            chunk.bytes,
            chunk.index,
            chunk.chunkCount,
            chunk.startByte,
            chunk.isFinal)
        }
      case None =>
        val random = new Random(0x4c5a2026L)
        val pseudoRandom = Vector.fill(SourceBytes)(random.nextInt(256))
        val repetitive =
          Vector.tabulate(SourceBytes)(index => "abcd"(index & 3).toInt)
        val prefixSize = (SourceBytes + 1) / 2
        val prefix = Vector.fill(prefixSize)(random.nextInt(256))
        val mixed = prefix ++ prefix.take(SourceBytes - prefixSize)
        val suffix = SourceBytes.toString
        Seq(
          Workload(s"pseudo_random_$suffix", pseudoRandom),
          Workload(s"repetitive_$suffix", repetitive),
          Workload(s"mixed_repeat_$suffix", mixed)
        ).take(WorkloadLimit)
    }
  }

  private def lz4Compressor =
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
      useRegisteredCandidateHashAddress = true,
      useCandidateResponseCaptureOverlap = true
    )

  private def snappyCompressor =
    new SnappySimpleIntCompressor(
      MaxFrameBytes,
      TokenLiteralBytes,
      TableEntries,
      outBytes = 4,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamContainerStorage = true,
      useRegisteredCandidateHashAddress = true,
      useCandidateResponseCaptureOverlap = true
    )

  private def lz4Inverse(enablePrefetch: Boolean = true) =
    new Lz4SimpleIntDecompressor(
      MaxFrameBytes,
      TokenLiteralBytes,
      inBytes = 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true,
      enableFormatReadPrefetch = enablePrefetch
    )

  private def snappyInverse(enablePrefetch: Boolean = true) =
    new SnappySimpleIntDecompressor(
      MaxFrameBytes,
      TokenLiteralBytes,
      inBytes = 4,
      useBlockRamHistory = true,
      registerParserInput = true,
      useDirectTokenParser = true,
      useBlockRamContainerStorage = true,
      useBlockRamFormatStorage = true,
      enableFormatReadPrefetch = enablePrefetch
    )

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
      workload: Workload,
      frameId: Int
  ): Encoded = {
    configure(dut, frameId, workload.bytes.size)
    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var tokenCount = BigInt(0)
    var firstInput = -1
    var lastInput = -1
    var firstOutput = -1
    var lastOutput = -1
    var resultCycle = -1
    while (resultCycle < 0 && elapsed < CycleLimit) {
      val cycle = elapsed + 1
      val offer = sent < workload.bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer)
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, workload.bytes(sent), 1,
          sent == 0, sent == workload.bytes.size - 1)
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInput < 0) firstInput = cycle
        lastInput = cycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        if (firstOutput < 0) firstOutput = cycle
        lastOutput = cycle
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        (0 until count).foreach { lane =>
          output += ((data >> (8 * lane)) & 0xff).toInt
        }
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.bytes.size.U)
        dut.io.result.bits.outputBytes(0).expect(output.size.U)
        tokenCount = dut.io.result.bits.blockCount.peek().litValue
        resultCycle = cycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0 && sent == workload.bytes.size)
    assert(firstInput > 0 && lastInput >= firstInput)
    assert(firstOutput > 0 && lastOutput >= firstOutput)
    assert(output.take(4) == Vector('L', '4', 'I', '1').map(_.toInt))
    assert(
      Lz4Golden.decodeBlock(output.drop(24).toVector, workload.bytes.size) ==
        workload.bytes)
    Encoded(
      workload,
      output.toVector,
      tokenCount,
      firstOutput,
      resultCycle,
      lastInput - firstInput + 1,
      lastOutput - firstOutput + 1)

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
      workload: Workload,
      frameId: Int
  ): Encoded = {
    configure(dut, frameId, workload.bytes.size)
    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var tokenCount = BigInt(0)
    var firstInput = -1
    var lastInput = -1
    var firstOutput = -1
    var lastOutput = -1
    var resultCycle = -1
    while (resultCycle < 0 && elapsed < CycleLimit) {
      val cycle = elapsed + 1
      val offer = sent < workload.bytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer)
        ProtocolTestUtils.pokeByteBeat(
          dut.io.in.bits, workload.bytes(sent), 1,
          sent == 0, sent == workload.bytes.size - 1)
      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInput < 0) firstInput = cycle
        lastInput = cycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        if (firstOutput < 0) firstOutput = cycle
        lastOutput = cycle
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        (0 until count).foreach { lane =>
          output += ((data >> (8 * lane)) & 0xff).toInt
        }
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.bytes.size.U)
        dut.io.result.bits.outputBytes(0).expect(output.size.U)
        tokenCount = dut.io.result.bits.blockCount.peek().litValue
        resultCycle = cycle
      }
      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }
    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0 && sent == workload.bytes.size)
    assert(firstInput > 0 && lastInput >= firstInput)
    assert(firstOutput > 0 && lastOutput >= firstOutput)
    assert(SnappyGolden.decodeRaw(snappyPayload(output.toVector)) ==
      workload.bytes)
    Encoded(
      workload,
      output.toVector,
      tokenCount,
      firstOutput,
      resultCycle,
      lastInput - firstInput + 1,
      lastOutput - firstOutput + 1)
  }

  private def configureInverse(
      bits: modularhwcomp.protocol.FrameCommand,
      valid: Bool,
      ready: Bool,
      clock: Clock,
      encoded: Encoded,
      frameId: Int
  ): Unit = {
    ProtocolTestUtils.pokeCommand(
      bits, frameId, encoded.file.size, encoded.workload.bytes.size,
      elementBits = 8)
    valid.poke(true.B)
    while (!ready.peek().litToBoolean) clock.step()
    clock.step()
    valid.poke(false.B)
  }

  private def measureInverse(
      encoded: Encoded,
      clock: Clock,
      inputReady: () => Boolean,
      driveInput: (Boolean, BigInt, Int, Boolean, Boolean) => Unit,
      outputValid: () => Boolean,
      outputData: () => Int,
      resultValid: () => Boolean,
      checkResult: () => Unit
  ): Measurement = {
    val output = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInput = -1
    var lastInput = -1
    var firstOutput = -1
    var lastOutput = -1
    var resultCycle = -1
    while (resultCycle < 0 && elapsed < CycleLimit) {
      val cycle = elapsed + 1
      val offer = sent < encoded.file.size
      val count = if (offer) math.min(4, encoded.file.size - sent) else 0
      val data =
        if (!offer) BigInt(0)
        else (0 until count).foldLeft(BigInt(0)) {
          case (value, lane) =>
            value | (BigInt(encoded.file(sent + lane)) << (8 * lane))
        }
      driveInput(
        offer, data, count, offer && sent == 0,
        offer && sent + count == encoded.file.size)
      val inputFire = offer && inputReady()
      if (inputFire) {
        if (firstInput < 0) firstInput = cycle
        lastInput = cycle
      }
      if (outputValid()) {
        if (firstOutput < 0) firstOutput = cycle
        lastOutput = cycle
        output += (outputData() & 0xff)
      }
      if (resultValid()) {
        checkResult()
        resultCycle = cycle
      }
      clock.step()
      if (inputFire) sent += count
      elapsed += 1
    }
    driveInput(false, BigInt(0), 0, false, false)
    assert(
      resultCycle > 0,
      s"${encoded.workload.label}: inverse timed out after $elapsed cycles")
    assert(sent == encoded.file.size)
    assert(output.toVector == encoded.workload.bytes)
    assert(firstInput > 0 && lastInput >= firstInput)
    assert(firstOutput > 0 && lastOutput >= firstOutput)
    Measurement(
      firstOutput,
      resultCycle,
      lastInput - firstInput + 1,
      lastOutput - firstOutput + 1)
  }

  private def runInverse(
      dut: Lz4SimpleIntDecompressor,
      encoded: Encoded,
      frameId: Int
  ): Measurement = {
    configureInverse(
      dut.io.cfg.bits, dut.io.cfg.valid, dut.io.cfg.ready,
      dut.clock, encoded, frameId)
    measureInverse(
      encoded,
      dut.clock,
      () => dut.io.in.ready.peek().litToBoolean,
      (valid, data, count, start, end) => {
        dut.io.in.valid.poke(valid.B)
        if (valid)
          ProtocolTestUtils.pokeByteBeat(
            dut.io.in.bits, data, count, start, end)
      },
      () => dut.io.out.valid.peek().litToBoolean,
      () => dut.io.out.bits.data.peek().litValue.toInt,
      () => dut.io.result.valid.peek().litToBoolean,
      () => {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.file.size.U)
        dut.io.result.bits.outputBytes(0)
          .expect(encoded.workload.bytes.size.U)
      })
  }

  private def runInverse(
      dut: SnappySimpleIntDecompressor,
      encoded: Encoded,
      frameId: Int
  ): Measurement = {
    configureInverse(
      dut.io.cfg.bits, dut.io.cfg.valid, dut.io.cfg.ready,
      dut.clock, encoded, frameId)
    measureInverse(
      encoded,
      dut.clock,
      () => dut.io.in.ready.peek().litToBoolean,
      (valid, data, count, start, end) => {
        dut.io.in.valid.poke(valid.B)
        if (valid)
          ProtocolTestUtils.pokeByteBeat(
            dut.io.in.bits, data, count, start, end)
      },
      () => dut.io.out.valid.peek().litToBoolean,
      () => dut.io.out.bits.data.peek().litValue.toInt,
      () => dut.io.result.valid.peek().litToBoolean,
      () => {
        dut.io.result.bits.frameId.expect(frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.file.size.U)
        dut.io.result.bits.outputBytes(0)
          .expect(encoded.workload.bytes.size.U)
      })
  }

  private def printMeasurement(
      codec: String,
      encoded: Encoded,
      measurement: Measurement
  ): Unit = {
    println(
      "LZ_INVERSE_CYCLE_RESULT|" +
        s"codec=$codec|workload=${encoded.workload.label}|" +
        s"source_bytes=${encoded.workload.bytes.size}|" +
        s"compressed_bytes=${encoded.file.size}|" +
        s"token_count=${encoded.tokenCount}|" +
        s"dataset_chunk_index=${encoded.workload.datasetChunkIndex}|" +
        s"dataset_chunk_count=${encoded.workload.datasetChunkCount}|" +
        s"source_start_byte=${encoded.workload.sourceStartByte}|" +
        s"is_final_chunk=${encoded.workload.isFinalChunk}|" +
        s"compressor_config_to_first_output_cycles=" +
        s"${encoded.configToFirstOutputCycles}|" +
        s"compressor_config_to_result_cycles=" +
        s"${encoded.configToResultCycles}|" +
        s"compressor_input_span_cycles=${encoded.inputSpanCycles}|" +
        s"compressor_output_span_cycles=${encoded.outputSpanCycles}|" +
        s"inverse_config_to_first_output_cycles=" +
        s"${measurement.configToFirstOutputCycles}|" +
        s"inverse_config_to_result_cycles=" +
        s"${measurement.configToResultCycles}|" +
        s"inverse_input_span_cycles=${measurement.inputSpanCycles}|" +
        s"inverse_output_span_cycles=${measurement.outputSpanCycles}"
    )
  }

  private def printPrefetchMeasurement(
      codec: String,
      encoded: Encoded,
      baseline: Measurement,
      prefetched: Measurement
  ): Unit = {
    println(
      "LZ_PREFETCH_CYCLE_RESULT|" +
        s"codec=$codec|workload=${encoded.workload.label}|" +
        s"source_bytes=${encoded.workload.bytes.size}|" +
        s"compressed_bytes=${encoded.file.size}|" +
        s"baseline_config_to_result_cycles=${baseline.configToResultCycles}|" +
        s"prefetched_config_to_result_cycles=${prefetched.configToResultCycles}|" +
        s"baseline_config_to_first_output_cycles=${baseline.configToFirstOutputCycles}|" +
        s"prefetched_config_to_first_output_cycles=${prefetched.configToFirstOutputCycles}"
    )
  }

  private val annotations = Seq(
    VerilatorBackendAnnotation,
    VerilatorFlags(Seq("--output-split", "0"))
  )

  it should "measure matched selected-compressor files exactly" in {
    assume(
      sys.env.get("RUN_LZ_INVERSE_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_lz_inverse_cycle_characterization.py")

    val selected = workloads
    var lz4Files = Vector.empty[Encoded]
    test(lz4Compressor).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      if (DatasetBatchWarmup)
        captureLz4(dut, BatchWarmup, 799)
      lz4Files = selected.zipWithIndex.map { case (workload, index) =>
        captureLz4(dut, workload, 800 + index)
      }.toVector
    }
    test(lz4Inverse()).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      lz4Files.zipWithIndex.foreach { case (encoded, index) =>
        printMeasurement("lz4", encoded, runInverse(dut, encoded, 820 + index))
      }
    }

    var snappyFiles = Vector.empty[Encoded]
    test(snappyCompressor).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      if (DatasetBatchWarmup)
        captureSnappy(dut, BatchWarmup, 899)
      snappyFiles = selected.zipWithIndex.map { case (workload, index) =>
        captureSnappy(dut, workload, 900 + index)
      }.toVector
    }
    test(snappyInverse()).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      snappyFiles.zipWithIndex.foreach { case (encoded, index) =>
        printMeasurement(
          "snappy", encoded, runInverse(dut, encoded, 920 + index))
      }
    }
  }

  it should "compare matched complete inverses with and without shared prefetch" in {
    assume(
      sys.env.get("RUN_LZ_INVERSE_PREFETCH_CHARACTERIZATION").contains("1"),
      "run through scripts/run_lz_inverse_prefetch_characterization.py")

    val selected = workloads
    var lz4Files = Vector.empty[Encoded]
    test(lz4Compressor).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      lz4Files = selected.zipWithIndex.map { case (workload, index) =>
        captureLz4(dut, workload, 1000 + index)
      }.toVector
    }
    var lz4Baseline = Vector.empty[Measurement]
    test(lz4Inverse(enablePrefetch = false)).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      lz4Baseline = lz4Files.zipWithIndex.map { case (encoded, index) =>
        runInverse(dut, encoded, 1020 + index)
      }
    }
    test(lz4Inverse(enablePrefetch = true)).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      lz4Files.zip(lz4Baseline).zipWithIndex.foreach {
        case ((encoded, baseline), index) =>
          val prefetched = runInverse(dut, encoded, 1040 + index)
          assert(prefetched.configToResultCycles <= baseline.configToResultCycles)
          printPrefetchMeasurement("lz4", encoded, baseline, prefetched)
      }
    }

    var snappyFiles = Vector.empty[Encoded]
    test(snappyCompressor).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      snappyFiles = selected.zipWithIndex.map { case (workload, index) =>
        captureSnappy(dut, workload, 1100 + index)
      }.toVector
    }
    var snappyBaseline = Vector.empty[Measurement]
    test(snappyInverse(enablePrefetch = false)).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      snappyBaseline = snappyFiles.zipWithIndex.map { case (encoded, index) =>
        runInverse(dut, encoded, 1120 + index)
      }
    }
    test(snappyInverse(enablePrefetch = true)).withAnnotations(annotations) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      snappyFiles.zip(snappyBaseline).zipWithIndex.foreach {
        case ((encoded, baseline), index) =>
          val prefetched = runInverse(dut, encoded, 1140 + index)
          assert(prefetched.configToResultCycles <= baseline.configToResultCycles)
          printPrefetchMeasurement("snappy", encoded, baseline, prefetched)
      }
    }
  }
}
