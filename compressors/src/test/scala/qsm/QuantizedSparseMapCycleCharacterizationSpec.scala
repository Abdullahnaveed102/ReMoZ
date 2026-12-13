/*
 * ReMoZ | qsm | QuantizedSparseMapCycleCharacterizationSpec
 *
 * - Measure byte-exact regimes and bounded reconstruction error.
 */

package modularhwcomp.pipelines.quantizedsparsemap

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol._
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import modularhwcomp.testutil.{QuantizedSparseMapGolden, RepresentativeFrameData}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/** Test-only common shell selecting the production or dense-only compressor. */
class QuantizedMapCharacterizationCompressor(
    denseOnly: Boolean,
    sampleBits: Int,
    maxBlockSize: Int,
    outBytes: Int,
    parallelLanes: Int
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new QuantizedSparseMapCodecConfig(maxBlockSize)
    ))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  if (denseOnly) {
    val implementation = Module(new QuantizedDenseMapSimpleIntCompressor(
      sampleBits, maxBlockSize, outBytes, parallelLanes
    ))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.result <> implementation.io.result
  } else {
    val implementation = Module(new QuantizedSparseMapSimpleIntCompressor(
      sampleBits, maxBlockSize, outBytes, parallelLanes
    ))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.result <> implementation.io.result
  }
}

/** Test-only common shell selecting the production or dense-only inverse. */
class QuantizedMapCharacterizationDecompressor(
    denseOnly: Boolean,
    sampleBits: Int,
    maxBlockSize: Int,
    inBytes: Int,
    parallelLanes: Int
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  if (denseOnly) {
    val implementation = Module(new QuantizedDenseMapSimpleIntDecompressor(
      sampleBits, maxBlockSize, inBytes, parallelLanes
    ))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.result <> implementation.io.result
  } else {
    val implementation = Module(new QuantizedSparseMapSimpleIntDecompressor(
      sampleBits, maxBlockSize, inBytes, parallelLanes
    ))
    implementation.io.cfg <> io.cfg
    implementation.io.in <> io.in
    io.out <> implementation.io.out
    io.result <> implementation.io.result
  }
}

/**
  * Gated cycle and error evidence for the complete unsigned QSM1 pair.
  *
  * Input is continuously offered and output is never stalled. Every hardware
  * stream must match the independent Scala oracle before it is supplied to a
  * separately instantiated validating inverse. Dataset mode reads only
  * explicitly selected UInt16 chunks so large-frame evaluation stays bounded.
  */
class QuantizedSparseMapCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  private val DenseOnly = sys.env.get("QSM1_VARIANT").contains("qsd1")
  private val FormatName = if (DenseOnly) "QSD1" else "QSM1"
  behavior of ("the complete " + FormatName + " compressor and decompressor")

  private val DatasetPath = sys.env.get("QSM1_DATASET_PATH")
  private val MaxValues = 4096
  private val SampleBits = 16
  private val BlockSize = 64
  private val BusBytes = 4
  private val CompressorParallelLanes = sys.env
    .get("QSM1_COMPRESSOR_PARALLEL_LANES").map(_.toInt).getOrElse(8)
  private val DecompressorParallelLanes = sys.env
    .get("QSM1_DECOMPRESSOR_PARALLEL_LANES").map(_.toInt).getOrElse(4)
  require(CompressorParallelLanes >= 1 && CompressorParallelLanes <= BlockSize,
    "QSM1_COMPRESSOR_PARALLEL_LANES must be within the configured block")
  require(DecompressorParallelLanes >= 1 && DecompressorParallelLanes <= BlockSize,
    "QSM1_DECOMPRESSOR_PARALLEL_LANES must be within the configured block")
  private val ErrorBound = sys.env.get("QSM1_ERROR_BOUND")
    .map(_.toInt).getOrElse(1)

  private case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartElement: Long = 0L
  )

  private case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )

  private case class Encoded(
      workload: Workload,
      bytes: Vector[Int],
      statistics: QuantizedSparseMapGolden.Statistics,
      measurement: Measurement
  )

  private case class Decoded(
      measurement: Measurement,
      maximumAbsoluteError: BigInt,
      absoluteErrorSum: BigInt,
      squaredErrorSum: BigInt
  )

  private def syntheticWorkloads: Seq[Workload] = Seq(
    Workload("all_zero", 1600, Vector.fill(MaxValues)(BigInt(0))),
    Workload("small_dense", 1601,
      Vector.tabulate(MaxValues)(index => BigInt(index % 10))),
    Workload("sparse_impulses", 1602,
      Vector.tabulate(MaxValues) { index =>
        if ((index & 15) == 0) BigInt(255 + (index & 255)) else BigInt(0)
      }),
    Workload("deterministic_pseudorandom", 1603,
      Vector.tabulate(MaxValues) { index =>
        BigInt(((index.toLong * 1103515245L + 12345L) >>> 8) & 0xffffL)
      }),
    Workload("partial_raw_tail", 1604,
      Vector.tabulate(65) { index =>
        if (index == 64) BigInt(65535) else BigInt((index * 977) & 0xffff)
      })
  )

  private def workloads: Seq[Workload] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("QSM1_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues <= MaxValues,
      s"dataset chunks must contain at most $MaxValues values")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("QSM1_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "QSM1_DATASET_CHUNK_INDICES is required with QSM1_DATASET_PATH")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      path, chunkValues, indices).map { chunk =>
      Workload(
        "dataset_chunk_" + chunk.index + "_of_" + chunk.chunkCount,
        2000 + chunk.index,
        chunk.values,
        datasetChunkIndex = chunk.index,
        datasetChunkCount = chunk.chunkCount,
        sourceStartElement = chunk.startElement
      )
    }
  }.getOrElse(syntheticWorkloads)

  private def initializeCompressor(
      dut: QuantizedMapCharacterizationCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def encode(
      dut: QuantizedMapCharacterizationCompressor,
      workload: Workload
  ): Encoded = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits.frame,
      workload.frameId,
      workload.values.size,
      workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.bits.blockSize.poke(BlockSize.U)
    dut.io.cfg.bits.errorBound.poke(ErrorBound.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val golden = if (DenseOnly)
      QuantizedSparseMapGolden.compressDenseWithStatistics(
        workload.values, SampleBits, BlockSize, ErrorBound)
    else QuantizedSparseMapGolden.compressWithStatistics(
        workload.values, SampleBits, BlockSize, ErrorBound)
    val observed = ArrayBuffer.empty[Int]
    val blockCount = (workload.values.size + BlockSize - 1) / BlockSize
    val timeout = workload.values.size * 100 + golden.bytes.size * 20 + 10000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val offer = sent < workload.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeSampleBeat(
          dut.io.in.bits,
          workload.values(sent),
          start = sent == 0,
          end = sent == workload.values.size - 1
        )
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        val data = dut.io.out.bits.data.peek().litValue
        assert(count >= 1 && count <= BusBytes)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        for (lane <- 0 until count)
          observed += ((data >> (8 * lane)) & 0xff).toInt
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(workload.values.size.U)
        dut.io.result.bits.outputBytes(0).expect(golden.bytes.size.U)
        dut.io.result.bits.blockCount.expect(blockCount.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, workload.label + ": compressor timed out")
    assert(sent == workload.values.size)
    assert(observed.toVector == golden.bytes,
      workload.label + ": compressed bytes differ from QSM1 oracle")

    Encoded(
      workload,
      observed.toVector,
      golden.statistics,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      )
    )
  }

  private def initializeDecompressor(
      dut: QuantizedMapCharacterizationDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decode(
      dut: QuantizedMapCharacterizationDecompressor,
      encoded: Encoded
  ): Decoded = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      encoded.workload.frameId,
      encoded.bytes.size,
      encoded.workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val beats = encoded.bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    val blockCount =
      (encoded.workload.values.size + BlockSize - 1) / BlockSize
    val timeout =
      encoded.workload.values.size * 100 + encoded.bytes.size * 20 + 10000
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < timeout) {
      val transferCycle = elapsed + 1
      val offer = sent < beats.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) =>
            value | (BigInt(byte) << (8 * lane))
        }
        pokeByteBeat(
          dut.io.in.bits,
          packed,
          beat.size,
          start = sent == 0,
          end = sent == beats.size - 1
        )
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }
      if (dut.io.out.valid.peek().litToBoolean) {
        dut.io.out.bits.nSamples.expect(1.U)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        observed += dut.io.out.bits.samples(0).peek().litValue
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(encoded.workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(
          encoded.workload.values.size.U)
        dut.io.result.bits.blockCount.expect(blockCount.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      encoded.workload.label + ": inverse timed out")
    assert(sent == beats.size)
    assert(observed.size == encoded.workload.values.size)
    val expected = QuantizedSparseMapGolden.reconstruct(
      encoded.workload.values, SampleBits, ErrorBound)
    assert(observed.toVector == expected,
      encoded.workload.label + ": inverse differs from QSM1 representative")
    val errors = encoded.workload.values.zip(observed).map {
      case (source, reconstructed) => (source - reconstructed).abs
    }
    assert(errors.forall(_ <= ErrorBound))

    Decoded(
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      ),
      errors.maxOption.getOrElse(BigInt(0)),
      errors.sum,
      errors.map(error => error * error).sum
    )
  }

  /** Reject one foreign QSM1 magic prefix, then leave the inverse reusable. */
  private def rejectForeignMagic(
      dut: QuantizedMapCharacterizationDecompressor,
      encoded: Encoded
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      encoded.workload.frameId + 100,
      encoded.bytes.size,
      encoded.workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val first = encoded.bytes.take(BusBytes).updated(0, 'X'.toInt)
    val packed = first.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, lane)) => value | (BigInt(byte) << (8 * lane))
    }
    pokeByteBeat(dut.io.in.bits, packed, first.size,
      start = true, end = encoded.bytes.size <= BusBytes)
    dut.io.in.valid.poke(true.B)
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.in.valid.poke(false.B)

    var cycles = 0
    while (!dut.io.result.valid.peek().litToBoolean && cycles < 1000) {
      dut.io.out.valid.expect(false.B)
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 1000, "foreign QSM1 magic was not rejected")
    dut.io.result.bits.status.expect(StreamStatus.MalformedStream)
    dut.io.result.bits.outputItems(0).expect(0.U)
    dut.io.out.valid.expect(false.B)
    dut.clock.step()
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
  }

  it should "measure byte-exact regimes and bounded reconstruction error" in {
    assume(
      sys.env.get("RUN_QSM1_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_qsm1_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(new QuantizedMapCharacterizationCompressor(DenseOnly,
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      outBytes = BusBytes,
      parallelLanes = CompressorParallelLanes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val decoded = ArrayBuffer.empty[Decoded]
    test(new QuantizedMapCharacterizationDecompressor(DenseOnly,
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      inBytes = BusBytes,
      parallelLanes = DecompressorParallelLanes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      rejectForeignMagic(dut, encoded.head)
      encoded.foreach(frame => decoded += decode(dut, frame))
    }

    encoded.zip(decoded).foreach { case (result, inverse) =>
      val forward = result.measurement
      val stats = result.statistics
      val measured = inverse.measurement
      val zeroCount = result.workload.values.count(_ == 0)
      println(
        "QSM1_CYCLE_RESULT" +
          "|name=" + result.workload.label +
          "|sample_count=" + result.workload.values.size +
          "|zero_count=" + zeroCount +
          "|compressed_bytes=" + result.bytes.size +
          "|sample_bits=" + SampleBits +
          "|block_size=" + BlockSize +
          "|error_bound=" + ErrorBound +
          "|raw_blocks=" + stats.rawBlocks +
          "|dense_blocks=" + stats.denseBlocks +
          "|sparse_blocks=" + stats.sparseBlocks +
          "|maximum_absolute_error=" + inverse.maximumAbsoluteError +
          "|absolute_error_sum=" + inverse.absoluteErrorSum +
          "|squared_error_sum=" + inverse.squaredErrorSum +
          "|dataset_chunk_index=" + result.workload.datasetChunkIndex +
          "|dataset_chunk_count=" + result.workload.datasetChunkCount +
          "|source_start_element=" + result.workload.sourceStartElement +
          "|is_final_chunk=" +
            (result.workload.datasetChunkIndex >= 0 &&
              result.workload.datasetChunkIndex ==
                result.workload.datasetChunkCount - 1) +
          "|block_count=" +
            ((result.workload.values.size + BlockSize - 1) / BlockSize) +
          "|config_to_first_output_cycles=" +
            forward.configToFirstOutputCycles +
          "|config_to_result_cycles=" + forward.configToResultCycles +
          "|input_span_cycles=" + forward.inputSpanCycles +
          "|output_span_cycles=" + forward.outputSpanCycles +
          "|inverse_config_to_first_output_cycles=" +
            measured.configToFirstOutputCycles +
          "|inverse_config_to_result_cycles=" +
            measured.configToResultCycles +
          "|inverse_input_span_cycles=" + measured.inputSpanCycles +
          "|inverse_output_span_cycles=" + measured.outputSpanCycles
      )
    }
  }
}
