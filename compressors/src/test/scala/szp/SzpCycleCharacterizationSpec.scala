/*
 * ReMoZ | szp | SzpCycleCharacterizationSpec
 *
 * - Measure selected synthetic or dataset workloads through both tops.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import modularhwcomp.testutil.{RepresentativeFrameData, SzpSimpleIntGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Deterministic complete-frame characterization of the selected SZp recipes.
  *
  * This suite is gated because each exact-rational transaction uses the
  * selected iterative arithmetic schedule.  It keeps every ready signal high,
  * continuously offers input, checks compressor bytes against the independent
  * model, and checks the hardware inverse against exact rational reconstruction.
  */
class SzpCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected SZp complete tops"

  private val DatasetPath = sys.env.get("SZP_DATASET_PATH")
  private val SampleBits = sys.env.get("SZP_CYCLE_SAMPLE_BITS")
    .map(_.toInt).getOrElse(32)
  private val BlockSize = 64
  private val BusBytes = 4
  private val SampleCount = sys.env.get("SZP_CYCLE_SAMPLE_COUNT")
    .map(_.toInt).getOrElse(4096)
  require(Set(16, 32).contains(SampleBits),
    "SZP_CYCLE_SAMPLE_BITS must be 16 or 32")
  DatasetPath.foreach(_ => require(SampleBits == 16,
    "the representative frame contract is little-endian uint16"))
  require(DatasetPath.nonEmpty || SampleBits == 32,
    "synthetic SZp characterization is defined for uint32")
  require(SampleCount >= 2 && SampleCount <= 4096)
  private val SizeSuffix = SampleCount.toString
  private val CycleLimit = sys.env.get("SZP_CYCLE_LIMIT")
    .map(_.toInt).getOrElse(1000000)
  require(CycleLimit >= 1000)
  private val DividerQuotientBitsPerCycle = sys.env
    .get("SZP_DIVIDER_QUOTIENT_BITS_PER_CYCLE").map(_.toInt).getOrElse(1)
  require(Set(1, 2, 4).contains(DividerQuotientBitsPerCycle))
  // The selected publication point remains 3/2 by default, while explicit
  // environment controls let the same complete hardware pair characterize
  // other positive rational error bounds without changing or rerouting RTL.
  private val ErrNumer = sys.env.get("SZP_ERROR_NUMERATOR")
    .map(_.toInt).getOrElse(3)
  private val ErrDenom = sys.env.get("SZP_ERROR_DENOMINATOR")
    .map(_.toInt).getOrElse(2)
  require(ErrNumer > 0, "SZP_ERROR_NUMERATOR must be positive")
  require(ErrDenom > 0, "SZP_ERROR_DENOMINATOR must be positive")
  private val GoldenConfig = SzpSimpleIntGolden.Config(
    SampleBits, BlockSize, ErrNumer, ErrDenom)

  private final case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartElement: Long = 0L
  )

  private final case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )

  private final case class Encoded(
      workload: Workload,
      bytes: Vector[Int],
      reconstructed: Vector[BigInt],
      maxAbsError: BigInt,
      measurement: Measurement
  )

  private def mixedBlockValues: Vector[BigInt] = {
    Vector.tabulate(SampleCount) { index =>
      val block = index / BlockSize
      val lane = index % BlockSize
      (block & 3) match {
        case 0 => BigInt(900000 + block)
        case 1 => BigInt(1000000 + block * 4096 + lane * 3)
        case 2 => BigInt(1200000000L + block * 65536L + lane * 4096L)
        case _ => if ((lane & 1) == 0) BigInt(250000000L)
                  else BigInt(3000000000L)
      }
    }
  }

  private def syntheticWorkloads: Seq[Workload] = Seq(
    Workload(
      s"constant_$SizeSuffix",
      900,
      Vector.fill(SampleCount)(BigInt(1000000))
    ),
    Workload(
      s"smooth_delta_$SizeSuffix",
      901,
      Vector.tabulate(SampleCount)(index => BigInt(1000000 + index * 3))
    ),
    Workload(
      s"mixed_block_width_$SizeSuffix",
      902,
      mixedBlockValues
    ),
    Workload(
      s"alternating_31bit_delta_$SizeSuffix",
      903,
      Vector.tabulate(SampleCount) { index =>
        if ((index & 1) == 0) BigInt(0) else BigInt(3000000000L)
      }
    )
  )
  /** Load only requested native frames; the final partial frame is preserved. */
  private def datasetWorkloads: Option[Seq[Workload]] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("SZP_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(4096)
    require(chunkValues >= 2 && chunkValues <= 4096,
      "SZp dataset chunks must contain 2..4096 samples")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("SZP_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "SZP_DATASET_CHUNK_INDICES is required with SZP_DATASET_PATH")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      path, chunkValues, indices).map { chunk =>
      Workload(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        1000 + chunk.index,
        chunk.values,
        datasetChunkIndex = chunk.index,
        datasetChunkCount = chunk.chunkCount,
        sourceStartElement = chunk.startElement
      )
    }
  }

  private def pokeCompressorConfig(
      dut: SzpSimpleIntCompressor,
      workload: Workload
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(workload.frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(workload.values.size.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(workload.values.size.U)
    dut.io.cfg.bits.frame.elementBits.poke(SampleBits.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(BlockSize.U)
    dut.io.cfg.bits.errNumer.poke(ErrNumer.U)
    dut.io.cfg.bits.errDenom.poke(ErrDenom.U)
  }

  private def initializeCompressor(dut: SzpSimpleIntCompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: SzpSimpleIntCompressor,
      workload: Workload
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCompressorConfig(dut, workload)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: SzpSimpleIntCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val expected = SzpSimpleIntGolden.compress(
      workload.values, GoldenConfig).toVector
    val reconstructed = workload.values.map(value =>
      SzpSimpleIntGolden.reconstruct(
        SzpSimpleIntGolden.quantize(value, GoldenConfig), GoldenConfig))
    val maxAbsError = workload.values.zip(reconstructed)
      .map { case (source, result) => (source - result).abs }.max
    assert(maxAbsError * ErrDenom <= ErrNumer,
      s"${workload.label}: exact-rational error $maxAbsError exceeds " +
        s"the configured $ErrNumer/$ErrDenom bound")
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < CycleLimit) {
      val transferCycle = elapsed + 1
      val offer = sent < workload.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(workload.values(sent).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == workload.values.size - 1).B)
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
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.bits.blockCount.expect(
          ((workload.values.size - 1 + BlockSize - 1) / BlockSize).U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      s"${workload.label}: compressor timed out after $elapsed cycles; " +
        s"accepted=$sent bytes=${observed.size}")
    assert(sent == workload.values.size)
    assert(observed.toVector == expected,
      s"${workload.label}: compressed bytes differ from the golden model")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Encoded(
      workload,
      observed.toVector,
      reconstructed,
      maxAbsError,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      )
    )
  }

  private def initializeDecompressor(dut: SzpSimpleIntDecompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: SzpSimpleIntDecompressor,
      encoded: Encoded
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(encoded.workload.frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(encoded.bytes.size.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(encoded.workload.values.size.U)
    dut.io.cfg.bits.elementBits.poke(SampleBits.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def decode(
      dut: SzpSimpleIntDecompressor,
      encoded: Encoded
  ): Measurement = {
    configureDecompressor(dut, encoded)
    val beats = encoded.bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < CycleLimit) {
      val transferCycle = elapsed + 1
      val offer = sent < beats.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) =>
            value | (BigInt(byte) << (8 * lane))
        }
        dut.io.in.bits.data.poke(packed.U)
        dut.io.in.bits.nBytes.poke(beat.size.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == beats.size - 1).B)
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.out.valid.peek().litToBoolean) {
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
        dut.io.result.bits.blockCount.expect(
          ((encoded.workload.values.size - 1 + BlockSize - 1) / BlockSize).U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      s"${encoded.workload.label}: inverse timed out after $elapsed cycles; " +
        s"accepted_beats=$sent outputs=${observed.size}")
    assert(sent == beats.size)
    assert(observed.toVector == encoded.reconstructed,
      s"${encoded.workload.label}: inverse differs from exact reconstruction")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1
    )
  }

  it should "measure selected synthetic or dataset workloads through both tops" in {
    assume(
      sys.env.get("RUN_SZP_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_szp_cycle_characterization.py"
    )

    val availableWorkloads = datasetWorkloads.getOrElse(syntheticWorkloads)
    val workloadLimit = sys.env.get("SZP_CYCLE_WORKLOAD_LIMIT")
      .map(_.toInt).getOrElse(availableWorkloads.size)
    val selectedWorkloads = availableWorkloads.take(workloadLimit)
    val encoded = ArrayBuffer.empty[Encoded]
    test(new SzpSimpleIntCompressor(
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      outBytes = BusBytes,
      useSequentialMagnitudePacker = true,
      useIterativeRationalQuantizer = true,
      useSequentialBitWidthDetector = true,
      rationalDividerQuotientBitsPerCycle = DividerQuotientBitsPerCycle
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      selectedWorkloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(new SzpSimpleIntDecompressor(
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      inBytes = BusBytes,
      useIterativeRationalDequantizer = true,
      useShiftReservoirMagnitudeUnpacker = true,
      useShiftSignMagnitudeExpander = true,
      useSequentialSignUnpacker = true,
      rationalDividerQuotientBitsPerCycle = DividerQuotientBitsPerCycle
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => inverse += decode(dut, frame))
    }

    encoded.zip(inverse).foreach { case (result, decoded) =>
      val forward = result.measurement
      println(
        "SZP_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|sample_bits=$SampleBits" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex >= 0 && result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|compressed_bytes=${result.bytes.size}" +
          s"|block_count=${(result.workload.values.size - 1 + BlockSize - 1) / BlockSize}" +
          s"|max_abs_error=${result.maxAbsError}" +
          s"|config_to_first_output_cycles=${forward.configToFirstOutputCycles}" +
          s"|config_to_result_cycles=${forward.configToResultCycles}" +
          s"|input_span_cycles=${forward.inputSpanCycles}" +
          s"|output_span_cycles=${forward.outputSpanCycles}" +
          s"|inverse_config_to_first_output_cycles=${decoded.configToFirstOutputCycles}" +
          s"|inverse_config_to_result_cycles=${decoded.configToResultCycles}" +
          s"|inverse_input_span_cycles=${decoded.inputSpanCycles}" +
          s"|inverse_output_span_cycles=${decoded.outputSpanCycles}"
      )
    }
  }
}
