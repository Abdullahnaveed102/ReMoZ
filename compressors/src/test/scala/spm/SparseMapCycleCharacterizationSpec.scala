/*
 * ReMoZ | spm | SparseMapCycleCharacterizationSpec
 *
 * - Measure exact zero-density and representative-frame workloads.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{SparseMapCodecConfig, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import modularhwcomp.testutil.{RepresentativeFrameData, SparseMapGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Gated cycle/rate evidence for the selected SparseMap production pair.
  *
  * Inputs are continuously offered and outputs are never stalled.  Each
  * compressed frame must match the independent SPM1 byte model before those
  * bytes are presented to the separately instantiated hardware inverse.  The
  * optional dataset mode reads only explicitly selected 4,096-value chunks,
  * allowing a complete large frame to be evaluated in bounded JVM batches.
  */
class SparseMapCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected SparseMap compressor and decompressor"

  private val DatasetPath = sys.env.get("SPARSEMAP_DATASET_PATH")
  private val MaxValues = 4096
  private val SampleBits = 16
  private val BlockSize = 64
  private val BusBytes = 4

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
      measurement: Measurement
  )

  private def nonzero(index: Int): BigInt = {
    val candidate = (index * 257 + 1) & 0xffff
    BigInt(if (candidate == 0) 1 else candidate)
  }

  private def densityWorkload(
      label: String,
      frameId: Int,
      isZero: Int => Boolean
  ): Workload = Workload(
    label,
    frameId,
    Vector.tabulate(MaxValues) { index =>
      if (isZero(index)) BigInt(0) else nonzero(index)
    }
  )

  private def syntheticWorkloads: Seq[Workload] = Seq(
    densityWorkload("zero_fraction_1_00", 900, _ => true),
    densityWorkload("zero_fraction_0_75", 901, index => (index & 3) != 0),
    densityWorkload("zero_fraction_0_50", 902, index => (index & 1) == 0),
    densityWorkload("zero_fraction_0_25", 903, index => (index & 3) == 0),
    densityWorkload("zero_fraction_0_00", 904, _ => false)
  )

  private def workloads: Seq[Workload] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("SPARSEMAP_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues <= MaxValues,
      s"dataset chunks must contain at most $MaxValues values")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("SPARSEMAP_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "SPARSEMAP_DATASET_CHUNK_INDICES is required with " +
            "SPARSEMAP_DATASET_PATH")))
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
  }.getOrElse(syntheticWorkloads)

  private def initializeCompressor(
      dut: SparseMapSimpleIntCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: SparseMapSimpleIntCompressor,
      workload: Workload
  ): Unit = {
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
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: SparseMapSimpleIntCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val expected = SparseMapGolden.compress(
      workload.values, SampleBits, BlockSize).toVector
    val observed = ArrayBuffer.empty[Int]
    val blockCount = (workload.values.size + BlockSize - 1) / BlockSize
    val timeout = workload.values.size * 12 + expected.size * 4 + 5000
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
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.bits.blockCount.expect(blockCount.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${workload.label}: compressor timed out")
    assert(sent == workload.values.size)
    assert(observed.toVector == expected,
      s"${workload.label}: compressed bytes differ from SparseMapGolden")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Encoded(
      workload,
      observed.toVector,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      )
    )
  }

  private def initializeDecompressor(
      dut: SparseMapSimpleIntDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: SparseMapSimpleIntDecompressor,
      encoded: Encoded
  ): Unit = {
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
  }

  private def decode(
      dut: SparseMapSimpleIntDecompressor,
      encoded: Encoded
  ): Measurement = {
    configureDecompressor(dut, encoded)
    val beats = encoded.bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    val blockCount = (encoded.workload.values.size + BlockSize - 1) / BlockSize
    val timeout = encoded.workload.values.size * 12 + encoded.bytes.size * 4 + 5000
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
    assert(resultCycle > 0, s"${encoded.workload.label}: inverse timed out")
    assert(sent == beats.size)
    assert(observed.toVector == encoded.workload.values,
      s"${encoded.workload.label}: inverse values differ")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1
    )
  }

  it should "measure exact zero-density and representative-frame workloads" in {
    assume(
      sys.env.get("RUN_SPARSEMAP_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_sparsemap_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(new SparseMapSimpleIntCompressor(
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      outBytes = BusBytes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(new SparseMapSimpleIntDecompressor(
      sampleBits = SampleBits,
      maxBlockSize = BlockSize,
      inBytes = BusBytes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => inverse += decode(dut, frame))
    }

    encoded.zip(inverse).foreach { case (result, decoded) =>
      val forward = result.measurement
      val zeroCount = result.workload.values.count(_ == 0)
      println(
        "SPARSEMAP_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|zero_count=$zeroCount" +
          s"|compressed_bytes=${result.bytes.size}" +
          s"|sample_bits=$SampleBits" +
          s"|block_size=$BlockSize" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex >= 0 && result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|block_count=${(result.workload.values.size + BlockSize - 1) / BlockSize}" +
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
