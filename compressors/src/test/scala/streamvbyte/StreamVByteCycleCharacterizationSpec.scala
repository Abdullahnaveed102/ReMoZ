/*
 * ReMoZ | streamvbyte | StreamVByteCycleCharacterizationSpec
 *
 * - Measure full-depth width classes through both selected tops.
 */

package modularhwcomp.pipelines.streamvbyte

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import modularhwcomp.testutil.StreamVByteGolden
import modularhwcomp.testutil.RepresentativeFrameData
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Gated, unstalled complete-frame measurements for production StreamVByte.
  *
  * Every workload contains 4,096 unsigned 32-bit values and isolates one or
  * more encoded byte widths. Compression and decompression run separately so
  * each latency belongs to one selected physical top. Files must match the
  * independent format model exactly before the hardware inverse consumes them.
  */
class StreamVByteCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the production StreamVByte compressor and decompressor"

  private val DatasetPath = sys.env.get("STREAMVBYTE_DATASET_PATH")
  private val SampleBits = sys.env.get("STREAMVBYTE_CYCLE_SAMPLE_BITS")
    .map(_.toInt).getOrElse(32)
  private val MaxValues = 4096
  private val BusBytes = 4

  require(Set(16, 32).contains(SampleBits),
    "STREAMVBYTE_CYCLE_SAMPLE_BITS must be 16 or 32")
  DatasetPath.foreach(_ => require(SampleBits == 16,
    "the representative frame contract is little-endian uint16"))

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

  private def syntheticWorkloads: Seq[Workload] = Seq(
    Workload(
      "all_1byte_4096",
      800,
      Vector.tabulate(MaxValues)(index => BigInt(index & 0xff))
    ),
    Workload(
      "all_2byte_4096",
      801,
      Vector.tabulate(MaxValues)(index => BigInt(0x100 + index))
    ),
    Workload(
      "all_3byte_4096",
      802,
      Vector.tabulate(MaxValues)(index => BigInt(0x10000 + index))
    ),
    Workload(
      "all_4byte_4096",
      803,
      Vector.tabulate(MaxValues)(index => BigInt(0x1000000 + index))
    ),
    Workload(
      "mixed_width_4096",
      804,
      Vector.tabulate(MaxValues) { index =>
        (index & 3) match {
          case 0 => BigInt(index & 0xff)
          case 1 => BigInt(0x100 + index)
          case 2 => BigInt(0x10000 + index)
          case _ => BigInt(0x1000000 + index)
        }
      }
    )
  )

  private def workloads: Seq[Workload] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("STREAMVBYTE_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues <= MaxValues,
      s"dataset chunks must contain at most $MaxValues values")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("STREAMVBYTE_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "STREAMVBYTE_DATASET_CHUNK_INDICES is required with " +
            "STREAMVBYTE_DATASET_PATH")))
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
      dut: StreamVByteSimpleIntCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: StreamVByteSimpleIntCompressor,
      workload: Workload
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      workload.frameId,
      workload.values.size,
      workload.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def pokeGroup(
      dut: StreamVByteSimpleIntCompressor,
      values: Seq[BigInt],
      groupIndex: Int,
      groupCount: Int
  ): Unit = {
    for (lane <- 0 until 4) {
      dut.io.in.bits.samples(lane).poke(
        if (lane < values.size) values(lane).U else 0.U)
    }
    dut.io.in.bits.nSamples.poke(values.size.U)
    dut.io.in.bits.frameStart.poke((groupIndex == 0).B)
    dut.io.in.bits.frameEnd.poke((groupIndex == groupCount - 1).B)
  }

  private def encode(
      dut: StreamVByteSimpleIntCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val groups = workload.values.grouped(4).toVector
    val expected = StreamVByteGolden.file(
      workload.values, SampleBits).toVector
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < 200000) {
      val transferCycle = elapsed + 1
      val offer = sent < groups.size
      dut.io.in.valid.poke(offer.B)
      if (offer)
        pokeGroup(dut, groups(sent), sent, groups.size)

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
        dut.io.result.bits.blockCount.expect(groups.size.U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${workload.label}: compressor timed out")
    assert(sent == groups.size)
    assert(observed.toVector == expected,
      s"${workload.label}: compressed bytes differ from the golden file")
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
      dut: StreamVByteSimpleIntDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: StreamVByteSimpleIntDecompressor,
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
      dut: StreamVByteSimpleIntDecompressor,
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

    while (resultCycle < 0 && elapsed < 200000) {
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
        val count = dut.io.out.bits.nSamples.peek().litValue.toInt
        assert(count >= 1 && count <= 4)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        for (lane <- 0 until count)
          observed += dut.io.out.bits.samples(lane).peek().litValue
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(encoded.workload.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(
          encoded.workload.values.size.U)
        dut.io.result.bits.blockCount.expect(
          ((encoded.workload.values.size + 3) / 4).U)
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0,
      s"${encoded.workload.label}: decompressor timed out")
    assert(sent == beats.size)
    assert(observed.toVector == encoded.workload.values,
      s"${encoded.workload.label}: decompressed values differ")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1
    )
  }

  it should "measure full-depth width classes through both selected tops" in {
    assume(
      sys.env.get("RUN_STREAMVBYTE_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_streamvbyte_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(new StreamVByteSimpleIntCompressor(
      sampleBits = SampleBits,
      maxValuesPerFrame = MaxValues,
      outBytes = BusBytes,
      useSynchronousGroupStorage = true,
      useExplicitBlockRamGroupStorage = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(new StreamVByteSimpleIntDecompressor(
      sampleBits = SampleBits,
      maxValuesPerFrame = MaxValues,
      inBytes = BusBytes,
      useSynchronousKeyStorage = true,
      useExplicitBlockRamKeyStorage = true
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
        "STREAMVBYTE_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|compressed_bytes=${result.bytes.size}" +
          s"|sample_bits=$SampleBits" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex >= 0 && result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|group_count=${(result.workload.values.size + 3) / 4}" +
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
