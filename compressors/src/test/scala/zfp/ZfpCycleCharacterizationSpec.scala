/*
 * ReMoZ | zfp | ZfpCycleCharacterizationSpec
 *
 * - Assemble the fixed local-C file vector independently.
 * - Measure selected synthetic or dataset workloads through both selected tops.
 */

package modularhwcomp.pipelines.zfp

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand}
import modularhwcomp.testutil.{RepresentativeFrameData, ZfpCoefficientGolden, ZfpEmbeddedGolden, ZfpGolden}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Independent whole-file model assembled from the scalar zfp reference loops.
  *
  * The implementation deliberately builds the physical LSB-first stream
  * directly rather than reusing any hardware serializer. This makes exact
  * file comparison sensitive to the header, partial-block padding, coefficient
  * transform, embedded grammar, inter-record alignment, and final 64-bit flush.
  */
private object ZfpCompleteFileGolden {
  private val MagicAndVersion = BigInt("0570667a", 16)
  private val ReversibleMode = BigInt(2176)
  private val Mask32 = (BigInt(1) << 32) - 1

  private def pad(block: Vector[BigInt]): Vector[BigInt] = block.size match {
    case 1 => Vector.fill(4)(block.head)
    case 2 => Vector(block(0), block(1), block(1), block(0))
    case 3 => Vector(block(0), block(1), block(2), block(0))
    case 4 => block
    case _ => throw new IllegalArgumentException("zfp block must contain 1..4 values")
  }

  def file(values: Vector[BigInt]): Vector[Int] = {
    require(values.nonEmpty)
    require(values.forall(value => value >= 0 && value <= Mask32))

    val metadata = BigInt(values.size - 1) << 4
    var stream =
      MagicAndVersion | (metadata << 32) | (ReversibleMode << 84)
    var cursor = 96

    values.grouped(4).foreach { source =>
      val lifted = ZfpGolden.forward(pad(source.toVector))
      val mapped = lifted.map(ZfpCoefficientGolden.map)
      val record = ZfpEmbeddedGolden.encode(mapped)
      val field = (record.payload << 5) | record.precisionCode
      val fieldBits = record.payloadBitCount + 5
      require((field >> fieldBits) == 0)
      stream |= field << cursor
      cursor += fieldBits
    }

    val storedBytes = ((cursor + 63) / 64) * 8
    Vector.tabulate(storedBytes) { index =>
      ((stream >> (8 * index)) & 0xff).toInt
    }
  }
}

/**
  * Gated, unstalled complete-frame measurements for the selected zfp pair.
  *
  * Compression and decompression run as separate physical tops so each cycle
  * count can use its own qualified clock. Every hardware file must first match
  * the independent complete-file model byte for byte, and the validating
  * hardware inverse must then reproduce every signed int32 bit pattern exactly.
  */
class ZfpCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected zfp complete tops"

  private val DatasetPath = sys.env.get("ZFP_DATASET_PATH")
  private val SampleCount = sys.env.get("ZFP_CYCLE_SAMPLE_COUNT")
    .map(_.toInt).getOrElse(4096)
  require(SampleCount >= 1 && SampleCount <= 4096)
  private val CycleLimit = sys.env.get("ZFP_CYCLE_LIMIT")
    .map(_.toInt).getOrElse(1000000)
  require(CycleLimit >= 1000)
  private val BusBytes = 4
  private val Mask32 = (BigInt(1) << 32) - 1
  private val SizeSuffix = SampleCount.toString
  private val UsePlaneParallelDecoder =
    sys.env.get("ZFP_USE_PLANE_PARALLEL_DECODER").contains("1")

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
      measurement: Measurement
  )

  private def u32(value: BigInt): BigInt = value & Mask32

  private def pseudoRandomValues: Vector[BigInt] = {
    var state = BigInt("6d2b79f5", 16)
    Vector.fill(SampleCount) {
      state = (state * BigInt(1664525) + BigInt(1013904223)) & Mask32
      state
    }
  }

  private def mixedValues: Vector[BigInt] = Vector.tabulate(SampleCount) { index =>
    val block = index / 4
    val lane = index & 3
    (block & 3) match {
      case 0 => BigInt(0)
      case 1 => u32(BigInt(-100000 + block))
      case 2 => u32(BigInt(-500000 + block * 17 + lane * 3))
      case _ =>
        Vector(
          BigInt(0),
          BigInt("7fffffff", 16),
          BigInt("80000000", 16),
          BigInt("ffffffff", 16)
        )(lane)
    }
  }

  private def workloads: Seq[Workload] = Seq(
    Workload(
      s"constant_zero_$SizeSuffix",
      1000,
      Vector.fill(SampleCount)(BigInt(0))
    ),
    Workload(
      s"smooth_signed_$SizeSuffix",
      1001,
      Vector.tabulate(SampleCount) { index =>
        u32(BigInt(index * 3) - BigInt(SampleCount * 3 / 2))
      }
    ),
    Workload(
      s"mixed_block_patterns_$SizeSuffix",
      1002,
      mixedValues
    ),
    Workload(
      s"pseudorandom_bitpatterns_$SizeSuffix",
      1003,
      pseudoRandomValues
    )
  )

  /**
    * Read only requested UInt16 chunks and widen each value numerically to the
    * signed-Int32 zfp contract. Values remain 0..65535, so widening is exact;
    * the file format and raw-byte denominator are nevertheless Int32.
    */
  private def datasetWorkloads: Option[Seq[Workload]] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("ZFP_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(4096)
    require(chunkValues >= 1 && chunkValues <= 4096,
      "zfp dataset chunks must contain 1..4096 samples")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("ZFP_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "ZFP_DATASET_CHUNK_INDICES is required with ZFP_DATASET_PATH")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      path, chunkValues, indices).map { chunk =>
      Workload(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        2000 + chunk.index,
        chunk.values,
        datasetChunkIndex = chunk.index,
        datasetChunkCount = chunk.chunkCount,
        sourceStartElement = chunk.startElement)
    }
  }

  private def initializeCompressor(dut: ZfpSimpleIntCompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: ZfpSimpleIntCompressor,
      workload: Workload
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      workload.frameId,
      workload.values.size,
      workload.values.size,
      elementBits = 32,
      signed = true
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def encode(
      dut: ZfpSimpleIntCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val expected = ZfpCompleteFileGolden.file(workload.values)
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
          ((workload.values.size + 3) / 4).U)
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
      s"${workload.label}: compressed file differs from the golden model")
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

  private def initializeDecompressor(dut: ZfpSimpleIntDecompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: ZfpSimpleIntDecompressor,
      encoded: Encoded
  ): Unit = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      encoded.workload.frameId,
      encoded.bytes.size,
      encoded.workload.values.size,
      elementBits = 32,
      signed = true
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)
  }

  private def decode(
      dut: ZfpSimpleIntDecompressor,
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
      s"${encoded.workload.label}: inverse timed out after $elapsed cycles; " +
        s"accepted_beats=$sent outputs=${observed.size}")
    assert(sent == beats.size)
    assert(observed.toVector == encoded.workload.values,
      s"${encoded.workload.label}: inverse differs from source bit patterns")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1
    )
  }

  it should "assemble the fixed local-C file vector independently" in {
    val source =
      Vector(0, 65536, 0, 0, 0, 0, 0).map(BigInt(_))
    val expected = Vector(
      0x7a, 0x66, 0x70, 0x05, 0x60, 0x00, 0x00, 0x00,
      0x00, 0x00, 0x00, 0x88, 0x0f, 0x00, 0x04, 0x2b,
      0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    )
    assert(ZfpCompleteFileGolden.file(source) == expected)
  }

  it should "measure selected synthetic or dataset workloads through both selected tops" in {
    assume(
      sys.env.get("RUN_ZFP_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_zfp_cycle_characterization.py"
    )

    val availableWorkloads = datasetWorkloads.getOrElse(workloads)
    val workloadLimit = sys.env.get("ZFP_CYCLE_WORKLOAD_LIMIT")
      .map(_.toInt).getOrElse(availableWorkloads.size)
    val selectedWorkloads = availableWorkloads.take(workloadLimit)
    val encoded = ArrayBuffer.empty[Encoded]

    test(new ZfpSimpleIntCompressor(
      outBytes = BusBytes,
      useRegisteredLiftBoundary = true
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      selectedWorkloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(new ZfpSimpleIntDecompressor(
      inBytes = BusBytes,
      usePlaneParallelDecoder = UsePlaneParallelDecoder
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
        "ZFP_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|sample_bits=32" +
          s"|dataset_chunk_index=${result.workload.datasetChunkIndex}" +
          s"|dataset_chunk_count=${result.workload.datasetChunkCount}" +
          s"|source_start_element=${result.workload.sourceStartElement}" +
          s"|is_final_chunk=${result.workload.datasetChunkIndex >= 0 && result.workload.datasetChunkIndex == result.workload.datasetChunkCount - 1}" +
          s"|compressed_bytes=${result.bytes.size}" +
          s"|block_count=${(result.workload.values.size + 3) / 4}" +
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
