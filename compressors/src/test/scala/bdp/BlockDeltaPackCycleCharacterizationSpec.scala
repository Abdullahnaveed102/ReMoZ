/*
 * ReMoZ | bdp | BlockDeltaPackCycleCharacterizationSpec
 *
 * - Measure exact delta regimes and representative-frame chunks.
 */

package modularhwcomp.pipelines.blockdeltapack

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{BlockDeltaPackCodecConfig, StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeByteBeat, pokeCommand, pokeSampleBeat}
import modularhwcomp.testutil.{BlockDeltaPackGolden, RepresentativeFrameData}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Gated cycle/rate evidence for the selected exact `BDP1` production pair.
  *
  * The compressor is continuously offered input and neither output direction
  * is stalled. Every compressed frame must match the independent byte model
  * before it is supplied to a separately instantiated validating inverse. The
  * dataset mode seeks only requested bounded chunks so a complete large frame
  * can be evaluated across several reproducible JVM batches.
  */
class BlockDeltaPackCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected BlockDeltaPack compressor and decompressor"

  private val DatasetPath = sys.env.get("BLOCKDELTAPACK_DATASET_PATH")
  private val MaxValues = 4096
  private val SampleBits = 16
  private val BlockSize = 64
  private val BusBytes = 4
  private val NMinusOne =
    sys.env.get("BLOCKDELTAPACK_VARIANT").contains("bdn1")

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
    Workload("constant", 1200, Vector.fill(MaxValues)(BigInt(1234))),
    Workload("unit_ramp", 1201,
      Vector.tabulate(MaxValues)(index => BigInt(index & 0xffff))),
    Workload("small_signed_deltas", 1202,
      Vector.tabulate(MaxValues) { index =>
        BigInt((20000 + ((index % 31) - 15) * 3) & 0xffff)
      }),
    Workload("alternating_extrema", 1203,
      Vector.tabulate(MaxValues)(index => if ((index & 1) == 0) BigInt(0) else BigInt(65535))),
    Workload("deterministic_pseudorandom", 1204,
      Vector.tabulate(MaxValues) { index =>
        BigInt(((index.toLong * 1103515245L + 12345L) >>> 8) & 0xffffL)
      })
  )

  private def workloads: Seq[Workload] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("BLOCKDELTAPACK_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    require(chunkValues <= MaxValues,
      s"dataset chunks must contain at most $MaxValues values")
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("BLOCKDELTAPACK_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "BLOCKDELTAPACK_DATASET_CHUNK_INDICES is required with " +
            "BLOCKDELTAPACK_DATASET_PATH")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      path, chunkValues, indices).map { chunk =>
      Workload(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        2000 + chunk.index,
        chunk.values,
        datasetChunkIndex = chunk.index,
        datasetChunkCount = chunk.chunkCount,
        sourceStartElement = chunk.startElement
      )
    }
  }.getOrElse(syntheticWorkloads)

  private def initializeCompressor(dut: BlockDeltaPackCompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureCompressor(
      dut: BlockDeltaPackCompressor,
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
      dut: BlockDeltaPackCompressor,
      workload: Workload
  ): Encoded = {
    configureCompressor(dut, workload)
    val expected = (if (NMinusOne)
      BlockDeltaPackGolden.compressNMinusOne(
        workload.values, SampleBits, BlockSize)
    else BlockDeltaPackGolden.compress(
      workload.values, SampleBits, BlockSize)).toVector
    val observed = ArrayBuffer.empty[Int]
    val blockCount = (workload.values.size + BlockSize - 1) / BlockSize
    val timeout = workload.values.size * 40 + expected.size * 20 + 10000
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
      s"${workload.label}: compressed bytes differ from BlockDeltaPackGolden")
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
      dut: BlockDeltaPackDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def configureDecompressor(
      dut: BlockDeltaPackDecompressor,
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
      dut: BlockDeltaPackDecompressor,
      encoded: Encoded
  ): Measurement = {
    configureDecompressor(dut, encoded)
    val beats = encoded.bytes.grouped(BusBytes).toVector
    val observed = ArrayBuffer.empty[BigInt]
    val blockCount = (encoded.workload.values.size + BlockSize - 1) / BlockSize
    val timeout = encoded.workload.values.size * 40 + encoded.bytes.size * 20 + 10000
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
        dut.io.result.bits.outputItems(0).expect(encoded.workload.values.size.U)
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

  it should "measure exact delta regimes and representative-frame chunks" in {
    assume(
      sys.env.get("RUN_BLOCKDELTAPACK_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_blockdeltapack_cycle_characterization.py"
    )

    val encoded = ArrayBuffer.empty[Encoded]
    test(if (NMinusOne) {
        new BlockDeltaNMinusOneCompressor(
          sampleBits = SampleBits, maxBlockSize = BlockSize, outBytes = BusBytes)
      } else new BlockDeltaPackCompressor(
        sampleBits = SampleBits, maxBlockSize = BlockSize,
        outBytes = BusBytes, useDirectSerializer = true)
    ).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      workloads.foreach(workload => encoded += encode(dut, workload))
    }

    val inverse = ArrayBuffer.empty[Measurement]
    test(if (NMinusOne) {
        new BlockDeltaNMinusOneDecompressor(
          sampleBits = SampleBits, maxBlockSize = BlockSize, inBytes = BusBytes)
      } else new BlockDeltaPackDecompressor(
        sampleBits = SampleBits, maxBlockSize = BlockSize,
        inBytes = BusBytes)
    ).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => inverse += decode(dut, frame))
    }

    encoded.zip(inverse).foreach { case (result, decoded) =>
      val forward = result.measurement
      val adjacent = result.workload.values.sliding(2).toVector
      val equalCount = adjacent.count(pair => pair(0) == pair(1))
      val absoluteDeltaSum = adjacent.map { pair =>
        (pair(1) - pair(0)).abs
      }.sum
      println(
        "BLOCKDELTAPACK_CYCLE_RESULT" +
          s"|name=${result.workload.label}" +
          s"|sample_count=${result.workload.values.size}" +
          s"|adjacent_equal_count=$equalCount" +
          s"|absolute_delta_sum=$absoluteDeltaSum" +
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
