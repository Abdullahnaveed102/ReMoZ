/*
 * ReMoZ | szx | SzxCycleCharacterizationSpec
 *
 * - Measure representative frames through both selected tops.
 */

package modularhwcomp.pipelines.szx

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat,
  pokeSzxConfig
}
import modularhwcomp.testutil.SzxSimpleIntGolden
import modularhwcomp.testutil.RepresentativeFrameData
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Gated, unstalled frame-cycle measurements for the selected SZx tops.
  *
  * Compression and decompression run separately so each command-to-result
  * latency belongs to one selected top. The byte stream is checked against the
  * independent local format model before it is passed to the hardware inverse;
  * decoded values must then match that model and the configured error bound.
  */
class SzxCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected SZx compressor and decompressor"

  private val DatasetPath = sys.env.get("SZX_DATASET_PATH")
  private val SampleBits = sys.env.get("SZX_CYCLE_SAMPLE_BITS")
    .map(_.toInt).getOrElse(32)
  private val MaxBlockSize = 64
  private val BusBytes = 4

  require(Set(8, 16, 32).contains(SampleBits),
    "SZX_CYCLE_SAMPLE_BITS must be 8, 16, or 32")
  DatasetPath.foreach(_ => require(SampleBits == 16,
    "the representative frame contract is little-endian uint16"))

  private case class Frame(
      label: String,
      frameId: Int,
      values: Seq[BigInt],
      blockSize: Int,
      quantStep: BigInt,
      datasetChunkIndex: Int = -1,
      datasetChunkCount: Int = 0,
      sourceStartElement: Long = 0L
  )

  private def datasetFrames: Option[Seq[Frame]] = DatasetPath.map { path =>
    val chunkValues = sys.env.get("SZX_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(4096)
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse("SZX_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "SZX_DATASET_CHUNK_INDICES is required with SZX_DATASET_PATH")))
    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      path, chunkValues, indices).map { chunk =>
      Frame(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        1000 + chunk.index,
        chunk.values,
        blockSize = MaxBlockSize,
        quantStep = 1,
        datasetChunkIndex = chunk.index,
        datasetChunkCount = chunk.chunkCount,
        sourceStartElement = chunk.startElement
      )
    }
  }

  private case class Measurement(
      configToFirstOutputCycles: Int,
      configToResultCycles: Int,
      inputSpanCycles: Int,
      outputSpanCycles: Int
  )

  private case class Encoded(
      frame: Frame,
      bytes: Seq[Int],
      measurement: Measurement
  )

  private def initializeCompressor(dut: SzxSimpleIntCompressor): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def encode(
      dut: SzxSimpleIntCompressor,
      frame: Frame
  ): Encoded = {
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeSzxConfig(
      dut.io.cfg.bits,
      frame.frameId,
      frame.values.size,
      SampleBits,
      frame.blockSize,
      frame.quantStep
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val expected = SzxSimpleIntGolden.compress(
      frame.values,
      SampleBits,
      frame.blockSize,
      frame.quantStep
    )
    val observed = ArrayBuffer.empty[Int]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < 100000) {
      val transferCycle = elapsed + 1
      val offer = sent < frame.values.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        pokeSampleBeat(
          dut.io.in.bits,
          frame.values(sent),
          start = sent == 0,
          end = sent == frame.values.size - 1
        )
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (inputFire) {
        if (firstInputCycle < 0) firstInputCycle = transferCycle
        lastInputCycle = transferCycle
      }

      if (dut.io.out.valid.peek().litToBoolean) {
        val count = dut.io.out.bits.nBytes.peek().litValue.toInt
        assert(count >= 1 && count <= BusBytes)
        if (firstOutputCycle < 0) firstOutputCycle = transferCycle
        lastOutputCycle = transferCycle
        val data = dut.io.out.bits.data.peek().litValue
        for (lane <- 0 until count) {
          observed += ((data >> (8 * lane)) & 0xff).toInt
        }
        markers += ((
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(frame.values.size.U)
        dut.io.result.bits.outputItems(0).expect(expected.size.U)
        dut.io.result.bits.outputBytes(0).expect(expected.size.U)
        dut.io.result.bits.blockCount.expect(
          ((frame.values.size + frame.blockSize - 1) / frame.blockSize).U
        )
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${frame.label}: compressor timed out")
    assert(sent == frame.values.size)
    assert(observed.toSeq == expected, s"${frame.label}: byte mismatch")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(markers.head._1 && markers.tail.forall(!_._1))
    assert(markers.last._2 && markers.dropRight(1).forall(!_._2))

    Encoded(
      frame,
      observed.toSeq,
      Measurement(
        firstOutputCycle,
        resultCycle,
        lastInputCycle - firstInputCycle + 1,
        lastOutputCycle - firstOutputCycle + 1
      )
    )
  }

  private def initializeDecompressor(
      dut: SzxSimpleIntDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
  }

  private def decode(
      dut: SzxSimpleIntDecompressor,
      encoded: Encoded
  ): Measurement = {
    val frame = encoded.frame
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    pokeCommand(
      dut.io.cfg.bits,
      frame.frameId,
      encoded.bytes.size,
      frame.values.size,
      elementBits = SampleBits,
      signed = false
    )
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val beats = encoded.bytes.grouped(BusBytes).toSeq
    val expected = SzxSimpleIntGolden.reconstruct(
      frame.values,
      SampleBits,
      frame.blockSize,
      frame.quantStep
    )
    val observed = ArrayBuffer.empty[BigInt]
    val markers = ArrayBuffer.empty[(Boolean, Boolean)]
    var sent = 0
    var elapsed = 0
    var firstInputCycle = -1
    var lastInputCycle = -1
    var firstOutputCycle = -1
    var lastOutputCycle = -1
    var resultCycle = -1

    while (resultCycle < 0 && elapsed < 100000) {
      val transferCycle = elapsed + 1
      val offer = sent < beats.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        val beat = beats(sent)
        val packed = beat.zipWithIndex.foldLeft(BigInt(0)) {
          case (value, (byte, lane)) => value | (BigInt(byte) << (8 * lane))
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
        markers += ((
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean
        ))
      }

      if (dut.io.result.valid.peek().litToBoolean) {
        dut.io.result.bits.frameId.expect(frame.frameId.U)
        dut.io.result.bits.status.expect(StreamStatus.Success)
        dut.io.result.bits.inputItems.expect(encoded.bytes.size.U)
        dut.io.result.bits.outputItems(0).expect(frame.values.size.U)
        dut.io.result.bits.blockCount.expect(
          ((frame.values.size + frame.blockSize - 1) / frame.blockSize).U
        )
        resultCycle = transferCycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      elapsed += 1
    }

    dut.io.in.valid.poke(false.B)
    assert(resultCycle > 0, s"${frame.label}: decompressor timed out")
    assert(sent == beats.size)
    assert(observed.toSeq == expected, s"${frame.label}: inverse mismatch")
    assert(firstInputCycle > 0 && lastInputCycle >= firstInputCycle)
    assert(firstOutputCycle > 0 && lastOutputCycle >= firstOutputCycle)
    assert(markers.head._1 && markers.tail.forall(!_._1))
    assert(markers.last._2 && markers.dropRight(1).forall(!_._2))
    frame.values.zip(observed).zipWithIndex.foreach {
      case ((source, reconstructed), index) =>
        val error = (source - reconstructed).abs
        assert(
          error <= frame.quantStep / 2,
          s"${frame.label}: sample $index error $error exceeds bound " +
            s"${frame.quantStep / 2}"
        )
    }

    Measurement(
      firstOutputCycle,
      resultCycle,
      lastInputCycle - firstInputCycle + 1,
      lastOutputCycle - firstOutputCycle + 1
    )
  }

  it should "measure representative frames through both selected tops" in {
    assume(
      sys.env.get("RUN_SZX_CYCLE_CHARACTERIZATION").contains("1"),
      "run through scripts/run_szx_cycle_characterization.py"
    )

    val unsignedMax = (BigInt(1) << SampleBits) - 1
    val syntheticFrames = Seq(
      Frame("constant_8", 600, Seq.fill(8)(BigInt(17)), 8, 1),
      Frame(
        "smooth_32",
        601,
        Seq.tabulate(32)(index => BigInt(index * 4)),
        8,
        1
      ),
      Frame(
        "mixed_lossy_32",
        602,
        Seq.tabulate(32)(index =>
          if (index % 7 == 0) BigInt(100000 + index * 19)
          else BigInt(index * index + 3)),
        16,
        7
      ),
      Frame(
        "alternating_full_range_64",
        603,
        Seq.tabulate(64)(index =>
          if (index % 2 == 0) unsignedMax else BigInt(index)),
        64,
        1
      )
    )
    val frames = datasetFrames.getOrElse(syntheticFrames)

    val encoded = ArrayBuffer.empty[Encoded]
    test(new SzxSimpleIntCompressor(
      SampleBits,
      MaxBlockSize,
      BusBytes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeCompressor(dut)
      frames.foreach(frame => encoded += encode(dut, frame))
    }

    val inverseMeasurements = ArrayBuffer.empty[Measurement]
    test(new SzxSimpleIntDecompressor(
      SampleBits,
      MaxBlockSize,
      BusBytes
    )).withAnnotations(Seq(
      VerilatorBackendAnnotation,
      VerilatorFlags(Seq("--output-split", "0"))
    )) { dut =>
      initializeDecompressor(dut)
      encoded.foreach(frame => inverseMeasurements += decode(dut, frame))
    }

    assert(encoded.size == frames.size)
    assert(inverseMeasurements.size == frames.size)
    encoded.zip(inverseMeasurements).foreach {
      case (result, inverse) =>
        val frame = result.frame
        val forward = result.measurement
        val blocks = (frame.values.size + frame.blockSize - 1) / frame.blockSize
        println(
          "SZX_CYCLE_RESULT" +
            s"|name=${frame.label}" +
            s"|sample_count=${frame.values.size}" +
            s"|block_size=${frame.blockSize}" +
            s"|sample_bits=$SampleBits" +
            s"|dataset_chunk_index=${frame.datasetChunkIndex}" +
            s"|dataset_chunk_count=${frame.datasetChunkCount}" +
            s"|source_start_element=${frame.sourceStartElement}" +
            s"|is_final_chunk=${frame.datasetChunkIndex >= 0 && frame.datasetChunkIndex == frame.datasetChunkCount - 1}" +
            s"|quant_step=${frame.quantStep}" +
            s"|compressed_bytes=${result.bytes.size}" +
            s"|block_count=$blocks" +
            s"|config_to_first_output_cycles=${forward.configToFirstOutputCycles}" +
            s"|config_to_result_cycles=${forward.configToResultCycles}" +
            s"|input_span_cycles=${forward.inputSpanCycles}" +
            s"|output_span_cycles=${forward.outputSpanCycles}" +
            s"|inverse_config_to_first_output_cycles=${inverse.configToFirstOutputCycles}" +
            s"|inverse_config_to_result_cycles=${inverse.configToResultCycles}" +
            s"|inverse_input_span_cycles=${inverse.inputSpanCycles}" +
            s"|inverse_output_span_cycles=${inverse.outputSpanCycles}"
        )
    }
  }
}
