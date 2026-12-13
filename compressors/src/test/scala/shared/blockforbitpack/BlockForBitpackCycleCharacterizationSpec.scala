/*
 * ReMoZ | shared / blockforbitpack | BlockForBitpackCycleCharacterizationSpec
 *
 * - Match every independent Python BFP1 stream.
 * - Reconstruct every Python BFP1 stream exactly.
 */

package modularhwcomp.pipelines.blockforbitpack

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import modularhwcomp.testutil.ProtocolTestUtils.{
  pokeByteBeat,
  pokeCommand,
  pokeSampleBeat
}
import modularhwcomp.testutil.RepresentativeFrameData
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.file.{Files, Path, Paths}
import scala.collection.mutable.ArrayBuffer

/**
  * Gated no-stall cycle and Python-oracle interoperability evidence for BFP1.
  *
  * The external runner generates one exact stream with the independent Python
  * ablation oracle for every requested UInt16 chunk. Both hardware directions
  * must match those bytes/samples before their cycle spans are reported.
  */
class BlockForBitpackCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the selected BFP1 compressor and inverse"

  private val MaxValues = 4096
  private val SampleBits = 16
  private val BlockSize = 64
  private val BusBytes = 4

  private case class Workload(
      label: String,
      frameId: Int,
      values: Vector[BigInt],
      expectedBytes: Vector[Int],
      chunkIndex: Int,
      chunkCount: Int,
      sourceStartElement: Long
  )

  private def enabled: Boolean =
    sys.env.get("RUN_BLOCKFORBITPACK_CYCLE_CHARACTERIZATION").contains("1")

  private lazy val workloads: Seq[Workload] = {
    val dataset = sys.env.getOrElse(
      "BLOCKFORBITPACK_DATASET_PATH",
      throw new IllegalArgumentException(
        "BLOCKFORBITPACK_DATASET_PATH is required"))
    val oracleDir = Paths.get(sys.env.getOrElse(
      "BLOCKFORBITPACK_ORACLE_DIR",
      throw new IllegalArgumentException(
        "BLOCKFORBITPACK_ORACLE_DIR is required")))
    val chunkValues = sys.env.get("BLOCKFORBITPACK_DATASET_CHUNK_VALUES")
      .map(_.toInt).getOrElse(MaxValues)
    val indices = RepresentativeFrameData.parseChunkIndices(
      sys.env.getOrElse(
        "BLOCKFORBITPACK_DATASET_CHUNK_INDICES",
        throw new IllegalArgumentException(
          "BLOCKFORBITPACK_DATASET_CHUNK_INDICES is required")))

    RepresentativeFrameData.loadLittleEndianUInt16Chunks(
      dataset, chunkValues, indices).map { chunk =>
      val oraclePath: Path =
        oracleDir.resolve(f"chunk_${chunk.index}%06d.bfp")
      require(Files.isRegularFile(oraclePath),
        s"missing BFP1 oracle stream: $oraclePath")
      Workload(
        s"dataset_chunk_${chunk.index}_of_${chunk.chunkCount}",
        14000 + chunk.index,
        chunk.values,
        Files.readAllBytes(oraclePath).iterator.map(_ & 0xff).toVector,
        chunk.index,
        chunk.chunkCount,
        chunk.startElement
      )
    }
  }

  private def packBeat(bytes: Seq[Int]): BigInt =
    bytes.zipWithIndex.foldLeft(BigInt(0)) {
      case (value, (byte, lane)) =>
        value | (BigInt(byte & 0xff) << (8 * lane))
    }

  it should "match every independent Python BFP1 stream" in {
    if (!enabled) cancel("set RUN_BLOCKFORBITPACK_CYCLE_CHARACTERIZATION=1")
    test(new BlockForBitpackCompressor(
      SampleBits,
      MaxValues,
      BlockSize,
      BusBytes,
      useExplicitBlockRam = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)

      workloads.foreach { workload =>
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

        val observed = ArrayBuffer.empty[Int]
        var sent = 0
        var elapsed = 0
        var firstInput = -1
        var lastInput = -1
        var firstOutput = -1
        var lastOutput = -1
        var resultCycle = -1
        val timeout = 2000000

        while (resultCycle < 0 && elapsed < timeout) {
          val cycle = elapsed + 1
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
          val inputFire =
            offer && dut.io.in.ready.peek().litToBoolean
          if (inputFire) {
            if (firstInput < 0) firstInput = cycle
            lastInput = cycle
          }
          if (dut.io.out.valid.peek().litToBoolean) {
            val count = dut.io.out.bits.nBytes.peek().litValue.toInt
            val data = dut.io.out.bits.data.peek().litValue
            if (firstOutput < 0) firstOutput = cycle
            lastOutput = cycle
            for (lane <- 0 until count)
              observed += ((data >> (8 * lane)) & 0xff).toInt
          }
          if (dut.io.result.valid.peek().litToBoolean) {
            dut.io.result.bits.status.expect(StreamStatus.Success)
            dut.io.result.bits.inputItems.expect(workload.values.size.U)
            dut.io.result.bits.outputBytes(0).expect(
              workload.expectedBytes.size.U)
            resultCycle = cycle
          }
          dut.clock.step()
          if (inputFire) sent += 1
          elapsed += 1
        }
        dut.io.in.valid.poke(false.B)

        assert(resultCycle > 0, s"${workload.label}: compressor timeout")
        assert(observed.toVector == workload.expectedBytes,
          s"${workload.label}: hardware bytes differ from Python BFP1")
        val blockCount =
          (workload.values.size + BlockSize - 1) / BlockSize
        println(
          "BLOCKFORBITPACK_FORWARD|" +
            s"name=${workload.label}|" +
            s"chunk_index=${workload.chunkIndex}|" +
            s"chunk_count=${workload.chunkCount}|" +
            s"source_start_element=${workload.sourceStartElement}|" +
            s"sample_count=${workload.values.size}|" +
            s"compressed_bytes=${observed.size}|" +
            s"block_count=$blockCount|" +
            s"config_to_first_output_cycles=$firstOutput|" +
            s"config_to_result_cycles=$resultCycle|" +
            s"input_span_cycles=${lastInput - firstInput + 1}|" +
            s"output_span_cycles=${lastOutput - firstOutput + 1}"
        )
      }
    }
  }

  it should "reconstruct every Python BFP1 stream exactly" in {
    if (!enabled) cancel("set RUN_BLOCKFORBITPACK_CYCLE_CHARACTERIZATION=1")
    test(new BlockForBitpackDecompressor(
      SampleBits,
      MaxValues,
      BlockSize,
      BusBytes
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)

      workloads.foreach { workload =>
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        pokeCommand(
          dut.io.cfg.bits,
          workload.frameId,
          workload.expectedBytes.size,
          workload.values.size,
          elementBits = SampleBits,
          signed = false
        )
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val beats = workload.expectedBytes.grouped(BusBytes).toVector
        val observed = ArrayBuffer.empty[BigInt]
        var sent = 0
        var elapsed = 0
        var firstInput = -1
        var lastInput = -1
        var firstOutput = -1
        var lastOutput = -1
        var resultCycle = -1
        val timeout = 2000000

        while (resultCycle < 0 && elapsed < timeout) {
          val cycle = elapsed + 1
          val offer = sent < beats.size
          dut.io.in.valid.poke(offer.B)
          if (offer) {
            val beat = beats(sent)
            pokeByteBeat(
              dut.io.in.bits,
              packBeat(beat),
              beat.size,
              start = sent == 0,
              end = sent == beats.size - 1
            )
          }
          val inputFire =
            offer && dut.io.in.ready.peek().litToBoolean
          if (inputFire) {
            if (firstInput < 0) firstInput = cycle
            lastInput = cycle
          }
          if (dut.io.out.valid.peek().litToBoolean) {
            if (firstOutput < 0) firstOutput = cycle
            lastOutput = cycle
            observed += dut.io.out.bits.samples(0).peek().litValue
          }
          if (dut.io.result.valid.peek().litToBoolean) {
            dut.io.result.bits.status.expect(StreamStatus.Success)
            dut.io.result.bits.inputItems.expect(
              workload.expectedBytes.size.U)
            dut.io.result.bits.outputItems(0).expect(
              workload.values.size.U)
            resultCycle = cycle
          }
          dut.clock.step()
          if (inputFire) sent += 1
          elapsed += 1
        }
        dut.io.in.valid.poke(false.B)

        assert(resultCycle > 0, s"${workload.label}: inverse timeout")
        assert(observed.toVector == workload.values,
          s"${workload.label}: BFP1 inverse differs from source")
        println(
          "BLOCKFORBITPACK_INVERSE|" +
            s"name=${workload.label}|" +
            s"chunk_index=${workload.chunkIndex}|" +
            s"sample_count=${workload.values.size}|" +
            s"compressed_bytes=${workload.expectedBytes.size}|" +
            s"config_to_first_output_cycles=$firstOutput|" +
            s"config_to_result_cycles=$resultCycle|" +
            s"input_span_cycles=${lastInput - firstInput + 1}|" +
            s"output_span_cycles=${lastOutput - firstOutput + 1}"
        )
      }
    }
  }
}

