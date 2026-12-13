/*
 * ReMoZ | sz3 | Sz3TraversalCodecSpec
 *
 * - Round-trip repeated frames through prefetched shared block memory under stalls.
 * - Overlap a second traversal with the first ordered drain.
 */

package modularhwcomp.pipelines.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only composition with independently gateable dense and sparse links.
  *
  * The public output remains stalled until the decoder has committed the whole
  * traversal, so checking it also checks the inverse reorder boundary.
  */
class Sz3TraversalRoundTripHarness(
    val maxSamples: Int = 128,
    val useIterativeQuantizer: Boolean = false,
    val useRegisteredVisitHandoff: Boolean = false,
    val useSynchronousReconstructedBuffer: Boolean = false,
    val usePipelinedReconstructor: Boolean = false,
    val useExplicitBlockRamReconstructedBuffer: Boolean = false,
    val useSharedInverseValueStore: Boolean = false,
    val usePrefetchedSharedInverseValueStore: Boolean = false,
    val useDualBankSharedInverseValueStore: Boolean = false,
    val useRegisteredInverseChildErrorHandoff: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val in = Flipped(Decoupled(
      new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val denseEnable = Input(Bool())
    val rawEnable   = Input(Bool())
    val out = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val compressorResult = Decoupled(new FrameResult(2))
    val decompressorResult = Decoupled(new FrameResult(1))
  })

  val compressor = Module(new Sz3TraversalCompressor(
    maxSamples,
    useIterativeQuantizer = useIterativeQuantizer,
    useRegisteredVisitHandoff = useRegisteredVisitHandoff,
    useSynchronousReconstructedBuffer =
      useSynchronousReconstructedBuffer,
    useExplicitBlockRamReconstructedBuffer =
      useExplicitBlockRamReconstructedBuffer
  ))
  val decompressor = Module(new Sz3TraversalDecompressor(
    maxSamples,
    useSynchronousReconstructedBuffer =
      useSynchronousReconstructedBuffer,
    usePipelinedReconstructor =
      usePipelinedReconstructor,
    useRegisteredVisitHandoff =
      useRegisteredVisitHandoff,
    useExplicitBlockRamReconstructedBuffer =
      useExplicitBlockRamReconstructedBuffer,
    useSharedInverseValueStore =
      useSharedInverseValueStore,
    usePrefetchedSharedInverseValueStore =
      usePrefetchedSharedInverseValueStore,
    useDualBankSharedInverseValueStore =
      useDualBankSharedInverseValueStore,
    useRegisteredChildErrorHandoff =
      useRegisteredInverseChildErrorHandoff
  ))

  compressor.io.cfg.bits := io.cfg.bits
  decompressor.io.cfg.bits := io.cfg.bits
  compressor.io.cfg.valid :=
    io.cfg.valid && decompressor.io.cfg.ready
  decompressor.io.cfg.valid :=
    io.cfg.valid && compressor.io.cfg.ready
  io.cfg.ready :=
    compressor.io.cfg.ready && decompressor.io.cfg.ready

  compressor.io.in <> io.in

  decompressor.io.index.bits := compressor.io.index.bits
  decompressor.io.index.valid :=
    compressor.io.index.valid && io.denseEnable
  compressor.io.index.ready :=
    decompressor.io.index.ready && io.denseEnable

  decompressor.io.unpredictable.bits :=
    compressor.io.unpredictable.bits
  decompressor.io.unpredictable.valid :=
    compressor.io.unpredictable.valid && io.rawEnable
  compressor.io.unpredictable.ready :=
    decompressor.io.unpredictable.ready && io.rawEnable

  io.out <> decompressor.io.out
  io.compressorResult <> compressor.io.result
  io.decompressorResult <> decompressor.io.result
}

/** End-to-end traversal, backpressure, framing-fault, and recovery coverage. */
class Sz3TraversalCodecSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "the bounded SZ3 traversal compressor/decompressor"

  private final case class Visit(
      current: Int,
      first: Int,
      second: Int,
      kind: Int
  )

  private final case class Reference(
      reconstructed: Seq[Int],
      indices: Seq[Int],
      raw: Seq[Int]
  )

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  private def ceilLog2(value: Int): Int =
    if (value <= 1) 0 else 32 - Integer.numberOfLeadingZeros(value - 1)

  /** Independent literal traversal model matching the local interp_id=0 loop. */
  private def visits(sampleCount: Int): Seq[Visit] = {
    val result = ArrayBuffer(Visit(0, 0, 0, 0))
    for (level <- ceilLog2(sampleCount) to 1 by -1) {
      val stride = 1 << (level - 1)
      val blockSpan = 32 * stride
      val blockCount = (sampleCount - 1) / blockSpan + 1
      for (block <- 0 until blockCount) {
        val begin = block * blockSpan
        val end = math.min(begin + blockSpan, sampleCount - 1)
        val points = (end - begin) / stride + 1
        var point = 1
        while (point + 1 < points) {
          val current = begin + point * stride
          result += Visit(current, current - stride, current + stride, 1)
          point += 2
        }
        if (points % 2 == 0) {
          val current = begin + (points - 1) * stride
          if (points < 4) {
            result += Visit(current, current - stride, 0, 2)
          } else {
            result += Visit(
              current, current - 3 * stride, current - stride, 3)
          }
        }
      }
    }
    assert(result.size == sampleCount)
    result.toSeq
  }

  private def quantize(
      original: Int,
      prediction: BigInt,
      errorBound: BigInt
  ): (Int, Int, Option[Int]) = {
    val difference = BigInt(original) - prediction
    val rawIndex = difference.abs / errorBound + 1
    val halfIndex = rawIndex / 2
    val displacement =
      if (difference < 0) -2 * halfIndex * errorBound
      else 2 * halfIndex * errorBound
    val candidate = prediction + displacement
    val predictable =
      rawIndex < 65536 &&
      candidate >= Int.MinValue &&
      candidate <= Int.MaxValue &&
      (candidate - BigInt(original)).abs <= errorBound

    if (predictable) {
      val index =
        if (difference < 0) 32768 - halfIndex.toInt
        else 32768 + halfIndex.toInt
      (index, candidate.toInt, None)
    } else {
      (0, original, Some(original))
    }
  }

  private def reference(samples: Seq[Int], errorBound: Int): Reference = {
    val reconstructed = Array.fill(samples.size)(0)
    val indices = ArrayBuffer.empty[Int]
    val raw = ArrayBuffer.empty[Int]

    visits(samples.size).foreach { visit =>
      val prediction = visit.kind match {
        case 0 => BigInt(0)
        case 1 =>
          (BigInt(reconstructed(visit.first)) +
            BigInt(reconstructed(visit.second))) / 2
        case 2 => BigInt(reconstructed(visit.first))
        case 3 =>
          (-BigInt(reconstructed(visit.first)) +
            3 * BigInt(reconstructed(visit.second))) / 2
      }
      val (index, value, unpredictable) =
        quantize(samples(visit.current), prediction, errorBound)
      indices += index
      unpredictable.foreach(raw += _)
      reconstructed(visit.current) = value
    }

    Reference(reconstructed.toSeq, indices.toSeq, raw.toSeq)
  }

  it should "round-trip repeated frames through prefetched shared block memory under stalls" in {
    test(new Sz3TraversalRoundTripHarness(
      maxSamples = 128,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      val random = new Random(0x533343)
      val frames = Seq(
        (131, 3, Seq(17)),
        (132, 5, Seq.tabulate(9)(index =>
          if (index == 4) 1500000 else index * index * 19 - 73)),
        (133, 7, Seq.tabulate(34)(index =>
          random.nextInt(2000001) - 1000000 + index * 3))
      )

      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.denseEnable.poke(false.B)
      dut.io.rawEnable.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.compressorResult.ready.poke(false.B)
      dut.io.decompressorResult.ready.poke(false.B)
      var initializationCycles = 0
      while (!dut.io.cfg.ready.peek().litToBoolean &&
          initializationCycles < 256) {
        dut.clock.step()
        initializationCycles += 1
      }
      assert(initializationCycles < 256)

      frames.foreach { case (frameId, errorBound, samples) =>
        val expected = reference(samples, errorBound)

        dut.io.cfg.ready.expect(true.B)
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(samples.size.U)
        dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        var sent = 0
        var received = 0
        var sourceHolding = false
        var compressorDone = false
        var decompressorDone = false
        var cycles = 0

        while ((!compressorDone || !decompressorDone ||
            received < samples.size) && cycles < 5000) {
          if (!sourceHolding && sent < samples.size && random.nextBoolean()) {
            sourceHolding = true
          }
          if (sourceHolding) {
            dut.io.in.bits.samples(0).poke(bits(samples(sent)).U)
            dut.io.in.bits.nSamples.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == samples.size - 1).B)
            dut.io.in.valid.poke(true.B)
          } else {
            dut.io.in.valid.poke(false.B)
          }

          dut.io.denseEnable.poke(random.nextBoolean().B)
          dut.io.rawEnable.poke(random.nextBoolean().B)
          dut.io.out.ready.poke(random.nextBoolean().B)
          dut.io.compressorResult.ready.poke(random.nextBoolean().B)
          dut.io.decompressorResult.ready.poke(random.nextBoolean().B)

          val sourceFire =
            dut.io.in.valid.peek().litToBoolean &&
              dut.io.in.ready.peek().litToBoolean
          val outputFire =
            dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean
          val compressorResultFire =
            dut.io.compressorResult.valid.peek().litToBoolean &&
              dut.io.compressorResult.ready.peek().litToBoolean
          val decompressorResultFire =
            dut.io.decompressorResult.valid.peek().litToBoolean &&
              dut.io.decompressorResult.ready.peek().litToBoolean

          if (dut.io.out.valid.peek().litToBoolean) {
            dut.io.out.bits.samples(0).expect(
              bits(expected.reconstructed(received)).U)
            dut.io.out.bits.nSamples.expect(1.U)
            dut.io.out.bits.frameStart.expect((received == 0).B)
            dut.io.out.bits.frameEnd.expect(
              (received == samples.size - 1).B)
          }
          if (dut.io.compressorResult.valid.peek().litToBoolean) {
            dut.io.compressorResult.bits.frameId.expect(frameId.U)
            dut.io.compressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.compressorResult.bits.inputItems.expect(samples.size.U)
            dut.io.compressorResult.bits.outputItems(0).expect(samples.size.U)
            dut.io.compressorResult.bits.outputItems(1).expect(
              expected.raw.size.U)
          }
          if (dut.io.decompressorResult.valid.peek().litToBoolean) {
            dut.io.decompressorResult.bits.frameId.expect(frameId.U)
            dut.io.decompressorResult.bits.status.expect(StreamStatus.Success)
            dut.io.decompressorResult.bits.inputItems.expect(samples.size.U)
            dut.io.decompressorResult.bits.outputItems(0).expect(samples.size.U)
          }

          dut.clock.step()
          if (sourceFire) {
            sent += 1
            sourceHolding = false
          }
          if (outputFire) received += 1
          if (compressorResultFire) compressorDone = true
          if (decompressorResultFire) decompressorDone = true
          cycles += 1
        }

        assert(cycles < 5000)
        assert(sent == samples.size)
        assert(received == samples.size)
        assert(compressorDone)
        assert(decompressorDone)
        dut.io.in.valid.poke(false.B)
        dut.io.compressorResult.ready.poke(true.B)
        dut.io.decompressorResult.ready.poke(true.B)
        dut.clock.step()
        dut.io.cfg.ready.expect(true.B)
      }
    }
  }

  it should "overlap a second traversal with the first ordered drain" in {
    test(new Sz3TraversalDecompressor(
      maxSamples = 128,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useExplicitBlockRamReconstructedBuffer = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredChildErrorHandoff = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      dut.clock.setTimeout(0)
      val frames = Seq(
        (320, 3, Seq.tabulate(8)(index => index * index * 7 - 20)),
        (321, 5, Seq.tabulate(11)(index =>
          if (index % 4 == 0) 900000 + index else index * 31 - 400))
      )
      val expected = frames.map { case (_, errorBound, samples) =>
        reference(samples, errorBound)
      }

      dut.io.cfg.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(true.B)

      def configure(frameId: Int, count: Int, errorBound: Int): Unit = {
        var cycles = 0
        while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 1000) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 1000)
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(count.U)
        dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def send(encoded: Reference): Unit = {
        var dense = 0
        var sparse = 0
        var cycles = 0
        while ((dense < encoded.indices.size ||
            sparse < encoded.raw.size) && cycles < 10000) {
          if (dense < encoded.indices.size) {
            dut.io.index.bits.quantIndex.poke(encoded.indices(dense).U)
            dut.io.index.bits.frameStart.poke((dense == 0).B)
            dut.io.index.bits.frameEnd.poke(
              (dense == encoded.indices.size - 1).B)
            dut.io.index.valid.poke(true.B)
          } else {
            dut.io.index.valid.poke(false.B)
          }
          if (sparse < encoded.raw.size) {
            dut.io.unpredictable.bits.value.poke(
              bits(encoded.raw(sparse)).U)
            dut.io.unpredictable.valid.poke(true.B)
          } else {
            dut.io.unpredictable.valid.poke(false.B)
          }

          val denseFire =
            dut.io.index.valid.peek().litToBoolean &&
              dut.io.index.ready.peek().litToBoolean
          val sparseFire =
            dut.io.unpredictable.valid.peek().litToBoolean &&
              dut.io.unpredictable.ready.peek().litToBoolean
          dut.clock.step()
          if (denseFire) dense += 1
          if (sparseFire) sparse += 1
          cycles += 1
        }
        assert(dense == encoded.indices.size)
        assert(sparse == encoded.raw.size)
        dut.io.index.valid.poke(false.B)
        dut.io.unpredictable.valid.poke(false.B)
      }

      configure(frames.head._1, frames.head._3.size, frames.head._2)
      send(expected.head)

      var cycles = 0
      while (!(dut.io.cfg.ready.peek().litToBoolean &&
          dut.io.out.valid.peek().litToBoolean) && cycles < 2000) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 2000)
      dut.io.out.bits.samples(0).expect(
        bits(expected.head.reconstructed.head).U)
      dut.io.out.bits.frameStart.expect(true.B)

      configure(frames(1)._1, frames(1)._3.size, frames(1)._2)
      send(expected(1))
      dut.io.cfg.ready.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(
        bits(expected.head.reconstructed.head).U)

      var outputFrame = 0
      var outputOrdinal = 0
      var resultIndex = 0
      dut.io.out.ready.poke(true.B)
      cycles = 0
      while ((outputFrame < frames.size || resultIndex < frames.size) &&
          cycles < 5000) {
        val outputFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean) {
          val reconstructed = expected(outputFrame).reconstructed
          dut.io.out.bits.samples(0).expect(
            bits(reconstructed(outputOrdinal)).U)
          dut.io.out.bits.frameStart.expect((outputOrdinal == 0).B)
          dut.io.out.bits.frameEnd.expect(
            (outputOrdinal == reconstructed.size - 1).B)
        }

        val resultFire =
          dut.io.result.valid.peek().litToBoolean &&
            dut.io.result.ready.peek().litToBoolean
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.frameId.expect(frames(resultIndex)._1.U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(
            frames(resultIndex)._3.size.U)
          dut.io.result.bits.outputItems(0).expect(
            frames(resultIndex)._3.size.U)
        }

        dut.clock.step()
        if (outputFire) {
          val last =
            outputOrdinal == expected(outputFrame).reconstructed.size - 1
          if (last) {
            outputFrame += 1
            outputOrdinal = 0
          } else {
            outputOrdinal += 1
          }
        }
        if (resultFire) resultIndex += 1
        cycles += 1
      }

      assert(outputFrame == frames.size)
      assert(resultIndex == frames.size)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "publish an older success before an overlapped frame error" in {
    test(new Sz3TraversalDecompressor(
      maxSamples = 8,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true,
      useSharedInverseValueStore = true,
      usePrefetchedSharedInverseValueStore = true,
      useDualBankSharedInverseValueStore = true,
      useRegisteredChildErrorHandoff = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(false.B)

      def configure(frameId: Int): Unit = {
        var cycles = 0
        while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 500) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 500)
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(1.U)
        dut.io.cfg.bits.absErrorBound.poke(3.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      def sendOne(value: Int, validStart: Boolean): Unit = {
        dut.io.index.bits.quantIndex.poke(0.U)
        dut.io.index.bits.frameStart.poke(validStart.B)
        dut.io.index.bits.frameEnd.poke(true.B)
        dut.io.unpredictable.bits.value.poke(bits(value).U)
        dut.io.index.valid.poke(true.B)
        dut.io.unpredictable.valid.poke(true.B)
        var cycles = 0
        while (!(dut.io.index.ready.peek().litToBoolean &&
            dut.io.unpredictable.ready.peek().litToBoolean) &&
            cycles < 500) {
          dut.clock.step()
          cycles += 1
        }
        assert(cycles < 500)
        dut.clock.step()
        dut.io.index.valid.poke(false.B)
        dut.io.unpredictable.valid.poke(false.B)
      }

      configure(330)
      sendOne(-17, validStart = true)
      var cycles = 0
      while (!(dut.io.cfg.ready.peek().litToBoolean &&
          dut.io.out.valid.peek().litToBoolean) && cycles < 500) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500)

      configure(331)
      sendOne(-99, validStart = false)
      cycles = 0
      while (dut.io.cfg.ready.peek().litToBoolean && cycles < 20) {
        dut.clock.step()
        cycles += 1
      }
      dut.io.cfg.ready.expect(false.B)
      dut.io.result.valid.expect(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.samples(0).expect(bits(-17).U)

      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      var sawOutput = false
      var results = 0
      cycles = 0
      while (results < 2 && cycles < 500) {
        val outputFire =
          dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean
        val resultFire =
          dut.io.result.valid.peek().litToBoolean &&
            dut.io.result.ready.peek().litToBoolean
        if (dut.io.result.valid.peek().litToBoolean) {
          if (results == 0) {
            dut.io.result.bits.frameId.expect(330.U)
            dut.io.result.bits.status.expect(StreamStatus.Success)
          } else {
            dut.io.result.bits.frameId.expect(331.U)
            dut.io.result.bits.status.expect(
              StreamStatus.ProtocolViolation)
          }
        }
        dut.clock.step()
        if (outputFire) sawOutput = true
        if (resultFire) results += 1
        cycles += 1
      }
      assert(sawOutput)
      assert(results == 2)
      dut.io.cfg.ready.expect(true.B)
    }
  }

  it should "return a terminal source-framing error and accept a clean frame" in {
    test(new Sz3TraversalCompressor(
      maxSamples = 8,
      useIterativeQuantizer = true,
      useRegisteredVisitHandoff = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.index.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      dut.io.cfg.bits.frameId.poke(140.U)
      dut.io.cfg.bits.sampleCount.poke(2.U)
      dut.io.cfg.bits.absErrorBound.poke(3.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.samples(0).poke(10.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.result.bits.status.expect(StreamStatus.LengthMismatch)
      dut.io.result.ready.poke(true.B)
      dut.clock.step(2)
      dut.io.result.ready.poke(false.B)

      dut.io.cfg.ready.expect(true.B)
      dut.io.cfg.bits.frameId.poke(141.U)
      dut.io.cfg.bits.sampleCount.poke(1.U)
      dut.io.cfg.bits.absErrorBound.poke(2.U)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      dut.io.in.bits.samples(0).poke(123.U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.in.valid.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) {
        dut.clock.step()
      }
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 500) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 500)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.inputItems.expect(1.U)
      dut.io.result.bits.outputItems(0).expect(1.U)
    }
  }

  it should "reject inverse marker mismatch and reconstruct a later clean frame" in {
    test(new Sz3TraversalDecompressor(
      maxSamples = 8,
      useSynchronousReconstructedBuffer = true,
      usePipelinedReconstructor = true,
      useRegisteredVisitHandoff = true
    )) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(false.B)

      def configure(frameId: Int): Unit = {
        dut.io.cfg.ready.expect(true.B)
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(1.U)
        dut.io.cfg.bits.absErrorBound.poke(3.U)
        dut.io.cfg.valid.poke(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      configure(150)
      dut.io.index.bits.quantIndex.poke(0.U)
      dut.io.index.bits.frameStart.poke(false.B)
      dut.io.index.bits.frameEnd.poke(true.B)
      dut.io.unpredictable.bits.value.poke(bits(-5).U)
      dut.io.index.valid.poke(true.B)
      dut.io.unpredictable.valid.poke(true.B)
      var cycles = 0
      while (!(dut.io.index.ready.peek().litToBoolean &&
          dut.io.unpredictable.ready.peek().litToBoolean) && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.clock.step()
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)

      cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.result.ready.poke(true.B)
      dut.clock.step(2)
      dut.io.result.ready.poke(false.B)

      configure(151)
      dut.io.index.bits.quantIndex.poke(0.U)
      dut.io.index.bits.frameStart.poke(true.B)
      dut.io.index.bits.frameEnd.poke(true.B)
      dut.io.unpredictable.bits.value.poke(bits(-7).U)
      dut.io.index.valid.poke(true.B)
      dut.io.unpredictable.valid.poke(true.B)
      cycles = 0
      while (!(dut.io.index.ready.peek().litToBoolean &&
          dut.io.unpredictable.ready.peek().litToBoolean) && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.clock.step()
      dut.io.index.valid.poke(false.B)
      dut.io.unpredictable.valid.poke(false.B)

      cycles = 0
      while (!dut.io.out.valid.peek().litToBoolean && cycles < 200) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 200)
      dut.io.out.bits.samples(0).expect(bits(-7).U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.clock.step()

      cycles = 0
      while (!dut.io.result.valid.peek().litToBoolean && cycles < 100) {
        dut.clock.step()
        cycles += 1
      }
      assert(cycles < 100)
      dut.io.result.bits.status.expect(StreamStatus.Success)
      dut.io.result.bits.outputItems(0).expect(1.U)
    }
  }
}
