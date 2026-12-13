/*
 * ReMoZ | sz3 | Sz3DenseSideFrameAdaptersSpec
 *
 * - Preserve traversal configuration, dense markers, and unpredictable order.
 * - Bridge the complete SZ3 traversal pair through generic storage.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Test-only composition of both thin adapters around generic frame storage. */
class Sz3DenseSideStorageRoundTripHarness(
    val maxSamples: Int = 8,
    val useRegisteredHandoff: Boolean = false,
    val useRegisteredPrevalidationCapture: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val indexIn = Flipped(Decoupled(new Sz3QuantizationIndex))
    val unpredictableIn = Flipped(Decoupled(new Sz3UnpredictableValue))
    val metadataOut = Decoupled(new Sz3DenseSideFrameMetadata(maxSamples))
    val indexOut = Decoupled(new Sz3QuantizationIndex)
    val unpredictableOut = Decoupled(new Sz3UnpredictableValue)
    val error = Valid(StreamStatus())
  })

  private val writer = Module(new Sz3DenseSideFrameWriter(maxSamples))
  private val reader = Module(new Sz3DenseSideFrameReader(
    maxSamples,
    useRegisteredPrevalidationCapture =
      useRegisteredPrevalidationCapture
  ))

  writer.io.cfg <> io.cfg
  writer.io.index <> io.indexIn
  writer.io.unpredictable <> io.unpredictableIn
  if (useRegisteredHandoff) {
    val handoff = Module(new ElasticBuffer(
      new DenseSideStoredFrame(
        Sz3IntConstants.QuantIndexBits,
        Sz3IntConstants.SampleBits,
        maxSamples,
        maxSamples,
        frameIdBits = 16,
        metadataBits = 32
      ),
      entries = 1
    ))
    handoff.io.in <> writer.io.out
    reader.io.in <> handoff.io.out
  } else {
    reader.io.in <> writer.io.out
  }
  io.metadataOut <> reader.io.metadata
  io.indexOut <> reader.io.index
  io.unpredictableOut <> reader.io.unpredictable
  io.error.valid := writer.io.error.valid || reader.io.error.valid
  io.error.bits := Mux(writer.io.error.valid, writer.io.error.bits, reader.io.error.bits)
}

/** Test-only integration of both complete traversal tops through stored streams. */
class Sz3StoredTraversalRoundTripHarness(val maxSamples: Int = 16)
    extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new Sz3TraversalCodecConfig(maxSamples)))
    val in = Flipped(Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits)))
    val out = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
    val result = Decoupled(new FrameResult(1))
    val storageError = Valid(StreamStatus())
  })

  private val compressor = Module(
    new modularhwcomp.pipelines.sz3.Sz3TraversalCompressor(maxSamples))
  private val writer = Module(new Sz3DenseSideFrameWriter(maxSamples))
  private val reader = Module(new Sz3DenseSideFrameReader(maxSamples))
  private val decompressor = Module(
    new modularhwcomp.pipelines.sz3.Sz3TraversalDecompressor(maxSamples))

  // Atomic configuration fork: both forward traversal and storage observe the
  // same frame exactly once even if either branch initially backpressures.
  compressor.io.cfg.valid := io.cfg.valid && writer.io.cfg.ready
  compressor.io.cfg.bits  := io.cfg.bits
  writer.io.cfg.valid     := io.cfg.valid && compressor.io.cfg.ready
  writer.io.cfg.bits      := io.cfg.bits
  io.cfg.ready := compressor.io.cfg.ready && writer.io.cfg.ready

  compressor.io.in <> io.in
  writer.io.index <> compressor.io.index
  writer.io.unpredictable <> compressor.io.unpredictable
  reader.io.in <> writer.io.out

  decompressor.io.cfg.valid := reader.io.metadata.valid
  decompressor.io.cfg.bits  := reader.io.metadata.bits.codecConfig
  reader.io.metadata.ready  := decompressor.io.cfg.ready
  decompressor.io.index <> reader.io.index
  decompressor.io.unpredictable <> reader.io.unpredictable
  io.out <> decompressor.io.out
  io.result <> decompressor.io.result
  compressor.io.result.ready := true.B

  io.storageError.valid := writer.io.error.valid || reader.io.error.valid
  io.storageError.bits := Mux(
    writer.io.error.valid, writer.io.error.bits, reader.io.error.bits)
}

class Sz3DenseSideFrameAdaptersSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "SZ3 dense/side storage adapters"

  private def bits(value: Int): BigInt =
    BigInt(value.toLong & 0xffffffffL)

  it should "preserve traversal configuration, dense markers, and unpredictable order" in {
    Seq(
      (false, false),
      (true, false),
      (false, true)
    ).foreach { case (useRegisteredHandoff, usePrevalidationCapture) =>
      test(new Sz3DenseSideStorageRoundTripHarness(
        maxSamples = 8,
        useRegisteredHandoff = useRegisteredHandoff,
        useRegisteredPrevalidationCapture = usePrevalidationCapture
      )) { dut =>
      val indices = Seq(32768, 0, 32769, 32767, 0, 32768)
      val raw = Seq(Int.MinValue, Int.MaxValue)
      val frameId = 0x53
      val errorBound = 17
      val random = new Random(0x533d)

      dut.io.cfg.valid.poke(false.B)
      dut.io.indexIn.valid.poke(false.B)
      dut.io.unpredictableIn.valid.poke(false.B)
      dut.io.metadataOut.ready.poke(false.B)
      dut.io.indexOut.ready.poke(false.B)
      dut.io.unpredictableOut.ready.poke(false.B)

      var cfgSent = false
      var indexSent = 0
      var rawSent = 0
      var metadataReceived = false
      var indexReceived = 0
      var rawReceived = 0
      var indexHolding = false
      var rawHolding = false
      var cycles = 0

      while ((!metadataReceived || indexReceived < indices.size ||
          rawReceived < raw.size) && cycles < 3000) {
        dut.io.cfg.valid.poke((!cfgSent).B)
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.sampleCount.poke(indices.size.U)
        dut.io.cfg.bits.absErrorBound.poke(errorBound.U)

        if (!indexHolding && indexSent < indices.size && random.nextBoolean()) {
          indexHolding = true
        }
        if (indexHolding) {
          dut.io.indexIn.valid.poke(true.B)
          dut.io.indexIn.bits.quantIndex.poke(indices(indexSent).U)
          dut.io.indexIn.bits.frameStart.poke((indexSent == 0).B)
          dut.io.indexIn.bits.frameEnd.poke((indexSent == indices.size - 1).B)
        } else {
          dut.io.indexIn.valid.poke(false.B)
        }

        if (!rawHolding && rawSent < raw.size && random.nextBoolean()) {
          rawHolding = true
        }
        if (rawHolding) {
          dut.io.unpredictableIn.valid.poke(true.B)
          dut.io.unpredictableIn.bits.value.poke(bits(raw(rawSent)).U)
        } else {
          dut.io.unpredictableIn.valid.poke(false.B)
        }

        dut.io.metadataOut.ready.poke(random.nextBoolean().B)
        dut.io.indexOut.ready.poke(random.nextBoolean().B)
        dut.io.unpredictableOut.ready.poke(random.nextBoolean().B)

        val cfgFire = dut.io.cfg.valid.peek().litToBoolean &&
          dut.io.cfg.ready.peek().litToBoolean
        val indexInFire = dut.io.indexIn.valid.peek().litToBoolean &&
          dut.io.indexIn.ready.peek().litToBoolean
        val rawInFire = dut.io.unpredictableIn.valid.peek().litToBoolean &&
          dut.io.unpredictableIn.ready.peek().litToBoolean
        val metadataFire = dut.io.metadataOut.valid.peek().litToBoolean &&
          dut.io.metadataOut.ready.peek().litToBoolean
        val indexOutFire = dut.io.indexOut.valid.peek().litToBoolean &&
          dut.io.indexOut.ready.peek().litToBoolean
        val rawOutFire = dut.io.unpredictableOut.valid.peek().litToBoolean &&
          dut.io.unpredictableOut.ready.peek().litToBoolean

        dut.io.error.valid.expect(false.B)
        if (dut.io.metadataOut.valid.peek().litToBoolean) {
          dut.io.metadataOut.bits.codecConfig.frameId.expect(frameId.U)
          dut.io.metadataOut.bits.codecConfig.sampleCount.expect(indices.size.U)
          dut.io.metadataOut.bits.codecConfig.absErrorBound.expect(errorBound.U)
          dut.io.metadataOut.bits.unpredictableCount.expect(raw.size.U)
        }
        if (dut.io.indexOut.valid.peek().litToBoolean) {
          dut.io.indexOut.bits.quantIndex.expect(indices(indexReceived).U)
          dut.io.indexOut.bits.frameStart.expect((indexReceived == 0).B)
          dut.io.indexOut.bits.frameEnd.expect(
            (indexReceived == indices.size - 1).B)
        }
        if (dut.io.unpredictableOut.valid.peek().litToBoolean) {
          dut.io.unpredictableOut.bits.value.expect(bits(raw(rawReceived)).U)
        }

        dut.clock.step()
        if (cfgFire) cfgSent = true
        if (indexInFire) {
          indexSent += 1
          indexHolding = false
        }
        if (rawInFire) {
          rawSent += 1
          rawHolding = false
        }
        if (metadataFire) metadataReceived = true
        if (indexOutFire) indexReceived += 1
        if (rawOutFire) rawReceived += 1
        cycles += 1
      }

      assert(cycles < 3000)
      assert(cfgSent)
      assert(indexSent == indices.size)
      assert(rawSent == raw.size)
      assert(metadataReceived)
      assert(indexReceived == indices.size)
      assert(rawReceived == raw.size)
      }
    }
  }

  it should "bridge the complete SZ3 traversal pair through generic storage" in {
    test(new Sz3StoredTraversalRoundTripHarness(maxSamples = 16)) { dut =>
      val source = Seq(12, -3, 7, 41, 39, Int.MinValue, 100, -75, Int.MaxValue)
      val errorBound = 5
      val random = new Random(0x5341)

      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(0x77.U)
      dut.io.cfg.bits.sampleCount.poke(source.size.U)
      dut.io.cfg.bits.absErrorBound.poke(errorBound.U)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.result.ready.poke(true.B)

      var cfgSent = false
      var sent = 0
      var received = 0
      var inputHolding = false
      var resultReceived = false
      var cycles = 0

      while (!resultReceived && cycles < 20000) {
        dut.io.cfg.valid.poke((!cfgSent).B)
        if (!inputHolding && cfgSent && sent < source.size && random.nextBoolean()) {
          inputHolding = true
        }
        if (inputHolding) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.samples(0).poke(bits(source(sent)).U)
          dut.io.in.bits.nSamples.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val cfgFire = dut.io.cfg.valid.peek().litToBoolean &&
          dut.io.cfg.ready.peek().litToBoolean
        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        val outputFire = dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean
        val resultFire = dut.io.result.valid.peek().litToBoolean &&
          dut.io.result.ready.peek().litToBoolean

        dut.io.storageError.valid.expect(false.B)
        if (dut.io.out.valid.peek().litToBoolean) {
          val raw = dut.io.out.bits.samples(0).peek().litValue
          val reconstructed =
            if (raw.testBit(31)) (raw - (BigInt(1) << 32)).toInt else raw.toInt
          assert(
            (BigInt(reconstructed) - BigInt(source(received))).abs <= errorBound,
            s"sample $received reconstructed $reconstructed from ${source(received)}"
          )
          dut.io.out.bits.nSamples.expect(1.U)
          dut.io.out.bits.frameStart.expect((received == 0).B)
          dut.io.out.bits.frameEnd.expect((received == source.size - 1).B)
        }
        if (dut.io.result.valid.peek().litToBoolean) {
          dut.io.result.bits.frameId.expect(0x77.U)
          dut.io.result.bits.status.expect(StreamStatus.Success)
          dut.io.result.bits.inputItems.expect(source.size.U)
          dut.io.result.bits.outputItems(0).expect(source.size.U)
        }

        dut.clock.step()
        if (cfgFire) cfgSent = true
        if (inputFire) {
          sent += 1
          inputHolding = false
        }
        if (outputFire) received += 1
        if (resultFire) resultReceived = true
        cycles += 1
      }

      assert(cycles < 20000)
      assert(cfgSent)
      assert(sent == source.size)
      assert(received == source.size)
      assert(resultReceived)
    }
  }

  it should "reject semantic mismatches immediately and recover in both readers" in {
    Seq(false, true).foreach { usePrevalidationCapture =>
      test(new Sz3DenseSideFrameReader(
        maxSamples = 4,
        useRegisteredPrevalidationCapture = usePrevalidationCapture
      )) { dut =>
      dut.io.metadata.ready.poke(true.B)
      dut.io.index.ready.poke(true.B)
      dut.io.unpredictable.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.frameId.poke(9.U)
      dut.io.in.bits.denseCount.poke(1.U)
      dut.io.in.bits.sideCount.poke(0.U)
      dut.io.in.bits.metadata.poke(5.U)
      for (i <- 0 until 4) {
        dut.io.in.bits.denseData(i).poke(0.U)
        dut.io.in.bits.denseNeedsSide(i).poke(false.B)
        dut.io.in.bits.sideData(i).poke(0.U)
      }

      // This is cardinality-consistent generically, but index zero must request a side value in SZ3.
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.metadata.valid.expect(false.B)
      dut.io.index.valid.expect(false.B)
      dut.io.unpredictable.valid.expect(false.B)
      dut.clock.step()

      // A zero stored error bound is also invalid before any stream is released.
      dut.io.in.bits.denseData(0).poke(32768.U)
      dut.io.in.bits.metadata.poke(0.U)
      dut.io.error.valid.expect(true.B)
      dut.clock.step()

      // A clean record can follow immediately. The registered candidate adds
      // one capture/replay cycle but preserves all metadata and output gating.
      dut.io.in.bits.metadata.poke(5.U)
      dut.io.in.ready.expect(true.B)
      dut.io.error.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)

      var recoveryCycles = 0
      while (!dut.io.metadata.valid.peek().litToBoolean && recoveryCycles < 3) {
        dut.io.error.valid.expect(false.B)
        dut.io.index.valid.expect(false.B)
        dut.io.unpredictable.valid.expect(false.B)
        dut.clock.step()
        recoveryCycles += 1
      }
      assert(recoveryCycles < 3)
      dut.io.metadata.bits.codecConfig.frameId.expect(9.U)
      dut.io.metadata.bits.codecConfig.sampleCount.expect(1.U)
      dut.io.metadata.bits.codecConfig.absErrorBound.expect(5.U)
      dut.io.metadata.bits.unpredictableCount.expect(0.U)
      }
    }
  }
}
