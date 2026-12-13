/*
 * ReMoZ | storage | DenseSideFrameStorageSpec
 *
 * - Round-trip repeated frames under independent input and output stalls.
 * - Reject malformed markers, excess side values, and corrupt records.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Test-only composition proving that the stored record is a reversible boundary. */
class DenseSideFrameStorageRoundTripHarness(
    val denseBits: Int = 8,
    val sideBits: Int = 16,
    val maxItems: Int = 8
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new DenseSideFrameConfig(maxItems, frameIdBits = 8, metadataBits = 12)))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(denseBits)))
    val sideIn  = Flipped(Decoupled(new DenseSideValue(sideBits)))
    val metadataOut = Decoupled(new DenseSideFrameMetadata(
      maxItems, maxItems, frameIdBits = 8, metadataBits = 12))
    val denseOut = Decoupled(new DenseSideDenseBeat(denseBits))
    val sideOut  = Decoupled(new DenseSideValue(sideBits))
    val error = Valid(StreamStatus())
  })

  private val writer = Module(new DenseSideFrameWriter(
    denseBits, sideBits, maxItems, maxItems, frameIdBits = 8, metadataBits = 12))
  private val reader = Module(new DenseSideFrameReader(
    denseBits, sideBits, maxItems, maxItems, frameIdBits = 8, metadataBits = 12))

  writer.io.cfg <> io.cfg
  writer.io.dense <> io.denseIn
  writer.io.side <> io.sideIn
  reader.io.in <> writer.io.out
  io.metadataOut <> reader.io.metadata
  io.denseOut <> reader.io.dense
  io.sideOut <> reader.io.side
  io.error.valid := writer.io.error.valid || reader.io.error.valid
  io.error.bits := Mux(writer.io.error.valid, writer.io.error.bits, reader.io.error.bits)
}

class DenseSideFrameStorageSpec
    extends AnyFlatSpec
    with ChiselScalatestTester {
  behavior of "generic dense/side frame storage"

  private final case class Dense(data: Int, needsSide: Boolean)
  private final case class Frame(
      frameId: Int,
      metadata: Int,
      dense: Seq[Dense],
      side: Seq[Int]
  )

  it should "round-trip repeated frames under independent input and output stalls" in {
    test(new DenseSideFrameStorageRoundTripHarness) { dut =>
      val frames = Seq(
        Frame(
          frameId = 3,
          metadata = 0x5a3,
          dense = Seq(
            Dense(9, needsSide = false),
            Dense(0, needsSide = true),
            Dense(4, needsSide = false),
            Dense(0, needsSide = true),
            Dense(7, needsSide = false)
          ),
          side = Seq(0x1234, 0xabcd)
        ),
        Frame(
          frameId = 4,
          metadata = 0x021,
          dense = Seq(Dense(1, false), Dense(2, false), Dense(3, false)),
          side = Seq.empty
        )
      )
      val random = new Random(0xd35e)

      dut.io.cfg.valid.poke(false.B)
      dut.io.denseIn.valid.poke(false.B)
      dut.io.sideIn.valid.poke(false.B)
      dut.io.metadataOut.ready.poke(false.B)
      dut.io.denseOut.ready.poke(false.B)
      dut.io.sideOut.ready.poke(false.B)

      frames.foreach { frame =>
        assert(frame.side.size == frame.dense.count(_.needsSide))
        var cfgSent = false
        var denseSent = 0
        var sideSent = 0
        var metadataReceived = false
        var denseReceived = 0
        var sideReceived = 0
        var denseHolding = false
        var sideHolding = false
        var cycles = 0

        while ((!metadataReceived || denseReceived < frame.dense.size ||
            sideReceived < frame.side.size) && cycles < 3000) {
          dut.io.cfg.valid.poke((!cfgSent).B)
          dut.io.cfg.bits.frameId.poke(frame.frameId.U)
          dut.io.cfg.bits.denseCount.poke(frame.dense.size.U)
          dut.io.cfg.bits.metadata.poke(frame.metadata.U)

          if (!denseHolding && denseSent < frame.dense.size && random.nextBoolean()) {
            denseHolding = true
          }
          if (denseHolding) {
            val item = frame.dense(denseSent)
            dut.io.denseIn.valid.poke(true.B)
            dut.io.denseIn.bits.data.poke(item.data.U)
            dut.io.denseIn.bits.needsSide.poke(item.needsSide.B)
            dut.io.denseIn.bits.frameStart.poke((denseSent == 0).B)
            dut.io.denseIn.bits.frameEnd.poke(
              (denseSent == frame.dense.size - 1).B)
          } else {
            dut.io.denseIn.valid.poke(false.B)
          }

          if (!sideHolding && sideSent < frame.side.size && random.nextBoolean()) {
            sideHolding = true
          }
          if (sideHolding) {
            dut.io.sideIn.valid.poke(true.B)
            dut.io.sideIn.bits.data.poke(frame.side(sideSent).U)
          } else {
            dut.io.sideIn.valid.poke(false.B)
          }

          dut.io.metadataOut.ready.poke(random.nextBoolean().B)
          dut.io.denseOut.ready.poke(random.nextBoolean().B)
          dut.io.sideOut.ready.poke(random.nextBoolean().B)

          val cfgFire = dut.io.cfg.valid.peek().litToBoolean &&
            dut.io.cfg.ready.peek().litToBoolean
          val denseInFire = dut.io.denseIn.valid.peek().litToBoolean &&
            dut.io.denseIn.ready.peek().litToBoolean
          val sideInFire = dut.io.sideIn.valid.peek().litToBoolean &&
            dut.io.sideIn.ready.peek().litToBoolean
          val metadataFire = dut.io.metadataOut.valid.peek().litToBoolean &&
            dut.io.metadataOut.ready.peek().litToBoolean
          val denseOutFire = dut.io.denseOut.valid.peek().litToBoolean &&
            dut.io.denseOut.ready.peek().litToBoolean
          val sideOutFire = dut.io.sideOut.valid.peek().litToBoolean &&
            dut.io.sideOut.ready.peek().litToBoolean

          dut.io.error.valid.expect(false.B)
          if (dut.io.metadataOut.valid.peek().litToBoolean) {
            dut.io.metadataOut.bits.frameId.expect(frame.frameId.U)
            dut.io.metadataOut.bits.denseCount.expect(frame.dense.size.U)
            dut.io.metadataOut.bits.sideCount.expect(frame.side.size.U)
            dut.io.metadataOut.bits.metadata.expect(frame.metadata.U)
          }
          if (dut.io.denseOut.valid.peek().litToBoolean) {
            val expected = frame.dense(denseReceived)
            dut.io.denseOut.bits.data.expect(expected.data.U)
            dut.io.denseOut.bits.needsSide.expect(expected.needsSide.B)
            dut.io.denseOut.bits.frameStart.expect((denseReceived == 0).B)
            dut.io.denseOut.bits.frameEnd.expect(
              (denseReceived == frame.dense.size - 1).B)
          }
          if (dut.io.sideOut.valid.peek().litToBoolean) {
            dut.io.sideOut.bits.data.expect(frame.side(sideReceived).U)
          }

          dut.clock.step()
          if (cfgFire) cfgSent = true
          if (denseInFire) {
            denseSent += 1
            denseHolding = false
          }
          if (sideInFire) {
            sideSent += 1
            sideHolding = false
          }
          if (metadataFire) metadataReceived = true
          if (denseOutFire) denseReceived += 1
          if (sideOutFire) sideReceived += 1
          cycles += 1
        }

        assert(cycles < 3000)
        assert(cfgSent)
        assert(denseSent == frame.dense.size)
        assert(sideSent == frame.side.size)
        assert(metadataReceived)
        assert(denseReceived == frame.dense.size)
        assert(sideReceived == frame.side.size)
        dut.clock.step()
      }
    }
  }

  it should "reject malformed markers, excess side values, and corrupt records" in {
    test(new DenseSideFrameWriter(8, 16, 4, 4, frameIdBits = 8, metadataBits = 8)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.dense.valid.poke(false.B)
      dut.io.side.valid.poke(false.B)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(1.U)
      dut.io.cfg.bits.denseCount.poke(2.U)
      dut.io.cfg.bits.metadata.poke(0.U)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      // First item cannot claim frameEnd in a two-item frame.
      dut.io.dense.valid.poke(true.B)
      dut.io.dense.bits.data.poke(1.U)
      dut.io.dense.bits.needsSide.poke(false.B)
      dut.io.dense.bits.frameStart.poke(true.B)
      dut.io.dense.bits.frameEnd.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.dense.valid.poke(false.B)
      dut.io.out.valid.expect(false.B)

      // A clean configuration is accepted immediately after the terminal error.
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.bits.frameId.poke(2.U)
      dut.io.cfg.bits.denseCount.poke(1.U)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      // One side value is already excessive because the only dense item does not request it.
      dut.io.side.valid.poke(true.B)
      dut.io.side.bits.data.poke(0x55.U)
      dut.clock.step()
      dut.io.side.valid.poke(false.B)
      dut.io.dense.valid.poke(true.B)
      dut.io.dense.bits.data.poke(3.U)
      dut.io.dense.bits.needsSide.poke(false.B)
      dut.io.dense.bits.frameStart.poke(true.B)
      dut.io.dense.bits.frameEnd.poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }

    test(new DenseSideFrameReader(8, 16, 4, 4, frameIdBits = 8, metadataBits = 8)) { dut =>
      dut.io.metadata.ready.poke(true.B)
      dut.io.dense.ready.poke(true.B)
      dut.io.side.ready.poke(true.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.frameId.poke(7.U)
      dut.io.in.bits.denseCount.poke(2.U)
      dut.io.in.bits.sideCount.poke(0.U)
      dut.io.in.bits.metadata.poke(0.U)
      for (i <- 0 until 4) {
        dut.io.in.bits.denseData(i).poke(0.U)
        dut.io.in.bits.denseNeedsSide(i).poke(false.B)
        dut.io.in.bits.sideData(i).poke(0.U)
      }
      // Cardinality says one side value is needed, but sideCount says zero.
      dut.io.in.bits.denseNeedsSide(0).poke(true.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.io.metadata.valid.expect(false.B)
      dut.io.dense.valid.expect(false.B)
      dut.io.side.valid.expect(false.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.metadata.valid.expect(false.B)
    }
  }
}
