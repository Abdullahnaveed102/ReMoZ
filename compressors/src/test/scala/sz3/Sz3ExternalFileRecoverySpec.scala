/*
 * ReMoZ | sz3 | Sz3ExternalFileRecoverySpec
 *
 * - Drain a too-short wrapped payload and accept the next file.
 */

package modularhwcomp.formats.sz3

import chisel3._
import chiseltest._
import modularhwcomp.protocol.ByteBeat
import org.scalatest.flatspec.AnyFlatSpec

/** Ensures an invalid inner-wrapper length is drained before frame reuse. */
class Sz3ExternalFileRecoverySpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "Sz3ExternalFileReader malformed-frame recovery"

  private val errorBound = BigInt("3f50624dd2f1a9fc", 16)

  private def le(value: BigInt, bytes: Int): Seq[Int] =
    (0 until bytes).map(index =>
      ((value >> (8 * index)) & 0xff).toInt
    )

  private val savedConfig =
    Seq(33, 1, 2, 2) ++ le(2, 8) ++
      Seq(2, 0) ++ le(errorBound, 8) ++
      Seq(0xa0, 0) ++ le(65536, 4) ++ le(128, 4) ++ Seq(1)

  private def file(payload: Seq[Int]): Seq[Int] =
    le(Sz3LocalContainerConstants.Magic, 4) ++
      le(Sz3LocalContainerConstants.Version, 4) ++
      le(payload.size, 8) ++ payload ++ savedConfig

  private def driveByte(bits: ByteBeat, data: Seq[Int], index: Int): Unit = {
    bits.data.poke(data.lift(index).getOrElse(0).U)
    bits.nBytes.poke(1.U)
    bits.frameStart.poke((index == 0).B)
    bits.frameEnd.poke((index == data.size - 1).B)
  }

  it should "drain a too-short wrapped payload and accept the next file" in {
    val malformed = file(Seq(1, 2, 3, 4))
    val compressed = Seq(0x28, 0xb5, 0x2f, 0xfd)
    val valid = file(le(107, 8) ++ compressed)

    test(new Sz3ExternalFileReader(1024, 512, 64)) { dut =>
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.zstd.ready.poke(true.B)
      dut.io.compressed.ready.poke(true.B)
      dut.io.savedConfig.ready.poke(true.B)

      def configure(data: Seq[Int], frameId: Int): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.fileByteCount.poke(data.size.U)
        dut.io.cfg.valid.poke(true.B)
        dut.io.cfg.ready.expect(true.B)
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
      }

      configure(malformed, 40)
      var send = 0
      var sawError = false
      var cycles = 0
      while (send < malformed.size && cycles < 500) {
        dut.io.in.valid.poke(true.B)
        driveByte(dut.io.in.bits, malformed, send)
        if (dut.io.error.valid.peek().litToBoolean) sawError = true
        val fire = dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      dut.io.in.valid.poke(false.B)
      assert(cycles < 500)
      assert(send == malformed.size)
      assert(sawError)
      dut.clock.step()

      configure(valid, 41)
      send = 0
      var sawZstd = false
      var sawConfig = false
      var compressedBytes = 0
      cycles = 0
      while ((!sawZstd || !sawConfig ||
          compressedBytes < compressed.size) && cycles < 1000) {
        dut.io.in.valid.poke((send < valid.size).B)
        driveByte(dut.io.in.bits, valid, send)
        dut.io.error.valid.expect(false.B)
        if (dut.io.zstd.valid.peek().litToBoolean) {
          dut.io.zstd.bits.frameId.expect(41.U)
          dut.io.zstd.bits.stagedByteCount.expect(107.U)
          sawZstd = true
        }
        if (dut.io.compressed.valid.peek().litToBoolean) {
          compressedBytes += 1
        }
        if (dut.io.savedConfig.valid.peek().litToBoolean) {
          dut.io.savedConfig.bits.frameId.expect(41.U)
          dut.io.savedConfig.bits.sampleCount.expect(2.U)
          sawConfig = true
        }
        val fire =
          send < valid.size && dut.io.in.ready.peek().litToBoolean
        dut.clock.step()
        if (fire) send += 1
        cycles += 1
      }
      assert(cycles < 1000)
      assert(sawZstd && sawConfig)
      assert(compressedBytes == compressed.size)
    }
  }
}
