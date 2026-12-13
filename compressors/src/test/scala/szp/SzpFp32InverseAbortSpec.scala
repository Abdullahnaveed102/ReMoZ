/*
 * ReMoZ | szp | SzpFp32InverseAbortSpec
 *
 * Check inverse sample accounting across aborts.
 * - Exercise simultaneous handshakes and recovery after a stalled transfer.
 */

package modularhwcomp.pipelines.szp

import chisel3._
import chiseltest._
import chiseltest.simulator.VerilatorBackendAnnotation
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Verifies transactional inverse aborts, exact accounting, and reset-free recovery. */
class SzpFp32InverseAbortSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SZp FP32 inverse terminal abort boundary"

  for (inBytes <- Seq(1, 4); pipelined <- Seq(false, true)) {
    it should s"retire stalled samples, count simultaneous handshakes, and recover (inBytes=$inBytes,pipelined=$pipelined)" in {
      test(new SzpFp32Decompressor(maxFrameSamples = 4, inBytes = inBytes,
        usePipelinedDequantizerMultiplier = pipelined))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        dut.clock.setTimeout(0)
        dut.io.cfg.valid.poke(false.B)
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.result.ready.poke(false.B)
        dut.clock.step()

        var frameId = 810
        type Offered = (BigInt, BigInt, Boolean, Boolean)
        def offered: Offered = (
          dut.io.out.bits.samples(0).peek().litValue,
          dut.io.out.bits.nSamples.peek().litValue,
          dut.io.out.bits.frameStart.peek().litToBoolean,
          dut.io.out.bits.frameEnd.peek().litToBoolean)

        def configure(count: Int, bytes: Int): Unit = {
          frameId += 1
          dut.io.cfg.bits.contractVersion.poke(1.U)
          dut.io.cfg.bits.frameId.poke(frameId.U)
          dut.io.cfg.bits.inputCountKnown.poke(true.B)
          dut.io.cfg.bits.inputItemCount.poke(bytes.U)
          dut.io.cfg.bits.sourceCountKnown.poke(true.B)
          dut.io.cfg.bits.sourceItemCount.poke(count.U)
          dut.io.cfg.bits.elementBits.poke(32.U)
          dut.io.cfg.bits.signedData.poke(false.B)
          dut.io.cfg.bits.flags.poke(0.U)
          dut.io.cfg.valid.poke(true.B)
          var cycles = 0
          while (!dut.io.cfg.ready.peek().litToBoolean && cycles < 30) {
            dut.io.out.valid.expect(false.B)
            dut.clock.step(); cycles += 1
          }
          assert(cycles < 30, "inverse did not recover configuration without reset")
          dut.clock.step()
          dut.io.cfg.valid.poke(false.B)
        }

        def checkTerminal(status: StreamStatus.Type, acceptedBytes: Int, acceptedSamples: Int): Unit = {
          dut.io.in.valid.poke(false.B)
          dut.io.out.ready.poke(true.B)
          def snapshot = Vector(
            dut.io.result.bits.frameId.peek().litValue,
            dut.io.result.bits.status.peek().litValue,
            dut.io.result.bits.sourceId.peek().litValue,
            dut.io.result.bits.inputItems.peek().litValue,
            dut.io.result.bits.outputItems(0).peek().litValue,
            dut.io.result.bits.outputBytes(0).peek().litValue,
            dut.io.result.bits.blockCount.peek().litValue)
          val terminal = snapshot
          for (_ <- 0 until 10) {
            dut.io.result.valid.expect(true.B)
            dut.io.result.bits.status.expect(status)
            dut.io.result.bits.frameId.expect(frameId.U)
            dut.io.result.bits.inputItems.expect(acceptedBytes.U)
            dut.io.result.bits.outputItems(0).expect(acceptedSamples.U)
            dut.io.result.bits.outputBytes(0).expect(0.U)
            assert(snapshot == terminal,
              "terminal payload changed under result backpressure")
            dut.io.out.valid.expect(false.B)
            dut.io.in.ready.expect(false.B)
            dut.io.cfg.ready.expect(false.B)
            dut.clock.step()
          }
          dut.io.result.ready.poke(true.B)
          dut.clock.step()
          dut.io.result.ready.poke(false.B)
          dut.io.out.valid.expect(false.B)
        }

        val header = Vector(0x3f, 0x80) ++ Vector.fill(14)(0)

        def malformedFrame(retireWithError: Boolean): Unit = {
          // Header and malformed body occupy separate physical input beats.
          // Width=33 rejects the body; the entire final input beat counts as
          // accepted even if its remaining scalar lanes are discarded.
          val body = Vector(0x21) ++ Vector.fill(inBytes - 1)(0)
          val beats = header.grouped(inBytes).map(_.toVector).toVector :+ body
          configure(2, header.length + body.length)
          var beatIndex = 0
          var acceptedBytes = 0
          var acceptedSamples = 0
          var cycles = 0
          var firstOffered = false
          var bodyAcceptedAt = -1
          var held: Option[Offered] = None
          while (!dut.io.result.valid.peek().litToBoolean && cycles < 5000) {
            val valid = dut.io.out.valid.peek().litToBoolean
            if (valid) firstOffered = true
            // bodyAcceptedAt+1: scalar parser consumes the buffered width.
            // +2: its registered error is observed by the parent. Retiring q0
            // in exactly that cycle exercises simultaneous error/output fire.
            val release = bodyAcceptedAt >= 0 &&
              cycles >= bodyAcceptedAt + (if (retireWithError) 2 else 20)
            dut.io.out.ready.poke(release.B)
            val supply = beatIndex < beats.length &&
              (beatIndex < beats.length - 1 || firstOffered)
            dut.io.in.valid.poke(supply.B)
            if (supply) {
              val bytes = beats(beatIndex)
              val packed = bytes.zipWithIndex.foldLeft(BigInt(0)) {
                case (word, (byte, lane)) => word | (BigInt(byte) << (lane * 8))
              }
              dut.io.in.bits.data.poke(packed.U)
              dut.io.in.bits.nBytes.poke(bytes.length.U)
              dut.io.in.bits.frameStart.poke((beatIndex == 0).B)
              dut.io.in.bits.frameEnd.poke((beatIndex + 1 == beats.length).B)
            }
            held.foreach { previous =>
              assert(valid, "malformed inverse withdrew an offered stalled sample")
              assert(previous == offered, "malformed inverse changed a stalled sample")
            }
            held = if (valid && !release) Some(offered) else None
            if (valid) {
              dut.io.out.bits.samples(0).expect(0.U)
              dut.io.out.bits.nSamples.expect(1.U)
              dut.io.out.bits.frameStart.expect(true.B)
              dut.io.out.bits.frameEnd.expect(false.B)
            }
            if (valid && release) acceptedSamples += 1
            if (supply && dut.io.in.ready.peek().litToBoolean) {
              acceptedBytes += beats(beatIndex).length
              if (beatIndex + 1 == beats.length) bodyAcceptedAt = cycles
              beatIndex += 1
            }
            dut.clock.step(); cycles += 1
          }
          assert(cycles < 5000, "malformed inverse failed to terminate")
          assert(firstOffered && bodyAcceptedAt >= 0, "diagnostic ordering was not exercised")
          assert(acceptedBytes == header.length + body.length)
          assert(acceptedSamples == 1, "abort published before the offered sample retired")
          assert(held.isEmpty, "terminal error crossed an unresolved stalled output")
          checkTerminal(StreamStatus.MalformedStream, acceptedBytes, acceptedSamples)
        }

        def validFrame(count: Int): Unit = {
          // E=1,q0=0 and width-zero block reconstruct count zero-valued samples.
          val payload = header ++ (if (count == 1) Vector.empty else Vector(0))
          val beats = payload.grouped(inBytes).map(_.toVector).toVector
          configure(count, payload.length)
          var beatIndex = 0
          var acceptedBytes = 0
          var samples = 0
          var cycles = 0
          var held: Option[Offered] = None
          while (!dut.io.result.valid.peek().litToBoolean && cycles < 5000) {
            val ready = cycles % 9 >= 3
            dut.io.out.ready.poke(ready.B)
            val supply = beatIndex < beats.length
            dut.io.in.valid.poke(supply.B)
            if (supply) {
              val bytes = beats(beatIndex)
              val packed = bytes.zipWithIndex.foldLeft(BigInt(0)) {
                case (word, (byte, lane)) => word | (BigInt(byte) << (lane * 8))
              }
              dut.io.in.bits.data.poke(packed.U)
              dut.io.in.bits.nBytes.poke(bytes.length.U)
              dut.io.in.bits.frameStart.poke((beatIndex == 0).B)
              dut.io.in.bits.frameEnd.poke((beatIndex + 1 == beats.length).B)
            }
            val valid = dut.io.out.valid.peek().litToBoolean
            held.foreach { previous =>
              assert(valid && previous == offered, "recovered frame violated output stall stability")
            }
            held = if (valid && !ready) Some(offered) else None
            if (valid && ready) {
              dut.io.out.bits.samples(0).expect(0.U)
              dut.io.out.bits.nSamples.expect(1.U)
              dut.io.out.bits.frameStart.expect((samples == 0).B)
              dut.io.out.bits.frameEnd.expect((samples + 1 == count).B)
              samples += 1
            }
            if (supply && dut.io.in.ready.peek().litToBoolean) {
              acceptedBytes += beats(beatIndex).length
              beatIndex += 1
            }
            dut.clock.step(); cycles += 1
          }
          assert(cycles < 5000 && samples == count && acceptedBytes == payload.length,
            "valid frame failed after inverse abort")
          assert(held.isEmpty)
          checkTerminal(StreamStatus.Success, acceptedBytes, samples)
        }

        malformedFrame(retireWithError = false)
        validFrame(2)
        malformedFrame(retireWithError = true)
        validFrame(1)
        validFrame(4)
        validFrame(2)
      }
    }
  }
}

