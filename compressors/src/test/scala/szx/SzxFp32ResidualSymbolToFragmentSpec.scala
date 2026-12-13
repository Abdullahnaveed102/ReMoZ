/*
 * ReMoZ | szx | SzxFp32ResidualSymbolToFragmentSpec
 *
 * - Match the independent upstream byte-order rule exhaustively.
 * - Hold exact bytes under backpressure and canonicalize empty data.
 */

package modularhwcomp.families.szx

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

import scala.util.Random

/** Exact byte-order, canonicalization, and handshake tests for the bridge. */
class SzxFp32ResidualSymbolToFragmentSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SzxFp32ResidualSymbolToFragment"

  private def poke(
      dut: SzxFp32ResidualSymbolToFragment,
      word: Long,
      requiredBytes: Int,
      leadingBytes: Int,
      transmittedBytes: Int,
      position: Int = 0,
      count: Int = 1
  ): Unit = {
    dut.io.in.bits.tag.frameId.poke(11.U)
    dut.io.in.bits.tag.blockIndex.poke(3.U)
    dut.io.in.bits.tag.itemCount.poke(count.U)
    dut.io.in.bits.tag.lastBlock.poke(true.B)
    dut.io.in.bits.position.poke(position.U)
    dut.io.in.bits.requiredBytes.poke(requiredBytes.U)
    dut.io.in.bits.leadingBytes.poke(leadingBytes.U)
    dut.io.in.bits.transmittedBytes.poke(transmittedBytes.U)
    dut.io.in.bits.deltaBits.poke(BigInt(word & 0xffffffffL).U)
    dut.io.in.bits.truncatedWord.poke(BigInt(word & 0xffffffffL).U)
    dut.io.in.bits.arithmeticExceptionFlags.poke(0.U)
    dut.io.in.bits.isValid.poke(true.B)
    dut.io.in.bits.status.poke(StreamStatus.Success)
  }

  private def expected(
      word: Long,
      requiredBytes: Int,
      transmittedBytes: Int
  ): Long = {
    val start = 4 - requiredBytes
    (0 until transmittedBytes).foldLeft(0L) { (packed, index) =>
      val byte = (word >>> (8 * (start + index))) & 0xffL
      packed | (byte << (8 * index))
    }
  }

  it should "match the independent upstream byte-order rule exhaustively" in {
    test(new SzxFp32ResidualSymbolToFragment(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(true.B)
      val random = new Random(0x535a785245534944L)

      for {
        required <- 2 to 4
        leading <- 0 to 3
        trial <- 0 until 20
      } {
        val word = random.nextInt().toLong & 0xffffffffL
        val transmitted = required - math.min(leading, required)
        poke(dut, word, required, leading, transmitted)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.residualBytes.expect(
          BigInt(expected(word, required, transmitted)).U)
        dut.io.out.bits.requiredBytes.expect(required.U)
        dut.io.out.bits.leadingBytes.expect(leading.U)
        dut.io.out.bits.transmittedBytes.expect(transmitted.U)
        dut.io.error.valid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "hold exact bytes under backpressure and canonicalize empty data" in {
    test(new SzxFp32ResidualSymbolToFragment(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      poke(dut, 0xa1b2c3d4L, 3, 1, 2)
      dut.io.out.valid.expect(true.B)
      dut.io.in.ready.expect(false.B)
      dut.io.out.bits.residualBytes.expect("h0000b2c3".U)
      dut.clock.step(4)
      dut.io.out.bits.residualBytes.expect("h0000b2c3".U)

      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      poke(dut, 0xffffffffL, 3, 3, 0)
      dut.io.out.bits.residualBytes.expect(0.U)
      dut.io.error.valid.expect(false.B)
    }
  }

  it should "consume malformed metadata without producing a fragment" in {
    test(new SzxFp32ResidualSymbolToFragment(128)) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.out.ready.poke(false.B)
      poke(dut, 0x12345678L, 3, 1, 1)
      dut.io.in.ready.expect(true.B)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
      dut.io.error.bits.expect(StreamStatus.ProtocolViolation)
      dut.clock.step()

      poke(dut, 0x12345678L, 1, 0, 1)
      dut.io.out.valid.expect(false.B)
      dut.io.error.valid.expect(true.B)
    }
  }

  it should "reject capacities outside the public contract" in {
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualSymbolToFragment(0)) { _ => () }
    }
    assertThrows[IllegalArgumentException] {
      test(new SzxFp32ResidualSymbolToFragment(4097)) { _ => () }
    }
  }
}
