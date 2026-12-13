/*
 * ReMoZ | blocking | AddressedStencilContextGathererSpec
 *
 * - Read destination then operands and retain the complete result.
 * - Omit destination reads and reject noncanonical inactive lanes.
 */

package modularhwcomp.blocking

import chisel3._
import chiseltest._
import modularhwcomp.protocol.StreamStatus
import org.scalatest.flatspec.AnyFlatSpec

/** Read-order, canonicalization, malformed-input, and stall tests. */
class AddressedStencilContextGathererSpec extends AnyFlatSpec
    with ChiselScalatestTester {
  private val ScheduleLength = 15
  private val AddressSpaceSize = 16
  private val LevelCount = 4
  private val MaxOperands = 6
  private val KernelTagBits = 4
  private val DataWidth = 32

  private def initialize(dut: AddressedStencilContextGatherer): Unit = {
    dut.io.in.valid.poke(false.B)
    dut.io.readRequest.ready.poke(false.B)
    dut.io.readResponse.valid.poke(false.B)
    dut.io.readResponse.bits.poke(0.U)
    dut.io.out.ready.poke(false.B)
  }

  private def send(
      dut: AddressedStencilContextGatherer,
      destination: Int,
      operands: Seq[Int],
      includeDestination: Boolean,
      noncanonicalLane: Option[(Int, Int)] = None): Unit = {
    while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
    dut.io.in.bits.frameId.poke(23.U)
    dut.io.in.bits.schedulePosition.poke(6.U)
    dut.io.in.bits.address.poke(destination.U)
    dut.io.in.bits.level.poke(2.U)
    dut.io.in.bits.kernelTag.poke(9.U)
    dut.io.in.bits.operandCount.poke(operands.size.U)
    (0 until MaxOperands).foreach(index =>
      dut.io.in.bits.operandAddresses(index).poke(0.U))
    operands.indices.foreach(index =>
      dut.io.in.bits.operandAddresses(index).poke(operands(index).U))
    noncanonicalLane.foreach { case (index, address) =>
      dut.io.in.bits.operandAddresses(index).poke(address.U)
    }
    dut.io.in.bits.includeDestination.poke(includeDestination.B)
    dut.io.in.bits.frameStart.poke(true.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.in.valid.poke(true.B)
    dut.clock.step()
    dut.io.in.valid.poke(false.B)
  }

  private def serveRead(
      dut: AddressedStencilContextGatherer,
      expectedAddress: Int,
      value: BigInt): Unit = {
    var cycles = 0
    while (!dut.io.readRequest.valid.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "read request timed out")
    dut.io.readRequest.bits.expect(expectedAddress.U)
    dut.io.readRequest.ready.poke(true.B)
    dut.clock.step()
    dut.io.readRequest.ready.poke(false.B)

    cycles = 0
    dut.io.readResponse.bits.poke(value.U)
    dut.io.readResponse.valid.poke(true.B)
    while (!dut.io.readResponse.ready.peek().litToBoolean && cycles < 20) {
      dut.clock.step()
      cycles += 1
    }
    assert(cycles < 20, "read response timed out")
    dut.clock.step()
    dut.io.readResponse.valid.poke(false.B)
  }

  behavior of "AddressedStencilContextGatherer"

  it should "read destination then operands and retain the complete result" in {
    test(new AddressedStencilContextGatherer(
      ScheduleLength, AddressSpaceSize, LevelCount, MaxOperands,
      KernelTagBits, DataWidth)) { dut =>
      initialize(dut)
      send(dut, destination = 9, operands = Seq(2, 5, 7),
        includeDestination = true)
      Seq(9 -> 900, 2 -> 200, 5 -> 500, 7 -> 700).foreach {
        case (address, value) => serveRead(dut, address, value)
      }

      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(true.B)
      dut.io.out.bits.status.expect(StreamStatus.Success)
      dut.io.out.bits.destinationValid.expect(true.B)
      dut.io.out.bits.destinationBits.expect(900.U)
      Seq(200, 500, 700).zipWithIndex.foreach { case (value, index) =>
        dut.io.out.bits.operandBits(index).expect(value.U)
      }
      (3 until MaxOperands).foreach(index =>
        dut.io.out.bits.operandBits(index).expect(0.U))
      dut.io.out.bits.address.expect(9.U)
      dut.io.out.bits.kernelTag.expect(9.U)
      dut.io.out.bits.frameId.expect(23.U)
      for (_ <- 0 until 4) {
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.destinationBits.expect(900.U)
        dut.io.out.bits.operandBits(2).expect(700.U)
        dut.clock.step()
      }
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
  }

  it should "omit destination reads and reject noncanonical inactive lanes" in {
    test(new AddressedStencilContextGatherer(
      ScheduleLength, AddressSpaceSize, LevelCount, MaxOperands,
      KernelTagBits, DataWidth)) { dut =>
      initialize(dut)
      send(dut, destination = 11, operands = Seq(4),
        includeDestination = false)
      serveRead(dut, expectedAddress = 4, value = 404)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.destinationValid.expect(false.B)
      dut.io.out.bits.destinationBits.expect(0.U)
      dut.io.out.bits.operandBits(0).expect(404.U)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.ready.poke(false.B)

      send(dut, destination = 12, operands = Seq(3),
        includeDestination = true, noncanonicalLane = Some(5 -> 8))
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.isValid.expect(false.B)
      dut.io.out.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.readRequest.valid.expect(false.B)
      dut.io.out.bits.destinationBits.expect(0.U)
      (0 until MaxOperands).foreach(index =>
        dut.io.out.bits.operandBits(index).expect(0.U))
    }
  }
}
