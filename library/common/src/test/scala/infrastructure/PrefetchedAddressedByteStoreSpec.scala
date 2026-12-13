/*
 * ReMoZ | infrastructure | PrefetchedAddressedByteStoreSpec
 *
 * - Retain same-cycle register-store behavior.
 * - Prefetch sequential RAM bytes and reject stale cache aliases on seeks.
 */

package modularhwcomp.infrastructure

import chisel3._
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

/** Exercises sequential prefetch, stalls, and discontinuous parser seeks. */
class PrefetchedAddressedByteStoreSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "PrefetchedAddressedByteStore"

  private def initialize(dut: PrefetchedAddressedByteStore): Unit = {
    dut.io.writeEnable.poke(false.B)
    dut.io.lookupValid.poke(false.B)
    dut.io.consume.poke(false.B)
  }

  private def writeFixture(
      dut: PrefetchedAddressedByteStore,
      depth: Int
  ): Unit = {
    for (address <- 0 until depth) {
      dut.io.writeEnable.poke(true.B)
      dut.io.writeAddress.poke(address.U)
      dut.io.writeData.poke(((address * 17 + 3) & 0xff).U)
      dut.clock.step()
    }
    dut.io.writeEnable.poke(false.B)
  }

  private def read(
      dut: PrefetchedAddressedByteStore,
      address: Int,
      stallCycles: Int = 0,
      expectedOverride: Option[Int] = None
  ): (Int, Int) = {
    dut.io.lookupValid.poke(true.B)
    dut.io.lookupAddress.poke(address.U)
    dut.io.consume.poke(false.B)
    var waited = 0
    while (!dut.io.dataValid.peek().litToBoolean && waited < 20) {
      dut.clock.step()
      waited += 1
    }
    assert(dut.io.dataValid.peek().litToBoolean,
      s"address $address was not returned")
    val expected = expectedOverride.getOrElse((address * 17 + 3) & 0xff)
    assert(dut.io.data.peek().litValue == expected)

    for (_ <- 0 until stallCycles) {
      dut.clock.step()
      assert(dut.io.dataValid.peek().litToBoolean)
      assert(dut.io.data.peek().litValue == expected)
    }

    dut.io.consume.poke(true.B)
    dut.clock.step()
    dut.io.consume.poke(false.B)
    (expected, waited)
  }

  it should "retain same-cycle register-store behavior" in {
    test(new PrefetchedAddressedByteStore(16, useBlockRam = false)) { dut =>
      initialize(dut)
      writeFixture(dut, 16)

      val (_, waited) = read(dut, address = 7, stallCycles = 2)
      assert(waited == 0)
      read(dut, address = 1)
      read(dut, address = 15)
    }
  }

  it should "prefetch sequential RAM bytes and reject stale cache aliases on seeks" in {
    test(new PrefetchedAddressedByteStore(16, useBlockRam = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        writeFixture(dut, 16)

        val waits = Vector.newBuilder[Int]
        Vector(0, 1, 2, 3, 11, 4, 5, 15).foreach { address =>
          val (_, waited) = read(
            dut,
            address,
            stallCycles = if (address == 1) 3 else 0)
          waits += waited
        }

        val observed = waits.result()
        assert(observed.forall(_ < 20))
        // After the first miss, at least two sequential successors must come
        // from the speculative path rather than taking a longer miss path.
        assert(observed(1) <= observed.head)
        assert(observed(2) <= observed.head)
      }
  }

  for ((useBlockRam, prefetch, label) <- Seq(
      (false, true, "register control"),
      (true, false, "RAM without prefetch"),
      (true, true, "RAM with prefetch"))) {
    it should s"return a rewritten byte across separated phases in the $label" in {
      test(new PrefetchedAddressedByteStore(
          5, useBlockRam = useBlockRam,
          enableSequentialPrefetch = prefetch))
        .withAnnotations(if (useBlockRam)
          Seq(VerilatorBackendAnnotation) else Seq.empty) { dut =>
          initialize(dut)
          writeFixture(dut, 5)

          // Reading address zero permits the RAM treatment to retain an
          // unconsumed speculative line for address one.
          read(dut, address = 0, stallCycles = 4)
          dut.io.lookupValid.poke(false.B)
          dut.clock.step(4)

          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(1.U)
          dut.io.writeData.poke(0xa5.U)
          dut.clock.step()
          dut.io.writeEnable.poke(false.B)
          dut.clock.step(4)

          read(dut, address = 1, expectedOverride = Some(0xa5))

          // Repeat at the final address of a non-power-of-two store so address
          // truncation and next-address range checks are exercised together.
          read(dut, address = 3, stallCycles = 4)
          dut.io.lookupValid.poke(false.B)
          dut.clock.step(4)
          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(4.U)
          dut.io.writeData.poke(0x5a.U)
          dut.clock.step()
          dut.io.writeEnable.poke(false.B)
          dut.clock.step(4)
          read(dut, address = 4, expectedOverride = Some(0x5a))
        }
    }
  }

  it should "discard a prefetched response that returns during a rewrite" in {
    test(new PrefetchedAddressedByteStore(
        5, useBlockRam = true, enableSequentialPrefetch = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        writeFixture(dut, 5)

        // Establish a hit at address zero.  Consuming that hit issues the
        // speculative read of address one in the same cycle.
        dut.io.lookupValid.poke(true.B)
        dut.io.lookupAddress.poke(0.U)
        var waited = 0
        while (!dut.io.dataValid.peek().litToBoolean && waited < 20) {
          dut.clock.step()
          waited += 1
        }
        dut.io.dataValid.expect(true.B)
        dut.io.data.expect(3.U)
        dut.io.consume.poke(true.B)
        dut.clock.step()

        // Move to the retain phase immediately, while the synchronous
        // speculative response is pending.  That response belongs to the old
        // value epoch and must not refill the cache at this edge.
        dut.io.consume.poke(false.B)
        dut.io.lookupValid.poke(false.B)
        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(1.U)
        dut.io.writeData.poke(0xc3.U)
        dut.clock.step()
        dut.io.writeEnable.poke(false.B)
        dut.clock.step(4)

        read(dut, address = 1, expectedOverride = Some(0xc3))
      }
  }

  it should "clear cached and pending state on reset between epochs" in {
    test(new PrefetchedAddressedByteStore(
        5, useBlockRam = true, enableSequentialPrefetch = true))
      .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
        initialize(dut)
        writeFixture(dut, 5)
        read(dut, address = 0, stallCycles = 4)

        dut.io.lookupValid.poke(false.B)
        dut.reset.poke(true.B)
        dut.clock.step(2)
        dut.reset.poke(false.B)
        initialize(dut)

        dut.io.writeEnable.poke(true.B)
        dut.io.writeAddress.poke(1.U)
        dut.io.writeData.poke(0x7e.U)
        dut.clock.step()
        dut.io.writeEnable.poke(false.B)
        dut.clock.step(2)
        read(dut, address = 1, expectedOverride = Some(0x7e))
      }
  }

  it should "reject overlapping retain and replay phases" in {
    intercept[ChiselAssertionError] {
      test(new PrefetchedAddressedByteStore(
          5, useBlockRam = true, enableSequentialPrefetch = true))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          initialize(dut)
          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(1.U)
          dut.io.writeData.poke(0x44.U)
          dut.io.lookupValid.poke(true.B)
          dut.io.lookupAddress.poke(1.U)
          dut.clock.step()
        }
    }
  }

  for (lookahead <- Seq(false, true)) {
    it should s"forward exact RAM responses across stalls, rewrites and seeks (lookahead=$lookahead)" in {
      test(new PrefetchedAddressedByteStore(13, useBlockRam = true,
          enableSequentialPrefetch = lookahead, forwardRamResponse = true))
        .withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
          initialize(dut)
          writeFixture(dut, 13)
          val waits = (0 until 13).map(i => read(dut, i)._2)
          assert(waits.head == 1 && waits.tail.forall(_ == (if (lookahead) 0 else 1)))
          read(dut, 0, stallCycles = 5)
          dut.io.lookupValid.poke(false.B)
          dut.io.writeEnable.poke(true.B)
          dut.io.writeAddress.poke(1.U)
          dut.io.writeData.poke(0xc3.U)
          dut.clock.step()
          dut.io.writeEnable.poke(false.B)
          read(dut, 1, stallCycles = 3, expectedOverride = Some(0xc3))
          for (addr <- Seq(12, 0, 7, 4, 4, 12)) read(dut, addr, stallCycles = addr % 3)
        }
    }
  }
}
