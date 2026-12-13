/*
 * ReMoZ | coding | SmallDictionaryCodecSpec
 *
 * - Emit exact hit indices and explicit canonical misses.
 * - Round-trip hits and misses under randomized stalls.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util.Decoupled
import chiseltest._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable
import scala.util.Random

private class SmallDictionaryRoundTrip(
    parameters: SmallDictionaryCodecParameters
) extends Module {
  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SmallDictionaryEncodeRequest(parameters)))
    val out = Decoupled(new SmallDictionaryEncodeRequest(parameters))
  })
  private val encoder = Module(new SmallDictionaryEncoder(parameters))
  private val decoder = Module(new SmallDictionaryDecoder(parameters))
  encoder.io.in <> io.in
  decoder.io.in <> encoder.io.out
  io.out <> decoder.io.out
}

class SmallDictionaryCodecSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "SmallDictionaryCodec"

  private val parameters = AlpRdSmallDictionaryParameters.binary32

  private def pokeRequest(
      dut: SmallDictionaryEncoder,
      key: Int,
      dictionary: Vector[Int],
      count: Int,
      valid: Boolean = true
  ): Unit = {
    dut.io.in.bits.key.poke(key.U)
    dut.io.in.bits.entryCount.poke(count.U)
    dut.io.in.bits.isValid.poke(valid.B)
    for (index <- 0 until parameters.maximumEntries)
      dut.io.in.bits.dictionary(index).poke(
        (if (index < dictionary.size) dictionary(index) else 0).U)
  }

  it should "emit exact hit indices and explicit canonical misses" in {
    test(new SmallDictionaryEncoder(parameters)) { dut =>
      val dictionary = Vector(0x7e, 0x7d, 0x71, 0x73, 0x72, 0x6c, 0x6f, 0x6b)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      dictionary.zipWithIndex.foreach { case (key, index) =>
        pokeRequest(dut, key, dictionary, dictionary.size)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.dictionaryIndex.expect(index.U)
        dut.io.out.bits.isException.expect(false.B)
        dut.io.out.bits.exceptionKey.expect(0.U)
        dut.io.out.bits.isValid.expect(true.B)
        dut.clock.step()
      }

      pokeRequest(dut, 0x70, dictionary, dictionary.size)
      dut.io.in.valid.poke(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      // Full eight-entry ALP-RD dictionaries truncate sentinel 8 to code 0.
      dut.io.out.bits.dictionaryIndex.expect(0.U)
      dut.io.out.bits.isException.expect(true.B)
      dut.io.out.bits.exceptionKey.expect(0x70.U)
      dut.io.out.bits.isValid.expect(true.B)
    }
  }

  it should "round-trip hits and misses under randomized stalls" in {
    test(new SmallDictionaryRoundTrip(parameters)) { dut =>
      val random = new Random(0x44494354L)
      final case class Request(key: Int, dictionary: Vector[Int], count: Int)
      val requests = Vector.fill(1024) {
        val count = 1 + random.nextInt(8)
        val dictionary = random.shuffle((0 until 256).toVector).take(count)
        val key =
          if (random.nextBoolean()) dictionary(random.nextInt(count))
          else (256 + random.nextInt(65536 - 256))
        Request(key, dictionary, count)
      }
      val expected = mutable.Queue.from(requests)
      var sourceIndex = 0
      var holding = false
      var cycles = 0
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.clock.step()

      while (expected.nonEmpty && cycles < 20000) {
        if (!holding && sourceIndex < requests.size &&
            random.nextInt(4) != 0)
          holding = true
        dut.io.in.valid.poke(holding.B)
        if (sourceIndex < requests.size) {
          val request = requests(sourceIndex)
          dut.io.in.bits.key.poke(request.key.U)
          dut.io.in.bits.entryCount.poke(request.count.U)
          dut.io.in.bits.isValid.poke(true.B)
          for (index <- 0 until parameters.maximumEntries)
            dut.io.in.bits.dictionary(index).poke(
              (if (index < request.count)
                request.dictionary(index) else 0).U)
        }
        val ready = random.nextInt(3) != 0
        dut.io.out.ready.poke(ready.B)
        val inputFire = holding && dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean && ready) {
          val request = expected.dequeue()
          dut.io.out.bits.key.expect(request.key.U)
          dut.io.out.bits.entryCount.expect(request.count.U)
          dut.io.out.bits.isValid.expect(true.B)
          for (index <- 0 until parameters.maximumEntries)
            dut.io.out.bits.dictionary(index).expect(
              (if (index < request.count)
                request.dictionary(index) else 0).U)
        }
        dut.clock.step()
        if (inputFire) {
          sourceIndex += 1
          holding = false
        }
        cycles += 1
      }
      assert(cycles < 20000)
      assert(sourceIndex == requests.size)
      assert(expected.isEmpty)
    }
  }

  it should "reject duplicate or nonzero-unused dictionaries" in {
    test(new SmallDictionaryEncoder(parameters)) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      for ((dictionary, count) <- Seq(
        (Vector(1, 1), 2),
        (Vector(1, 2, 9), 2)
      )) {
        pokeRequest(dut, 1, dictionary, count)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.dictionaryIndex.expect(0.U)
        dut.io.out.bits.isException.expect(false.B)
        dut.io.out.bits.exceptionKey.expect(0.U)
        dut.io.out.bits.entryCount.expect(0.U)
        dut.io.out.bits.isValid.expect(false.B)
        dut.clock.step()
      }
    }
  }

  it should "reject malformed hit and exception records in the decoder" in {
    test(new SmallDictionaryDecoder(parameters)) { dut =>
      val dictionary = Vector(10, 20, 30)
      dut.io.out.ready.poke(true.B)
      dut.io.in.valid.poke(false.B)
      dut.clock.step()

      def send(index: Int, exception: Boolean, exceptionKey: Int): Unit = {
        dut.io.in.bits.dictionaryIndex.poke(index.U)
        dut.io.in.bits.isException.poke(exception.B)
        dut.io.in.bits.exceptionKey.poke(exceptionKey.U)
        dut.io.in.bits.entryCount.poke(dictionary.size.U)
        dut.io.in.bits.isValid.poke(true.B)
        for (slot <- 0 until parameters.maximumEntries)
          dut.io.in.bits.dictionary(slot).poke(
            (if (slot < dictionary.size) dictionary(slot) else 0).U)
        dut.io.in.valid.poke(true.B)
        dut.clock.step()
        dut.io.in.valid.poke(false.B)
        dut.io.out.valid.expect(true.B)
      }

      send(index = 3, exception = false, exceptionKey = 0)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      send(index = 3, exception = true, exceptionKey = 20)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      send(index = 2, exception = true, exceptionKey = 40)
      dut.io.out.bits.isValid.expect(false.B)
      dut.clock.step()

      send(index = 3, exception = true, exceptionKey = 40)
      dut.io.out.bits.key.expect(40.U)
      dut.io.out.bits.isValid.expect(true.B)
    }
  }
}
