/*
 * ReMoZ | spm | SpmConstructionExampleSpec
 *
 * Connect the sparse-map encoder directly to its inverse.
 * - Input: REMOZ_SPM_WORDS supplies UInt16 samples; REMOZ_SPM_BLOCK sets the block size.
 * - Check the accepted bytes against the reference encoding and the decoded samples
 *   against the input.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chisel3.util.Valid
import chiseltest._
import modularhwcomp.protocol.{ByteBeat,StreamStatus}
import modularhwcomp.testutil.ProtocolTestUtils.{pokeCommand,pokeSampleBeat}
import modularhwcomp.testutil.SparseMapGolden
import org.scalatest.flatspec.AnyFlatSpec
import scala.collection.mutable.ArrayBuffer

// Count a beat only when both sides accept it. Watching valid alone would
// record a stalled beat more than once. The tap never drives ready.
class ObservableSpmPair extends SparseMapRoundTripHarness() {
  val encoded = IO(Output(Valid(new ByteBeat(4))))
  encoded.valid := compressor.io.out.fire
  encoded.bits := compressor.io.out.bits
}

class SpmConstructionExampleSpec extends AnyFlatSpec with ChiselScalatestTester {
  it should "encode the user's samples and reconstruct them through the connected inverse" in {
    val default = "0,7,0,0,12,0,0,0"
    val words = sys.env.getOrElse("REMOZ_SPM_WORDS",default).split(",",-1).toVector.map(w => BigInt(w.trim))
    require(words.nonEmpty && words.size <= 256 && words.forall(w => w>=0 && w<=65535),
      "expected between 1 and 256 unsigned 16-bit words")
    val block = sys.env.getOrElse("REMOZ_SPM_BLOCK","8").toInt
    require(block >= 1 && block <= 8, "example supports runtime block size 1..8")
    val expected = SparseMapGolden.compress(words,16,block)
    test(new ObservableSpmPair) { dut =>
      val io = dut.io
      io.in.valid.poke(false.B)
      io.out.ready.poke(false.B)
      io.compressorResult.ready.poke(false.B)
      io.decompressorResult.ready.poke(false.B)
      pokeCommand(io.compressorCfg.bits.frame,1,words.size,words.size,16)
      io.compressorCfg.bits.blockSize.poke(block.U)
      pokeCommand(io.decompressorCfg.bits,1,0,words.size,16)
      io.decompressorCfg.bits.inputCountKnown.poke(false.B)
      io.compressorCfg.valid.poke(true.B)
      io.decompressorCfg.valid.poke(true.B)
      io.compressorCfg.ready.expect(true.B)
      io.decompressorCfg.ready.expect(true.B)
      dut.clock.step()
      io.compressorCfg.valid.poke(false.B)
      io.decompressorCfg.valid.poke(false.B)
      val bytes=ArrayBuffer.empty[Int]
      val restored=ArrayBuffer.empty[BigInt]
      var sent=0
      var cycles=0
      while (!(io.compressorResult.valid.peek().litToBoolean &&
          io.decompressorResult.valid.peek().litToBoolean) && cycles<30000) {
        io.in.valid.poke((sent<words.size).B)
        if(sent<words.size) pokeSampleBeat(io.in.bits,words(sent),sent==0,sent+1==words.size)
        io.out.ready.poke((cycles%5!=1).B)
        val accepted=sent<words.size && io.in.ready.peek().litToBoolean
        if(dut.encoded.valid.peek().litToBoolean) {
          val beat=dut.encoded.bits
          val lanes=beat.nBytes.peek().litValue.toInt
          assert(lanes>=1 && lanes<=4)
          beat.frameStart.expect(bytes.isEmpty.B)
          beat.frameEnd.expect((bytes.size+lanes==expected.size).B)
          val data=beat.data.peek().litValue
          for(i<-0 until lanes) bytes+=((data>>(8*i)) & 255).toInt
        }
        if(io.out.valid.peek().litToBoolean && io.out.ready.peek().litToBoolean) {
          io.out.bits.frameStart.expect(restored.isEmpty.B)
          io.out.bits.frameEnd.expect((restored.size+1==words.size).B)
          restored+=io.out.bits.samples(0).peek().litValue
        }
        dut.clock.step(); if(accepted) sent+=1; cycles+=1
      }
      assert(cycles<30000 && sent==words.size && bytes.toVector==expected && restored.toVector==words)
      io.compressorResult.bits.status.expect(StreamStatus.Success)
      io.decompressorResult.bits.status.expect(StreamStatus.Success)
      io.compressorResult.bits.outputBytes(0).expect(expected.size.U)
      io.compressorResult.ready.poke(true.B)
      io.decompressorResult.ready.poke(true.B)
      dut.clock.step()
      println(s"SPM1: ${words.size} UInt16 samples, block $block, ${bytes.size} complete frame bytes")
      println(bytes.map(b => f"$b%02x").mkString(" "))
      println("Restored: "+restored.mkString(", "))
    }
  }
}
