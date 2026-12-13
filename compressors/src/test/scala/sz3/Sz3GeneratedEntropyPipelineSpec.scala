/*
 * ReMoZ | sz3 | Sz3GeneratedEntropyPipelineSpec
 *
 * - Histogram, build, encode, and decode reusable frames under stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.coding._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/**
  * Test-only two-pass SZ3 entropy composition.
  *
  * The first pass buffers quantization indices while building their histogram.
  * After the generated codebook is accepted by both entropy directions, the
  * buffered frame is replayed through encode and decode. A production design
  * can replace this register buffer with the project's shared blob storage.
  */
private class Sz3GeneratedEntropyRoundTripHarness(
    maxFrameSymbols: Int,
    maxAlphabetSize: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int
) extends Module {
  private val symbolBits = Sz3IntConstants.QuantIndexBits
  private val bufferIndexBits = math.max(1, log2Ceil(maxFrameSymbols))
  private val symbolCountBits = log2Ceil(maxFrameSymbols + 1)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SymbolHistogramConfig(
      symbolBits,
      maxFrameSymbols,
      maxAlphabetSize
    )))
    val in = Flipped(Decoupled(new Sz3QuantizationIndex))
    val out = Decoupled(new Sz3QuantizationIndex)
    val bitEnable = Input(Bool())
    val histogramError = Valid(StreamStatus())
    val builderError = Valid(StreamStatus())
    val encoderError = Valid(StreamStatus())
    val decoderError = Valid(StreamStatus())
  })

  val histogram = Module(new BoundedSymbolHistogram(
    symbolBits,
    maxFrameSymbols,
    maxAlphabetSize
  ))
  val builder = Module(new BoundedHuffmanCodebookBuilder(
    symbolBits,
    maxFrameSymbols,
    maxAlphabetSize,
    maxCodeEntries,
    maxCodeBits
  ))
  val collectAdapter = Module(new Sz3QuantIndexToEntropySymbol)
  val replayAdapter = Module(new Sz3QuantIndexToEntropySymbol)
  val encoder = Module(new HuffmanPrefixEncoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  ))
  val decoder = Module(new HuffmanPrefixDecoder(
    symbolBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  ))
  val inverseAdapter = Module(new Sz3EntropySymbolToQuantIndex)

  val frameBusyReg = RegInit(false.B)
  val collectingReg = RegInit(false.B)
  val replayActiveReg = RegInit(false.B)
  val frameSymbolCountReg = Reg(UInt(symbolCountBits.W))
  val writeIndexReg = RegInit(0.U(bufferIndexBits.W))
  val readIndexReg = RegInit(0.U(bufferIndexBits.W))
  val frameBuffer =
    Reg(Vec(maxFrameSymbols, UInt(symbolBits.W)))

  histogram.io.cfg.valid := io.cfg.valid && !frameBusyReg
  histogram.io.cfg.bits := io.cfg.bits
  io.cfg.ready := histogram.io.cfg.ready && !frameBusyReg

  collectAdapter.io.in.valid := io.in.valid && collectingReg
  collectAdapter.io.in.bits := io.in.bits
  io.in.ready := collectAdapter.io.in.ready && collectingReg
  histogram.io.in <> collectAdapter.io.out
  builder.io.in <> histogram.io.out

  encoder.io.codebook.valid :=
    builder.io.out.valid && decoder.io.codebook.ready
  decoder.io.codebook.valid :=
    builder.io.out.valid && encoder.io.codebook.ready
  encoder.io.codebook.bits := builder.io.out.bits
  decoder.io.codebook.bits := builder.io.out.bits
  builder.io.out.ready :=
    encoder.io.codebook.ready && decoder.io.codebook.ready

  replayAdapter.io.in.valid := replayActiveReg
  replayAdapter.io.in.bits.quantIndex := frameBuffer(readIndexReg)
  replayAdapter.io.in.bits.frameStart := readIndexReg === 0.U
  replayAdapter.io.in.bits.frameEnd :=
    readIndexReg === frameSymbolCountReg - 1.U
  encoder.io.in <> replayAdapter.io.out

  decoder.io.in.valid := encoder.io.out.valid && io.bitEnable
  decoder.io.in.bits := encoder.io.out.bits
  encoder.io.out.ready := decoder.io.in.ready && io.bitEnable
  inverseAdapter.io.in <> decoder.io.out
  io.out <> inverseAdapter.io.out

  io.histogramError := histogram.io.error
  io.builderError := builder.io.error
  io.encoderError := encoder.io.error
  io.decoderError := decoder.io.error

  when(io.cfg.fire) {
    frameBusyReg := true.B
    collectingReg := true.B
    replayActiveReg := false.B
    frameSymbolCountReg := io.cfg.bits.symbolCount
    writeIndexReg := 0.U
    readIndexReg := 0.U
  }

  when(io.in.fire) {
    frameBuffer(writeIndexReg) := io.in.bits.quantIndex
    when(writeIndexReg === frameSymbolCountReg - 1.U) {
      collectingReg := false.B
    }.otherwise {
      writeIndexReg := writeIndexReg + 1.U
    }
  }

  when(builder.io.out.fire) {
    replayActiveReg := true.B
    readIndexReg := 0.U
  }

  when(replayAdapter.io.in.fire) {
    when(readIndexReg === frameSymbolCountReg - 1.U) {
      replayActiveReg := false.B
    }.otherwise {
      readIndexReg := readIndexReg + 1.U
    }
  }

  when(io.out.fire && io.out.bits.frameEnd) {
    frameBusyReg := false.B
  }
}

/** Verifies the generated SZ3 entropy codebook in a complete inverse path. */
class Sz3GeneratedEntropyPipelineSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the generated SZ3 entropy mini-pipeline"

  it should "histogram, build, encode, and decode reusable frames under stalls" in {
    val maxFrame = 64
    val maxAlphabet = 8
    val maxEntries = 8
    val maxCodeBits = 8

    test(new Sz3GeneratedEntropyRoundTripHarness(
      maxFrame,
      maxAlphabet,
      maxEntries,
      maxCodeBits
    )) { dut =>
      val random = new Random(0x5234855)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      dut.io.bitEnable.poke(false.B)

      def runFrame(
          frameId: Int,
          alphabetOffset: Int,
          alphabetSize: Int,
          indices: Seq[Int]
      ): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(indices.size.U)
        dut.io.cfg.bits.alphabetOffset.poke(alphabetOffset.U)
        dut.io.cfg.bits.alphabetSize.poke(alphabetSize.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[(Int, Boolean, Boolean)]
        var sendIndex = 0
        var offering = false
        var cycles = 0
        while (observed.size < indices.size && cycles < 5000) {
          if (!offering && sendIndex < indices.size &&
              random.nextBoolean()) {
            offering = true
          }
          dut.io.in.valid.poke(offering.B)
          if (sendIndex < indices.size) {
            dut.io.in.bits.quantIndex.poke(indices(sendIndex).U)
            dut.io.in.bits.frameStart.poke((sendIndex == 0).B)
            dut.io.in.bits.frameEnd.poke(
              (sendIndex == indices.size - 1).B
            )
          }
          dut.io.bitEnable.poke(random.nextBoolean().B)
          dut.io.out.ready.poke(random.nextBoolean().B)

          dut.io.histogramError.valid.expect(false.B)
          dut.io.builderError.valid.expect(false.B)
          dut.io.encoderError.valid.expect(false.B)
          dut.io.decoderError.valid.expect(false.B)

          val inFire =
            offering && dut.io.in.ready.peek().litToBoolean
          val outFire =
            dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean
          if (outFire) {
            observed += ((
              dut.io.out.bits.quantIndex.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            ))
          }

          dut.clock.step()
          if (inFire) {
            sendIndex += 1
            offering = false
          }
          cycles += 1
        }

        assert(cycles < 5000)
        assert(sendIndex == indices.size)
        assert(observed.map(_._1).toSeq == indices)
        assert(observed.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == indices.size - 1)
        })

        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        dut.io.bitEnable.poke(false.B)
      }

      val centeredAlphabet = 32764 until 32772
      val centeredIndices = Seq.fill(32) {
        centeredAlphabet(random.nextInt(centeredAlphabet.size))
      }
      runFrame(
        frameId = 21,
        alphabetOffset = 32764,
        alphabetSize = 8,
        indices = centeredIndices
      )
      runFrame(
        frameId = 22,
        alphabetOffset = 0,
        alphabetSize = 1,
        indices = Seq.fill(13)(0)
      )
    }
  }
}
