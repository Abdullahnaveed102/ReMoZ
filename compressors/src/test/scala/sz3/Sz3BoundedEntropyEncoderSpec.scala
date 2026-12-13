/*
 * ReMoZ | sz3 | Sz3BoundedEntropyEncoderSpec
 *
 * - Round-trip changing frames under independent stalls.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.coding.HuffmanMsbByteDecoder
import modularhwcomp.formats.sz3.Sz3HuffmanTreeToCodebook
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

/** Test-only composition of the complete bounded SZ3 entropy middle pair. */
private class Sz3BoundedEntropyRoundTripHarness(
    maxFrameSymbols: Int,
    maxCodeEntries: Int,
    maxCodeBits: Int,
    useIterativeHuffmanBuilder: Boolean,
    usePipelinedSparseHistogram: Boolean,
    useParentTableCodebookConverter: Boolean,
    useEagerCaptureDenseSideReader: Boolean,
    useTrustedCodebookHandoff: Boolean,
    useExplicitBlockRamByteStorage: Boolean,
    useExplicitBlockRamSymbolReplayStorage: Boolean
) extends Module {
  private val maxEntropyBits = maxFrameSymbols * maxCodeBits
  private val maxEntropyBytes = (maxEntropyBits + 7) / 8

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseSymbolHistogramConfig(
      Sz3IntConstants.QuantIndexBits,
      maxFrameSymbols,
      maxCodeEntries
    )))
    val in = Flipped(Decoupled(new Sz3QuantizationIndex))
    val out = Decoupled(new Sz3QuantizationIndex)
    val busy = Output(Bool())
    val forwardError = Valid(StreamStatus())
    val treeError = Valid(StreamStatus())
    val decoderError = Valid(StreamStatus())
  })

  val forward = Module(new Sz3BoundedEntropyEncoder(
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    useIterativeHuffmanBuilder = useIterativeHuffmanBuilder,
    usePipelinedSparseHistogram = usePipelinedSparseHistogram,
    useParentTableCodebookConverter = useParentTableCodebookConverter,
    useEagerCaptureDenseSideReader = useEagerCaptureDenseSideReader,
    useTrustedCodebookHandoff = useTrustedCodebookHandoff,
    useExplicitBlockRamByteStorage = useExplicitBlockRamByteStorage,
    useExplicitBlockRamSymbolReplayStorage =
      useExplicitBlockRamSymbolReplayStorage
  ))
  val treeConverter = Module(new Sz3HuffmanTreeToCodebook(
    Sz3IntConstants.QuantIndexBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits
  ))
  val decoder = Module(new HuffmanMsbByteDecoder(
    Sz3IntConstants.QuantIndexBits,
    maxFrameSymbols,
    maxCodeEntries,
    maxCodeBits,
    maxEntropyBytes
  ))
  val inverse = Module(new Sz3EntropySymbolToQuantIndex)

  forward.io.cfg <> io.cfg
  forward.io.in <> io.in
  treeConverter.io.in <> forward.io.tree

  val pairValid =
    treeConverter.io.out.valid && forward.io.info.valid
  decoder.io.codebook.valid := pairValid
  decoder.io.codebook.bits := treeConverter.io.out.bits
  decoder.io.cfg.valid := pairValid
  decoder.io.cfg.bits.frameId := forward.io.info.bits.frameId
  decoder.io.cfg.bits.byteCount := forward.io.info.bits.byteCount
  treeConverter.io.out.ready :=
    forward.io.info.valid &&
      decoder.io.codebook.ready && decoder.io.cfg.ready
  forward.io.info.ready :=
    treeConverter.io.out.valid &&
      decoder.io.codebook.ready && decoder.io.cfg.ready

  decoder.io.in <> forward.io.out
  inverse.io.in <> decoder.io.out
  io.out <> inverse.io.out

  io.busy := forward.io.busy
  io.forwardError := forward.io.error
  io.treeError := treeConverter.io.error
  io.decoderError := decoder.io.error
}

/** Proves generated tree, variable bit packing, and byte-count inverse agree. */
class Sz3BoundedEntropyEncoderSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the bounded SZ3 entropy middle pair"

  it should "round-trip changing frames under independent stalls" in {
    val maxFrame = 32
    val maxEntries = 8
    val maxCodeBits = 8

    val recipes = Seq(
      (false, false, false, false, false, false, false),
      (true, false, false, false, false, false, false),
      (true, true, false, false, false, false, false),
      (true, true, true, false, false, false, false),
      (true, true, true, true, false, false, false),
      (true, true, true, true, true, false, false),
      (true, true, true, true, true, true, false),
      (true, true, true, true, true, true, true)
    )
    val explicitOnly =
      sys.env.get("SZ3_EXPLICIT_ENTROPY_ONLY").contains("1")
    recipes.filter(recipe => !explicitOnly || recipe._7).foreach {
      case (
          useIterativeHuffmanBuilder,
          usePipelinedSparseHistogram,
          useParentTableCodebookConverter,
          useEagerCaptureDenseSideReader,
          useTrustedCodebookHandoff,
          useExplicitBlockRamByteStorage,
          useExplicitBlockRamSymbolReplayStorage
      ) =>
    test(new Sz3BoundedEntropyRoundTripHarness(
      maxFrame,
      maxEntries,
      maxCodeBits,
      useIterativeHuffmanBuilder,
      usePipelinedSparseHistogram,
      useParentTableCodebookConverter,
      useEagerCaptureDenseSideReader,
      useTrustedCodebookHandoff,
      useExplicitBlockRamByteStorage,
      useExplicitBlockRamSymbolReplayStorage
    )).withAnnotations(
      if (useExplicitBlockRamByteStorage || useExplicitBlockRamSymbolReplayStorage)
        Seq(
          VerilatorBackendAnnotation,
          VerilatorFlags(Seq("--output-split", "0"))
        )
      else Seq.empty
    ) { dut =>
      val random = new Random(0x534245)
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)

      def runFrame(
          frameId: Int,
          values: Seq[Int]
      ): Unit = {
        dut.io.cfg.bits.frameId.poke(frameId.U)
        dut.io.cfg.bits.symbolCount.poke(values.size.U)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)
        dut.io.busy.expect(true.B)

        val observed =
          ArrayBuffer.empty[(Int, Boolean, Boolean)]
        var send = 0
        var offering = false
        var cycles = 0
        while (observed.size < values.size && cycles < 10000) {
          if (!offering && send < values.size &&
              random.nextBoolean()) {
            offering = true
          }
          dut.io.in.valid.poke(offering.B)
          if (send < values.size) {
            dut.io.in.bits.quantIndex.poke(values(send).U)
            dut.io.in.bits.frameStart.poke((send == 0).B)
            dut.io.in.bits.frameEnd.poke(
              (send == values.size - 1).B
            )
          }
          val outReady = random.nextBoolean()
          dut.io.out.ready.poke(outReady.B)

          dut.io.forwardError.valid.expect(false.B)
          dut.io.treeError.valid.expect(false.B)
          assert(
            !dut.io.decoderError.valid.peek().litToBoolean,
            s"decoder error in frame $frameId at cycle $cycles: " +
              dut.io.decoderError.bits.peek().litValue
          )
          val inFire =
            offering && dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean && outReady) {
            observed += ((
              dut.io.out.bits.quantIndex.peek().litValue.toInt,
              dut.io.out.bits.frameStart.peek().litToBoolean,
              dut.io.out.bits.frameEnd.peek().litToBoolean
            ))
          }
          dut.clock.step()
          if (inFire) {
            send += 1
            offering = false
          }
          cycles += 1
        }

        assert(cycles < 10000)
        assert(send == values.size)
        assert(observed.map(_._1).toSeq == values)
        assert(observed.zipWithIndex.forall {
          case ((_, start, end), index) =>
            start == (index == 0) && end == (index == values.size - 1)
        })
        dut.io.in.valid.poke(false.B)
        dut.io.out.ready.poke(false.B)
        var drain = 0
        while (dut.io.busy.peek().litToBoolean && drain < 20) {
          dut.clock.step()
          drain += 1
        }
        dut.io.busy.expect(false.B)
      }

      // A rejected command must not leave any child or local reservation
      // active; the two clean frames below are the recovery proof.
      dut.io.cfg.bits.frameId.poke(29.U)
      dut.io.cfg.bits.symbolCount.poke(0.U)
      dut.io.cfg.valid.poke(true.B)
      dut.io.cfg.ready.expect(true.B)
      dut.io.forwardError.valid.expect(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.busy.expect(false.B)
      dut.clock.step()

      val alphabet =
        Seq(0, 7, 104, 32764, 32768, 32771, 60000, 65535)
      val values =
        Seq.fill(24)(alphabet(random.nextInt(alphabet.size)))
      runFrame(30, values)
    }
    }
  }
}
