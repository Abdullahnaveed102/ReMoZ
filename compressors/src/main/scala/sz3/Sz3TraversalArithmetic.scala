/*
 * ReMoZ | sz3 | Sz3TraversalArithmetic
 *
 * Stable traversal-facing interface for one forward SZ3 arithmetic profile.
 * - Definitions: Sz3ForwardTraversalArithmeticIO, HasSz3ForwardTraversalArithmeticIO,
 *   Sz3IntegerForwardTraversalArithmetic.
 */

package modularhwcomp.families.sz3

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/** Stable traversal-facing interface for one forward SZ3 arithmetic profile. */
final class Sz3ForwardTraversalArithmeticIO(val maxSamples: Int) extends Bundle {
  val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
  val in = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
  val out = Decoupled(new Sz3QuantizedSample)
  val error = Valid(StreamStatus())
}

/** Common Scala type for selectable forward arithmetic implementations. */
trait HasSz3ForwardTraversalArithmeticIO { this: Module =>
  val io: Sz3ForwardTraversalArithmeticIO
}

/** Existing signed-int32 predictor/quantizer behind the stable parent boundary. */
class Sz3IntegerForwardTraversalArithmetic(
    val maxSamples: Int = 64,
    val useIterativeQuantizer: Boolean = false
) extends Module with HasSz3ForwardTraversalArithmeticIO {
  val io = IO(new Sz3ForwardTraversalArithmeticIO(maxSamples))
  private val predictor = Module(new Sz3InterpolationPredictor(maxSamples))
  private val quantizer = Module(new Sz3LinearQuantizerSelectable(
    useIterativeDivider = useIterativeQuantizer
  ))

  predictor.io.in <> io.in
  quantizer.io.in <> predictor.io.out
  quantizer.io.cfg <> io.cfg
  io.out <> quantizer.io.out
  io.error := predictor.io.error
}

/**
  * Genuine IEEE-binary32 predictor/quantizer behind the same traversal shell.
  *
  * `cfg.absErrorBound` is physically a 32-bit field inherited from the internal
  * traversal boundary; in this profile it carries a positive finite nonzero
  * binary32 stored word. The typed public binary32 wrapper uses the unambiguous
  * name `errorBoundBits` and maps it here only inside the parent composition.
  */
class Sz3Binary32ForwardTraversalArithmetic(
    val maxSamples: Int = 64,
    val maxPredictableIndices: Int = 0,
    val expediteExactPredictionScale: Boolean = false,
    val portableNativeDecode: Boolean = false
) extends Module with HasSz3ForwardTraversalArithmeticIO {
  def this(samples: Int, indices: Int) = this(samples, indices, false, false)
  def this(samples: Int, indices: Int, fast: Boolean) = this(samples, indices, fast, false)
  require(maxPredictableIndices >= 0 && maxPredictableIndices <= 127)
  val io = IO(new Sz3ForwardTraversalArithmeticIO(maxSamples))
  private val predictor = Module(new Sz3Binary32InterpolationPredictor(expediteExactPredictionScale))
  private val quantizer = Module(new Sz3Binary32LinearQuantizer(portableNativeDecode))

  predictor.io.in.valid := io.in.valid
  io.in.ready := predictor.io.in.ready
  predictor.io.in.bits.originalBits := io.in.bits.originalValue
  predictor.io.in.bits.firstBits := io.in.bits.firstValue
  predictor.io.in.bits.secondBits := io.in.bits.secondValue
  predictor.io.in.bits.kind := io.in.bits.visit.kind
  predictor.io.in.bits.frameStart := io.in.bits.visit.frameStart
  predictor.io.in.bits.frameEnd := io.in.bits.visit.frameEnd
  quantizer.io.in <> predictor.io.out
  private val originalBitsReg = Reg(UInt(32.W))
  when(quantizer.io.in.fire) {
    originalBitsReg := predictor.io.out.bits.originalBits
  }
  // Upstream interp_linear1 promotes both products to double before adding.
  // Keep the per-stage tag aligned with each accepted request (the predictor
  // can already be working on the next visit while the quantizer is stalled).
  private val forcePortableRaw = if (portableNativeDecode) {
    val extrap = RegEnable(io.in.bits.visit.kind === Sz3InterpolationKind.LinearExtrapolate, io.in.fire)
    RegEnable(extrap && predictor.io.out.bits.arithmeticExceptionFlags.orR, quantizer.io.in.fire)
  } else false.B

  quantizer.io.cfg.valid := io.cfg.valid
  io.cfg.ready := quantizer.io.cfg.ready
  quantizer.io.cfg.bits.frameId := io.cfg.bits.frameId
  quantizer.io.cfg.bits.errorBoundBits := io.cfg.bits.absErrorBound

  io.out.valid := quantizer.io.out.valid && quantizer.io.out.bits.isValid
  quantizer.io.out.ready := Mux(
    quantizer.io.out.bits.isValid,
    io.out.ready,
    true.B
  )
  if (maxPredictableIndices == 0) {
    // The standalone traversal retains its original unrestricted semantics.
    io.out.bits.quantIndex := quantizer.io.out.bits.quantIndex
    io.out.bits.reconstructedValue := quantizer.io.out.bits.reconstructedBits
    io.out.bits.unpredictable := quantizer.io.out.bits.unpredictable
    io.out.bits.unpredictableValue := quantizer.io.out.bits.unpredictableBits
    io.out.bits.frameStart := quantizer.io.out.bits.frameStart
    io.out.bits.frameEnd := quantizer.io.out.bits.frameEnd
  } else {
    // The staged Huffman profile has a deliberately bounded alphabet. Keep a
    // frame-local first-seen palette of predictable indices and turn every
    // later unseen index into the existing exact-raw index-zero escape. This
    // guarantees that the entropy stage cannot exceed its code-entry bound;
    // the inverse and byte format need no special overflow mode.
    val entryCountBits = log2Ceil(maxPredictableIndices + 1)
    val palette = Reg(Vec(maxPredictableIndices, UInt(16.W)))
    val entryCountReg = RegInit(0.U(entryCountBits.W))
    val predictable =
      !forcePortableRaw && !quantizer.io.out.bits.unpredictable &&
        quantizer.io.out.bits.quantIndex =/= 0.U
    val matches = VecInit((0 until maxPredictableIndices).map { index =>
      index.U < entryCountReg &&
        palette(index) === quantizer.io.out.bits.quantIndex
    })
    val alreadyAdmitted = matches.asUInt.orR
    val paletteFull = entryCountReg === maxPredictableIndices.U
    val forceRaw = predictable && !alreadyAdmitted && paletteFull

    io.out.bits.quantIndex :=
      Mux(forceRaw, 0.U, quantizer.io.out.bits.quantIndex)
    io.out.bits.reconstructedValue :=
      Mux(forceRaw, originalBitsReg, quantizer.io.out.bits.reconstructedBits)
    io.out.bits.unpredictable :=
      Mux(forceRaw, true.B, quantizer.io.out.bits.unpredictable)
    io.out.bits.unpredictableValue :=
      Mux(forceRaw, originalBitsReg, quantizer.io.out.bits.unpredictableBits)
    io.out.bits.frameStart := quantizer.io.out.bits.frameStart
    io.out.bits.frameEnd := quantizer.io.out.bits.frameEnd

    when(io.cfg.fire) {
      entryCountReg := 0.U
    }
    when(io.out.fire && predictable && !alreadyAdmitted && !paletteFull) {
      palette(entryCountReg) := quantizer.io.out.bits.quantIndex
      entryCountReg := entryCountReg + 1.U
    }
  }

  // Native and RTL users can both decode the canonical index-zero escape.
  // Do not consume a scarce Huffman palette slot for an escaped visit.
  when(forcePortableRaw) {
    io.out.bits.quantIndex := 0.U
    io.out.bits.reconstructedValue := originalBitsReg
    io.out.bits.unpredictable := true.B
    io.out.bits.unpredictableValue := originalBitsReg
  }

  private val resultInvalid =
    quantizer.io.out.valid && !quantizer.io.out.bits.isValid
  io.error.valid := quantizer.io.cfgError.valid || resultInvalid
  io.error.bits := Mux(
    quantizer.io.cfgError.valid,
    quantizer.io.cfgError.bits,
    quantizer.io.out.bits.status
  )
}

/** Stable traversal-facing interface for one inverse SZ3 arithmetic profile. */
final class Sz3InverseTraversalArithmeticIO(val maxSamples: Int) extends Bundle {
  val cfg = Flipped(Decoupled(new Sz3IntQuantizerConfig))
  val operands = Flipped(Decoupled(new Sz3InterpolationOperands(maxSamples)))
  val index = Flipped(Decoupled(new Sz3QuantizationIndex))
  val unpredictable = Flipped(Decoupled(new Sz3UnpredictableValue))
  val out = Decoupled(new SampleBeat(1, Sz3IntConstants.SampleBits))
  val error = Valid(StreamStatus())
}

/** Common Scala type for selectable inverse arithmetic implementations. */
trait HasSz3InverseTraversalArithmeticIO { this: Module =>
  val io: Sz3InverseTraversalArithmeticIO
}

/** Existing signed-int32 prediction/join/reconstruction arithmetic boundary. */
class Sz3IntegerInverseTraversalArithmetic(
    val maxSamples: Int = 64,
    val usePipelinedReconstructor: Boolean = false
) extends Module with HasSz3InverseTraversalArithmeticIO {
  val io = IO(new Sz3InverseTraversalArithmeticIO(maxSamples))
  private val predictor = Module(new Sz3InterpolationPredictor(maxSamples))
  private val predictionQueue = Module(new Queue(new Sz3PredictionSample, 1))
  private val joiner = Module(new Sz3RecoverySampleJoiner)
  private val reconstructor = Module(new Sz3LinearReconstructorSelectable(
    usePipelined = usePipelinedReconstructor
  ))

  predictor.io.in <> io.operands
  predictionQueue.io.enq <> predictor.io.out
  joiner.io.prediction <> predictionQueue.io.deq
  joiner.io.index <> io.index
  joiner.io.unpredictable <> io.unpredictable
  reconstructor.io.in <> joiner.io.out
  reconstructor.io.cfg <> io.cfg
  io.out <> reconstructor.io.out

  io.error.valid := predictor.io.error.valid || joiner.io.error.valid ||
    reconstructor.io.error.valid
  io.error.bits := MuxCase(StreamStatus.InternalError, Seq(
    predictor.io.error.valid -> predictor.io.error.bits,
    joiner.io.error.valid -> joiner.io.error.bits,
    reconstructor.io.error.valid -> reconstructor.io.error.bits
  ))
}

/**
  * IEEE-binary32 prediction/join/reconstruction arithmetic boundary.
  *
  * The binary32-specific join retains arithmetic flags and raw IEEE patterns,
  * while the public sample stream remains the library's 32-bit stored-word
  * SampleBeat. Numeric interpretation is fixed by the typed parent contract.
  */
class Sz3Binary32InverseTraversalArithmetic(
    val maxSamples: Int = 64,
    val expediteExactPredictionScale: Boolean = false,
    val displacementSchedule:Sz3DisplacementSchedule=Sz3DisplacementSchedule.Serial
) extends Module with HasSz3InverseTraversalArithmeticIO {
  def this(samples:Int,fast:Boolean)=this(samples,fast,Sz3DisplacementSchedule.Serial)
  def this(samples: Int) = this(samples, false, Sz3DisplacementSchedule.Serial)
  val io = IO(new Sz3InverseTraversalArithmeticIO(maxSamples))
  private val predictor = Module(new Sz3Binary32InterpolationPredictor(expediteExactPredictionScale))
  private val joiner = Module(new Sz3Binary32RecoverySampleJoiner)
  private val reconstructor = Module(new Sz3Binary32LinearReconstructor(displacementSchedule))

  predictor.io.in.valid := io.operands.valid
  io.operands.ready := predictor.io.in.ready
  predictor.io.in.bits.originalBits := 0.U
  predictor.io.in.bits.firstBits := io.operands.bits.firstValue
  predictor.io.in.bits.secondBits := io.operands.bits.secondValue
  predictor.io.in.bits.kind := io.operands.bits.visit.kind
  predictor.io.in.bits.frameStart := io.operands.bits.visit.frameStart
  predictor.io.in.bits.frameEnd := io.operands.bits.visit.frameEnd

  joiner.io.prediction <> predictor.io.out
  joiner.io.index <> io.index
  joiner.io.unpredictable <> io.unpredictable
  reconstructor.io.in <> joiner.io.out
  reconstructor.io.cfg.valid := io.cfg.valid
  io.cfg.ready := reconstructor.io.cfg.ready
  reconstructor.io.cfg.bits.frameId := io.cfg.bits.frameId
  reconstructor.io.cfg.bits.errorBoundBits := io.cfg.bits.absErrorBound

  io.out.valid := reconstructor.io.out.valid &&
    reconstructor.io.out.bits.isValid
  reconstructor.io.out.ready := Mux(
    reconstructor.io.out.bits.isValid,
    io.out.ready,
    true.B
  )
  io.out.bits.samples(0) := reconstructor.io.out.bits.reconstructedBits
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart := reconstructor.io.out.bits.frameStart
  io.out.bits.frameEnd := reconstructor.io.out.bits.frameEnd

  private val resultInvalid =
    reconstructor.io.out.valid && !reconstructor.io.out.bits.isValid
  io.error.valid := joiner.io.error.valid || reconstructor.io.cfgError.valid ||
    reconstructor.io.error.valid || resultInvalid
  io.error.bits := MuxCase(StreamStatus.InternalError, Seq(
    joiner.io.error.valid -> joiner.io.error.bits,
    reconstructor.io.cfgError.valid -> reconstructor.io.cfgError.bits,
    reconstructor.io.error.valid -> reconstructor.io.error.bits,
    resultInvalid -> reconstructor.io.out.bits.status
  ))
}

object EmitSz3Binary32ForwardTraversalArithmetic extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32ForwardTraversalArithmetic(64),
    Array("--target-dir", "build/sz3_binary32_forward_traversal_arithmetic")
  )
}

object EmitSz3Binary32InverseTraversalArithmetic extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Sz3Binary32InverseTraversalArithmetic(64),
    Array("--target-dir", "build/sz3_binary32_inverse_traversal_arithmetic")
  )
}
