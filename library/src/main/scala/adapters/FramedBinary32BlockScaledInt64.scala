/*
 * ReMoZ | adapters | FramedBinary32BlockScaledInt64
 *
 * Shared exact arithmetic and record checks for the reciprocal block pair.
 * - Methods: requireCapacity, magnitude, fitsSigned64.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol.{
  Binary32BlockScaleDecision,
  Binary32CanonicalDyadicBeat,
  Binary32DyadicConstants,
  Binary32ScaledInt64Beat,
  BlockTag,
  StreamStatus
}

/** Shared exact arithmetic and record checks for the reciprocal block pair. */
private[adapters] object FramedBinary32BlockScaledInt64 {
  val Signed64PositiveLimit: BigInt = (BigInt(1) << 63) - 1
  val Signed64NegativeMagnitudeLimit: BigInt = BigInt(1) << 63

  def requireCapacity(maxBlockSize: Int): Unit =
    require(
      maxBlockSize >= 1 && maxBlockSize <= 4096,
      "binary32 signed-64 block capacity must be in [1, 4096]"
    )

  private val binary32Parameters =
    FloatingStoredPatternClassifier.requireParameters(ScalarFormat.binary32)

  /** Unsigned magnitude of one two's-complement value, including -2^63. */
  def magnitude(value: SInt): UInt = {
    val bits = value.asUInt
    Mux(value < 0.S, (~bits).asUInt + 1.U, bits)
  }

  /** Exact fit predicate for `coefficient << shift` in signed 64 bits. */
  def fitsSigned64(coefficient: SInt, shiftWide: SInt): Bool = {
    val shiftNonnegative = shiftWide >= 0.S
    val shiftBelow64 = shiftWide < 64.S
    val safeShift = shiftWide.asUInt(5, 0)
    val limit = Mux(
      coefficient < 0.S,
      Signed64NegativeMagnitudeLimit.U(64.W),
      Signed64PositiveLimit.U(64.W)
    )
    val allowedMagnitude = limit >> safeShift
    shiftNonnegative && shiftBelow64 &&
      magnitude(coefficient).pad(64) <= allowedMagnitude
  }

  /** Exact signed-64 shift, called only after [[fitsSigned64]] succeeds. */
  def scaleCoefficient(coefficient: SInt, shiftWide: SInt): SInt =
    (coefficient.pad(64).asUInt << shiftWide.asUInt(5, 0))(63, 0).asSInt

  final case class CanonicalizedScaled(
      coefficient: SInt,
      binaryExponent: SInt,
      canonical: Bool
  )

  /** Strip powers of two from one nonzero scaled integer exactly. */
  def canonicalizeScaled(value: SInt, scale: SInt): CanonicalizedScaled = {
    // A two's-complement integer and its absolute magnitude have the same
    // number of trailing zero bits.  Because 2^trailingZeros divides `value`,
    // an arithmetic shift produces the exact signed odd coefficient directly,
    // including -2^63 >> 63 == -1.  This avoids an otherwise redundant 64-bit
    // absolute-value carry chain followed by a second coefficient negation.
    val valueBits = value.asUInt
    val trailingZeros = PriorityEncoder(valueBits)
    val oddSigned64 = value >> trailingZeros
    val oddBits64 = oddSigned64.asUInt
    val upperCoefficientBits = oddBits64(63, 24)
    val coefficientFits = Mux(
      value < 0.S,
      upperCoefficientBits.andR,
      !upperCoefficientBits.orR
    )
    val coefficient = oddBits64(24, 0).asSInt
    val exponentWide = scale.pad(11) + trailingZeros.pad(11).asSInt
    val exponent = exponentWide(8, 0).asSInt
    val decoded = Binary32CanonicalDyadic.decodeLane(coefficient, exponent)
    CanonicalizedScaled(
      coefficient,
      exponent,
      value =/= 0.S && coefficientFits &&
        exponentWide >= Binary32CanonicalDyadic.MinimumBinaryExponent.S &&
        exponentWide <= Binary32CanonicalDyadic.MaximumBinaryExponent.S &&
        decoded.canonical
    )
  }

  def isNonFiniteNormal(storedBits: UInt): Bool =
    !FramedFloatingDomainBoundary.isFiniteNormal(
      storedBits,
      binary32Parameters
    )

  /** Canonical lane fields; protocol count and markers are checked separately. */
  def canonicalDyadicFields(beat: Binary32CanonicalDyadicBeat): Bool = {
    val bypass = beat.bypassMask(0)
    val decoded = Binary32CanonicalDyadic.decodeLane(
      beat.coefficient(0),
      beat.binaryExponent(0)
    )
    Mux(
      bypass,
      beat.coefficient(0) === 0.S &&
        beat.binaryExponent(0) === 0.S &&
        isNonFiniteNormal(beat.bypassBits(0)),
      beat.bypassBits(0) === 0.U && decoded.canonical &&
        FramedFloatingDomainBoundary.isFiniteNormal(
          decoded.storedBits,
          binary32Parameters
        )
    )
  }

  /**
    * A BlockTag ends a block; frame markers identify only first/last blocks of
    * the enclosing frame.  Interior block beats therefore carry no markers.
    */
  def canonicalMarkers(
      frameStart: Bool,
      frameEnd: Bool,
      index: UInt,
      tag: BlockTag
  ): Bool = {
    val first = index === 0.U
    val last = index +& 1.U >= tag.itemCount
    val expectedStart = first && tag.blockIndex === 0.U
    val expectedEnd = last && tag.lastBlock
    frameStart === expectedStart && frameEnd === expectedEnd
  }
}

/**
  * Block-atomic exact scaler from canonical binary32 dyadics to signed 64 bits.
  *
  * A backpressured BlockTag configures one bounded block.  The module captures
  * exactly `tag.itemCount` one-sample beats into `SyncReadMem`, chooses the
  * minimum numeric exponent as the exact common scale, and scans every numeric
  * value for full mathematical signed-64 fit before publishing anything.
  * Every configured block produces one tagged decision.  ProtocolViolation,
  * MalformedStream, and ArithmeticOverflow are operational failures (in that
  * precedence order) and emit no candidate data.  The parent owns raw fallback.
  */
class FramedCanonicalDyadicToScaledInt64(
    val maxBlockSize: Int = 64
) extends Module {
  FramedBinary32BlockScaledInt64.requireCapacity(maxBlockSize)

  private val addressBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new Binary32CanonicalDyadicBeat(lanes = 1)))
    val decision = Decoupled(new Binary32BlockScaleDecision(maxBlockSize))
    val out = Decoupled(new Binary32ScaledInt64Beat)
  })

  private val memory =
    SyncReadMem(maxBlockSize, new Binary32CanonicalDyadicBeat(lanes = 1))

  private val Seq(
    sConfig,
    sCapture,
    sScanRequest,
    sScanResponse,
    sDecision,
    sEmitRequest,
    sEmitResponse,
    sEmitHold
  ) = Enum(8)
  private val stateReg = RegInit(sConfig)

  private val tagReg = Reg(new BlockTag)
  private val captureIndexReg = RegInit(0.U(addressBits.W))
  private val scanIndexReg = RegInit(0.U(addressBits.W))
  private val emitIndexReg = RegInit(0.U(addressBits.W))
  private val minimumExponentReg =
    RegInit(0.S(Binary32DyadicConstants.ExponentBits.W))
  private val scaleReg =
    RegInit(0.S(Binary32DyadicConstants.ExponentBits.W))
  private val hasNumericReg = RegInit(false.B)
  private val overflowReg = RegInit(false.B)
  private val protocolInvalidReg = RegInit(false.B)
  private val malformedReg = RegInit(false.B)
  private val candidateAvailableReg = RegInit(false.B)
  private val selectionStatusReg = RegInit(StreamStatus.Success)
  private val outputReg = Reg(new Binary32ScaledInt64Beat)

  private val readRequest =
    stateReg === sScanRequest || stateReg === sEmitRequest
  private val readAddress = Mux(
    stateReg === sScanRequest,
    scanIndexReg,
    emitIndexReg
  )
  private val readData = memory.read(readAddress, readRequest)

  io.cfg.ready := stateReg === sConfig
  io.in.ready := stateReg === sCapture
  io.decision.valid := stateReg === sDecision
  io.decision.bits.tag := tagReg
  io.decision.bits.candidateAvailable := candidateAvailableReg
  io.decision.bits.selectionStatus := selectionStatusReg
  io.decision.bits.scale := Mux(candidateAvailableReg, scaleReg, 0.S)
  io.out.valid := stateReg === sEmitHold
  io.out.bits := outputReg

  when(io.cfg.fire) {
    tagReg := io.cfg.bits
    captureIndexReg := 0.U
    hasNumericReg := false.B
    overflowReg := false.B
    protocolInvalidReg := false.B
    malformedReg := false.B
    scaleReg := 0.S

    val supported = io.cfg.bits.itemCount >= 1.U &&
      io.cfg.bits.itemCount <= maxBlockSize.U
    when(supported) {
      stateReg := sCapture
    }.otherwise {
      candidateAvailableReg := false.B
      selectionStatusReg := StreamStatus.UnsupportedConfig
      stateReg := sDecision
    }
  }

  when(io.in.fire) {
    val protocolValid = io.in.bits.nSamples === 1.U &&
      FramedBinary32BlockScaledInt64.canonicalMarkers(
        io.in.bits.frameStart,
        io.in.bits.frameEnd,
        captureIndexReg,
        tagReg
      )
    val fieldsValid =
      FramedBinary32BlockScaledInt64.canonicalDyadicFields(io.in.bits)
    protocolInvalidReg := protocolInvalidReg || !protocolValid
    malformedReg := malformedReg || !fieldsValid

    memory.write(captureIndexReg, io.in.bits)
    val numeric = !io.in.bits.bypassMask(0)
    val exponent = io.in.bits.binaryExponent(0)
    val nextHasNumeric = hasNumericReg || numeric
    val nextMinimumExponent = Mux(
      !hasNumericReg,
      exponent,
      Mux(
        numeric && exponent < minimumExponentReg,
        exponent,
        minimumExponentReg
      )
    )
    when(numeric) {
      minimumExponentReg := nextMinimumExponent
      hasNumericReg := true.B
    }

    when(captureIndexReg +& 1.U >= tagReg.itemCount) {
      scaleReg := Mux(nextHasNumeric, nextMinimumExponent, 0.S)
      scanIndexReg := 0.U
      stateReg := sScanRequest
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(stateReg === sScanRequest) {
    stateReg := sScanResponse
  }

  when(stateReg === sScanResponse) {
    val numeric = !readData.bypassMask(0)
    val shiftWide =
      readData.binaryExponent(0).pad(11) - scaleReg.pad(11)
    val laneFits = !numeric ||
      FramedBinary32BlockScaledInt64.fitsSigned64(
        readData.coefficient(0),
        shiftWide
      )
    val nextOverflow = overflowReg || !laneFits
    overflowReg := nextOverflow

    when(scanIndexReg +& 1.U >= tagReg.itemCount) {
      val success =
        !protocolInvalidReg && !malformedReg && !nextOverflow
      candidateAvailableReg := success
      selectionStatusReg := Mux(
        protocolInvalidReg,
        StreamStatus.ProtocolViolation,
        Mux(
          malformedReg,
          StreamStatus.MalformedStream,
          Mux(
            nextOverflow,
            StreamStatus.ArithmeticOverflow,
            StreamStatus.Success
          )
        )
      )
      stateReg := sDecision
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
      stateReg := sScanRequest
    }
  }

  when(io.decision.fire) {
    when(candidateAvailableReg) {
      emitIndexReg := 0.U
      stateReg := sEmitRequest
    }.otherwise {
      stateReg := sConfig
    }
  }

  when(stateReg === sEmitRequest) {
    stateReg := sEmitResponse
  }

  when(stateReg === sEmitResponse) {
    val bypass = readData.bypassMask(0)
    val shiftWide =
      readData.binaryExponent(0).pad(11) - scaleReg.pad(11)
    outputReg.scaledValue := Mux(
      bypass,
      0.S,
      FramedBinary32BlockScaledInt64.scaleCoefficient(
        readData.coefficient(0),
        shiftWide
      )
    )
    outputReg.bypassBits := Mux(bypass, readData.bypassBits(0), 0.U)
    outputReg.bypass := bypass
    outputReg.nSamples := 1.U
    outputReg.frameStart := readData.frameStart
    outputReg.frameEnd := readData.frameEnd
    stateReg := sEmitHold
  }

  when(io.out.fire) {
    when(emitIndexReg +& 1.U >= tagReg.itemCount) {
      stateReg := sConfig
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
      stateReg := sEmitRequest
    }
  }
}

/**
  * Exact block-atomic inverse of [[FramedCanonicalDyadicToScaledInt64]].
  *
  * A successful tagged decision configures one scalar stream.  The inverse
  * buffers and validates the complete cfg-declared block before publishing its
  * reciprocal tagged decision or any dyadic output.  Invalid configuration,
  * protocol, or scaled records produce no partial output.
  */
class FramedScaledInt64ToCanonicalDyadic(
    val maxBlockSize: Int = 64
) extends Module {
  FramedBinary32BlockScaledInt64.requireCapacity(maxBlockSize)

  private val addressBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new Binary32BlockScaleDecision(maxBlockSize)))
    val in = Flipped(Decoupled(new Binary32ScaledInt64Beat))
    val decision = Decoupled(new Binary32BlockScaleDecision(maxBlockSize))
    val out = Decoupled(new Binary32CanonicalDyadicBeat(lanes = 1))
  })

  private val memory = SyncReadMem(maxBlockSize, new Binary32ScaledInt64Beat)

  private val Seq(
    sDescriptor,
    sCapture,
    sDecision,
    sEmitRequest,
    sEmitResponse,
    sEmitHold
  ) = Enum(6)
  private val stateReg = RegInit(sDescriptor)

  private val tagReg = Reg(new BlockTag)
  private val scaleReg =
    RegInit(0.S(Binary32DyadicConstants.ExponentBits.W))
  private val captureIndexReg = RegInit(0.U(addressBits.W))
  private val emitIndexReg = RegInit(0.U(addressBits.W))
  private val malformedReg = RegInit(false.B)
  private val protocolInvalidReg = RegInit(false.B)
  private val hasNumericReg = RegInit(false.B)
  private val candidateAvailableReg = RegInit(false.B)
  private val selectionStatusReg = RegInit(StreamStatus.Success)
  private val outputReg = Reg(new Binary32CanonicalDyadicBeat(lanes = 1))

  private val readRequest = stateReg === sEmitRequest
  private val readData = memory.read(emitIndexReg, readRequest)

  io.descriptor.ready := stateReg === sDescriptor
  io.in.ready := stateReg === sCapture
  io.decision.valid := stateReg === sDecision
  io.decision.bits.tag := tagReg
  io.decision.bits.candidateAvailable := candidateAvailableReg
  io.decision.bits.selectionStatus := selectionStatusReg
  io.decision.bits.scale := Mux(candidateAvailableReg, scaleReg, 0.S)
  io.out.valid := stateReg === sEmitHold
  io.out.bits := outputReg

  when(io.descriptor.fire) {
    tagReg := io.descriptor.bits.tag
    scaleReg := io.descriptor.bits.scale
    captureIndexReg := 0.U
    malformedReg := false.B
    protocolInvalidReg := false.B
    hasNumericReg := false.B

    val supported = io.descriptor.bits.candidateAvailable &&
      io.descriptor.bits.selectionStatus === StreamStatus.Success &&
      io.descriptor.bits.tag.itemCount >= 1.U &&
      io.descriptor.bits.tag.itemCount <= maxBlockSize.U &&
      io.descriptor.bits.scale >=
        Binary32CanonicalDyadic.MinimumBinaryExponent.S &&
      io.descriptor.bits.scale <=
        Binary32CanonicalDyadic.MaximumBinaryExponent.S
    when(supported) {
      stateReg := sCapture
    }.otherwise {
      candidateAvailableReg := false.B
      selectionStatusReg := StreamStatus.UnsupportedConfig
      stateReg := sDecision
    }
  }

  when(io.in.fire) {
    val expectedLast = captureIndexReg +& 1.U >= tagReg.itemCount
    val bypass = io.in.bits.bypass
    val canonicalized =
      FramedBinary32BlockScaledInt64.canonicalizeScaled(
        io.in.bits.scaledValue,
        scaleReg
      )
    val fieldsValid = Mux(
      bypass,
      io.in.bits.scaledValue === 0.S &&
        FramedBinary32BlockScaledInt64.isNonFiniteNormal(
          io.in.bits.bypassBits
        ),
      io.in.bits.bypassBits === 0.U && canonicalized.canonical
    )
    val protocolValid = io.in.bits.nSamples === 1.U &&
      FramedBinary32BlockScaledInt64.canonicalMarkers(
        io.in.bits.frameStart,
        io.in.bits.frameEnd,
        captureIndexReg,
        tagReg
      )
    val nextProtocolInvalid = protocolInvalidReg || !protocolValid
    val nextMalformed = malformedReg || !fieldsValid
    val nextHasNumeric = hasNumericReg || !bypass

    memory.write(captureIndexReg, io.in.bits)
    protocolInvalidReg := nextProtocolInvalid
    malformedReg := nextMalformed
    hasNumericReg := nextHasNumeric

    when(expectedLast) {
      val allBypassScaleValid = nextHasNumeric || scaleReg === 0.S
      val success = !nextProtocolInvalid && !nextMalformed &&
        allBypassScaleValid
      candidateAvailableReg := success
      selectionStatusReg := Mux(
        nextProtocolInvalid,
        StreamStatus.ProtocolViolation,
        Mux(
          !nextMalformed && !allBypassScaleValid,
          StreamStatus.MalformedStream,
          Mux(
            nextMalformed,
            StreamStatus.MalformedStream,
            StreamStatus.Success
          )
        )
      )
      stateReg := sDecision
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(io.decision.fire) {
    when(candidateAvailableReg) {
      emitIndexReg := 0.U
      stateReg := sEmitRequest
    }.otherwise {
      stateReg := sDescriptor
    }
  }

  when(stateReg === sEmitRequest) {
    stateReg := sEmitResponse
  }

  when(stateReg === sEmitResponse) {
    val canonicalized =
      FramedBinary32BlockScaledInt64.canonicalizeScaled(
        readData.scaledValue,
        scaleReg
      )
    outputReg.coefficient(0) := Mux(
      readData.bypass,
      0.S,
      canonicalized.coefficient
    )
    outputReg.binaryExponent(0) := Mux(
      readData.bypass,
      0.S,
      canonicalized.binaryExponent
    )
    outputReg.bypassBits(0) := Mux(
      readData.bypass,
      readData.bypassBits,
      0.U
    )
    outputReg.bypassMask := readData.bypass.asUInt
    outputReg.nSamples := 1.U
    outputReg.frameStart := readData.frameStart
    outputReg.frameEnd := readData.frameEnd
    stateReg := sEmitHold
  }

  when(io.out.fire) {
    when(emitIndexReg +& 1.U >= tagReg.itemCount) {
      stateReg := sDescriptor
    }.otherwise {
      emitIndexReg := emitIndexReg + 1.U
      stateReg := sEmitRequest
    }
  }
}

object EmitFramedCanonicalDyadicToScaledInt64Block64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedCanonicalDyadicToScaledInt64(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/framed_canonical_dyadic_to_scaled_int64_block64"
    )
  )
}

object EmitFramedScaledInt64ToCanonicalDyadicBlock64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FramedScaledInt64ToCanonicalDyadic(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/framed_scaled_int64_to_canonical_dyadic_block64"
    )
  )
}
