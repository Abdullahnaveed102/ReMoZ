/*
 * ReMoZ | bol1 | Binary32OddLatticeProofBlock
 *
 * - Inputs: command, scaledIn, rawResponse.
 * - Outputs: rawRead, decision, candidate.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  Binary32RneClassification,
  PositiveBinary32ErrorBoundDecoder,
  Signed64DyadicToBinary32Rne
}
import modularhwcomp.protocol.{
  Binary32BlockScaleDecision,
  Binary32DyadicConstants,
  Binary32ScaledInt64Beat,
  BlockTag,
  StreamStatus
}
import modularhwcomp.quantization.{
  Binary32ExactAbsoluteErrorChecker,
  Binary32OddLatticeRadiusDeriver,
  IterativeCheckedOddLatticeQuantizer
}

/** One atomic request for a checked, already-scaled binary32 block. */
final class Binary32OddLatticeProofCommand(val maxBlockSize: Int)
    extends Bundle {
  val scaleDecision = new Binary32BlockScaleDecision(maxBlockSize)
  val errorBoundBits = UInt(32.W)
}

/**
  * Addressed request to the parent-owned raw artifact.
  *
  * The explicit block identity prevents a live raw store for a different
  * transaction from being silently used as the proof reference.
  */
final class Binary32OddLatticeRawReadRequest(val maxBlockSize: Int)
    extends Bundle {
  private val addressBits = math.max(1, log2Ceil(maxBlockSize))
  val tag = new BlockTag
  val position = UInt(addressBits.W)
}

/** Full-tagged original binary32 word returned by the parent-owned raw store. */
final class Binary32OddLatticeRawReadResponse(val maxBlockSize: Int)
    extends Bundle {
  private val addressBits = math.max(1, log2Ceil(maxBlockSize))
  val tag = new BlockTag
  val position = UInt(addressBits.W)
  val storedBits = UInt(32.W)
}

/**
  * Block-atomic result of building and proving an odd-lattice candidate.
  *
  * candidateAvailable=false asks the parent to keep/select its raw artifact.
  * It does not transfer raw data. Candidate-only scale/base/step are canonical
  * zero on every rejected outcome.
  */
final class Binary32OddLatticeProofDecision(val maxBlockSize: Int)
    extends Bundle {
  val tag = new BlockTag
  val candidateAvailable = Bool()
  val selectionStatus = StreamStatus()
  val scale = SInt(9.W)
  val base = SInt(64.W)
  val step = UInt(64.W)
}

/**
  * One position of a proved, format-neutral candidate artifact.
  *
  * Numeric positions carry a UInt64 lattice code and canonical-zero bypass
  * bits. Exact bypass positions carry the original binary32 stored pattern and
  * a canonical-zero code. This record is deliberately not a byte format.
  */
final class Binary32OddLatticeCandidateBeat extends Bundle {
  val code = UInt(64.W)
  val bypassBits = UInt(32.W)
  val bypass = Bool()
  val nSamples = UInt(1.W)
  val frameStart = Bool()
  val frameEnd = Bool()
}

private final class Binary32OddLatticeStoredEntry extends Bundle {
  val scaledValue = SInt(64.W)
  val bypassBits = UInt(32.W)
  val bypass = Bool()
}

private final class Binary32OddLatticeCandidateEntry extends Bundle {
  val code = UInt(64.W)
  val bypassBits = UInt(32.W)
  val bypass = Bool()
}

/**
  * Block-atomic odd-lattice quantization and exact binary32 proof gate.
  *
  * The module begins at the successful exact signed-64 block-scaling boundary.
  * It buffers the complete scaled block, derives a mask-aware signed minimum,
  * quantizes numeric positions, rounds their reconstructed dyadics to binary32,
  * and proves each stored result against the parent-provided original word and
  * E. Bypass positions are copied exactly and never enter numeric arithmetic.
  *
  * No candidate beat is visible until the complete block has passed. Any
  * rejected outcome publishes one tagged decision and zero candidate beats;
  * the parent remains the sole owner of raw fallback and serialization.
  */
class Binary32OddLatticeProofBlock(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice proof block capacity must be in [1, 4096]"
  )

  private val addressBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val command = Flipped(
      Decoupled(new Binary32OddLatticeProofCommand(maxBlockSize))
    )
    val scaledIn = Flipped(Decoupled(new Binary32ScaledInt64Beat))
    val rawRead = Decoupled(
      new Binary32OddLatticeRawReadRequest(maxBlockSize)
    )
    val rawResponse = Flipped(
      Decoupled(new Binary32OddLatticeRawReadResponse(maxBlockSize))
    )
    val decision = Decoupled(
      new Binary32OddLatticeProofDecision(maxBlockSize)
    )
    val candidate = Decoupled(new Binary32OddLatticeCandidateBeat)
  })

  private object State extends ChiselEnum {
    val command, errorBoundDecode, errorBoundRequest, errorBoundResult, capture,
      processReadRequest, processReadResponse,
      rawReadRequest, rawReadResponse,
      sourceRneRequest, sourceRneResult,
      quantizerRequest, quantizerResult,
      reconstructionRneRequest, reconstructionRneResult,
      checkerRequest, checkerResult,
      decision, candidateReadRequest, candidateReadResponse,
      candidateHold = Value
  }

  private val stateReg = RegInit(State.command)
  private val tagReg = Reg(new BlockTag)
  private val errorBoundBitsReg = RegInit(0.U(32.W))
  private val errorBoundCoefficientReg =
    RegInit(0.S(Binary32DyadicConstants.CoefficientBits.W))
  private val errorBoundExponentReg =
    RegInit(0.S(Binary32DyadicConstants.ExponentBits.W))
  private val scaleReg = RegInit(0.S(9.W))
  private val baseReg = RegInit(0.S(64.W))
  private val radiusReg = RegInit(0.U(63.W))
  private val stepReg = RegInit(0.U(64.W))
  private val statusReg = RegInit(StreamStatus.Success)
  private val candidateAvailableReg = RegInit(false.B)
  private val errorBoundDomainValidReg = RegInit(false.B)

  private val captureIndexReg = RegInit(0.U(addressBits.W))
  private val processIndexReg = RegInit(0.U(addressBits.W))
  private val candidateIndexReg = RegInit(0.U(addressBits.W))
  private val hasNumericReg = RegInit(false.B)
  private val minimumReg = RegInit(0.S(64.W))
  private val protocolInvalidReg = RegInit(false.B)
  private val malformedReg = RegInit(false.B)

  private val processEntryReg =
    Reg(new Binary32OddLatticeStoredEntry)
  private val rawOriginalBitsReg = RegInit(0.U(32.W))
  private val quantizedCodeReg = RegInit(0.U(64.W))
  private val quantizedReconstructionReg = RegInit(0.S(64.W))
  private val reconstructedBitsReg = RegInit(0.U(32.W))
  private val candidateOutputReg =
    Reg(new Binary32OddLatticeCandidateEntry)

  private val scaledMemory =
    SyncReadMem(maxBlockSize, new Binary32OddLatticeStoredEntry)
  private val candidateMemory =
    SyncReadMem(maxBlockSize, new Binary32OddLatticeCandidateEntry)

  private val scaledReadData = scaledMemory.read(
    processIndexReg,
    stateReg === State.processReadRequest
  )
  private val candidateReadData = candidateMemory.read(
    candidateIndexReg,
    stateReg === State.candidateReadRequest
  )

  private val errorBoundDecoder =
    Module(new PositiveBinary32ErrorBoundDecoder)
  private val radiusDeriver =
    Module(new Binary32OddLatticeRadiusDeriver)
  private val quantizer =
    Module(new IterativeCheckedOddLatticeQuantizer)
  private val rneConverter =
    Module(new Signed64DyadicToBinary32Rne)
  private val checker =
    Module(new Binary32ExactAbsoluteErrorChecker)

  private def finiteNormal(word: UInt): Bool = {
    val exponent = word(30, 23)
    exponent =/= 0.U && exponent =/= 255.U
  }

  private def expectedStart(index: UInt): Bool =
    index === 0.U && tagReg.blockIndex === 0.U

  private def expectedEnd(index: UInt): Bool =
    index.pad(32) + 1.U >= tagReg.itemCount && tagReg.lastBlock

  private def reject(status: StreamStatus.Type): Unit = {
    candidateAvailableReg := false.B
    statusReg := status
    stateReg := State.decision
  }

  private def advanceAfterCandidateWrite(): Unit = {
    when(processIndexReg.pad(32) + 1.U >= tagReg.itemCount) {
      candidateAvailableReg := true.B
      statusReg := StreamStatus.Success
      stateReg := State.decision
    }.otherwise {
      processIndexReg := processIndexReg + 1.U
      stateReg := State.processReadRequest
    }
  }

  io.command.ready := stateReg === State.command
  io.scaledIn.ready := stateReg === State.capture

  io.rawRead.valid := stateReg === State.rawReadRequest
  io.rawRead.bits.tag := tagReg
  io.rawRead.bits.position := processIndexReg
  io.rawResponse.ready := stateReg === State.rawReadResponse

  io.decision.valid := stateReg === State.decision
  io.decision.bits.tag := tagReg
  io.decision.bits.candidateAvailable := candidateAvailableReg
  io.decision.bits.selectionStatus := statusReg
  io.decision.bits.scale :=
    Mux(candidateAvailableReg && hasNumericReg, scaleReg, 0.S)
  io.decision.bits.base :=
    Mux(candidateAvailableReg && hasNumericReg, baseReg, 0.S)
  io.decision.bits.step :=
    Mux(
      candidateAvailableReg,
      Mux(hasNumericReg, stepReg, 1.U(64.W)),
      0.U(64.W)
    )

  io.candidate.valid := stateReg === State.candidateHold
  io.candidate.bits.code := candidateOutputReg.code
  io.candidate.bits.bypassBits := candidateOutputReg.bypassBits
  io.candidate.bits.bypass := candidateOutputReg.bypass
  io.candidate.bits.nSamples := 1.U
  io.candidate.bits.frameStart := expectedStart(candidateIndexReg)
  io.candidate.bits.frameEnd := expectedEnd(candidateIndexReg)

  // Decode E first, then cross a real register boundary before issuing the
  // radius request.  Keeping these two reusable services in distinct cycles
  // avoids a decoder-to-variable-shift combinational path while retaining the
  // original stored E separately for every exact post-check.
  errorBoundDecoder.io.in.valid :=
    stateReg === State.errorBoundDecode
  errorBoundDecoder.io.in.bits := errorBoundBitsReg
  errorBoundDecoder.io.out.ready :=
    stateReg === State.errorBoundDecode

  radiusDeriver.io.in.valid :=
    stateReg === State.errorBoundRequest
  radiusDeriver.io.in.bits.coefficient :=
    errorBoundCoefficientReg
  radiusDeriver.io.in.bits.binaryExponent :=
    errorBoundExponentReg
  radiusDeriver.io.in.bits.blockScale := scaleReg
  radiusDeriver.io.out.ready := stateReg === State.errorBoundResult

  quantizer.io.in.valid := stateReg === State.quantizerRequest
  quantizer.io.in.bits.value := processEntryReg.scaledValue
  quantizer.io.in.bits.base := baseReg
  quantizer.io.in.bits.radius := radiusReg
  quantizer.io.in.bits.step := stepReg
  quantizer.io.out.ready := stateReg === State.quantizerResult

  private val sourceRne = stateReg === State.sourceRneRequest
  private val reconstructionRne =
    stateReg === State.reconstructionRneRequest
  rneConverter.io.in.valid := sourceRne || reconstructionRne
  rneConverter.io.in.bits.coefficient :=
    Mux(sourceRne, processEntryReg.scaledValue,
      quantizedReconstructionReg)
  rneConverter.io.in.bits.scale := scaleReg
  rneConverter.io.out.ready :=
    stateReg === State.sourceRneResult ||
      stateReg === State.reconstructionRneResult

  checker.io.in.valid := stateReg === State.checkerRequest
  checker.io.in.bits.originalBits := rawOriginalBitsReg
  checker.io.in.bits.reconstructedBits := reconstructedBitsReg
  checker.io.in.bits.errorBoundBits := errorBoundBitsReg
  checker.io.out.ready := stateReg === State.checkerResult

  when(io.command.fire) {
    tagReg := io.command.bits.scaleDecision.tag
    errorBoundBitsReg := io.command.bits.errorBoundBits
    errorBoundCoefficientReg := 0.S
    errorBoundExponentReg := 0.S
    scaleReg := io.command.bits.scaleDecision.scale
    baseReg := 0.S
    radiusReg := 0.U
    stepReg := 0.U
    candidateAvailableReg := false.B
    statusReg := StreamStatus.Success
    captureIndexReg := 0.U
    processIndexReg := 0.U
    candidateIndexReg := 0.U
    hasNumericReg := false.B
    minimumReg := 0.S
    protocolInvalidReg := false.B
    malformedReg := false.B

    val itemCountSupported =
      io.command.bits.scaleDecision.tag.itemCount >= 1.U &&
        io.command.bits.scaleDecision.tag.itemCount <= maxBlockSize.U
    val sourceSuccess =
      io.command.bits.scaleDecision.selectionStatus ===
        StreamStatus.Success
    val sourceConsistent =
      io.command.bits.scaleDecision.candidateAvailable === sourceSuccess
    val scaleSupported =
      io.command.bits.scaleDecision.scale >= (-149).S(9.W) &&
        io.command.bits.scaleDecision.scale <= 127.S(9.W)

    when(!itemCountSupported) {
      statusReg := StreamStatus.UnsupportedConfig
      stateReg := State.decision
    }.elsewhen(!sourceConsistent) {
      statusReg := StreamStatus.InternalError
      stateReg := State.decision
    }.elsewhen(!io.command.bits.scaleDecision.candidateAvailable) {
      statusReg := io.command.bits.scaleDecision.selectionStatus
      stateReg := State.decision
    }.elsewhen(!scaleSupported) {
      statusReg := StreamStatus.UnsupportedConfig
      stateReg := State.decision
    }.otherwise {
      stateReg := State.errorBoundDecode
    }
  }

  when(errorBoundDecoder.io.out.fire) {
    errorBoundDomainValidReg :=
      errorBoundDecoder.io.out.bits.isValid
    errorBoundCoefficientReg :=
      errorBoundDecoder.io.out.bits.coefficient
    errorBoundExponentReg :=
      errorBoundDecoder.io.out.bits.binaryExponent
    stateReg := State.errorBoundRequest
  }

  when(stateReg === State.errorBoundRequest &&
      radiusDeriver.io.in.fire) {
    stateReg := State.errorBoundResult
  }

  when(radiusDeriver.io.out.fire) {
    val eValid = errorBoundDomainValidReg
    val metadataValid = radiusDeriver.io.out.bits.metadataValid
    val capacityAvailable =
      radiusDeriver.io.out.bits.capacityAvailable

    radiusReg := Mux(
      eValid && metadataValid && capacityAvailable,
      radiusDeriver.io.out.bits.radius,
      0.U
    )
    stepReg := Mux(
      eValid && metadataValid && capacityAvailable,
      radiusDeriver.io.out.bits.step,
      0.U
    )
    statusReg := Mux(
      !eValid,
      StreamStatus.UnsupportedConfig,
      Mux(
        !metadataValid,
        StreamStatus.InternalError,
        Mux(
          !capacityAvailable,
          StreamStatus.CapacityExceeded,
          StreamStatus.Success
        )
      )
    )
    stateReg := State.capture
  }

  when(io.scaledIn.fire) {
    val last =
      captureIndexReg.pad(32) + 1.U >= tagReg.itemCount
    val protocolValid =
      io.scaledIn.bits.nSamples === 1.U &&
        io.scaledIn.bits.frameStart === expectedStart(captureIndexReg) &&
        io.scaledIn.bits.frameEnd === expectedEnd(captureIndexReg)
    val bypass = io.scaledIn.bits.bypass
    val fieldsValid = Mux(
      bypass,
      io.scaledIn.bits.scaledValue === 0.S &&
        !finiteNormal(io.scaledIn.bits.bypassBits),
      io.scaledIn.bits.scaledValue =/= 0.S &&
        io.scaledIn.bits.bypassBits === 0.U
    )

    val entry = Wire(new Binary32OddLatticeStoredEntry)
    entry.scaledValue := io.scaledIn.bits.scaledValue
    entry.bypassBits := io.scaledIn.bits.bypassBits
    entry.bypass := bypass
    scaledMemory.write(captureIndexReg, entry)

    val numeric = !bypass
    val nextHasNumeric = hasNumericReg || numeric
    val nextMinimum = Mux(
      !hasNumericReg,
      io.scaledIn.bits.scaledValue,
      Mux(
        numeric && io.scaledIn.bits.scaledValue < minimumReg,
        io.scaledIn.bits.scaledValue,
        minimumReg
      )
    )
    when(numeric) {
      hasNumericReg := true.B
      minimumReg := nextMinimum
    }

    val nextProtocolInvalid =
      protocolInvalidReg || !protocolValid
    val nextMalformed = malformedReg || !fieldsValid
    protocolInvalidReg := nextProtocolInvalid
    malformedReg := nextMalformed

    when(last) {
      baseReg := Mux(nextHasNumeric, nextMinimum, 0.S)
      processIndexReg := 0.U

      // Full-block structural validation wins. Invalid caller E then wins
      // over data-domain rejection; ordinary capacity is considered only
      // after the captured stream itself is valid.
      when(nextProtocolInvalid) {
        reject(StreamStatus.ProtocolViolation)
      }.elsewhen(statusReg === StreamStatus.UnsupportedConfig) {
        reject(StreamStatus.UnsupportedConfig)
      }.elsewhen(nextMalformed) {
        reject(StreamStatus.MalformedStream)
      }.elsewhen(statusReg =/= StreamStatus.Success) {
        reject(statusReg)
      }.otherwise {
        stateReg := State.processReadRequest
      }
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(stateReg === State.processReadRequest) {
    stateReg := State.processReadResponse
  }

  when(stateReg === State.processReadResponse) {
    processEntryReg := scaledReadData
    when(scaledReadData.bypass) {
      val candidate = Wire(new Binary32OddLatticeCandidateEntry)
      candidate.code := 0.U
      candidate.bypassBits := scaledReadData.bypassBits
      candidate.bypass := true.B
      candidateMemory.write(processIndexReg, candidate)
      advanceAfterCandidateWrite()
    }.otherwise {
      stateReg := State.rawReadRequest
    }
  }

  when(io.rawRead.fire) {
    stateReg := State.rawReadResponse
  }

  when(io.rawResponse.fire) {
    val identityMatches =
      io.rawResponse.bits.tag.frameId === tagReg.frameId &&
        io.rawResponse.bits.tag.blockIndex === tagReg.blockIndex &&
        io.rawResponse.bits.tag.itemCount === tagReg.itemCount &&
        io.rawResponse.bits.tag.lastBlock === tagReg.lastBlock &&
        io.rawResponse.bits.position === processIndexReg
    when(!identityMatches) {
      reject(StreamStatus.ProtocolViolation)
    }.elsewhen(!finiteNormal(io.rawResponse.bits.storedBits)) {
      // A numeric scaled position can originate only from a finite normal.
      reject(StreamStatus.InternalError)
    }.otherwise {
      rawOriginalBitsReg := io.rawResponse.bits.storedBits
      stateReg := State.sourceRneRequest
    }
  }

  when(rneConverter.io.in.fire) {
    when(sourceRne) {
      stateReg := State.sourceRneResult
    }.otherwise {
      stateReg := State.reconstructionRneResult
    }
  }

  when(stateReg === State.sourceRneResult &&
      rneConverter.io.out.fire) {
    val exactSourceMatches =
      rneConverter.io.out.bits.classification ===
        Binary32RneClassification.FiniteNormal &&
        rneConverter.io.out.bits.storedBits === rawOriginalBitsReg
    when(!exactSourceMatches) {
      // This indicates that the tagged raw artifact and exact scaler stream
      // were not produced from the same source position.
      reject(StreamStatus.InternalError)
    }.otherwise {
      stateReg := State.quantizerRequest
    }
  }

  when(quantizer.io.in.fire) {
    stateReg := State.quantizerResult
  }

  when(quantizer.io.out.fire) {
    when(!quantizer.io.out.bits.success) {
      when(quantizer.io.out.bits.status ===
          StreamStatus.ArithmeticOverflow) {
        reject(StreamStatus.ArithmeticOverflow)
      }.otherwise {
        // Radius/step and minimum-base invariants make configuration and
        // negative-delta failures impossible for a valid captured block.
        reject(StreamStatus.InternalError)
      }
    }.otherwise {
      quantizedCodeReg := quantizer.io.out.bits.code
      quantizedReconstructionReg :=
        quantizer.io.out.bits.reconstructed
      stateReg := State.reconstructionRneRequest
    }
  }

  when(stateReg === State.reconstructionRneResult &&
      rneConverter.io.out.fire) {
    when(rneConverter.io.out.bits.classification =/=
        Binary32RneClassification.FiniteNormal) {
      // The candidate cannot enter the checker's finite-normal operand
      // domain. This is an ordinary candidate-capacity rejection.
      reject(StreamStatus.CapacityExceeded)
    }.otherwise {
      reconstructedBitsReg := rneConverter.io.out.bits.storedBits
      stateReg := State.checkerRequest
    }
  }

  when(checker.io.in.fire) {
    stateReg := State.checkerResult
  }

  when(checker.io.out.fire) {
    val proofPassed =
      checker.io.out.bits.proofValid &&
        checker.io.out.bits.pass &&
        checker.io.out.bits.status === StreamStatus.Success
    val provedViolation =
      checker.io.out.bits.proofValid &&
        !checker.io.out.bits.pass &&
        checker.io.out.bits.status ===
          StreamStatus.ErrorBoundViolation

    when(proofPassed) {
      val candidate = Wire(new Binary32OddLatticeCandidateEntry)
      candidate.code := quantizedCodeReg
      candidate.bypassBits := 0.U
      candidate.bypass := false.B
      candidateMemory.write(processIndexReg, candidate)
      advanceAfterCandidateWrite()
    }.elsewhen(provedViolation) {
      reject(StreamStatus.ErrorBoundViolation)
    }.otherwise {
      // E and both operands were independently prevalidated. Any other
      // checker outcome signals a broken composition invariant.
      reject(StreamStatus.InternalError)
    }
  }

  when(io.decision.fire) {
    when(candidateAvailableReg) {
      candidateIndexReg := 0.U
      stateReg := State.candidateReadRequest
    }.otherwise {
      stateReg := State.command
    }
  }

  when(stateReg === State.candidateReadRequest) {
    stateReg := State.candidateReadResponse
  }

  when(stateReg === State.candidateReadResponse) {
    candidateOutputReg := candidateReadData
    stateReg := State.candidateHold
  }

  when(io.candidate.fire) {
    when(candidateIndexReg.pad(32) + 1.U >= tagReg.itemCount) {
      stateReg := State.command
    }.otherwise {
      candidateIndexReg := candidateIndexReg + 1.U
      stateReg := State.candidateReadRequest
    }
  }
}

object EmitBinary32OddLatticeProofBlock64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeProofBlock(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_proof_block64"
    )
  )
}
