/*
 * ReMoZ | bol1 | Binary32OddLatticeCandidateReconstructor
 *
 * - Inputs: descriptor (Binary32OddLatticeProofDecision), candidate
 *   (Binary32OddLatticeCandidateBeat).
 * - Outputs: decision (Binary32OddLatticeReconstructionDecision), reconstructed
 *   (SampleBeat).
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.{
  Binary32RneClassification,
  Signed64DyadicToBinary32Rne
}
import modularhwcomp.protocol.{BlockTag, SampleBeat, StreamStatus}
import modularhwcomp.quantization.EarlyTerminatingCheckedUnsignedProductToSigned64

/**
  * Block-atomic outcome from the format-neutral odd-lattice inverse.
  *
  * `reconstructedAvailable` is true exactly when a complete reconstructed
  * stored-binary32 block follows.  The tag is retained on every outcome so a
  * parent can associate a rejection with the matching encoded artifact.
  */
final class Binary32OddLatticeReconstructionDecision(
    val maxBlockSize: Int
) extends Bundle {
  require(
    maxBlockSize >= 1,
    "binary32 odd-lattice reconstruction capacity must be positive"
  )

  val tag = new BlockTag
  val reconstructedAvailable = Bool()
  val reconstructionStatus = StreamStatus()
}

/**
  * Checked, block-atomic inverse for a proved odd-lattice candidate artifact.
  *
  * Numeric records reconstruct `base + code * step` with the shared exact
  * early-terminating checked product and then convert the signed dyadic to IEEE binary32
  * with round-to-nearest/ties-to-even.  Exact-bypass records copy their stored
  * binary32 pattern without entering numeric arithmetic.  A numeric result is
  * accepted only when it is finite normal; bypass records must hold a
  * non-finite-normal word and canonical-zero code.
  *
  * The complete reconstructed block is held in SyncReadMem.  No output sample
  * becomes visible until every candidate position has been accepted and
  * validated.  On any failure the module drains the commanded candidate
  * extent, reports one tagged unavailable decision, and leaks no partial
  * reconstruction.  Descriptor rejections do not consume candidate input.
  *
  * The output uses the library's standard SampleBeat(1, 32) boundary.  Each
  * sample is the exact stored IEEE-binary32 word; using a sample boundary is
  * truthful without claiming that downstream logic performs floating-point
  * arithmetic.
  */
class Binary32OddLatticeCandidateReconstructor(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "binary32 odd-lattice reconstructor capacity must be in [1, 4096]"
  )

  private val addressBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val descriptor = Flipped(
      Decoupled(new Binary32OddLatticeProofDecision(maxBlockSize))
    )
    val candidate = Flipped(
      Decoupled(new Binary32OddLatticeCandidateBeat)
    )
    val decision = Decoupled(
      new Binary32OddLatticeReconstructionDecision(maxBlockSize)
    )
    val reconstructed = Decoupled(new SampleBeat(1, 32))
  })

  private object State extends ChiselEnum {
    val descriptor, candidate, productRequest, productResult,
      rneRequest, rneResult, drain, decision,
      outputReadRequest, outputReadResponse, outputHold = Value
  }

  private val stateReg = RegInit(State.descriptor)
  private val tagReg = Reg(new BlockTag)
  private val scaleReg = RegInit(0.S(9.W))
  private val baseReg = RegInit(0.S(64.W))
  private val stepReg = RegInit(0.U(64.W))
  private val inputIndexReg = RegInit(0.U(addressBits.W))
  private val outputIndexReg = RegInit(0.U(addressBits.W))
  private val codeReg = RegInit(0.U(64.W))
  private val reconstructionCoefficientReg = RegInit(0.S(64.W))

  private val reconstructedAvailableReg = RegInit(false.B)
  private val statusReg = RegInit(StreamStatus.Success)
  private val protocolInvalidReg = RegInit(false.B)
  private val malformedReg = RegInit(false.B)
  private val failureStatusReg = RegInit(StreamStatus.Success)
  private val outputWordReg = RegInit(0.U(32.W))
  private val hasNumericReg = RegInit(false.B)

  private val reconstructedMemory = SyncReadMem(maxBlockSize, UInt(32.W))
  private val reconstructedReadData = reconstructedMemory.read(
    outputIndexReg,
    stateReg === State.outputReadRequest
  )

  // The reusable early-terminating service preserves the baseline arithmetic
  // contract while avoiding shifts above the highest set public code bit.
  private val checkedProduct =
    Module(new EarlyTerminatingCheckedUnsignedProductToSigned64)
  private val rneConverter = Module(new Signed64DyadicToBinary32Rne)

  private def finiteNormal(word: UInt): Bool = {
    val exponent = word(30, 23)
    exponent =/= 0.U && exponent =/= 255.U
  }

  private def expectedStart(index: UInt): Bool =
    index === 0.U && tagReg.blockIndex === 0.U

  private def expectedEnd(index: UInt): Bool =
    index.pad(32) + 1.U >= tagReg.itemCount && tagReg.lastBlock

  private def structuralValid(
      beat: Binary32OddLatticeCandidateBeat,
      index: UInt
  ): Bool =
    beat.nSamples === 1.U &&
      beat.frameStart === expectedStart(index) &&
      beat.frameEnd === expectedEnd(index)

  private def fieldsValid(
      beat: Binary32OddLatticeCandidateBeat
  ): Bool = Mux(
    beat.bypass,
    beat.code === 0.U && !finiteNormal(beat.bypassBits),
    beat.bypassBits === 0.U
  )

  private def finishRejected(
      currentProtocolInvalid: Bool,
      currentMalformed: Bool,
      fallbackStatus: StreamStatus.Type
  ): Unit = {
    reconstructedAvailableReg := false.B
    statusReg := Mux(
      currentProtocolInvalid,
      StreamStatus.ProtocolViolation,
      Mux(
        currentMalformed,
        StreamStatus.MalformedStream,
        fallbackStatus
      )
    )
    stateReg := State.decision
  }

  private def failOrDrain(status: StreamStatus.Type): Unit = {
    failureStatusReg := status
    reconstructedAvailableReg := false.B
    when(inputIndexReg.pad(32) + 1.U >= tagReg.itemCount) {
      finishRejected(protocolInvalidReg, malformedReg, status)
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
      stateReg := State.drain
    }
  }

  private def acceptReconstructedWord(word: UInt): Unit = {
    reconstructedMemory.write(inputIndexReg, word)
    when(inputIndexReg.pad(32) + 1.U >= tagReg.itemCount) {
      reconstructedAvailableReg := true.B
      statusReg := StreamStatus.Success
      stateReg := State.decision
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
      stateReg := State.candidate
    }
  }

  io.descriptor.ready := stateReg === State.descriptor
  io.candidate.ready :=
    stateReg === State.candidate || stateReg === State.drain

  io.decision.valid := stateReg === State.decision
  io.decision.bits.tag := tagReg
  io.decision.bits.reconstructedAvailable :=
    reconstructedAvailableReg
  io.decision.bits.reconstructionStatus := statusReg

  io.reconstructed.valid := stateReg === State.outputHold
  io.reconstructed.bits.samples(0) := outputWordReg
  io.reconstructed.bits.nSamples := 1.U
  io.reconstructed.bits.frameStart := expectedStart(outputIndexReg)
  io.reconstructed.bits.frameEnd := expectedEnd(outputIndexReg)

  checkedProduct.io.in.valid := stateReg === State.productRequest
  checkedProduct.io.in.bits.base := baseReg
  checkedProduct.io.in.bits.code := codeReg
  checkedProduct.io.in.bits.step := stepReg
  checkedProduct.io.out.ready := stateReg === State.productResult

  rneConverter.io.in.valid := stateReg === State.rneRequest
  rneConverter.io.in.bits.coefficient :=
    reconstructionCoefficientReg
  rneConverter.io.in.bits.scale := scaleReg
  rneConverter.io.out.ready := stateReg === State.rneResult

  when(io.descriptor.fire) {
    tagReg := io.descriptor.bits.tag
    scaleReg := io.descriptor.bits.scale
    baseReg := io.descriptor.bits.base
    stepReg := io.descriptor.bits.step
    inputIndexReg := 0.U
    outputIndexReg := 0.U
    reconstructedAvailableReg := false.B
    statusReg := StreamStatus.Success
    protocolInvalidReg := false.B
    malformedReg := false.B
    failureStatusReg := StreamStatus.Success
    hasNumericReg := false.B

    val countSupported =
      io.descriptor.bits.tag.itemCount >= 1.U &&
        io.descriptor.bits.tag.itemCount <= maxBlockSize.U
    val sourceSuccess =
      io.descriptor.bits.selectionStatus === StreamStatus.Success
    val sourceConsistent =
      io.descriptor.bits.candidateAvailable === sourceSuccess
    val scaleSupported =
      io.descriptor.bits.scale >= (-149).S(9.W) &&
        io.descriptor.bits.scale <= 127.S(9.W)

    when(!countSupported) {
      statusReg := StreamStatus.UnsupportedConfig
      stateReg := State.decision
    }.elsewhen(!sourceConsistent) {
      statusReg := StreamStatus.InternalError
      stateReg := State.decision
    }.elsewhen(!io.descriptor.bits.candidateAvailable) {
      statusReg := io.descriptor.bits.selectionStatus
      stateReg := State.decision
    }.elsewhen(!scaleSupported) {
      statusReg := StreamStatus.UnsupportedConfig
      stateReg := State.decision
    }.otherwise {
      stateReg := State.candidate
    }
  }

  when(stateReg === State.candidate && io.candidate.fire) {
    val protocolValid = structuralValid(io.candidate.bits, inputIndexReg)
    val candidateFieldsValid = fieldsValid(io.candidate.bits)
    val nextProtocolInvalid = protocolInvalidReg || !protocolValid
    val nextMalformed = malformedReg || !candidateFieldsValid
    val last = inputIndexReg.pad(32) + 1.U >= tagReg.itemCount

    protocolInvalidReg := nextProtocolInvalid
    malformedReg := nextMalformed

    when(!protocolValid || !candidateFieldsValid) {
      failureStatusReg := Mux(
        !protocolValid,
        StreamStatus.ProtocolViolation,
        StreamStatus.MalformedStream
      )
      when(last) {
        finishRejected(
          nextProtocolInvalid,
          nextMalformed,
          StreamStatus.MalformedStream
        )
      }.otherwise {
        inputIndexReg := inputIndexReg + 1.U
        stateReg := State.drain
      }
    }.elsewhen(io.candidate.bits.bypass) {
      val canonicalAllBypassDescriptor =
        scaleReg === 0.S && baseReg === 0.S && stepReg === 1.U
      when(last && !hasNumericReg && !canonicalAllBypassDescriptor) {
        finishRejected(
          nextProtocolInvalid,
          true.B,
          StreamStatus.MalformedStream
        )
      }.otherwise {
        acceptReconstructedWord(io.candidate.bits.bypassBits)
      }
    }.otherwise {
      hasNumericReg := true.B
      when(stepReg === 0.U || !stepReg(0)) {
        failOrDrain(StreamStatus.MalformedStream)
      }.otherwise {
        codeReg := io.candidate.bits.code
        stateReg := State.productRequest
      }
    }
  }

  when(checkedProduct.io.in.fire) {
    stateReg := State.productResult
  }

  when(stateReg === State.productResult && checkedProduct.io.out.fire) {
    when(checkedProduct.io.out.bits.success &&
        checkedProduct.io.out.bits.status === StreamStatus.Success) {
      // Register the child response before presenting it to the next child;
      // this preserves a physical timing boundary at the composition edge.
      reconstructionCoefficientReg := checkedProduct.io.out.bits.value
      stateReg := State.rneRequest
    }.otherwise {
      failOrDrain(checkedProduct.io.out.bits.status)
    }
  }

  when(rneConverter.io.in.fire) {
    stateReg := State.rneResult
  }

  when(stateReg === State.rneResult && rneConverter.io.out.fire) {
    when(rneConverter.io.out.bits.classification ===
        Binary32RneClassification.FiniteNormal) {
      acceptReconstructedWord(rneConverter.io.out.bits.storedBits)
    }.otherwise {
      // A stored candidate that reconstructs outside the promised numeric
      // finite-normal domain is malformed, not an alternate output format.
      failOrDrain(StreamStatus.MalformedStream)
    }
  }

  when(stateReg === State.drain && io.candidate.fire) {
    val protocolValid = structuralValid(io.candidate.bits, inputIndexReg)
    val candidateFieldsValid = fieldsValid(io.candidate.bits)
    val nextProtocolInvalid = protocolInvalidReg || !protocolValid
    val nextMalformed = malformedReg || !candidateFieldsValid
    val last = inputIndexReg.pad(32) + 1.U >= tagReg.itemCount

    protocolInvalidReg := nextProtocolInvalid
    malformedReg := nextMalformed

    when(last) {
      finishRejected(
        nextProtocolInvalid,
        nextMalformed,
        failureStatusReg
      )
    }.otherwise {
      inputIndexReg := inputIndexReg + 1.U
    }
  }

  when(io.decision.fire) {
    when(reconstructedAvailableReg) {
      outputIndexReg := 0.U
      stateReg := State.outputReadRequest
    }.otherwise {
      stateReg := State.descriptor
    }
  }

  when(stateReg === State.outputReadRequest) {
    stateReg := State.outputReadResponse
  }

  when(stateReg === State.outputReadResponse) {
    outputWordReg := reconstructedReadData
    stateReg := State.outputHold
  }

  when(stateReg === State.outputHold && io.reconstructed.fire) {
    when(outputIndexReg.pad(32) + 1.U >= tagReg.itemCount) {
      stateReg := State.descriptor
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
      stateReg := State.outputReadRequest
    }
  }
}

object EmitBinary32OddLatticeCandidateReconstructor64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeCandidateReconstructor(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_candidate_reconstructor64"
    )
  )
}
