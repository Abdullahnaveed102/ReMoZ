/*
 * ReMoZ | ccsds121 | Ccsds121UInt16Codec
 *
 * Parameters for the selected CCSDS-121 Basic-profile integer family.
 * - Definitions: Ccsds121IntegerCompressor, Ccsds121IntegerDecompressor,
 *   Ccsds121UInt8Compressor.
 */

package modularhwcomp.pipelines.ccsds121

import chisel3._
import chisel3.util._
import modularhwcomp.coding._
import modularhwcomp.formats.ccsds121.{
  CcsdsBasicBlockFormatter,
  CcsdsBasicBlockParser,
  CcsdsBasicSequenceBytePacker,
  CcsdsBasicSequenceByteParser
}
import modularhwcomp.infrastructure.SynchronousScalarFifo
import modularhwcomp.prediction.{
  UnitDelayPredictionErrorDecoder,
  UnitDelayPredictionErrorEncoder
}
import modularhwcomp.protocol._
import modularhwcomp.quantization.{
  CcsdsPredictionErrorMapper,
  CcsdsPredictionErrorUnmapper
}
import modularhwcomp.storage.MappedBlockArtifactStoreAddressed

/**
  * Parameters for the selected CCSDS-121 Basic-profile integer family.
  *
  * Width is an elaboration-time binding. It changes only the source dynamic
  * range and raw-fallback width; block size, RSI=1 processing, option IDs,
  * Rice selection, bit order, and inverse grammar remain identical. Signed
  * source profiles are deliberately excluded because they require a separately
  * specified source-data preprocessor rather than a width alias.
  */
private[ccsds121] final case class Ccsds121IntegerProfile(sampleBits: Int) {
  require(sampleBits == 8 || sampleBits == 16 || sampleBits == 32,
    "the qualified CCSDS-121 integer family supports UInt8/UInt16/UInt32")
  final val SampleBits = sampleBits
  final val BlockSamples = 64
  final val MaxCodes = BlockSamples - 1
  final val MaxK = math.min(13, SampleBits - 1)
  final val FrameIdBits = 16
  final val MaxBlocks = 64
  final val MaxBits = MaxBlocks * (4 + SampleBits + MaxCodes * SampleBits)
}

/**
  * Complete multiblock compressor for the selected CCSDS-121 UInt16 profile.
  *
  * Every 64-sample block is independently Unit-Delay predicted and mapped,
  * retained once in the generic addressed artifact store, costed against the
  * Basic raw and Rice options, and replayed through the selected formatter.
  * The sequence boundary concatenates blocks without inter-block padding and
  * pads only the final byte.  The parent, rather than any child, owns block
  * retirement: storage is released only after replay, block formatting, and
  * sequence acceptance have all completed.
  *
  * The profile deliberately implements RSI=1: the first sample of every block
  * is an uncoded reference.  Input frame markers remain global at this public
  * boundary and are rewritten into exact local block markers internally.
  */
class Ccsds121IntegerCompressor(sampleBits: Int) extends Module {
  private val profile = Ccsds121IntegerProfile(sampleBits)
  import profile._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new CcsdsBasicSequenceFormatConfig(MaxBlocks, FrameIdBits)))
    val in = Flipped(Decoupled(new SampleBeat(1, SampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val info = Decoupled(
      new CcsdsBasicSequenceInfo(MaxBlocks, MaxBits, FrameIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val predictor = withReset(childReset) {
    Module(new UnitDelayPredictionErrorEncoder(SampleBits, signedData = false))
  }
  private val mapper = withReset(childReset) {
    Module(new CcsdsPredictionErrorMapper(SampleBits, signedData = false))
  }
  private val owner = withReset(childReset) {
    Module(new MappedBlockArtifactStoreAddressed(SampleBits, MaxCodes))
  }
  private val scheduler = withReset(childReset) {
    Module(new RiceMappedBlockReplayScheduler(
      SampleBits, MaxCodes, MaxK, 4, FrameIdBits))
  }
  private val unary = withReset(childReset) {
    Module(new RiceUnaryQuotientEncoder(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val remainder = withReset(childReset) {
    Module(new RiceFixedRemainderEncoder(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val formatter = withReset(childReset) {
    Module(new CcsdsBasicBlockFormatter(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val sequence = withReset(childReset) {
    Module(new CcsdsBasicSequenceBytePacker(
      MaxCodes, MaxBlocks, MaxBits, FrameIdBits))
  }

  predictor.io.out <> mapper.io.in
  mapper.io.out <> owner.io.in
  scheduler.io.descriptor <> owner.io.descriptor
  owner.io.read <> scheduler.io.read
  scheduler.io.readIn <> owner.io.readOut
  formatter.io.cfg <> scheduler.io.formatCfg
  unary.io.cfg <> scheduler.io.unaryCfg
  remainder.io.cfg <> scheduler.io.remainderCfg
  formatter.io.raw <> scheduler.io.raw
  unary.io.in <> scheduler.io.quotient
  remainder.io.in <> scheduler.io.remainder
  formatter.io.unary <> unary.io.out
  formatter.io.remainder <> remainder.io.out
  sequence.io.in <> formatter.io.out

  scheduler.io.decision.ready := true.B
  unary.io.info.ready := true.B
  remainder.io.info.ready := true.B

  private object State extends ChiselEnum {
    val idle, sequenceSetup, blockSetup, capture, awaitDescriptor,
        replay, finalInfo = Value
  }
  private val stateReg = RegInit(State.idle)
  private val configReg = Reg(
    new CcsdsBasicSequenceFormatConfig(MaxBlocks, FrameIdBits))
  private val blockIndexReg = RegInit(0.U(32.W))
  private val sampleIndexReg = RegInit(0.U(6.W))
  private val ownerCfgAcceptedReg = RegInit(false.B)
  private val sequenceBlockAcceptedReg = RegInit(false.B)
  private val schedulerDoneReg = RegInit(false.B)
  private val formatterDoneReg = RegInit(false.B)
  private val sequenceBlockDoneReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  abortChildrenReg := false.B
  errorValidReg := false.B

  private val lastBlock =
    blockIndexReg +& 1.U === configReg.blockCount
  private val blockTag = Wire(new BlockTag)
  blockTag.frameId := configReg.frameId
  blockTag.blockIndex := blockIndexReg
  blockTag.itemCount := BlockSamples.U
  blockTag.lastBlock := lastBlock

  private def abort(status: StreamStatus.Type): Unit = {
    abortChildrenReg := true.B
    stateReg := State.idle
    blockIndexReg := 0.U
    sampleIndexReg := 0.U
    ownerCfgAcceptedReg := false.B
    sequenceBlockAcceptedReg := false.B
    schedulerDoneReg := false.B
    formatterDoneReg := false.B
    sequenceBlockDoneReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.cfg.ready := stateReg === State.idle
  sequence.io.cfg.valid := stateReg === State.sequenceSetup
  sequence.io.cfg.bits := configReg

  owner.io.cfg.valid := stateReg === State.blockSetup &&
    !ownerCfgAcceptedReg
  owner.io.cfg.bits := blockTag
  sequence.io.block.valid := stateReg === State.blockSetup &&
    !sequenceBlockAcceptedReg
  sequence.io.block.bits := blockTag

  private val expectedGlobalStart =
    blockIndexReg === 0.U && sampleIndexReg === 0.U
  private val expectedGlobalEnd = lastBlock &&
    sampleIndexReg === (BlockSamples - 1).U
  private val malformedInput = io.in.bits.nSamples =/= 1.U ||
    io.in.bits.frameStart =/= expectedGlobalStart ||
    io.in.bits.frameEnd =/= expectedGlobalEnd

  predictor.io.in.valid := stateReg === State.capture &&
    io.in.valid && !malformedInput
  predictor.io.in.bits.samples(0) := io.in.bits.samples(0)
  predictor.io.in.bits.nSamples := 1.U
  predictor.io.in.bits.frameStart := sampleIndexReg === 0.U
  predictor.io.in.bits.frameEnd :=
    sampleIndexReg === (BlockSamples - 1).U
  io.in.ready := stateReg === State.capture && predictor.io.in.ready

  owner.io.release.valid := stateReg === State.replay &&
    schedulerDoneReg && formatterDoneReg && sequenceBlockDoneReg
  owner.io.release.bits.tag := blockTag

  sequence.io.out.ready := io.out.ready
  io.out.valid := sequence.io.out.valid
  io.out.bits := sequence.io.out.bits
  sequence.io.info.ready := stateReg === State.finalInfo && io.info.ready
  io.info.valid := stateReg === State.finalInfo && sequence.io.info.valid
  io.info.bits := sequence.io.info.bits

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle || sequence.io.busy ||
    owner.io.busy || scheduler.io.busy || formatter.io.info.valid ||
    sequence.io.out.valid || sequence.io.info.valid

  when(io.cfg.fire) {
    when(io.cfg.bits.blockCount === 0.U ||
        io.cfg.bits.blockCount > MaxBlocks.U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.cfg.bits
      blockIndexReg := 0.U
      sampleIndexReg := 0.U
      stateReg := State.sequenceSetup
    }
  }

  when(stateReg === State.sequenceSetup && sequence.io.cfg.fire) {
    ownerCfgAcceptedReg := false.B
    sequenceBlockAcceptedReg := false.B
    stateReg := State.blockSetup
  }

  when(stateReg === State.blockSetup) {
    when(owner.io.cfg.fire) { ownerCfgAcceptedReg := true.B }
    when(sequence.io.block.fire) { sequenceBlockAcceptedReg := true.B }
    val ownerDone = ownerCfgAcceptedReg || owner.io.cfg.fire
    val sequenceDone = sequenceBlockAcceptedReg || sequence.io.block.fire
    when(ownerDone && sequenceDone) {
      sampleIndexReg := 0.U
      schedulerDoneReg := false.B
      formatterDoneReg := false.B
      sequenceBlockDoneReg := false.B
      stateReg := State.capture
    }
  }

  when(stateReg === State.capture && io.in.fire) {
    when(malformedInput) {
      abort(StreamStatus.ProtocolViolation)
    }.elsewhen(sampleIndexReg === (BlockSamples - 1).U) {
      sampleIndexReg := 0.U
      stateReg := State.awaitDescriptor
    }.otherwise {
      sampleIndexReg := sampleIndexReg + 1.U
    }
  }

  when(stateReg === State.awaitDescriptor && owner.io.descriptor.fire) {
    stateReg := State.replay
  }

  when(scheduler.io.complete.valid) {
    assert(scheduler.io.complete.bits.frameId === configReg.frameId)
    assert(scheduler.io.complete.bits.blockIndex === blockIndexReg)
    schedulerDoneReg := true.B
  }
  formatter.io.info.ready := true.B
  when(formatter.io.info.fire) {
    assert(formatter.io.info.bits.frameId === configReg.frameId)
    assert(formatter.io.info.bits.codeCount === MaxCodes.U)
    formatterDoneReg := true.B
  }
  when(sequence.io.blockComplete.valid) {
    assert(sequence.io.blockComplete.bits.frameId === blockTag.frameId)
    assert(sequence.io.blockComplete.bits.blockIndex === blockTag.blockIndex)
    sequenceBlockDoneReg := true.B
  }

  when(owner.io.release.fire) {
    when(lastBlock) {
      stateReg := State.finalInfo
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
      ownerCfgAcceptedReg := false.B
      sequenceBlockAcceptedReg := false.B
      schedulerDoneReg := false.B
      formatterDoneReg := false.B
      sequenceBlockDoneReg := false.B
      stateReg := State.blockSetup
    }
  }

  when(io.info.fire) {
    stateReg := State.idle
    blockIndexReg := 0.U
  }

  private val childErrors = Vector(
    owner.io.error,
    scheduler.io.error,
    unary.io.error,
    remainder.io.error,
    formatter.io.error,
    sequence.io.error)
  private val childErrorValid = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(source => source.valid -> source.bits))
  when(childErrorValid && !errorValidReg) {
    abort(childErrorStatus)
  }
}

/**
  * Exact inverse of [[Ccsds121UInt16Compressor]].
  *
  * The checked sequence and block parsers recover one uncoded reference plus
  * either raw residuals or separated Rice fields.  Basic blocks place every
  * unary field before every fixed-remainder field, whereas the reusable Rice
  * joiner consumes paired values; a generic synchronous scalar FIFO therefore
  * retains the 63 quotient values and aligns the two phases without changing
  * either public contract.  Boundary unmapping and Unit-Delay reconstruction
  * then recover the original UInt16 samples exactly.
  */
class Ccsds121IntegerDecompressor(sampleBits: Int) extends Module {
  private val profile = Ccsds121IntegerProfile(sampleBits)
  import profile._

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(
      new CcsdsBasicSequenceParseConfig(MaxBlocks, MaxBits, FrameIdBits)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, SampleBits))
    val info = Decoupled(
      new CcsdsBasicSequenceInfo(MaxBlocks, MaxBits, FrameIdBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildrenReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildrenReg
  private val sequence = withReset(childReset) {
    Module(new CcsdsBasicSequenceByteParser(
      SampleBits, MaxCodes, MaxK, MaxBlocks, MaxBits, FrameIdBits))
  }
  private val parser = withReset(childReset) {
    Module(new CcsdsBasicBlockParser(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val unary = withReset(childReset) {
    Module(new RiceUnaryQuotientDecoder(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val quotientFifo = withReset(childReset) {
    Module(new SynchronousScalarFifo(
      MaxCodes, SampleBits, responseDepth = 3,
      useExplicitBlockRam = true))
  }
  private val remainder = withReset(childReset) {
    Module(new RiceFixedRemainderDecoder(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val joiner = withReset(childReset) {
    Module(new RiceMappedValueJoiner(
      SampleBits, MaxCodes, MaxK, FrameIdBits))
  }
  private val unmapper = withReset(childReset) {
    Module(new CcsdsPredictionErrorUnmapper(
      SampleBits, signedData = false))
  }
  private val reconstructor = withReset(childReset) {
    Module(new UnitDelayPredictionErrorDecoder(
      SampleBits, signedData = false))
  }

  sequence.io.parseCfg <> parser.io.cfg
  sequence.io.out <> parser.io.in
  unmapper.io.out <> reconstructor.io.in

  private object State extends ChiselEnum {
    val idle, sequenceSetup, blockSetup, awaitParseConfig, awaitHeader,
        splitSetup, reconstruct, blockRetire, finalInfo = Value
  }
  private val stateReg = RegInit(State.idle)
  private val configReg = Reg(
    new CcsdsBasicSequenceParseConfig(MaxBlocks, MaxBits, FrameIdBits))
  private val headerReg = Reg(
    new CcsdsBasicBlockHeader(SampleBits, MaxCodes, MaxK, FrameIdBits))
  private val infoReg = Reg(
    new CcsdsBasicSequenceInfo(MaxBlocks, MaxBits, FrameIdBits))
  private val infoCapturedReg = RegInit(false.B)
  private val blockIndexReg = RegInit(0.U(32.W))
  private val outputIndexReg = RegInit(0.U(6.W))
  private val quotientIndexReg = RegInit(0.U(6.W))
  private val referencePendingReg = RegInit(false.B)
  private val unaryCfgAcceptedReg = RegInit(false.B)
  private val remainderCfgAcceptedReg = RegInit(false.B)
  private val joinerCfgAcceptedReg = RegInit(false.B)
  private val sequenceBlockDoneReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  abortChildrenReg := false.B
  errorValidReg := false.B

  private val lastBlock =
    blockIndexReg +& 1.U === configReg.blockCount
  private val blockTag = Wire(new BlockTag)
  blockTag.frameId := configReg.frameId
  blockTag.blockIndex := blockIndexReg
  blockTag.itemCount := BlockSamples.U
  blockTag.lastBlock := lastBlock

  private def abort(status: StreamStatus.Type): Unit = {
    abortChildrenReg := true.B
    stateReg := State.idle
    blockIndexReg := 0.U
    outputIndexReg := 0.U
    quotientIndexReg := 0.U
    referencePendingReg := false.B
    unaryCfgAcceptedReg := false.B
    remainderCfgAcceptedReg := false.B
    joinerCfgAcceptedReg := false.B
    sequenceBlockDoneReg := false.B
    infoCapturedReg := false.B
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.cfg.ready := stateReg === State.idle
  sequence.io.cfg.valid := stateReg === State.sequenceSetup
  sequence.io.cfg.bits := configReg
  sequence.io.block.valid := stateReg === State.blockSetup
  sequence.io.block.bits := blockTag
  sequence.io.in.valid := io.in.valid
  sequence.io.in.bits := io.in.bits
  io.in.ready := sequence.io.in.ready

  parser.io.header.ready := stateReg === State.awaitHeader

  private val splitConfig = stateReg === State.splitSetup
  unary.io.cfg.valid := splitConfig && !unaryCfgAcceptedReg
  unary.io.cfg.bits.frameId := headerReg.frameId
  unary.io.cfg.bits.codeCount := headerReg.codeCount
  unary.io.cfg.bits.k := headerReg.k
  remainder.io.cfg.valid := splitConfig && !remainderCfgAcceptedReg
  remainder.io.cfg.bits := unary.io.cfg.bits
  joiner.io.cfg.valid := splitConfig && !joinerCfgAcceptedReg
  joiner.io.cfg.bits := unary.io.cfg.bits

  parser.io.unary <> unary.io.in
  parser.io.remainder <> remainder.io.in

  quotientFifo.io.enq.valid := unary.io.out.valid
  quotientFifo.io.enq.bits := unary.io.out.bits.codes(0)
  unary.io.out.ready := quotientFifo.io.enq.ready
  joiner.io.quotient.valid := quotientFifo.io.deq.valid
  joiner.io.quotient.bits.codes(0) := quotientFifo.io.deq.bits
  joiner.io.quotient.bits.nCodes := 1.U
  joiner.io.quotient.bits.frameStart := quotientIndexReg === 0.U
  joiner.io.quotient.bits.frameEnd :=
    quotientIndexReg === (MaxCodes - 1).U
  quotientFifo.io.deq.ready := joiner.io.quotient.ready
  joiner.io.remainder <> remainder.io.out

  when(quotientFifo.io.deq.fire) {
    when(quotientIndexReg === (MaxCodes - 1).U) {
      quotientIndexReg := 0.U
    }.otherwise {
      quotientIndexReg := quotientIndexReg + 1.U
    }
  }

  parser.io.raw.ready := false.B
  joiner.io.out.ready := false.B
  unmapper.io.in.valid := false.B
  unmapper.io.in.bits.codes(0) := 0.U
  unmapper.io.in.bits.nCodes := 1.U
  unmapper.io.in.bits.frameStart := false.B
  unmapper.io.in.bits.frameEnd := false.B

  when(stateReg === State.reconstruct) {
    when(referencePendingReg) {
      unmapper.io.in.valid := true.B
      unmapper.io.in.bits.codes(0) := headerReg.reference
      unmapper.io.in.bits.frameStart := true.B
      unmapper.io.in.bits.frameEnd := false.B
    }.elsewhen(headerReg.raw) {
      unmapper.io.in.valid := parser.io.raw.valid
      unmapper.io.in.bits.codes(0) := parser.io.raw.bits.codes(0)
      unmapper.io.in.bits.frameStart := false.B
      unmapper.io.in.bits.frameEnd := parser.io.raw.bits.frameEnd
      parser.io.raw.ready := unmapper.io.in.ready
    }.otherwise {
      unmapper.io.in.valid := joiner.io.out.valid
      unmapper.io.in.bits.codes(0) := joiner.io.out.bits.codes(0)
      unmapper.io.in.bits.frameStart := false.B
      unmapper.io.in.bits.frameEnd := joiner.io.out.bits.frameEnd
      joiner.io.out.ready := unmapper.io.in.ready
    }
  }

  when(stateReg === State.reconstruct && referencePendingReg &&
      unmapper.io.in.fire) {
    referencePendingReg := false.B
  }

  reconstructor.io.out.ready := io.out.ready
  io.out.valid := stateReg === State.reconstruct &&
    reconstructor.io.out.valid
  io.out.bits.samples(0) := reconstructor.io.out.bits.samples(0)
  io.out.bits.nSamples := 1.U
  io.out.bits.frameStart :=
    blockIndexReg === 0.U && outputIndexReg === 0.U
  io.out.bits.frameEnd := lastBlock &&
    outputIndexReg === (BlockSamples - 1).U

  sequence.io.info.ready := !infoCapturedReg
  io.info.valid := stateReg === State.finalInfo && infoCapturedReg
  io.info.bits := infoReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle || sequence.io.busy ||
    parser.io.header.valid || quotientFifo.io.count =/= 0.U ||
    reconstructor.io.out.valid || infoCapturedReg

  when(io.cfg.fire) {
    when(io.cfg.bits.blockCount === 0.U ||
        io.cfg.bits.blockCount > MaxBlocks.U ||
        io.cfg.bits.byteCount === 0.U ||
        io.cfg.bits.byteCount > ((MaxBits + 7) / 8).U) {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }.otherwise {
      configReg := io.cfg.bits
      blockIndexReg := 0.U
      outputIndexReg := 0.U
      quotientIndexReg := 0.U
      infoCapturedReg := false.B
      stateReg := State.sequenceSetup
    }
  }

  when(stateReg === State.sequenceSetup && sequence.io.cfg.fire) {
    stateReg := State.blockSetup
  }
  when(stateReg === State.blockSetup && sequence.io.block.fire) {
    sequenceBlockDoneReg := false.B
    stateReg := State.awaitParseConfig
  }
  when(stateReg === State.awaitParseConfig && sequence.io.parseCfg.fire) {
    stateReg := State.awaitHeader
  }

  when(parser.io.header.fire) {
    val invalid = parser.io.header.bits.frameId =/= configReg.frameId ||
      parser.io.header.bits.codeCount =/= MaxCodes.U
    when(invalid) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      assert(quotientFifo.io.count === 0.U)
      headerReg := parser.io.header.bits
      outputIndexReg := 0.U
      quotientIndexReg := 0.U
      referencePendingReg := true.B
      unaryCfgAcceptedReg := false.B
      remainderCfgAcceptedReg := false.B
      joinerCfgAcceptedReg := false.B
      stateReg := Mux(
        parser.io.header.bits.raw, State.reconstruct, State.splitSetup)
    }
  }

  when(stateReg === State.splitSetup) {
    when(unary.io.cfg.fire) { unaryCfgAcceptedReg := true.B }
    when(remainder.io.cfg.fire) { remainderCfgAcceptedReg := true.B }
    when(joiner.io.cfg.fire) { joinerCfgAcceptedReg := true.B }
    val unaryDone = unaryCfgAcceptedReg || unary.io.cfg.fire
    val remainderDone = remainderCfgAcceptedReg || remainder.io.cfg.fire
    val joinerDone = joinerCfgAcceptedReg || joiner.io.cfg.fire
    when(unaryDone && remainderDone && joinerDone) {
      stateReg := State.reconstruct
    }
  }

  when(sequence.io.blockComplete.valid) {
    assert(sequence.io.blockComplete.bits.frameId === blockTag.frameId)
    assert(sequence.io.blockComplete.bits.blockIndex === blockTag.blockIndex)
    sequenceBlockDoneReg := true.B
  }

  when(io.out.fire) {
    assert(reconstructor.io.out.bits.frameStart === (outputIndexReg === 0.U))
    assert(reconstructor.io.out.bits.frameEnd ===
      (outputIndexReg === (BlockSamples - 1).U))
    when(outputIndexReg === (BlockSamples - 1).U) {
      outputIndexReg := 0.U
      stateReg := State.blockRetire
    }.otherwise {
      outputIndexReg := outputIndexReg + 1.U
    }
  }

  when(stateReg === State.blockRetire && sequenceBlockDoneReg) {
    assert(headerReg.raw || quotientFifo.io.count === 0.U)
    when(lastBlock) {
      stateReg := State.finalInfo
    }.otherwise {
      blockIndexReg := blockIndexReg + 1.U
      sequenceBlockDoneReg := false.B
      stateReg := State.blockSetup
    }
  }

  when(sequence.io.info.fire) {
    val mismatch = sequence.io.info.bits.frameId =/= configReg.frameId ||
      sequence.io.info.bits.blockCount =/= configReg.blockCount ||
      sequence.io.info.bits.byteCount =/= configReg.byteCount
    when(mismatch) {
      abort(StreamStatus.ProtocolViolation)
    }.otherwise {
      infoReg := sequence.io.info.bits
      infoCapturedReg := true.B
    }
  }

  when(io.info.fire) {
    infoCapturedReg := false.B
    stateReg := State.idle
    blockIndexReg := 0.U
  }

  private val childErrors = Vector(
    sequence.io.error,
    parser.io.error,
    unary.io.error,
    remainder.io.error,
    joiner.io.error)
  private val childErrorValid = childErrors.map(_.valid).reduce(_ || _)
  private val childErrorStatus = MuxCase(
    StreamStatus.InternalError,
    childErrors.map(source => source.valid -> source.bits))
  when(childErrorValid && !errorValidReg) {
    abort(childErrorStatus)
  }
}

/** Explicit scalar-profile top names; UInt16 names remain backward compatible. */
class Ccsds121UInt8Compressor extends Ccsds121IntegerCompressor(8)
class Ccsds121UInt8Decompressor extends Ccsds121IntegerDecompressor(8)
class Ccsds121UInt16Compressor extends Ccsds121IntegerCompressor(16)
class Ccsds121UInt16Decompressor extends Ccsds121IntegerDecompressor(16)
class Ccsds121UInt32Compressor extends Ccsds121IntegerCompressor(32)
class Ccsds121UInt32Decompressor extends Ccsds121IntegerDecompressor(32)

object EmitCcsds121UInt8Compressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt8Compressor,
    Array("--target-dir", "build/ccsds121_uint8_b64_rsi1_compressor"))
}

object EmitCcsds121UInt8Decompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt8Decompressor,
    Array("--target-dir", "build/ccsds121_uint8_b64_rsi1_decompressor"))
}

object EmitCcsds121UInt16Compressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt16Compressor,
    Array("--target-dir", "build/ccsds121_uint16_b64_rsi1_compressor"))
}

object EmitCcsds121UInt16Decompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt16Decompressor,
    Array("--target-dir", "build/ccsds121_uint16_b64_rsi1_decompressor"))
}

object EmitCcsds121UInt32Compressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt32Compressor,
    Array("--target-dir", "build/ccsds121_uint32_b64_rsi1_compressor"))
}

object EmitCcsds121UInt32Decompressor extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Ccsds121UInt32Decompressor,
    Array("--target-dir", "build/ccsds121_uint32_b64_rsi1_decompressor"))
}
