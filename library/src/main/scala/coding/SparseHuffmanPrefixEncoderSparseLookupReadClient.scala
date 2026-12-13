/*
 * ReMoZ | coding | SparseHuffmanPrefixEncoderSparseLookupReadClient
 *
 * - Inputs: descriptor, codebookIn, in.
 * - Outputs: codebookRead (UInt), out (EntropyBitBeat), error (StreamStatus), busy
 *   (Bool).
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Loads a retained sparse codebook through addressed reads and encodes a
  * symbol frame with [[HuffmanPrefixEncoderSparseLookup]].
  *
  * Unlike the dense addressed client, this generic client does not allocate a
  * 2^symbolBits lookup table. It retains only active rows in explicit BRAM and
  * therefore supports wide sparse alphabets such as HPEZ UInt16 quantization
  * indices. The bounded sequential scan trades cycles for area while keeping
  * descriptor, response-order, framing, and error-recovery semantics identical
  * to the shared artifact-store protocol.
  */
class SparseHuffmanPrefixEncoderSparseLookupReadClient(
    val symbolBits: Int,
    val maxFrameSymbols: Int,
    val maxCodeEntries: Int,
    val maxCodeBits: Int,
    val metadataBits: Int = 1,
    val frameIdBits: Int = 16,
    val validateCodebook: Boolean = false
) extends Module {
  require(symbolBits >= 1 && symbolBits <= Int.MaxValue - 1)
  require(maxFrameSymbols >= 1 && maxFrameSymbols <= Int.MaxValue - 1)
  require(
    maxCodeEntries >= 2 &&
      maxCodeEntries <= maxFrameSymbols &&
      maxCodeEntries <= Int.MaxValue / 2)
  require(
    (BigInt(maxCodeEntries) - 1).bitLength <= symbolBits,
    "maxCodeEntries exceeds the unsigned symbol alphabet")
  require(maxCodeBits >= 1 && maxCodeBits <= Int.MaxValue - 1)
  require(
    BigInt(symbolBits) + BigInt(log2Ceil(maxCodeBits + 1)) +
      BigInt(maxCodeBits) <= Int.MaxValue,
    "packed sparse codebook row exceeds the supported Int width")
  require(metadataBits >= 1)
  require(frameIdBits >= 1)

  private val MaxNodes = 2 * maxCodeEntries - 1
  private val EntryAddressBits = math.max(1, log2Ceil(maxCodeEntries))
  private val EntryCountBits = log2Ceil(maxCodeEntries + 1)
  private val NodeCountBits = log2Ceil(MaxNodes + 1)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new SparseHuffmanArtifactDescriptor(
        symbolBits,
        maxFrameSymbols,
        maxCodeEntries,
        metadataBits,
        frameIdBits)))
    val codebookRead = Decoupled(UInt(EntryAddressBits.W))
    val codebookIn = Flipped(Decoupled(
      new HuffmanCodebookEntryBeat(
        symbolBits, maxCodeEntries, maxCodeBits)))
    val in = Flipped(Decoupled(new EntropySymbolBeat(symbolBits)))
    val out = Decoupled(new EntropyBitBeat)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val abortChildReg = RegInit(false.B)
  private val childReset = reset.asBool || abortChildReg
  private val child = withReset(childReset) {
    Module(new HuffmanPrefixEncoderSparseLookup(
      symbolBits,
      maxFrameSymbols,
      maxCodeEntries,
      maxCodeBits,
      frameIdBits,
      validateCodebook))
  }

  private val activeReg = RegInit(false.B)
  private val loadCompleteReg = RegInit(false.B)
  private val requestOutstandingReg = RegInit(false.B)
  private val entryIndexReg = RegInit(0.U(EntryAddressBits.W))
  private val entryCountReg = Reg(UInt(EntryCountBits.W))
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.InternalError)
  private val responseBeatReg = Reg(new HuffmanCodebookEntryBeat(
    symbolBits, maxCodeEntries, maxCodeBits))
  private val drainResponseReg = RegInit(false.B)
  private val drainErrorStatusReg = RegInit(StreamStatus.InternalError)
  private val errorBlocksDescriptorReg = RegInit(false.B)
  private val responseBeatValidReg = RegInit(false.B)

  private val expectedNodeCount =
    (io.descriptor.bits.entryCount << 1) - 1.U
  private val descriptorInvalid =
    io.descriptor.bits.symbolCount === 0.U ||
      io.descriptor.bits.symbolCount > maxFrameSymbols.U ||
      io.descriptor.bits.entryCount === 0.U ||
      io.descriptor.bits.entryCount > maxCodeEntries.U ||
      io.descriptor.bits.entryCount > io.descriptor.bits.symbolCount ||
      io.descriptor.bits.nodeCount =/= expectedNodeCount ||
      io.descriptor.bits.rootIndex.pad(NodeCountBits) + 1.U =/=
        io.descriptor.bits.nodeCount

  private val descriptorAdmissionOpen =
    !activeReg && !drainResponseReg && !errorBlocksDescriptorReg
  child.io.cfg.valid := io.descriptor.valid && descriptorAdmissionOpen &&
    !descriptorInvalid
  child.io.cfg.bits.frameId := io.descriptor.bits.frameId
  child.io.cfg.bits.symbolCount := io.descriptor.bits.symbolCount
  child.io.cfg.bits.entryCount := io.descriptor.bits.entryCount
  io.descriptor.ready := descriptorAdmissionOpen &&
    Mux(
      io.descriptor.valid && descriptorInvalid,
      true.B,
      child.io.cfg.ready)

  io.codebookRead.valid :=
    activeReg && !loadCompleteReg && !requestOutstandingReg &&
      !responseBeatValidReg
  io.codebookRead.bits := entryIndexReg
  when(io.codebookRead.fire) {
    requestOutstandingReg := true.B
  }

  // Buffer each synchronous response before presenting it to the local table.
  private val expectedResponse = requestOutstandingReg
  private val expectedStart = entryIndexReg === 0.U
  private val expectedEnd = entryIndexReg +& 1.U === entryCountReg
  private val responseInvalid =
    !expectedResponse ||
      io.codebookIn.bits.index =/= entryIndexReg ||
      io.codebookIn.bits.frameStart =/= expectedStart ||
      io.codebookIn.bits.frameEnd =/= expectedEnd
  child.io.entry.valid := responseBeatValidReg
  child.io.entry.bits := responseBeatReg
  io.codebookIn.ready := Mux(
    drainResponseReg,
    true.B,
    activeReg && !loadCompleteReg && !responseBeatValidReg)
  private val drainResponse = drainResponseReg && io.codebookIn.fire
  private val responseError =
    !drainResponseReg && io.codebookIn.fire && responseInvalid

  child.io.in.valid := io.in.valid && activeReg && loadCompleteReg
  child.io.in.bits := io.in.bits
  io.in.ready := activeReg && loadCompleteReg && child.io.in.ready
  io.out.valid := child.io.out.valid
  io.out.bits := child.io.out.bits
  child.io.out.ready := io.out.ready

  private val descriptorError = io.descriptor.fire && descriptorInvalid
  private val childError = child.io.error.valid
  private val actionableChildError = childError && !drainResponseReg
  private val childErrorNeedsDrain = actionableChildError &&
    (requestOutstandingReg || io.codebookRead.fire) &&
    !io.codebookIn.fire
  private val immediateChildError =
    actionableChildError && !childErrorNeedsDrain
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || drainResponseReg
  abortChildReg := false.B
  errorValidReg := false.B
  errorBlocksDescriptorReg := false.B

  when(descriptorError || responseError || immediateChildError ||
      drainResponse) {
    errorValidReg := true.B
    errorStatusReg := Mux(
      drainResponse,
      drainErrorStatusReg,
      Mux(
        descriptorError,
        StreamStatus.UnsupportedConfig,
        Mux(
          responseError,
          StreamStatus.ProtocolViolation,
          child.io.error.bits)))
    errorBlocksDescriptorReg := !descriptorError
  }
  when(drainResponse) {
    abortChildReg := true.B
  }

  when(io.descriptor.fire && !descriptorInvalid) {
    activeReg := true.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    drainResponseReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
    entryCountReg := io.descriptor.bits.entryCount
  }

  when(io.codebookIn.fire && !drainResponseReg && !responseInvalid) {
    requestOutstandingReg := false.B
    responseBeatReg := io.codebookIn.bits
    responseBeatValidReg := true.B
  }

  when(drainResponse) {
    drainResponseReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
  }

  when(child.io.entry.fire) {
    responseBeatValidReg := false.B
    when(expectedEnd) {
      loadCompleteReg := true.B
    }.otherwise {
      entryIndexReg := entryIndexReg + 1.U
    }
  }

  when(io.out.fire && io.out.bits.frameEnd) {
    activeReg := false.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
  }

  when(responseError || actionableChildError) {
    abortChildReg := true.B
    activeReg := false.B
    loadCompleteReg := false.B
    requestOutstandingReg := false.B
    responseBeatValidReg := false.B
    entryIndexReg := 0.U
    drainResponseReg := childErrorNeedsDrain
    when(childErrorNeedsDrain) {
      drainErrorStatusReg := child.io.error.bits
    }
  }
}

/** HPEZ-sized wide-symbol retained-codebook characterization target. */
object EmitSparseHuffmanPrefixEncoderSparseLookupReadClient256x256
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseHuffmanPrefixEncoderSparseLookupReadClient(
      symbolBits = 16,
      maxFrameSymbols = 256,
      maxCodeEntries = 256,
      maxCodeBits = 16,
      metadataBits = 256,
      validateCodebook = false),
    Array(
      "--target-dir",
      "build/sparse_huffman_prefix_encoder_sparse_lookup_read_client_256x256"))
}
