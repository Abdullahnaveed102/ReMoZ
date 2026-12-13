/*
 * ReMoZ | peh | PredictiveEscapeHuffmanPayloadStoreAddressed
 *
 * - Inputs: cfg (PredictiveEscapeHeader), in (ByteBeat), denseRead (UInt), sideRead
 *   (UInt), release (UInt).
 * - Outputs: descriptor, denseOut, sideOut, error.
 */

package modularhwcomp.formats.predictiveescapehuffman

import chisel3._
import chisel3.util._
import modularhwcomp.coding.HuffmanTreeMsbByteDecoder
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.protocol._
import modularhwcomp.storage.DenseSideFrameStoreAddressed

/**
  * Parses the exact PEH1 tree/entropy/side grammar into addressed storage.
  *
  * The compact preorder tree is validated and streamed into the reusable
  * BRAM-walking Huffman decoder. Decoded symbols and little-endian escape
  * values are written directly to the generic dense/side store, so production
  * capacity changes memory depth rather than the width of a retained record.
  * The published descriptor is scalar while the byte grammar and malformed-
  * stream behavior remain identical to the bounded oracle parser.
  */
class PredictiveEscapeHuffmanPayloadStoreAddressed(
    val sampleBits: Int = 16,
    val signedData: Boolean = false,
    val maxFrameSamples: Int = 4096,
    val maxCodeEntries: Int = 128,
    val maxCodeBits: Int = 127,
    val validateHeaderInput: Boolean = true,
    val useExplicitBlockRam: Boolean = true
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxFrameSamples >= 2 && maxFrameSamples <= 4096)
  require(maxCodeEntries >= 1 && maxCodeEntries <= maxFrameSamples)
  require(maxCodeEntries <= 128)
  require(maxCodeBits >= 1 && maxCodeBits <= 127)

  private val SampleBytes = sampleBits / 8
  private val MaxNodes = 2 * maxCodeEntries - 1
  private val MaxEntropyBytes = (maxFrameSamples * maxCodeBits + 7) / 8
  private val MaxPayloadBytes =
    (3 * maxCodeEntries - 1) + MaxEntropyBytes +
      maxFrameSamples * SampleBytes
  private val ByteCountBits = log2Ceil(MaxPayloadBytes + 1)
  private val AddressBits = log2Ceil(maxFrameSamples)
  private val MetadataBits =
    PredictiveEscapeStorage.metadataBits(maxFrameSamples)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new PredictiveEscapeHeader))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val descriptor = Decoupled(new DenseSideFrameMetadata(
      maxFrameSamples, maxFrameSamples, 16, MetadataBits))
    val denseRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val denseOut = Decoupled(new DenseSideDenseBeat(7))
    val sideRead = Flipped(Decoupled(UInt(AddressBits.W)))
    val sideOut = Decoupled(new DenseSideValue(sampleBits))
    val release = Flipped(Decoupled(UInt(16.W)))
    val error = Valid(StreamStatus())
  })

  val abortChildrenReg = RegInit(false.B)
  abortChildrenReg := false.B
  val childReset = reset.asBool || abortChildrenReg
  private val treeParser = withReset(childReset) {
    Module(new PredictiveEscapeTreeParser(
      maxFrameSamples, maxCodeEntries, maxCodeBits, frameIdBits = 16))
  }
  private val entropyDecoder = withReset(childReset) {
    Module(new HuffmanTreeMsbByteDecoder(
      7, maxFrameSamples, MaxNodes, MaxEntropyBytes, frameIdBits = 16))
  }
  private val treeByteStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new ByteBeat(1), entries = 2, isolateReady = true))
  }
  private val treeNodeStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new HuffmanDecodeNode(7, MaxNodes),
      entries = 2,
      isolateReady = true
    ))
  }
  private val entropyByteStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new ByteBeat(1), entries = 2, isolateReady = true))
  }
  private val symbolStage = withReset(childReset) {
    Module(new ElasticBuffer(
      new EntropySymbolBeat(7), entries = 2, isolateReady = true))
  }
  private val store = withReset(childReset) {
    Module(new DenseSideFrameStoreAddressed(
      denseBits = 7,
      sideBits = sampleBits,
      maxDenseItems = maxFrameSamples,
      maxSideItems = maxFrameSamples,
      frameIdBits = 16,
      metadataBits = MetadataBits,
      sideSentinel = Some(0),
      useExplicitBlockRam = useExplicitBlockRam
    ))
  }

  val sIdle :: sSetup :: sTree :: sEntropy :: sSide :: sStored :: Nil =
    Enum(6)
  val stateReg = RegInit(sIdle)
  val headerReg = Reg(new PredictiveEscapeHeader)
  val treeCfgPendingReg = RegInit(false.B)
  val storeCfgPendingReg = RegInit(false.B)
  val byteCountReg = RegInit(0.U(ByteCountBits.W))
  val sideWordReg = RegInit(0.U(sampleBits.W))
  val sideByteIndexReg = RegInit(0.U(
    math.max(1, log2Ceil(SampleBytes)).W))
  val sideValueReg = RegInit(0.U(sampleBits.W))
  val sideValueValidReg = RegInit(false.B)
  val descriptorConsumedReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val errorStatusReg = RegInit(StreamStatus.MalformedStream)
  errorValidReg := false.B

  val headerValid =
    if (validateHeaderInput) {
      PredictiveEscapeHuffmanPayloadChecks.headerValid(
        io.cfg.bits, sampleBits, signedData, maxFrameSamples,
        maxCodeEntries, maxCodeBits)
    } else true.B

  val entropyBytes =
    (headerReg.entropyBitCount.pad(ByteCountBits + 3) + 7.U) >> 3
  val treeEndOffset = headerReg.treeBytes.pad(ByteCountBits)
  val finalPayloadByte =
    byteCountReg + 1.U === headerReg.payloadByteCount
  val globalMarkerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= (byteCountReg === 0.U) ||
      io.in.bits.frameEnd =/= finalPayloadByte

  treeParser.io.cfg.valid := stateReg === sSetup && treeCfgPendingReg
  treeParser.io.cfg.bits.frameId := headerReg.frameId
  treeParser.io.cfg.bits.symbolCount := headerReg.sampleCount
  treeParser.io.cfg.bits.leafCount := headerReg.leafCount
  treeParser.io.cfg.bits.treeBytes := headerReg.treeBytes

  store.io.cfg.valid := stateReg === sSetup && storeCfgPendingReg
  store.io.cfg.bits.frameId := headerReg.frameId
  store.io.cfg.bits.denseCount :=
    headerReg.sampleCount(log2Ceil(maxFrameSamples + 1) - 1, 0)
  store.io.cfg.bits.metadata :=
    PredictiveEscapeHuffmanPayloadChecks.metadata(headerReg, maxFrameSamples)

  entropyDecoder.io.cfg.valid := treeParser.io.info.valid
  entropyDecoder.io.cfg.bits.frameId := treeParser.io.info.bits.frameId
  entropyDecoder.io.cfg.bits.symbolCount := treeParser.io.info.bits.symbolCount
  entropyDecoder.io.cfg.bits.nodeCount := treeParser.io.info.bits.nodeCount
  entropyDecoder.io.cfg.bits.byteCount := entropyBytes
  entropyDecoder.io.cfg.bits.bitCount := headerReg.entropyBitCount
  treeParser.io.info.ready := entropyDecoder.io.cfg.ready
  treeNodeStage.io.in <> treeParser.io.node
  entropyDecoder.io.node <> treeNodeStage.io.out

  treeByteStage.io.in.valid := false.B
  treeByteStage.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  treeParser.io.in <> treeByteStage.io.out
  entropyByteStage.io.in.valid := false.B
  entropyByteStage.io.in.bits := 0.U.asTypeOf(new ByteBeat(1))
  entropyDecoder.io.in <> entropyByteStage.io.out

  symbolStage.io.in <> entropyDecoder.io.out
  store.io.denseIn.valid := symbolStage.io.out.valid
  store.io.denseIn.bits.data := symbolStage.io.out.bits.symbol
  store.io.denseIn.bits.needsSide := symbolStage.io.out.bits.symbol === 0.U
  store.io.denseIn.bits.frameStart := symbolStage.io.out.bits.frameStart
  store.io.denseIn.bits.frameEnd := symbolStage.io.out.bits.frameEnd
  symbolStage.io.out.ready := store.io.denseIn.ready

  store.io.sideIn.valid := sideValueValidReg
  store.io.sideIn.bits.data := sideValueReg
  when(store.io.sideIn.fire) {
    sideValueValidReg := false.B
  }

  val treeSectionIndex = byteCountReg
  val entropySectionIndex = byteCountReg - treeEndOffset
  val treeSectionFinal = treeSectionIndex + 1.U === treeEndOffset
  val entropySectionFinal = entropySectionIndex + 1.U === entropyBytes
  val treeRoutedByte = Wire(new ByteBeat(1))
  treeRoutedByte.data := io.in.bits.data
  treeRoutedByte.nBytes := 1.U
  treeRoutedByte.frameStart := treeSectionIndex === 0.U
  treeRoutedByte.frameEnd := treeSectionFinal
  val entropyRoutedByte = Wire(new ByteBeat(1))
  entropyRoutedByte.data := io.in.bits.data
  entropyRoutedByte.nBytes := 1.U
  entropyRoutedByte.frameStart := entropySectionIndex === 0.U
  entropyRoutedByte.frameEnd := entropySectionFinal

  val selectedSectionReady = MuxCase(false.B, Seq(
    (stateReg === sTree) -> treeByteStage.io.in.ready,
    (stateReg === sEntropy) -> entropyByteStage.io.in.ready,
    (stateReg === sSide) -> !sideValueValidReg
  ))
  val activeInputState =
    stateReg === sTree || stateReg === sEntropy || stateReg === sSide
  io.in.ready := activeInputState &&
    Mux(io.in.valid && globalMarkerMalformed, true.B, selectedSectionReady)
  val routedValid = io.in.valid && activeInputState && !globalMarkerMalformed
  treeByteStage.io.in.valid := routedValid && stateReg === sTree
  treeByteStage.io.in.bits := treeRoutedByte
  entropyByteStage.io.in.valid := routedValid && stateReg === sEntropy
  entropyByteStage.io.in.bits := entropyRoutedByte

  val insertedSideByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (sideByteIndexReg << 3)
  val completedSideWord = sideWordReg | insertedSideByte(sampleBits - 1, 0)
  val finalSideByte = sideByteIndexReg === (SampleBytes - 1).U

  io.cfg.ready := stateReg === sIdle && !abortChildrenReg
  io.descriptor <> store.io.descriptor
  store.io.denseRead <> io.denseRead
  io.denseOut <> store.io.denseOut
  store.io.sideRead <> io.sideRead
  io.sideOut <> store.io.sideOut
  store.io.release <> io.release

  val setupTreeFire = treeParser.io.cfg.fire
  val setupStoreFire = store.io.cfg.fire
  val setupComplete =
    (!treeCfgPendingReg || setupTreeFire) &&
      (!storeCfgPendingReg || setupStoreFire)
  val childErrors = Seq(treeParser.io.error, entropyDecoder.io.error,
    store.io.error)
  val childError = childErrors.map(_.valid).reduce(_ || _)
  val childErrorStatus = MuxCase(StreamStatus.InternalError,
    childErrors.map(error => error.valid -> error.bits))
  val inputStoreError = store.io.error.valid && !descriptorConsumedReg

  io.error.valid := errorValidReg || childError
  io.error.bits := Mux(errorValidReg, errorStatusReg, childErrorStatus)

  def abort(status: StreamStatus.Type): Unit = {
    abortChildrenReg := true.B
    stateReg := sIdle
    treeCfgPendingReg := false.B
    storeCfgPendingReg := false.B
    sideValueValidReg := false.B
    descriptorConsumedReg := false.B
    byteCountReg := 0.U
    errorValidReg := true.B
    errorStatusReg := status
  }

  when(io.cfg.fire) {
    when(headerValid) {
      headerReg := io.cfg.bits
      treeCfgPendingReg := true.B
      storeCfgPendingReg := true.B
      byteCountReg := 0.U
      sideWordReg := 0.U
      sideByteIndexReg := 0.U
      sideValueValidReg := false.B
      descriptorConsumedReg := false.B
      stateReg := sSetup
    }.otherwise {
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(stateReg === sSetup) {
    when(setupTreeFire) { treeCfgPendingReg := false.B }
    when(setupStoreFire) { storeCfgPendingReg := false.B }
    when(setupComplete) { stateReg := sTree }
  }

  when(io.in.fire) {
    when(globalMarkerMalformed) {
      abort(StreamStatus.MalformedStream)
    }.otherwise {
      byteCountReg := byteCountReg + 1.U
      when(stateReg === sTree && treeSectionFinal) {
        stateReg := sEntropy
      }.elsewhen(stateReg === sEntropy && entropySectionFinal) {
        stateReg := Mux(headerReg.sideCount === 0.U, sStored, sSide)
      }.elsewhen(stateReg === sSide) {
        sideWordReg := completedSideWord
        when(finalSideByte) {
          sideValueReg := completedSideWord
          sideValueValidReg := true.B
          sideWordReg := 0.U
          sideByteIndexReg := 0.U
          when(finalPayloadByte) { stateReg := sStored }
        }.otherwise {
          sideByteIndexReg := sideByteIndexReg + 1.U
        }
      }
    }
  }

  when(treeParser.io.error.valid || entropyDecoder.io.error.valid ||
      inputStoreError) {
    abort(childErrorStatus)
  }
  when(io.descriptor.fire) {
    descriptorConsumedReg := true.B
  }
  when(io.release.fire && io.release.bits === headerReg.frameId) {
    stateReg := sIdle
    descriptorConsumedReg := false.B
  }
}

object EmitPredictiveEscapeHuffmanPayloadStoreAddressedUInt16_4096
    extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new PredictiveEscapeHuffmanPayloadStoreAddressed(
      sampleBits = 16,
      signedData = false,
      maxFrameSamples = 4096,
      maxCodeEntries = 128,
      maxCodeBits = 127,
      useExplicitBlockRam = true
    ),
    Array(
      "--target-dir",
      "build/predictive_escape_huffman_payload_store_addressed_uint16_4096"
    )
  )
}
