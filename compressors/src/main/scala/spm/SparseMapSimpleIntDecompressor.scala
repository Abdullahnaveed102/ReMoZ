/*
 * ReMoZ | spm | SparseMapSimpleIntDecompressor
 *
 * - Inputs: cfg (FrameCommand), in (ByteBeat).
 * - Outputs: out (SampleBeat), result (FrameResult).
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.ByteUnpacker
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.BlockExpander
import modularhwcomp.coding.ZeroBitmapJoiner
import modularhwcomp.formats.sparsemap.{SparseMapBlockParser, SparseMapHeaderParser}
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.manifest.SparseMapInstanceGraphs
import modularhwcomp.manifest.registry.{ContractBoundModule, ContractCheckedConnectionLedger}
import modularhwcomp.manifest.schema.PortDirection
import modularhwcomp.protocol._

/** Validating exact inverse of [[SparseMapSimpleIntCompressor]]. */
class SparseMapSimpleIntDecompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val inBytes: Int = 4,
    val moduleId: Int = 601
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(inBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new FrameCommand))
    val in = Flipped(Decoupled(new ByteBeat(inBytes)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val result = Decoupled(new FrameResult(1))
  })

  private val contractInstances = SparseMapInstanceGraphs.inverseInstances(
    ScalarFormat.UInt(sampleBits), maxBlockSize)

  val pipelineResetReg = RegInit(false.B)
  pipelineResetReg := false.B
  val childReset = reset.asBool || pipelineResetReg

  private val byteUnpack = withReset(childReset) { Module(new ByteUnpacker(inBytes)) }
  private val parserByteStage = withReset(childReset) {
    Module(new ElasticBuffer(new ByteBeat(1), entries = 1))
  }
  private val header = withReset(childReset) {
    Module(new SparseMapHeaderParser(sampleBits, maxBlockSize))
  }
  private val parser = withReset(childReset) {
    Module(new SparseMapBlockParser(sampleBits, maxBlockSize)
        with ContractBoundModule {
      override val nativeModuleContract = contractInstances.parser.contract
    })
  }
  private val joiner = withReset(childReset) {
    Module(new ZeroBitmapJoiner(sampleBits, maxBlockSize)
        with ContractBoundModule {
      override val nativeModuleContract = contractInstances.joiner.contract
    })
  }
  private val expander = withReset(childReset) {
    Module(new BlockExpander(sampleBits, maxBlockSize)
        with ContractBoundModule {
      override val nativeModuleContract = contractInstances.expander.contract
    })
  }

  // The inverse block spine uses the same checked operation for physical
  // wiring and graph evidence; header/config routing remains parent-owned.
  private val physicalConnections = new ContractCheckedConnectionLedger(
    SparseMapInstanceGraphs.inverseBodyIdentity, contractInstances.entries)
  physicalConnections.connect(
    physicalConnections.bindOutput(
      parser, parser.io.out, contractInstances.parser, "out"),
    physicalConnections.bindInput(
      joiner, joiner.io.in, contractInstances.joiner, "in"))
  physicalConnections.connect(
    physicalConnections.bindOutput(
      joiner, joiner.io.out, contractInstances.joiner, "out"),
    physicalConnections.bindInput(
      expander, expander.io.in, contractInstances.expander, "in"))
  physicalConnections.parentOwned(
    contractInstances.parser, PortDirection.Input, "cfg",
    "complete-codec header controller supplies validated block configuration")
  physicalConnections.parentOwned(
    contractInstances.parser, PortDirection.Input, "in",
    "complete-codec header/body byte mux owns parser admission")
  physicalConnections.parentOwned(
    contractInstances.parser, PortDirection.Output, "error",
    "complete-codec fault controller observes parser status")
  physicalConnections.externallyExposed(
    contractInstances.expander, PortDirection.Output, "out",
    "expanded samples leave the selected inverse block spine")
  private[modularhwcomp] val checkedPhysicalBlockSpine =
    physicalConnections.seal()
  io.out <> expander.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val frameIdReg = RegInit(0.U(16.W))
  val commandSignedReg = RegInit(false.B)
  val bodyPhaseReg = RegInit(false.B)
  val parserCfgPendingReg = RegInit(false.B)
  val inputCountKnownReg = RegInit(false.B)
  val sourceCountKnownReg = RegInit(false.B)
  val expectedBytesReg = RegInit(0.U(64.W))
  val commandSourceReg = RegInit(0.U(64.W))
  val decodedBlockSizeReg = RegInit(0.U(log2Ceil(maxBlockSize + 1).W))
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputBytesReg = RegInit(0.U(64.W))
  val outputItemsReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg && !parserCfgPendingReg

  byteUnpack.io.in.valid := activeReg && io.in.valid
  byteUnpack.io.in.bits := io.in.bits
  io.in.ready := activeReg && byteUnpack.io.in.ready
  parserByteStage.io.in <> byteUnpack.io.out

  header.io.in.valid := activeReg && !bodyPhaseReg && parserByteStage.io.out.valid
  header.io.in.bits := parserByteStage.io.out.bits
  parser.io.in.valid := activeReg && bodyPhaseReg && !parserCfgPendingReg &&
    parserByteStage.io.out.valid
  parser.io.in.bits := parserByteStage.io.out.bits
  parserByteStage.io.out.ready := Mux(
    bodyPhaseReg,
    !parserCfgPendingReg && parser.io.in.ready,
    header.io.in.ready
  )
  header.io.out.ready := activeReg

  parser.io.cfg.valid := parserCfgPendingReg
  parser.io.cfg.bits.frameId := frameIdReg
  parser.io.cfg.bits.blockSize := decodedBlockSizeReg
  when(parser.io.cfg.fire) {
    parserCfgPendingReg := false.B
  }

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.elementBits === sampleBits.U &&
      (!io.cfg.bits.inputCountKnown || io.cfg.bits.inputItemCount >= 16.U)

    frameIdReg := io.cfg.bits.frameId
    commandSignedReg := io.cfg.bits.signedData
    inputCountKnownReg := io.cfg.bits.inputCountKnown
    sourceCountKnownReg := io.cfg.bits.sourceCountKnown
    expectedBytesReg := io.cfg.bits.inputItemCount
    commandSourceReg := io.cfg.bits.sourceItemCount
    expectedItemsReg := 0.U
    inputBytesReg := 0.U
    outputItemsReg := 0.U
    blockCountReg := 0.U
    bodyPhaseReg := false.B
    parserCfgPendingReg := false.B

    when(supported) {
      activeReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(io.in.fire) {
    val nextBytes = inputBytesReg + io.in.bits.nBytes
    assert(io.in.bits.nBytes >= 1.U && io.in.bits.nBytes <= inBytes.U,
      "SparseMapSimpleIntDecompressor: invalid physical byte count")
    assert(io.in.bits.frameStart === (inputBytesReg === 0.U),
      "SparseMapSimpleIntDecompressor: frameStart must mark the first byte")
    when(inputCountKnownReg) {
      assert(nextBytes <= expectedBytesReg,
        "SparseMapSimpleIntDecompressor: compressed input exceeds its command")
      when(io.in.bits.frameEnd) {
        assert(nextBytes === expectedBytesReg,
          "SparseMapSimpleIntDecompressor: final byte length differs from command")
      }
    }
    inputBytesReg := nextBytes
  }

  when(header.io.out.fire) {
    val sourceMismatch = sourceCountKnownReg &&
      commandSourceReg =/= header.io.out.bits.sourceItemCount
    val signedMismatch = commandSignedReg =/= header.io.out.bits.signedData

    when(sourceMismatch || signedMismatch) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := Mux(
        sourceMismatch,
        StreamStatus.LengthMismatch,
        StreamStatus.UnsupportedConfig
      )
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }.otherwise {
      expectedItemsReg := header.io.out.bits.sourceItemCount
      decodedBlockSizeReg := header.io.out.bits.blockSize
      when(header.io.out.bits.sourceItemCount === 0.U) {
        activeReg := false.B
        resultReg.frameId := frameIdReg
        resultReg.status := StreamStatus.Success
        resultReg.sourceId := moduleId.U
        resultReg.inputItems := inputBytesReg
        resultReg.outputItems(0) := 0.U
        resultReg.outputBytes(0) := 0.U
        resultReg.blockCount := 0.U
        resultValidReg := true.B
      }.otherwise {
        bodyPhaseReg := true.B
        parserCfgPendingReg := true.B
      }
    }
  }

  when(parser.io.out.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextItems = outputItemsReg + 1.U
    val lengthFailure = nextItems > expectedItemsReg ||
      (nextItems === expectedItemsReg && !io.out.bits.frameEnd) ||
      (io.out.bits.frameEnd && nextItems =/= expectedItemsReg)
    outputItemsReg := nextItems

    when(lengthFailure) {
      pipelineResetReg := true.B
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.LengthMismatch
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }.elsewhen(io.out.bits.frameEnd) {
      activeReg := false.B
      resultReg.frameId := frameIdReg
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputBytesReg
      resultReg.outputItems(0) := nextItems
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }

  when(header.io.error.valid || parser.io.error.valid) {
    pipelineResetReg := true.B
    activeReg := false.B
    resultReg.frameId := frameIdReg
    resultReg.status := Mux(
      header.io.error.valid,
      header.io.error.bits,
      parser.io.error.bits
    )
    resultReg.sourceId := moduleId.U
    resultReg.inputItems := inputBytesReg
    resultReg.outputItems(0) := outputItemsReg
    resultReg.outputBytes(0) := 0.U
    resultReg.blockCount := blockCountReg
    resultValidReg := true.B
  }
}

object EmitSparseMapSimpleIntDecompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseMapSimpleIntDecompressor(sampleBits = 16, maxBlockSize = 64, inBytes = 4),
    Array("--target-dir", "build/sparsemap_simple_int_decompressor_uint16")
  )
}
