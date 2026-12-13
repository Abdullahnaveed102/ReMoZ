/*
 * ReMoZ | spm | SparseMapSimpleIntCompressor
 *
 * Choose between raw samples and a bitmap with nonzero values per block.
 * - Inputs: cfg supplies the frame settings; in carries integer samples.
 * - Outputs: out carries SPM1 bytes; result reports frame status.
 */

package modularhwcomp.pipelines.sparsemap

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.api.ScalarFormat
import modularhwcomp.blocking.{BlockCollector, BlockScheduler}
import modularhwcomp.coding.ZeroBitmapSplitter
import modularhwcomp.formats.sparsemap.{SparseMapBlockSerializer, SparseMapHeaderSerializer}
import modularhwcomp.manifest.SparseMapInstanceGraphs
import modularhwcomp.manifest.registry.{ContractBoundModule, ContractCheckedConnectionLedger}
import modularhwcomp.manifest.schema.PortDirection
import modularhwcomp.protocol._

/**
  * Lightweight lossless compressor composed from reusable block primitives.
  *
  * Every bounded block is stored either as raw little-endian samples or as a
  * zero-position bitmap followed by its exact nonzero values. Selection is
  * local and deterministic, so blocks are independently decodable and
  * incompressible data has only the two-byte record overhead.
  */
class SparseMapSimpleIntCompressor(
    val sampleBits: Int = 32,
    val maxBlockSize: Int = 64,
    val outBytes: Int = 4,
    val moduleId: Int = 600
) extends Module {
  require(Seq(8, 16, 32).contains(sampleBits))
  require(maxBlockSize >= 1 && maxBlockSize <= 255)
  require(outBytes >= 1)
  require(moduleId >= 0 && moduleId < (1 << 16))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new SparseMapCodecConfig(maxBlockSize)))
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(outBytes))
    val result = Decoupled(new FrameResult(1))
  })

  private val contractInstances = SparseMapInstanceGraphs.forwardInstances(
    ScalarFormat.UInt(sampleBits), maxBlockSize)

  private val header = Module(new SparseMapHeaderSerializer(maxBlockSize))
  private val scheduler = Module(new BlockScheduler(sampleBits, maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = contractInstances.scheduler.contract
  })
  private val collector = Module(new BlockCollector(sampleBits, maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = contractInstances.collector.contract
  })
  private val splitter = Module(new ZeroBitmapSplitter(sampleBits, maxBlockSize)
      with ContractBoundModule {
    override val nativeModuleContract = contractInstances.splitter.contract
  })
  private val serializer = Module(
    new SparseMapBlockSerializer(sampleBits, maxBlockSize)
      with ContractBoundModule {
      override val nativeModuleContract = contractInstances.serializer.contract
    })
  private val bytePack = Module(new BytePacker(outBytes))

  // Each connect checks and wires the same pair of ports. The frame controller
  // supplies the scheduler configuration separately from these three data paths.
  private val physicalConnections = new ContractCheckedConnectionLedger(
    SparseMapInstanceGraphs.forwardBodyIdentity, contractInstances.entries)
  physicalConnections.connect(
    physicalConnections.bindOutput(
      scheduler, scheduler.io.out, contractInstances.scheduler, "out"),
    physicalConnections.bindInput(
      collector, collector.io.in, contractInstances.collector, "in"))
  physicalConnections.connect(
    physicalConnections.bindOutput(
      collector, collector.io.out, contractInstances.collector, "out"),
    physicalConnections.bindInput(
      splitter, splitter.io.in, contractInstances.splitter, "in"))
  physicalConnections.connect(
    physicalConnections.bindOutput(
      splitter, splitter.io.out, contractInstances.splitter, "out"),
    physicalConnections.bindInput(
      serializer, serializer.io.in, contractInstances.serializer, "in"))
  physicalConnections.parentOwned(
    contractInstances.scheduler, PortDirection.Input, "cfg",
    "complete-codec frame controller owns runtime block configuration")
  physicalConnections.externallyExposed(
    contractInstances.scheduler, PortDirection.Input, "in",
    "complete-codec frame input drives the block spine")
  physicalConnections.parentOwned(
    contractInstances.serializer, PortDirection.Output, "out",
    "complete-codec header/body mux owns the serialized block stream")
  private[modularhwcomp] val checkedPhysicalBlockSpine =
    physicalConnections.seal()
  io.out <> bytePack.io.out

  val activeReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val configReg = Reg(new SparseMapCodecConfig(maxBlockSize))
  val headerCfgPendingReg = RegInit(false.B)
  val blockCfgPendingReg = RegInit(false.B)
  val headerPhaseReg = RegInit(false.B)
  val expectedItemsReg = RegInit(0.U(64.W))
  val inputItemsReg = RegInit(0.U(64.W))
  val outputBytesReg = RegInit(0.U(64.W))
  val blockCountReg = RegInit(0.U(32.W))
  val resultReg = Reg(new FrameResult(1))

  io.cfg.ready := !activeReg && !resultValidReg &&
    !headerCfgPendingReg && !blockCfgPendingReg

  header.io.cfg.valid := headerCfgPendingReg
  header.io.cfg.bits := configReg
  when(header.io.cfg.fire) {
    headerCfgPendingReg := false.B
  }

  scheduler.io.cfg.valid := blockCfgPendingReg
  scheduler.io.cfg.bits.frameId := configReg.frame.frameId
  scheduler.io.cfg.bits.blockSize := configReg.blockSize
  when(scheduler.io.cfg.fire) {
    blockCfgPendingReg := false.B
  }

  scheduler.io.in.valid := activeReg && !blockCfgPendingReg && io.in.valid
  scheduler.io.in.bits := io.in.bits
  io.in.ready := activeReg && !blockCfgPendingReg && scheduler.io.in.ready

  bytePack.io.in.valid := Mux(
    headerPhaseReg,
    header.io.out.valid,
    serializer.io.out.valid
  )
  bytePack.io.in.bits := Mux(
    headerPhaseReg,
    header.io.out.bits,
    serializer.io.out.bits
  )
  header.io.out.ready := headerPhaseReg && bytePack.io.in.ready
  serializer.io.out.ready := !headerPhaseReg && bytePack.io.in.ready

  io.result.valid := resultValidReg
  io.result.bits := resultReg
  when(io.result.fire) {
    resultValidReg := false.B
  }

  when(io.cfg.fire) {
    val supported =
      io.cfg.bits.frame.contractVersion === ProtocolVersion.current.U &&
      io.cfg.bits.frame.inputCountKnown &&
      io.cfg.bits.frame.sourceCountKnown &&
      io.cfg.bits.frame.inputItemCount === io.cfg.bits.frame.sourceItemCount &&
      io.cfg.bits.frame.elementBits === sampleBits.U &&
      io.cfg.bits.blockSize >= 1.U &&
      io.cfg.bits.blockSize <= maxBlockSize.U

    configReg := io.cfg.bits
    expectedItemsReg := io.cfg.bits.frame.sourceItemCount
    inputItemsReg := 0.U
    outputBytesReg := 0.U
    blockCountReg := 0.U

    when(supported) {
      activeReg := true.B
      headerCfgPendingReg := true.B
      blockCfgPendingReg := io.cfg.bits.frame.sourceItemCount =/= 0.U
      headerPhaseReg := true.B
    }.otherwise {
      activeReg := false.B
      resultReg.frameId := io.cfg.bits.frame.frameId
      resultReg.status := StreamStatus.UnsupportedConfig
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := 0.U
      resultReg.outputItems(0) := 0.U
      resultReg.outputBytes(0) := 0.U
      resultReg.blockCount := 0.U
      resultValidReg := true.B
    }
  }

  when(header.io.done) {
    headerPhaseReg := false.B
  }

  when(io.in.fire) {
    val nextItems = inputItemsReg + 1.U
    assert(io.in.bits.nSamples === 1.U,
      "SparseMapSimpleIntCompressor: exactly one sample is required per beat")
    assert(io.in.bits.frameStart === (inputItemsReg === 0.U),
      "SparseMapSimpleIntCompressor: frameStart must mark the first sample")
    assert(nextItems <= expectedItemsReg,
      "SparseMapSimpleIntCompressor: input exceeds the configured count")
    assert(io.in.bits.frameEnd === (nextItems === expectedItemsReg),
      "SparseMapSimpleIntCompressor: frameEnd disagrees with source count")
    inputItemsReg := nextItems
  }

  when(serializer.io.in.fire) {
    blockCountReg := blockCountReg + 1.U
  }

  when(io.out.fire) {
    val nextBytes = outputBytesReg + io.out.bits.nBytes
    outputBytesReg := nextBytes
    when(io.out.bits.frameEnd) {
      assert(inputItemsReg === expectedItemsReg,
        "SparseMapSimpleIntCompressor: output ended before all samples arrived")
      activeReg := false.B
      resultReg.frameId := configReg.frame.frameId
      resultReg.status := StreamStatus.Success
      resultReg.sourceId := moduleId.U
      resultReg.inputItems := inputItemsReg
      resultReg.outputItems(0) := nextBytes
      resultReg.outputBytes(0) := nextBytes
      resultReg.blockCount := blockCountReg
      resultValidReg := true.B
    }
  }
}

object EmitSparseMapSimpleIntCompressorUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SparseMapSimpleIntCompressor(sampleBits = 16, maxBlockSize = 64, outBytes = 4),
    Array("--target-dir", "build/sparsemap_simple_int_compressor_uint16")
  )
}
