/*
 * ReMoZ | storage | FloatingDomainBlockReplayAddressed
 *
 * Exact sequential replay client for one floating-domain block artifact.
 * - RTL emitter: EmitFloatingDomainBlockReplayBinary32Block64Side16.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.coding.DenseSideJoiner
import modularhwcomp.protocol._

/**
  * Exact sequential replay client for one floating-domain block artifact.
  *
  * Raw-only artifacts read the retained original bits. Compact artifacts read
  * every dense position and consume one ordered side value exactly when the
  * stored map requests it. The existing dense/side joiner and framed floating
  * joiner validate and restore the canonical representation before one
  * `BlockSample` is released. A matching block release is issued only after the
  * final reconstructed sample transfers.
  *
  * This is a correctness-oriented addressed client. It permits one outstanding
  * request at a time and makes no continuous-throughput claim.
  */
class FloatingDomainBlockReplayAddressed(
    val scalarFormat: ScalarFormat,
    val maxBlockSize: Int = 64,
    val maxSideItems: Int = 16
) extends Module {
  require(scalarFormat != null, "floating-domain replay format cannot be null")
  require(
    scalarFormat == ScalarFormat.binary16 ||
      scalarFormat == ScalarFormat.BFloat16 ||
      scalarFormat == ScalarFormat.binary32,
    "floating-domain replay supports binary16, bfloat16, or binary32"
  )
  require(maxBlockSize >= 2 && maxBlockSize <= 64,
    "floating-domain replay block capacity must be in [2, 64]")
  require(maxSideItems >= 2 && maxSideItems <= maxBlockSize,
    "floating-domain replay side capacity must be in [2, maxBlockSize]")

  private val SampleBits = scalarFormat.storageBits
  private val AddressBits = log2Ceil(maxBlockSize)
  private val CountBits = log2Ceil(maxBlockSize + 1)
  private val SideAddressBits = log2Ceil(maxSideItems)

  val io = IO(new Bundle {
    val descriptor = Flipped(Decoupled(
      new FloatingDomainBlockArtifactDescriptor(maxBlockSize)))

    val denseRead = Decoupled(UInt(AddressBits.W))
    val denseIn = Flipped(Decoupled(new DenseSideDenseBeat(SampleBits)))
    val sideRead = Decoupled(UInt(SideAddressBits.W))
    val sideIn = Flipped(Decoupled(new DenseSideValue(SampleBits)))

    val rawRead = Decoupled(UInt(AddressBits.W))
    val rawIn = Flipped(Decoupled(
      new FloatingDomainRawReadResponse(SampleBits, maxBlockSize)))

    val release = Decoupled(new FloatingDomainBlockRelease)
    val out = Decoupled(new BlockSample(SampleBits))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, requestRaw, waitRaw, outputRaw, requestDense, waitDense,
      requestSide, waitSide, joinCompact, release = Value
  }

  private val stateReg = RegInit(State.idle)
  private val descriptorReg = Reg(
    new FloatingDomainBlockArtifactDescriptor(maxBlockSize))
  private val positionReg = RegInit(0.U(CountBits.W))
  private val sideIndexReg = RegInit(0.U(CountBits.W))
  private val denseReg = Reg(new DenseSideDenseBeat(SampleBits))
  private val sideReg = Reg(new DenseSideValue(SampleBits))
  private val rawReg = Reg(
    new FloatingDomainRawReadResponse(SampleBits, maxBlockSize))

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B

  private val denseSideJoiner = Module(
    new DenseSideJoiner(SampleBits, SampleBits))
  private val floatingJoiner = Module(
    new FramedFloatingDomainJoiner(scalarFormat, lanes = 1))

  private val descriptorCountValid =
    io.descriptor.bits.tag.itemCount >= 1.U &&
      io.descriptor.bits.tag.itemCount <= maxBlockSize.U &&
      io.descriptor.bits.bypassCount <= maxBlockSize.U &&
      io.descriptor.bits.bypassCount <= io.descriptor.bits.tag.itemCount
  private val compactDescriptorValid =
    io.descriptor.bits.compactAvailable &&
      io.descriptor.bits.selectionStatus === StreamStatus.Success &&
      io.descriptor.bits.bypassCount <= maxSideItems.U
  private val rawDescriptorValid =
    !io.descriptor.bits.compactAvailable &&
      io.descriptor.bits.selectionStatus === StreamStatus.CapacityExceeded &&
      io.descriptor.bits.bypassCount > maxSideItems.U
  private val descriptorMalformed =
    !descriptorCountValid || !(compactDescriptorValid || rawDescriptorValid)

  io.descriptor.ready := stateReg === State.idle

  io.rawRead.valid := stateReg === State.requestRaw
  io.rawRead.bits := positionReg(AddressBits - 1, 0)
  io.rawIn.ready := stateReg === State.waitRaw

  io.denseRead.valid := stateReg === State.requestDense
  io.denseRead.bits := positionReg(AddressBits - 1, 0)
  io.denseIn.ready := stateReg === State.waitDense
  io.sideRead.valid := stateReg === State.requestSide
  io.sideRead.bits := sideIndexReg(SideAddressBits - 1, 0)
  io.sideIn.ready := stateReg === State.waitSide

  denseSideJoiner.io.dense.valid := stateReg === State.joinCompact
  denseSideJoiner.io.dense.bits := denseReg
  denseSideJoiner.io.side.valid :=
    stateReg === State.joinCompact && denseReg.needsSide
  denseSideJoiner.io.side.bits := sideReg

  floatingJoiner.io.in.valid := denseSideJoiner.io.out.valid
  floatingJoiner.io.in.bits.finiteNormalBits(0) := Mux(
    denseSideJoiner.io.out.bits.needsSide,
    0.U,
    denseSideJoiner.io.out.bits.denseData
  )
  floatingJoiner.io.in.bits.bypassBits(0) := Mux(
    denseSideJoiner.io.out.bits.needsSide,
    denseSideJoiner.io.out.bits.sideData,
    0.U
  )
  floatingJoiner.io.in.bits.bypassMask :=
    denseSideJoiner.io.out.bits.needsSide.asUInt
  floatingJoiner.io.in.bits.nSamples := 1.U
  floatingJoiner.io.in.bits.frameStart :=
    denseSideJoiner.io.out.bits.frameStart
  floatingJoiner.io.in.bits.frameEnd :=
    denseSideJoiner.io.out.bits.frameEnd
  denseSideJoiner.io.out.ready := floatingJoiner.io.in.ready

  private val finalPosition =
    positionReg + 1.U >= descriptorReg.tag.itemCount
  private val compactSideCountAfterOutput =
    sideIndexReg + denseReg.needsSide.asUInt
  private val compactFinalCountMatches =
    !finalPosition ||
      compactSideCountAfterOutput === descriptorReg.bypassCount
  private val reconstructedStoredBits = Mux(
    stateReg === State.outputRaw,
    rawReg.storedBits,
    floatingJoiner.io.out.bits.samples(0)
  )
  private val reconstructedValid = Mux(
    stateReg === State.outputRaw,
    true.B,
    stateReg === State.joinCompact &&
      floatingJoiner.io.out.valid &&
      compactFinalCountMatches
  )

  io.out.valid := reconstructedValid
  io.out.bits.sample := reconstructedStoredBits
  io.out.bits.frameId := descriptorReg.tag.frameId
  io.out.bits.blockIndex := descriptorReg.tag.blockIndex
  io.out.bits.frameStart :=
    descriptorReg.tag.blockIndex === 0.U && positionReg === 0.U
  io.out.bits.frameEnd := descriptorReg.tag.lastBlock && finalPosition
  io.out.bits.blockStart := positionReg === 0.U
  io.out.bits.blockEnd := finalPosition
  floatingJoiner.io.out.ready :=
    stateReg === State.joinCompact && Mux(
      finalPosition && !compactFinalCountMatches,
      true.B,
      io.out.ready)

  io.release.valid := stateReg === State.release
  io.release.bits.frameId := descriptorReg.tag.frameId
  io.release.bits.blockIndex := descriptorReg.tag.blockIndex

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  when(io.descriptor.fire) {
    descriptorReg := io.descriptor.bits
    positionReg := 0.U
    sideIndexReg := 0.U
    when(descriptorMalformed) {
      report(StreamStatus.UnsupportedConfig)
      stateReg := State.release
    }.elsewhen(io.descriptor.bits.compactAvailable) {
      stateReg := State.requestDense
    }.otherwise {
      stateReg := State.requestRaw
    }
  }

  when(io.rawRead.fire) {
    stateReg := State.waitRaw
  }
  when(io.rawIn.fire) {
    when(io.rawIn.bits.position.pad(CountBits) =/= positionReg) {
      report(StreamStatus.ProtocolViolation)
      stateReg := State.release
    }.otherwise {
      rawReg := io.rawIn.bits
      stateReg := State.outputRaw
    }
  }

  when(io.denseRead.fire) {
    stateReg := State.waitDense
  }
  when(io.denseIn.fire) {
    val expectedStart = positionReg === 0.U
    val expectedEnd = finalPosition
    when(io.denseIn.bits.frameStart =/= expectedStart ||
        io.denseIn.bits.frameEnd =/= expectedEnd) {
      report(StreamStatus.ProtocolViolation)
      stateReg := State.release
    }.otherwise {
      denseReg := io.denseIn.bits
      when(io.denseIn.bits.needsSide) {
        when(sideIndexReg >= descriptorReg.bypassCount) {
          report(StreamStatus.ProtocolViolation)
          stateReg := State.release
        }.otherwise {
          stateReg := State.requestSide
        }
      }.otherwise {
        sideReg.data := 0.U
        stateReg := State.joinCompact
      }
    }
  }

  when(io.sideRead.fire) {
    stateReg := State.waitSide
  }
  when(io.sideIn.fire) {
    sideReg := io.sideIn.bits
    stateReg := State.joinCompact
  }

  when(stateReg === State.joinCompact &&
      floatingJoiner.io.out.fire &&
      finalPosition && !compactFinalCountMatches) {
    report(StreamStatus.ProtocolViolation)
    stateReg := State.release
  }

  when(io.out.fire) {
    when(stateReg === State.outputRaw) {
      when(finalPosition) {
        stateReg := State.release
      }.otherwise {
        positionReg := positionReg + 1.U
        stateReg := State.requestRaw
      }
    }.otherwise {
      when(finalPosition) {
        stateReg := State.release
      }.otherwise {
        positionReg := positionReg + 1.U
        when(denseReg.needsSide) {
          sideIndexReg := sideIndexReg + 1.U
        }
        stateReg := State.requestDense
      }
    }
  }

  when(io.release.fire) {
    stateReg := State.idle
    positionReg := 0.U
    sideIndexReg := 0.U
  }
}

object EmitFloatingDomainBlockReplayBinary32Block64Side16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new FloatingDomainBlockReplayAddressed(
      ScalarFormat.binary32,
      maxBlockSize = 64,
      maxSideItems = 16
    ),
    Array(
      "--target-dir",
      "build/floating_domain_block_replay_binary32_block64_side16"
    )
  )
}
