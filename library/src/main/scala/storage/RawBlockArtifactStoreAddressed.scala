/*
 * ReMoZ | storage | RawBlockArtifactStoreAddressed
 *
 * - Inputs: cfg, in, read, release.
 * - Outputs: descriptor, readOut, error, busy.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.protocol._

/**
  * Durable, format-neutral owner for one exact raw source block.
  *
  * A full [[BlockTag]] configures a commanded extent of one-sample framed
  * beats.  Accepted stored patterns are written sequentially into synchronous
  * memory, so a 64-position owner has neither a frame-wide input record nor a
  * bank of parallel write ports.  Every accepted configuration publishes one
  * atomic descriptor: Success transfers durable ownership, while an invalid
  * configuration or malformed commanded capture publishes a non-owning
  * terminal outcome.  No partial raw artifact is ever readable.
  *
  * Successful ownership begins only after descriptor transfer.  Reads and
  * releases carry the complete block tag, one read may be outstanding, and a
  * live artifact survives invalid accesses until an exact full-tag release.
  * Asserted reads have priority over release, while pending memory work and a
  * backpressured response fence release.  The module interprets no stored bit:
  * integer, fixed, floating, and opaque formats share the same RTL behavior.
  */
class RawBlockArtifactStoreAddressed(
    val scalarFormat: ScalarFormat,
    val maxBlockSize: Int = 64
) extends Module {
  require(scalarFormat != null, "raw block artifact format cannot be null")
  require(
    maxBlockSize >= 1 && maxBlockSize <= 4096,
    "raw block artifact capacity must be in [1, 4096]"
  )

  private val SampleBits = scalarFormat.storageBits
  private val AddressBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new SampleBeat(1, SampleBits)))

    val descriptor = Decoupled(
      new RawBlockArtifactDescriptor(maxBlockSize))
    val read = Flipped(Decoupled(
      new RawBlockArtifactReadRequest(maxBlockSize)))
    val readOut = Decoupled(
      new RawBlockArtifactReadResponse(SampleBits, maxBlockSize))
    val release = Flipped(Decoupled(new RawBlockArtifactRelease))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, capture, publish, live = Value
  }

  private val stateReg = RegInit(State.idle)
  private val sourceTagReg = Reg(new BlockTag)
  private val descriptorReg =
    Reg(new RawBlockArtifactDescriptor(maxBlockSize))
  private val captureIndexReg = RegInit(0.U(AddressBits.W))
  private val protocolInvalidReg = RegInit(false.B)

  private val rawMemory = SyncReadMem(maxBlockSize, UInt(SampleBits.W))
  private val readPendingReg = RegInit(false.B)
  private val readPositionReg = RegInit(0.U(AddressBits.W))
  private val readResponseReg =
    Reg(new RawBlockArtifactReadResponse(SampleBits, maxBlockSize))
  private val readResponseValidReg = RegInit(false.B)

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock

  private def publish(
      tag: BlockTag,
      available: Bool,
      status: StreamStatus.Type
  ): Unit = {
    descriptorReg.tag := tag
    descriptorReg.artifactAvailable := available
    descriptorReg.selectionStatus := status
    stateReg := State.publish
  }

  private def report(status: StreamStatus.Type): Unit = {
    errorValidReg := true.B
    errorStatusReg := status
  }

  io.cfg.ready := stateReg === State.idle
  io.in.ready := stateReg === State.capture

  io.descriptor.valid := stateReg === State.publish
  io.descriptor.bits := descriptorReg

  private val readPortFree = !readPendingReg && !readResponseValidReg
  io.read.ready := stateReg === State.live && readPortFree
  private val readIdentityValid =
    tagsMatch(io.read.bits.tag, descriptorReg.tag)
  private val readPositionValid =
    io.read.bits.position.pad(32) < descriptorReg.tag.itemCount
  private val acceptedRead =
    io.read.fire && readIdentityValid && readPositionValid
  private val invalidRead =
    io.read.fire && !(readIdentityValid && readPositionValid)
  private val readData = rawMemory.read(io.read.bits.position, acceptedRead)

  io.readOut.valid := readResponseValidReg
  io.readOut.bits := readResponseReg

  private val releaseIdentityValid =
    tagsMatch(io.release.bits.tag, descriptorReg.tag)
  private val releaseSafe = stateReg === State.live &&
    !io.read.valid && !readPendingReg && !readResponseValidReg
  io.release.ready := releaseSafe
  private val wrongRelease = io.release.fire && !releaseIdentityValid

  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := stateReg =/= State.idle ||
    readPendingReg || readResponseValidReg

  when(io.cfg.fire) {
    sourceTagReg := io.cfg.bits
    captureIndexReg := 0.U
    protocolInvalidReg := false.B
    readPendingReg := false.B
    readResponseValidReg := false.B

    val countSupported =
      io.cfg.bits.itemCount >= 1.U &&
        io.cfg.bits.itemCount <= maxBlockSize.U
    when(countSupported) {
      stateReg := State.capture
    }.otherwise {
      publish(
        io.cfg.bits,
        false.B,
        StreamStatus.UnsupportedConfig
      )
      report(StreamStatus.UnsupportedConfig)
    }
  }

  when(io.in.fire) {
    val last =
      captureIndexReg.pad(32) + 1.U >= sourceTagReg.itemCount
    val expectedStart =
      captureIndexReg === 0.U && sourceTagReg.blockIndex === 0.U
    val expectedEnd = last && sourceTagReg.lastBlock
    val protocolValid =
      io.in.bits.nSamples === 1.U &&
        io.in.bits.frameStart === expectedStart &&
        io.in.bits.frameEnd === expectedEnd
    val nextProtocolInvalid = protocolInvalidReg || !protocolValid

    rawMemory.write(captureIndexReg, io.in.bits.samples(0))
    protocolInvalidReg := nextProtocolInvalid

    when(last) {
      publish(
        sourceTagReg,
        !nextProtocolInvalid,
        Mux(
          nextProtocolInvalid,
          StreamStatus.ProtocolViolation,
          StreamStatus.Success
        )
      )
      when(nextProtocolInvalid) {
        report(StreamStatus.ProtocolViolation)
      }
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(io.descriptor.fire) {
    when(descriptorReg.artifactAvailable) {
      stateReg := State.live
    }.otherwise {
      stateReg := State.idle
    }
  }

  when(acceptedRead) {
    readPendingReg := true.B
    readPositionReg := io.read.bits.position
  }
  when(readPendingReg) {
    readPendingReg := false.B
    readResponseReg.tag := descriptorReg.tag
    readResponseReg.position := readPositionReg
    readResponseReg.storedBits := readData
    readResponseValidReg := true.B
  }
  when(io.readOut.fire) {
    readResponseValidReg := false.B
  }

  when(invalidRead) {
    report(StreamStatus.ProtocolViolation)
  }
  when(wrongRelease) {
    report(StreamStatus.ProtocolViolation)
  }
  when(io.release.fire && releaseIdentityValid) {
    stateReg := State.idle
    captureIndexReg := 0.U
    protocolInvalidReg := false.B
  }
}

/** Emits the selected exact binary32, 64-position raw owner. */
object EmitRawBlockArtifactStoreAddressedBinary32Block64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new RawBlockArtifactStoreAddressed(
      scalarFormat = ScalarFormat.binary32,
      maxBlockSize = 64
    ),
    Array(
      "--target-dir",
      "build/raw_block_artifact_store_addressed_binary32_block64"
    )
  )
}
