/*
 * ReMoZ | storage | MappedBlockArtifactStoreAddressed
 *
 * - Inputs: cfg, in, read, release.
 * - Outputs: descriptor, readOut, error, busy.
 */

package modularhwcomp.storage

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Durable owner for one reference-plus-mapped-residual coding block.
  *
  * The first accepted code is retained as scalar reference metadata. Every
  * later code is written once into an addressed synchronous memory. A complete
  * and structurally valid commanded extent publishes one owning descriptor;
  * malformed or unsupported transactions publish a stable non-owning result.
  * No residual can be read before the successful descriptor transfers.
  *
  * Reads and release carry the complete [[BlockTag]]. One read may be in
  * flight, and asserted or pending reads fence release. Invalid reads and
  * releases report an error without destroying the live artifact, so a parent
  * may safely reuse the same block for analysis and multiple coding phases.
  */
class MappedBlockArtifactStoreAddressed(
    val sampleBits: Int = 16,
    val maxCodes: Int = 63
) extends Module {
  MappedBlockArtifactWidths.requireParameters(sampleBits, maxCodes)

  private val AddressBits = MappedBlockArtifactWidths.addressBits(maxCodes)
  private val CaptureCountBits = math.max(1, log2Ceil(maxCodes + 2))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new BlockTag))
    val in = Flipped(Decoupled(new CodeBeat(1, sampleBits)))

    val descriptor = Decoupled(
      new MappedBlockArtifactDescriptor(sampleBits, maxCodes))
    val read = Flipped(Decoupled(
      new MappedBlockArtifactReadRequest(maxCodes)))
    val readOut = Decoupled(
      new MappedBlockArtifactReadResponse(sampleBits, maxCodes))
    val release = Flipped(Decoupled(new MappedBlockArtifactRelease))

    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private object State extends ChiselEnum {
    val idle, capture, publish, live = Value
  }

  private val stateReg = RegInit(State.idle)
  private val sourceTagReg = Reg(new BlockTag)
  private val descriptorReg =
    Reg(new MappedBlockArtifactDescriptor(sampleBits, maxCodes))
  private val referenceReg = Reg(UInt(sampleBits.W))
  private val captureIndexReg = RegInit(0.U(CaptureCountBits.W))
  private val protocolInvalidReg = RegInit(false.B)

  private val mappedMemory = SyncReadMem(maxCodes, UInt(sampleBits.W))
  private val readPendingReg = RegInit(false.B)
  private val readPositionReg = RegInit(0.U(AddressBits.W))
  private val readResponseReg =
    Reg(new MappedBlockArtifactReadResponse(sampleBits, maxCodes))
  private val readResponseValidReg = RegInit(false.B)

  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)
  errorValidReg := false.B

  private def tagsMatch(left: BlockTag, right: BlockTag): Bool =
    left.frameId === right.frameId &&
      left.blockIndex === right.blockIndex &&
      left.itemCount === right.itemCount &&
      left.lastBlock === right.lastBlock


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
    io.read.bits.position.pad(32) < descriptorReg.mappedCount
  private val acceptedRead =
    io.read.fire && readIdentityValid && readPositionValid
  private val invalidRead =
    io.read.fire && !(readIdentityValid && readPositionValid)
  private val readData = mappedMemory.read(io.read.bits.position, acceptedRead)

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

    val countSupported = io.cfg.bits.itemCount >= 1.U &&
      io.cfg.bits.itemCount <= (maxCodes + 1).U
    when(countSupported) {
      stateReg := State.capture
    }.otherwise {
      descriptorReg.tag := io.cfg.bits
      descriptorReg.reference := 0.U
      descriptorReg.mappedCount := 0.U
      descriptorReg.artifactAvailable := false.B
      descriptorReg.selectionStatus := StreamStatus.UnsupportedConfig
      stateReg := State.publish
      report(StreamStatus.UnsupportedConfig)
    }
  }

  when(io.in.fire) {
    val first = captureIndexReg === 0.U
    val last = captureIndexReg.pad(32) + 1.U >= sourceTagReg.itemCount
    val protocolValid = io.in.bits.nCodes === 1.U &&
      io.in.bits.frameStart === first &&
      io.in.bits.frameEnd === last
    val nextProtocolInvalid = protocolInvalidReg || !protocolValid

    when(first) {
      referenceReg := io.in.bits.codes(0)
    }.otherwise {
      mappedMemory.write(
        (captureIndexReg - 1.U)(AddressBits - 1, 0),
        io.in.bits.codes(0))
    }
    protocolInvalidReg := nextProtocolInvalid

    when(last) {
      descriptorReg.tag := sourceTagReg
      descriptorReg.reference := Mux(
        first, io.in.bits.codes(0), referenceReg)
      descriptorReg.mappedCount :=
        (sourceTagReg.itemCount - 1.U)(
          MappedBlockArtifactWidths.countBits(maxCodes) - 1, 0)
      descriptorReg.artifactAvailable := !nextProtocolInvalid
      descriptorReg.selectionStatus := Mux(
        nextProtocolInvalid,
        StreamStatus.ProtocolViolation,
        StreamStatus.Success)
      stateReg := State.publish
      when(nextProtocolInvalid) {
        report(StreamStatus.ProtocolViolation)
      }
    }.otherwise {
      captureIndexReg := captureIndexReg + 1.U
    }
  }

  when(io.descriptor.fire) {
    stateReg := Mux(
      descriptorReg.artifactAvailable, State.live, State.idle)
  }

  when(acceptedRead) {
    readPendingReg := true.B
    readPositionReg := io.read.bits.position
  }
  when(readPendingReg) {
    readPendingReg := false.B
    readResponseReg.tag := descriptorReg.tag
    readResponseReg.position := readPositionReg
    readResponseReg.mappedValue := readData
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

/** Emits the selected CCSDS UInt16, 63-residual artifact owner. */
object EmitMappedBlockArtifactStoreAddressedUInt16B63 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MappedBlockArtifactStoreAddressed(16, 63),
    Array(
      "--target-dir",
      "build/mapped_block_artifact_store_addressed_uint16_b63"))
}
