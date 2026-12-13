/*
 * ReMoZ | bol1 | Binary32OddLatticeBlockScheduledSerializerAddressed
 *
 * Transaction boundary that serializes and then releases one selected BOL1 block.
 * - RTL emitter: EmitBinary32OddLatticeBlockScheduledSerializerAddressed64.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Transaction boundary that serializes and then releases one selected BOL1 block.
  *
  * The strict selection token and its binary32 error-bound representation enter
  * the commit/release scheduler atomically. Serializable decisions are sent to
  * the addressed payload serializer; terminal decisions bypass it. Both raw and
  * candidate owners remain live until the serializer has published a quiescent
  * outcome, and each owner is then released independently with its retained full
  * tag. Completion is held until every advertised release has transferred.
  *
  * The scheduler is the public diagnostic authority. A serializer failure is
  * first captured as its durable outcome and is then reported exactly once by
  * the scheduler, avoiding two error pulses for one failed transaction. Bytes
  * already accepted before a late serializer failure belong to an aborted block
  * and must be discarded by the enclosing frame transaction.
  */
class Binary32OddLatticeBlockScheduledSerializerAddressed(
    val maxBlockSize: Int = 64
) extends Module {
  require(
    maxBlockSize >= 1 &&
      maxBlockSize <= Binary32OddLatticeBlockFormat.MaximumBlockSize,
    "BOL1 scheduled serializer capacity must be in [1, 64]"
  )

  val io = IO(new Bundle {
    val decision = Flipped(Decoupled(
      new Binary32OddLatticeBlockSelectionResult(maxBlockSize)))
    val errorBoundBits = Input(UInt(32.W))

    val rawRead = Decoupled(new RawBlockArtifactReadRequest(maxBlockSize))
    val rawReadOut = Flipped(Decoupled(
      new RawBlockArtifactReadResponse(32, maxBlockSize)))
    val candidateRead = Decoupled(
      new Binary32OddLatticeCandidateReadRequest(maxBlockSize))
    val candidateReadOut = Flipped(Decoupled(
      new Binary32OddLatticeCandidateReadResponse(maxBlockSize)))

    val out = Decoupled(new ByteBeat(1))
    val rawRelease = Decoupled(new RawBlockArtifactRelease)
    val candidateRelease = Decoupled(
      new Binary32OddLatticeCandidateRelease)
    val completion = Decoupled(
      new Binary32OddLatticeBlockCommitResult)
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val scheduler = Module(
    new Binary32OddLatticeBlockCommitReleaseScheduler(maxBlockSize))
  private val serializer = Module(
    new Binary32OddLatticeBlockPayloadSerializerAddressed(maxBlockSize))

  scheduler.io.decision <> io.decision
  scheduler.io.errorBoundBits := io.errorBoundBits
  serializer.io.command <> scheduler.io.serializerCommand
  scheduler.io.serializerOutcome <> serializer.io.outcome

  io.rawRead <> serializer.io.rawRead
  serializer.io.rawReadOut <> io.rawReadOut
  io.candidateRead <> serializer.io.candidateRead
  serializer.io.candidateReadOut <> io.candidateReadOut
  io.out <> serializer.io.out

  io.rawRelease <> scheduler.io.rawRelease
  io.candidateRelease <> scheduler.io.candidateRelease
  io.completion <> scheduler.io.completion

  // Every serializer error has a durable failure outcome. Re-pulsing its
  // immediate diagnostic here would report the same transaction twice.
  io.error := scheduler.io.error
  io.busy := scheduler.io.busy || serializer.io.busy
}

/** Emits the block-64 BOL1 scheduled addressed serializer. */
object EmitBinary32OddLatticeBlockScheduledSerializerAddressed64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeBlockScheduledSerializerAddressed(maxBlockSize = 64),
    Array(
      "--target-dir",
      "build/binary32_odd_lattice_block_scheduled_serializer_addressed64"
    )
  )
}
