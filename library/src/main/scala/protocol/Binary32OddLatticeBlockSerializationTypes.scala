/*
 * ReMoZ | protocol | Binary32OddLatticeBlockSerializationTypes
 *
 * Complete scalar command for serializing one selected BOL1 block.
 * - Definitions: Binary32OddLatticeBlockSerializeCommand,
 *   Binary32OddLatticeBlockSerializeOutcome, Binary32OddLatticeBlockCommitResult.
 */

package modularhwcomp.protocol

import chisel3._

/**
  * Complete scalar command for serializing one selected BOL1 block.
  *
  * The selection token remains intact so the serializer can validate and use
  * the exact format fields chosen by the strict selector. `errorBoundBits` is
  * the original binary32 error-bound pattern carried by the frame parent; it is
  * required by the inverse grammar even though the forward block payload does
  * not serialize the derived odd-lattice step.
  */
final class Binary32OddLatticeBlockSerializeCommand(
    val maxBlockSize: Int
) extends Bundle {
  val selection = new Binary32OddLatticeBlockSelectionResult(maxBlockSize)
  val errorBoundBits = UInt(32.W)
}

/**
  * Quiescent outcome of one BOL1 block-serialization command.
  *
  * `committed=true` is legal only with Success and means the final selected
  * block byte has transferred. A non-success outcome must use committed=false
  * and may be published only after every accepted owner read and held output
  * obligation has drained, allowing the parent to release retained artifacts.
  */
final class Binary32OddLatticeBlockSerializeOutcome extends Bundle {
  val tag = new BlockTag
  val status = StreamStatus()
  val committed = Bool()
  val committedByteCount = UInt(64.W)
}

/** Durable result after serialization handling and all required owner release. */
final class Binary32OddLatticeBlockCommitResult extends Bundle {
  val rawTag = new BlockTag
  val candidateTag = new BlockTag
  val status = StreamStatus()
  val serialized = Bool()
  val committedByteCount = UInt(64.W)
  val rawOwnerReleased = Bool()
  val candidateOwnerReleased = Bool()
}
