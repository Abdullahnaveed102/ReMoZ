/*
 * ReMoZ | lz4 | Lz4ContainerReader
 *
 * `L4I1` specialization of the shared simple-integer container reader.
 * - RTL emitter: EmitLz4ContainerReader.
 */

package modularhwcomp.formats.lz4

import modularhwcomp.formats.common.IntCodecContainerReader

/** `L4I1` specialization of the shared simple-integer container reader. */
class Lz4ContainerReader(
    val payloadCapacity: Int = 96,
    val decodedCapacity: Int = 64,
    override val useBlockRamPayloadStorage: Boolean = false,
    overlap: Boolean = false
) extends IntCodecContainerReader(
      payloadCapacity,
      decodedCapacity,
      Seq('L'.toInt, '4'.toInt, 'I'.toInt, '1'.toInt),
      useBlockRamPayloadStorage, overlap
    ) {
  def this(payload: Int, decoded: Int, ram: Boolean) = this(payload, decoded, ram, false)
}

object EmitLz4ContainerReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4ContainerReader(96, 64),
    Array("--target-dir", "build/lz4_container_reader")
  )
}
