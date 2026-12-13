/*
 * ReMoZ | lz4 | Lz4ContainerWriter
 *
 * `L4I1` specialization of the shared simple-integer container writer.
 * - RTL emitters: EmitLz4ContainerWriter, EmitLz4ContainerWriterRamStorage4144.
 */

package modularhwcomp.formats.lz4

import modularhwcomp.formats.common.IntCodecContainerWriter

/** `L4I1` specialization of the shared simple-integer container writer. */
class Lz4ContainerWriter(
    val payloadCapacity: Int = 96,
    override val useBlockRamPayloadStorage: Boolean = false)
    extends IntCodecContainerWriter(
      payloadCapacity,
      Seq('L'.toInt, '4'.toInt, 'I'.toInt, '1'.toInt),
      useBlockRamPayloadStorage
    )

object EmitLz4ContainerWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4ContainerWriter(96),
    Array("--target-dir", "build/lz4_container_writer")
  )
}

object EmitLz4ContainerWriterRamStorage4144 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Lz4ContainerWriter(
      4144, useBlockRamPayloadStorage = true),
    Array("--target-dir", "build/lz4_container_writer_ram_storage_4144")
  )
}
