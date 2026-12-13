/*
 * ReMoZ | snappy | SnappyContainer
 *
 * `SNI1` specialization of the shared simple-integer container writer.
 * - Definitions: SnappyContainerWriter, SnappyContainerReader, EmitSnappyContainerWriter.
 */

package modularhwcomp.formats.snappy

import modularhwcomp.formats.common._

/** `SNI1` specialization of the shared simple-integer container writer. */
class SnappyContainerWriter(
    val payloadCapacity: Int = 107,
    override val useBlockRamPayloadStorage: Boolean = false)
    extends IntCodecContainerWriter(
      payloadCapacity,
      Seq('S'.toInt, 'N'.toInt, 'I'.toInt, '1'.toInt),
      useBlockRamPayloadStorage
    )

/** `SNI1` specialization of the shared simple-integer container reader. */
class SnappyContainerReader(
    val payloadCapacity: Int = 107,
    val decodedCapacity: Int = 64,
    override val useBlockRamPayloadStorage: Boolean = false,
    overlap: Boolean = false
) extends IntCodecContainerReader(
      payloadCapacity,
      decodedCapacity,
      Seq('S'.toInt, 'N'.toInt, 'I'.toInt, '1'.toInt),
      useBlockRamPayloadStorage, overlap
    ) {
  def this(payload: Int, decoded: Int, ram: Boolean) = this(payload, decoded, ram, false)
}

object EmitSnappyContainerWriter extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyContainerWriter(107),
    Array("--target-dir", "build/snappy_container_writer")
  )
}

object EmitSnappyContainerWriterRamStorage4810 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyContainerWriter(
      4810, useBlockRamPayloadStorage = true),
    Array("--target-dir",
      "build/snappy_container_writer_ram_storage_4810")
  )
}

object EmitSnappyContainerReader extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new SnappyContainerReader(107, 64),
    Array("--target-dir", "build/snappy_container_reader")
  )
}
