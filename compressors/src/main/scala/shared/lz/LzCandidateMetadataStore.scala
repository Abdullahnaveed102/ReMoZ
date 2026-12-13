/*
 * ReMoZ | shared / lz | LzCandidateMetadataStore
 *
 * - Inputs: writeEnable, writeAddress, writeData, readEnable, readAddress.
 * - Outputs: readData (LzCandidateMetadata), readValid (Bool).
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import modularhwcomp.infrastructure.ExplicitBlockRam1R1W

/** Candidate information retained for one searchable source position. */
class LzCandidateMetadata extends Bundle {
  val matched = Bool()
  val candidatePosition = UInt(32.W)
  val offset = UInt(32.W)
}

/**
  * Physical storage choice for tokenizer candidate metadata.
  *
  * The register implementation provides a combinational read and remains the
  * latency reference. The block-RAM implementation has a one-cycle synchronous
  * read and scales the per-position match/reference/offset state without
  * changing the metadata itself. Every searched position is written before the
  * scan phase, so this store needs neither validity bits nor a frame clear.
  */
class LzCandidateMetadataStore(
    val maxPositions: Int = 64,
    val useBlockRam: Boolean = false
) extends Module {
  require(maxPositions >= 2 && isPow2(maxPositions))

  private val addressBits = log2Ceil(maxPositions)
  private val dataBits = 65

  val io = IO(new Bundle {
    val writeEnable = Input(Bool())
    val writeAddress = Input(UInt(addressBits.W))
    val writeData = Input(new LzCandidateMetadata)
    val readEnable = Input(Bool())
    val readAddress = Input(UInt(addressBits.W))
    val readData = Output(new LzCandidateMetadata)
    val readValid = Output(Bool())
  })

  if (useBlockRam) {
    val memory = Module(new ExplicitBlockRam1R1W(maxPositions, dataBits))
    val readValidReg = RegInit(false.B)

    memory.io.clock := clock
    memory.io.readEnable := io.readEnable
    memory.io.readAddress := io.readAddress
    memory.io.writeEnable := io.writeEnable
    memory.io.writeAddress := io.writeAddress
    memory.io.writeData := Cat(
      io.writeData.matched,
      io.writeData.candidatePosition,
      io.writeData.offset
    )

    readValidReg := io.readEnable
    io.readValid := readValidReg
    io.readData.matched := memory.io.readData(64)
    io.readData.candidatePosition := memory.io.readData(63, 32)
    io.readData.offset := memory.io.readData(31, 0)
  } else {
    val entries = Reg(Vec(maxPositions, new LzCandidateMetadata))

    when(io.writeEnable) {
      entries(io.writeAddress) := io.writeData
    }

    io.readValid := io.readEnable
    io.readData := entries(io.readAddress)
  }
}

/** Emits a representative 4,096-position block-RAM metadata store. */
object EmitLzCandidateMetadataStoreBlockRam4096 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new LzCandidateMetadataStore(4096, useBlockRam = true),
    Array("--target-dir", "build/lz_candidate_metadata_store_bram_4096")
  )
}
