/*
 * ReMoZ | hpez | HpezFp32ProjectHeader16x16
 *
 * Metadata serialized ahead of the three HPEZ pre-Zstd payload sections.
 * - Method: positiveFinite64.
 */

package modularhwcomp.formats.hpez

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/** Fixed fields for the project-owned, algorithm-matched HPEZ Q2 container. */
object HpezFp32ProjectHeader16x16Constants {
  val HeaderBytes = 72
  val MaximumPayloadBytes = 3072
  val Version = 1
  val ProfileQ2 = 2
  val ScalarBinary32 = 32
}

/** Metadata serialized ahead of the three HPEZ pre-Zstd payload sections. */
final class HpezFp32ProjectHeader16x16 extends Bundle {
  val frameId = UInt(16.W)
  val sampleCount = UInt(9.W)
  val huffmanEntryCount = UInt(9.W)
  val huffmanNodeCount = UInt(9.W)
  val treeByteCount = UInt(10.W)
  val entropyBitCount = UInt(13.W)
  val entropyByteCount = UInt(10.W)
  val unpredictableCount = UInt(9.W)
  val unpredictableByteCount = UInt(11.W)
  val payloadByteCount = UInt(12.W)
  val levelErrorBoundBits = Vec(4, UInt(64.W))
  val isValid = Bool()
}

/** Structural rules shared by the reciprocal project-format boundaries. */
private[hpez] object HpezFp32ProjectHeader16x16Validation {
  def positiveFinite64(bits: UInt): Bool =
    !bits(63) && bits(62, 52) =/= 2047.U && bits(62, 0).orR

  def apply(header: HpezFp32ProjectHeader16x16): Bool = {
    val expectedNodes = (header.huffmanEntryCount << 1) - 1.U
    val expectedTreeBytes =
      header.huffmanNodeCount + (header.huffmanEntryCount << 1)
    val expectedEntropyBytes = (header.entropyBitCount + 7.U) >> 3
    val expectedSideBytes = header.unpredictableCount << 2
    val expectedPayloadBytes =
      header.treeByteCount +& header.entropyByteCount +&
        header.unpredictableByteCount
    val boundsValid =
      header.levelErrorBoundBits.map(positiveFinite64).reduce(_ && _)

    header.sampleCount === 256.U &&
      header.huffmanEntryCount >= 1.U &&
      header.huffmanEntryCount <= 256.U &&
      header.huffmanNodeCount === expectedNodes &&
      header.treeByteCount === expectedTreeBytes &&
      header.entropyBitCount >= 1.U &&
      header.entropyByteCount === expectedEntropyBytes &&
      header.unpredictableByteCount === expectedSideBytes &&
      header.unpredictableCount <= 256.U &&
      header.payloadByteCount === expectedPayloadBytes &&
      header.payloadByteCount <=
        HpezFp32ProjectHeader16x16Constants.MaximumPayloadBytes.U &&
      boundsValid
  }
}

/**
  * Serializes the fixed 72-byte project-owned HPEZ Q2 header.
  *
  * This header makes the project pre-Zstd stream independently decodable while
  * deliberately avoiding an upstream QoZ byte-compatibility claim. Multibyte
  * fields are little-endian, reserved bytes are canonical zero, and all size
  * relationships are validated before the first byte is emitted.
  */
class HpezFp32ProjectHeaderSerializer16x16 extends Module {
  import HpezFp32ProjectHeader16x16Constants._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new HpezFp32ProjectHeader16x16))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val activeReg = RegInit(false.B)
  private val headerReg = Reg(new HpezFp32ProjectHeader16x16)
  private val byteIndexReg = RegInit(0.U(7.W))
  private val errorValidReg = RegInit(false.B)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  io.in.ready := !activeReg
  io.out.valid := activeReg

  private val bytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  bytes := VecInit(Seq.fill(HeaderBytes)(0.U(8.W)))
  bytes(0) := "h48".U // H
  bytes(1) := "h50".U // P
  bytes(2) := "h5a".U // Z
  bytes(3) := "h31".U // 1
  bytes(4) := Version.U
  bytes(5) := ProfileQ2.U
  bytes(6) := ScalarBinary32.U
  bytes(7) := 0.U

  private def putLittle(value: UInt, offset: Int, count: Int): Unit =
    (0 until count).foreach { index =>
      bytes(offset + index) := value(8 * index + 7, 8 * index)
    }

  putLittle(headerReg.frameId.pad(16), 8, 2)
  putLittle(headerReg.sampleCount.pad(16), 10, 2)
  putLittle(16.U(16.W), 12, 2)
  putLittle(16.U(16.W), 14, 2)
  putLittle(headerReg.huffmanEntryCount.pad(16), 16, 2)
  putLittle(headerReg.huffmanNodeCount.pad(16), 18, 2)
  putLittle(headerReg.treeByteCount.pad(16), 20, 2)
  putLittle(headerReg.entropyByteCount.pad(16), 22, 2)
  putLittle(headerReg.unpredictableCount.pad(16), 24, 2)
  putLittle(headerReg.unpredictableByteCount.pad(16), 26, 2)
  putLittle(headerReg.entropyBitCount.pad(32), 28, 4)
  putLittle(headerReg.payloadByteCount.pad(32), 32, 4)
  (0 until 4).foreach { level =>
    putLittle(headerReg.levelErrorBoundBits(level), 36 + 8 * level, 8)
  }

  io.out.bits.data := bytes(byteIndexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := byteIndexReg === (HeaderBytes - 1).U

  when(io.in.fire) {
    when(io.in.bits.isValid &&
        HpezFp32ProjectHeader16x16Validation(io.in.bits)) {
      headerReg := io.in.bits
      byteIndexReg := 0.U
      activeReg := true.B
    }.otherwise {
      errorValidReg := true.B
    }
  }
  when(io.out.fire) {
    when(byteIndexReg === (HeaderBytes - 1).U) {
      activeReg := false.B
      byteIndexReg := 0.U
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Parses a complete project container, publishes its validated header, and
  * restamps the remaining bytes as the local three-section payload frame.
  *
  * The parser never exposes payload data until every magic, version, profile,
  * extent, reserved field, count relationship, and error bound has passed.
  * It then validates the exact payload length and global frame-end marker.
  */
class HpezFp32ProjectContainerReader16x16 extends Module {
  import HpezFp32ProjectHeader16x16Constants._

  private object State extends ChiselEnum {
    val CollectHeader, ValidateHeader, PublishHeader, StreamPayload = Value
  }
  import State._

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val header = Decoupled(new HpezFp32ProjectHeader16x16)
    val payload = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val stateReg = RegInit(CollectHeader)
  private val bytesReg = RegInit(VecInit(Seq.fill(HeaderBytes)(0.U(8.W))))
  private val byteIndexReg = RegInit(0.U(7.W))
  private val payloadIndexReg = RegInit(0.U(12.W))
  private val headerReg = Reg(new HpezFp32ProjectHeader16x16)
  private val errorValidReg = RegInit(false.B)

  private def little(offset: Int, count: Int): UInt =
    Cat((0 until count).reverse.map(index => bytesReg(offset + index)))

  private val decoded = Wire(new HpezFp32ProjectHeader16x16)
  decoded.frameId := little(8, 2)
  decoded.sampleCount := little(10, 2)
  decoded.huffmanEntryCount := little(16, 2)
  decoded.huffmanNodeCount := little(18, 2)
  decoded.treeByteCount := little(20, 2)
  decoded.entropyByteCount := little(22, 2)
  decoded.unpredictableCount := little(24, 2)
  decoded.unpredictableByteCount := little(26, 2)
  decoded.entropyBitCount := little(28, 4)
  decoded.payloadByteCount := little(32, 4)
  (0 until 4).foreach { level =>
    decoded.levelErrorBoundBits(level) := little(36 + 8 * level, 8)
  }

  private val fixedFieldsValid =
    bytesReg(0) === "h48".U &&
      bytesReg(1) === "h50".U &&
      bytesReg(2) === "h5a".U &&
      bytesReg(3) === "h31".U &&
      bytesReg(4) === Version.U &&
      bytesReg(5) === ProfileQ2.U &&
      bytesReg(6) === ScalarBinary32.U &&
      bytesReg(7) === 0.U &&
      little(10, 2) === 256.U &&
      little(12, 2) === 16.U &&
      little(14, 2) === 16.U &&
      little(16, 2) <= 256.U &&
      little(18, 2) <= 511.U &&
      little(20, 2) <= 1023.U &&
      little(22, 2) <= 1023.U &&
      little(24, 2) <= 256.U &&
      little(26, 2) <= 1024.U &&
      little(28, 4) <= 8191.U &&
      little(32, 4) <= MaximumPayloadBytes.U &&
      bytesReg.slice(68, 72).map(_ === 0.U).reduce(_ && _)
  decoded.isValid :=
    fixedFieldsValid && HpezFp32ProjectHeader16x16Validation(decoded)

  errorValidReg := false.B
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  io.header.valid := stateReg === PublishHeader
  io.header.bits := headerReg

  private val collecting = stateReg === CollectHeader
  private val collectEnvelopeValid =
    io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart === (byteIndexReg === 0.U) &&
      !io.in.bits.frameEnd
  private val nextPayloadIndex = payloadIndexReg + 1.U
  private val payloadEnvelopeValid =
    io.in.bits.nBytes === 1.U &&
      !io.in.bits.frameStart &&
      payloadIndexReg < headerReg.payloadByteCount &&
      io.in.bits.frameEnd ===
        (nextPayloadIndex === headerReg.payloadByteCount)

  io.payload.valid :=
    stateReg === StreamPayload && io.in.valid && payloadEnvelopeValid
  io.payload.bits.data := io.in.bits.data
  io.payload.bits.nBytes := 1.U
  io.payload.bits.frameStart := payloadIndexReg === 0.U
  io.payload.bits.frameEnd := io.in.bits.frameEnd

  io.in.ready := Mux(
    collecting,
    true.B,
    Mux(
      stateReg === StreamPayload,
      Mux(payloadEnvelopeValid, io.payload.ready, true.B),
      false.B))
  io.busy := stateReg =/= CollectHeader || byteIndexReg =/= 0.U

  when(io.in.fire && collecting) {
    when(collectEnvelopeValid) {
      bytesReg(byteIndexReg) := io.in.bits.data
      when(byteIndexReg === (HeaderBytes - 1).U) {
        stateReg := ValidateHeader
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }.otherwise {
      errorValidReg := true.B
      byteIndexReg := 0.U
    }
  }

  when(stateReg === ValidateHeader) {
    when(decoded.isValid) {
      headerReg := decoded
      stateReg := PublishHeader
    }.otherwise {
      errorValidReg := true.B
      stateReg := CollectHeader
      byteIndexReg := 0.U
    }
  }

  when(io.header.fire) {
    stateReg := StreamPayload
    payloadIndexReg := 0.U
  }

  when(stateReg === StreamPayload && io.in.fire) {
    when(payloadEnvelopeValid) {
      when(io.in.bits.frameEnd) {
        stateReg := CollectHeader
        byteIndexReg := 0.U
        payloadIndexReg := 0.U
      }.otherwise {
        payloadIndexReg := nextPayloadIndex
      }
    }.otherwise {
      errorValidReg := true.B
      stateReg := CollectHeader
      byteIndexReg := 0.U
      payloadIndexReg := 0.U
    }
  }
}

object EmitHpezFp32ProjectHeaderSerializer16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ProjectHeaderSerializer16x16,
    Array("--target-dir", "build/hpez_fp32_project_header_serializer16x16"))
}

object EmitHpezFp32ProjectContainerReader16x16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new HpezFp32ProjectContainerReader16x16,
    Array("--target-dir", "build/hpez_fp32_project_container_reader16x16"))
}
