/*
 * ReMoZ | coding | MsbFixedFieldPacker, MsbFixedFieldParser
 *
 * Packs ordered fixed-width fields into canonical MSB-first scalar bytes.
 * - Definitions: MsbFixedFieldPacker, MsbFixedFieldParser, EmitMsbFixedFieldPacker1x32.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Packs ordered fixed-width fields into canonical MSB-first scalar bytes.
  *
  * The first field occupies the most-significant field slot. Supported widths
  * divide one byte exactly, so fields never straddle bytes. Unused low slots in
  * the terminal byte are zero. A parent requiring transaction atomicity must
  * retain earlier bytes until the complete field frame succeeds.
  */
class MsbFixedFieldPacker(
    val fieldWidth: Int,
    val maxFields: Int
) extends Module {
  require(Set(1, 2, 4, 8).contains(fieldWidth),
    "MSB fixed-field width must be one of 1, 2, 4, or 8 bits")
  require(maxFields >= 1 && maxFields <= 4096,
    "MSB fixed-field capacity must be in [1, 4096]")

  private val FieldsPerByte = 8 / fieldWidth
  private val CountBits = log2Ceil(maxFields + 1)
  private val SlotBits = math.max(1, log2Ceil(FieldsPerByte))

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MsbFixedFieldConfig(maxFields)))
    val in = Flipped(Decoupled(new MsbFixedFieldBeat(fieldWidth)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val fieldCountReg = RegInit(0.U(CountBits.W))
  private val fieldIndexReg = RegInit(0.U(CountBits.W))
  private val slotReg = RegInit(0.U(SlotBits.W))
  private val byteReg = RegInit(0.U(8.W))
  private val outReg = Reg(new ByteBeat(1))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.ProtocolViolation)

  io.cfg.ready := !activeReg && !outValidReg
  io.in.ready := activeReg && !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || outValidReg
  errorValidReg := false.B

  when(io.cfg.fire) {
    fieldIndexReg := 0.U
    slotReg := 0.U
    byteReg := 0.U
    when(io.cfg.bits.fieldCount >= 1.U &&
        io.cfg.bits.fieldCount <= maxFields.U) {
      fieldCountReg := io.cfg.bits.fieldCount
      activeReg := true.B
    }.otherwise {
      fieldCountReg := 0.U
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
  }

  private val firstField = fieldIndexReg === 0.U
  private val finalField = fieldIndexReg +& 1.U === fieldCountReg
  private val markerMalformed =
    io.in.bits.frameStart =/= firstField ||
      io.in.bits.frameEnd =/= finalField
  private val shift =
    (8 - fieldWidth).U - slotReg * fieldWidth.U
  private val inserted = (io.in.bits.value.pad(8) << shift)(7, 0)
  private val completedByte = byteReg | inserted
  private val byteComplete =
    slotReg === (FieldsPerByte - 1).U || finalField

  when(io.in.fire) {
    when(markerMalformed) {
      activeReg := false.B
      fieldCountReg := 0.U
      fieldIndexReg := 0.U
      slotReg := 0.U
      byteReg := 0.U
      errorValidReg := true.B
      errorStatusReg := StreamStatus.ProtocolViolation
    }.otherwise {
      when(byteComplete) {
        outReg.data := completedByte
        outReg.nBytes := 1.U
        outReg.frameStart := fieldIndexReg < FieldsPerByte.U
        outReg.frameEnd := finalField
        outValidReg := true.B
        slotReg := 0.U
        byteReg := 0.U
      }.otherwise {
        slotReg := slotReg + 1.U
        byteReg := completedByte
      }

      when(finalField) {
        activeReg := false.B
        fieldCountReg := 0.U
        fieldIndexReg := 0.U
      }.otherwise {
        fieldIndexReg := fieldIndexReg + 1.U
      }
    }
  }
}

/** Strict reciprocal parser for [[MsbFixedFieldPacker]]. */
class MsbFixedFieldParser(
    val fieldWidth: Int,
    val maxFields: Int
) extends Module {
  require(Set(1, 2, 4, 8).contains(fieldWidth),
    "MSB fixed-field width must be one of 1, 2, 4, or 8 bits")
  require(maxFields >= 1 && maxFields <= 4096,
    "MSB fixed-field capacity must be in [1, 4096]")

  private val FieldsPerByte = 8 / fieldWidth
  private val CountBits = log2Ceil(maxFields + 1)
  private val SlotBits = math.max(1, log2Ceil(FieldsPerByte))
  private val ArithmeticBits = math.max(4, CountBits)

  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new MsbFixedFieldConfig(maxFields)))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new MsbFixedFieldBeat(fieldWidth))
    val error = Valid(StreamStatus())
    val busy = Output(Bool())
  })

  private val activeReg = RegInit(false.B)
  private val fieldCountReg = RegInit(0.U(CountBits.W))
  private val fieldIndexReg = RegInit(0.U(CountBits.W))
  private val slotReg = RegInit(0.U(SlotBits.W))
  private val byteReg = RegInit(0.U(8.W))
  private val byteValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)
  private val errorStatusReg = RegInit(StreamStatus.MalformedStream)

  io.cfg.ready := !activeReg && !byteValidReg
  io.in.ready := activeReg && !byteValidReg
  io.error.valid := errorValidReg
  io.error.bits := errorStatusReg
  io.busy := activeReg || byteValidReg
  errorValidReg := false.B

  private val readShift =
    (8 - fieldWidth).U - slotReg * fieldWidth.U
  io.out.valid := byteValidReg
  io.out.bits.value :=
    (byteReg >> readShift)(fieldWidth - 1, 0)
  io.out.bits.frameStart := fieldIndexReg === 0.U
  io.out.bits.frameEnd :=
    fieldIndexReg +& 1.U === fieldCountReg

  when(io.cfg.fire) {
    fieldIndexReg := 0.U
    slotReg := 0.U
    byteReg := 0.U
    byteValidReg := false.B
    when(io.cfg.bits.fieldCount >= 1.U &&
        io.cfg.bits.fieldCount <= maxFields.U) {
      fieldCountReg := io.cfg.bits.fieldCount
      activeReg := true.B
    }.otherwise {
      fieldCountReg := 0.U
      activeReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.UnsupportedConfig
    }
  }

  private val fieldsRemaining =
    fieldCountReg - fieldIndexReg
  private val finalByte = fieldsRemaining <= FieldsPerByte.U
  private val activeFields = Mux(
    finalByte,
    fieldsRemaining.pad(ArithmeticBits),
    FieldsPerByte.U(ArithmeticBits.W)
  )
  private val usedBits = activeFields * fieldWidth.U
  private val paddingMask = (255.U(8.W) >> usedBits)(7, 0)
  private val markerMalformed =
    io.in.bits.frameStart =/= (fieldIndexReg === 0.U) ||
      io.in.bits.frameEnd =/= finalByte
  private val paddingMalformed =
    finalByte && activeFields =/= FieldsPerByte.U &&
      (io.in.bits.data(7, 0) & paddingMask).orR
  private val inputMalformed =
    io.in.bits.nBytes =/= 1.U || markerMalformed || paddingMalformed

  when(io.in.fire) {
    when(inputMalformed) {
      activeReg := false.B
      fieldCountReg := 0.U
      fieldIndexReg := 0.U
      slotReg := 0.U
      byteReg := 0.U
      byteValidReg := false.B
      errorValidReg := true.B
      errorStatusReg := StreamStatus.MalformedStream
    }.otherwise {
      byteReg := io.in.bits.data(7, 0)
      slotReg := 0.U
      byteValidReg := true.B
    }
  }

  when(io.out.fire) {
    val finalField = fieldIndexReg +& 1.U === fieldCountReg
    when(finalField) {
      activeReg := false.B
      fieldCountReg := 0.U
      fieldIndexReg := 0.U
      slotReg := 0.U
      byteReg := 0.U
      byteValidReg := false.B
    }.otherwise {
      fieldIndexReg := fieldIndexReg + 1.U
      when(slotReg === (FieldsPerByte - 1).U) {
        slotReg := 0.U
        byteReg := 0.U
        byteValidReg := false.B
      }.otherwise {
        slotReg := slotReg + 1.U
      }
    }
  }
}

object EmitMsbFixedFieldPacker1x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MsbFixedFieldPacker(1, 32),
    Array("--target-dir", "build/msb_fixed_field_packer_1x32")
  )
}

object EmitMsbFixedFieldParser1x32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MsbFixedFieldParser(1, 32),
    Array("--target-dir", "build/msb_fixed_field_parser_1x32")
  )
}

object EmitMsbFixedFieldPacker2x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MsbFixedFieldPacker(2, 128),
    Array("--target-dir", "build/msb_fixed_field_packer_2x128")
  )
}

object EmitMsbFixedFieldParser2x128 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new MsbFixedFieldParser(2, 128),
    Array("--target-dir", "build/msb_fixed_field_parser_2x128")
  )
}
