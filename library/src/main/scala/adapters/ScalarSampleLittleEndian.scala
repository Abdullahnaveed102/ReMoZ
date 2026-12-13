/*
 * ReMoZ | adapters | ScalarSampleLittleEndianParser, ScalarSampleLittleEndianSerializer
 *
 * Serializes one 8/16/32/64-bit scalar sample beat into little-endian bytes.
 * - Definitions: ScalarSampleLittleEndianSerializer, ScalarSampleLittleEndianParser,
 *   EmitScalarSampleLittleEndianSerializerUInt16.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one 8/16/32/64-bit scalar sample beat into little-endian bytes.
  *
  * Input and output both retain exact frame markers. The reserved sample and
  * byte index are held under arbitrary backpressure, and malformed lane or
  * marker metadata is rejected before any byte is exposed.
  */
class ScalarSampleLittleEndianSerializer(
    val sampleBits: Int = 16
) extends Module {
  require(Seq(8, 16, 32, 64).contains(sampleBits))

  private val sampleBytes = sampleBits / 8
  private val byteIndexBits =
    math.max(1, log2Ceil(sampleBytes))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  val sampleReg = Reg(new SampleBeat(1, sampleBits))
  val byteIndexReg = RegInit(0.U(byteIndexBits.W))
  val activeReg = RegInit(false.B)
  val frameOpenReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  val inputMalformed =
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data :=
    (sampleReg.samples(0) >> (byteIndexReg << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    sampleReg.frameStart && byteIndexReg === 0.U
  io.out.bits.frameEnd :=
    sampleReg.frameEnd && byteIndexReg === (sampleBytes - 1).U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  when(io.in.fire) {
    byteIndexReg := 0.U
    when(inputMalformed) {
      activeReg := false.B
      frameOpenReg := false.B
      errorValidReg := true.B
    }.otherwise {
      sampleReg := io.in.bits
      activeReg := true.B
      frameOpenReg := true.B
    }
  }

  when(io.out.fire) {
    when(byteIndexReg === (sampleBytes - 1).U) {
      activeReg := false.B
      byteIndexReg := 0.U
      when(sampleReg.frameEnd) {
        frameOpenReg := false.B
      }
    }.otherwise {
      byteIndexReg := byteIndexReg + 1.U
    }
  }
}

/**
  * Reassembles a framed one-byte stream into 8/16/32/64-bit little-endian
  * scalar samples.
  *
  * This is the exact inverse boundary of
  * [[ScalarSampleLittleEndianSerializer]]. It reserves a completed sample
  * while the consumer stalls, rejects partial-sample frame termination, and
  * returns to a clean frame boundary after any protocol error.
  */
class ScalarSampleLittleEndianParser(
    val sampleBits: Int = 16
) extends Module {
  require(Seq(8, 16, 32, 64).contains(sampleBits))

  private val sampleBytes = sampleBits / 8
  private val byteIndexBits = math.max(1, log2Ceil(sampleBytes))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  val wordReg = RegInit(0.U(sampleBits.W))
  val byteIndexReg = RegInit(0.U(byteIndexBits.W))
  val frameOpenReg = RegInit(false.B)
  val sampleStartReg = RegInit(false.B)
  val outReg = Reg(new SampleBeat(1, sampleBits))
  val outValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  val lastByte = byteIndexReg === (sampleBytes - 1).U
  val inputMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg ||
      (io.in.bits.frameEnd && !lastByte)
  val insertedByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (byteIndexReg << 3)
  val completedWord = wordReg | insertedByte(sampleBits - 1, 0)

  when(io.in.fire) {
    when(inputMalformed) {
      wordReg := 0.U
      byteIndexReg := 0.U
      frameOpenReg := false.B
      sampleStartReg := false.B
      outValidReg := false.B
      errorValidReg := true.B
    }.elsewhen(lastByte) {
      outReg.samples(0) := completedWord
      outReg.nSamples := 1.U
      outReg.frameStart := Mux(
        byteIndexReg === 0.U,
        io.in.bits.frameStart,
        sampleStartReg
      )
      outReg.frameEnd := io.in.bits.frameEnd
      outValidReg := true.B
      wordReg := 0.U
      byteIndexReg := 0.U
      frameOpenReg := !io.in.bits.frameEnd
      sampleStartReg := false.B
    }.otherwise {
      wordReg := completedWord
      byteIndexReg := byteIndexReg + 1.U
      frameOpenReg := true.B
      when(byteIndexReg === 0.U) {
        sampleStartReg := io.in.bits.frameStart
      }
    }
  }

  when(io.out.fire) {
    outValidReg := false.B
  }
}

object EmitScalarSampleLittleEndianSerializerUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleLittleEndianSerializer(16),
    Array("--target-dir", "build/scalar_sample_little_endian_serializer_uint16")
  )
}

object EmitScalarSampleLittleEndianParserUInt16 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleLittleEndianParser(16),
    Array("--target-dir", "build/scalar_sample_little_endian_parser_uint16")
  )
}
