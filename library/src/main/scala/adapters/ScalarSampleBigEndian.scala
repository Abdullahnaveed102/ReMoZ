/*
 * ReMoZ | adapters | ScalarSampleBigEndian
 *
 * Serializes one opaque 8/16/32/64-bit stored pattern most-significant byte first.
 * - Definitions: ScalarSampleBigEndianSerializer, ScalarSampleBigEndianParser,
 *   EmitScalarSampleBigEndianSerializer32.
 */

package modularhwcomp.adapters

import chisel3._
import chisel3.util._
import modularhwcomp.protocol._

/**
  * Serializes one opaque 8/16/32/64-bit stored pattern most-significant byte
  * first. The exact SampleBeat and ByteBeat markers are retained, malformed
  * framing emits no byte for the affected sample, and all reserved state holds
  * under backpressure.
  */
class ScalarSampleBigEndianSerializer(
    val sampleBits: Int = 32
) extends Module {
  require(Set(8, 16, 32, 64).contains(sampleBits),
    "big-endian scalar transport supports 8, 16, 32, or 64 bits")

  private val SampleBytes = sampleBits / 8
  private val ByteIndexBits = math.max(1, log2Ceil(SampleBytes))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBeat(1, sampleBits)))
    val out = Decoupled(new ByteBeat(1))
    val error = Valid(StreamStatus())
  })

  private val sampleReg = Reg(new SampleBeat(1, sampleBits))
  private val byteIndexReg = RegInit(0.U(ByteIndexBits.W))
  private val activeReg = RegInit(false.B)
  private val frameOpenReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val inputMalformed =
    io.in.bits.nSamples =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg
  private val reverseIndex = (SampleBytes - 1).U - byteIndexReg

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data :=
    (sampleReg.samples(0) >> (reverseIndex << 3))(7, 0)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart :=
    sampleReg.frameStart && byteIndexReg === 0.U
  io.out.bits.frameEnd :=
    sampleReg.frameEnd && byteIndexReg === (SampleBytes - 1).U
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
    when(byteIndexReg === (SampleBytes - 1).U) {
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
  * Strict reciprocal parser for [[ScalarSampleBigEndianSerializer]].
  *
  * It accepts only scalar ByteBeat transfers, rejects termination inside a
  * stored pattern, retains complete samples under output stalls, and clears a
  * partial pattern after any protocol failure.
  */
class ScalarSampleBigEndianParser(
    val sampleBits: Int = 32
) extends Module {
  require(Set(8, 16, 32, 64).contains(sampleBits),
    "big-endian scalar transport supports 8, 16, 32, or 64 bits")

  private val SampleBytes = sampleBits / 8
  private val ByteIndexBits = math.max(1, log2Ceil(SampleBytes))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new SampleBeat(1, sampleBits))
    val error = Valid(StreamStatus())
  })

  private val wordReg = RegInit(0.U(sampleBits.W))
  private val byteIndexReg = RegInit(0.U(ByteIndexBits.W))
  private val frameOpenReg = RegInit(false.B)
  private val sampleStartReg = RegInit(false.B)
  private val outReg = Reg(new SampleBeat(1, sampleBits))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.ProtocolViolation
  errorValidReg := false.B

  private val lastByte = byteIndexReg === (SampleBytes - 1).U
  private val inputMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= !frameOpenReg ||
      (io.in.bits.frameEnd && !lastByte)
  private val reverseIndex = (SampleBytes - 1).U - byteIndexReg
  private val insertedByte =
    io.in.bits.data(7, 0).pad(sampleBits) << (reverseIndex << 3)
  private val completedWord = wordReg | insertedByte(sampleBits - 1, 0)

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

object EmitScalarSampleBigEndianSerializer32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleBigEndianSerializer(32),
    Array("--target-dir", "build/scalar_sample_big_endian_serializer_32")
  )
}

object EmitScalarSampleBigEndianParser32 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleBigEndianParser(32),
    Array("--target-dir", "build/scalar_sample_big_endian_parser_32")
  )
}

object EmitScalarSampleBigEndianSerializer64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleBigEndianSerializer(64),
    Array("--target-dir", "build/scalar_sample_big_endian_serializer_64")
  )
}

object EmitScalarSampleBigEndianParser64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new ScalarSampleBigEndianParser(64),
    Array("--target-dir", "build/scalar_sample_big_endian_parser_64")
  )
}
