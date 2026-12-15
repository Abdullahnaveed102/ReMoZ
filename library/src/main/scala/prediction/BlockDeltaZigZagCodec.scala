/*
 * ReMoZ | prediction | BlockDeltaZigZagDecoder, BlockDeltaZigZagEncoder
 *
 * Keep the first sample as the block anchor and ZigZag-encode adjacent differences.
 * The decoder restarts at each anchor and checks the reconstructed sample range.
 */

package modularhwcomp.coding

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{OffsetBlock, SampleBlock, StreamStatus}

/**
  * Converts a bounded sample block into restartable first-order delta codes.
  *
  * The first sample is retained as the block anchor in `base`; lane zero is an
  * explicit zero code. Later lanes are adjacent deltas widened by one bit and
  * ZigZag mapped. A sequential scan computes codes and their shared exact bit
  * width without a block-wide comparison or variable-shift path.
  */
class BlockDeltaZigZagEncoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val signedData: Boolean = false
) extends Module {
  require(sampleBits >= 2)
  require(maxBlockSize >= 1)

  val codeBits = sampleBits + 1
  private val laneBits = math.max(1, log2Ceil(maxBlockSize))
  private val widthBits = log2Ceil(codeBits + 1)

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new SampleBlock(maxBlockSize, sampleBits)))
    val out = Decoupled(new OffsetBlock(maxBlockSize, codeBits))
  })

  private def extend(value: UInt): UInt = {
    if (signedData) Cat(value(sampleBits - 1), value) else Cat(0.U(1.W), value)
  }

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val scanIndexReg = RegInit(0.U(laneBits.W))
  val previousReg = RegInit(0.U(sampleBits.W))
  val codeOrReg = RegInit(0.U(codeBits.W))
  val inputReg = Reg(new SampleBlock(maxBlockSize, sampleBits))
  val codesReg = Reg(Vec(maxBlockSize, UInt(codeBits.W)))
  val resultReg = Reg(new OffsetBlock(maxBlockSize, codeBits))

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg

  val zeroCodes = VecInit(Seq.fill(maxBlockSize)(0.U(codeBits.W)))

  when(io.in.fire) {
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockDeltaZigZagEncoder: itemCount is outside the bounded block")
    inputReg := io.in.bits
    codesReg := zeroCodes
    previousReg := io.in.bits.samples(0)
    codeOrReg := 0.U
    scanIndexReg := 1.U

    when(io.in.bits.tag.itemCount === 1.U) {
      resultReg.tag := io.in.bits.tag
      resultReg.base := io.in.bits.samples(0)
      resultReg.bitWidth := 0.U
      resultReg.offsets := zeroCodes
      resultValidReg := true.B
      busyReg := false.B
    }.otherwise {
      busyReg := true.B
    }
  }

  val currentSample = inputReg.samples(scanIndexReg)
  val currentExtended = extend(currentSample)
  val previousExtended = extend(previousReg)
  val deltaBits = (currentExtended.asSInt - previousExtended.asSInt).asUInt
  val shiftedDelta = (deltaBits << 1)(codeBits - 1, 0)
  val zigzagCode = shiftedDelta ^ Fill(codeBits, deltaBits(codeBits - 1))
  val nextCodeOr = codeOrReg | zigzagCode
  val detectedWidth = Wire(UInt(widthBits.W))
  detectedWidth := 0.U
  for (bit <- 0 until codeBits) {
    when(nextCodeOr(bit)) {
      detectedWidth := (bit + 1).U
    }
  }

  val completedCodes = Wire(Vec(maxBlockSize, UInt(codeBits.W)))
  completedCodes := codesReg
  completedCodes(scanIndexReg) := zigzagCode

  when(busyReg) {
    codesReg(scanIndexReg) := zigzagCode
    previousReg := currentSample
    codeOrReg := nextCodeOr
    when(scanIndexReg +& 1.U >= inputReg.tag.itemCount) {
      resultReg.tag := inputReg.tag
      resultReg.base := inputReg.samples(0)
      resultReg.bitWidth := detectedWidth
      resultReg.offsets := completedCodes
      busyReg := false.B
      resultValidReg := true.B
    }.otherwise {
      scanIndexReg := scanIndexReg + 1.U
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}

/**
  * Exact inverse of [[BlockDeltaZigZagEncoder]].
  *
  * Reconstruction is sequential because every delta depends on the previous
  * value. Syntactically legal streams that overflow the configured signed or
  * unsigned sample domain report `MalformedStream` without publishing a block.
  */
class BlockDeltaZigZagDecoder(
    val sampleBits: Int = 16,
    val maxBlockSize: Int = 64,
    val signedData: Boolean = false
) extends Module {
  require(sampleBits >= 2)
  require(maxBlockSize >= 1)

  val codeBits = sampleBits + 1
  private val laneBits = math.max(1, log2Ceil(maxBlockSize))

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new OffsetBlock(maxBlockSize, codeBits)))
    val out = Decoupled(new SampleBlock(maxBlockSize, sampleBits))
    val error = Valid(StreamStatus())
  })

  private def extend(value: UInt): UInt = {
    if (signedData) Cat(value(sampleBits - 1), value) else Cat(0.U(1.W), value)
  }

  val busyReg = RegInit(false.B)
  val resultValidReg = RegInit(false.B)
  val errorValidReg = RegInit(false.B)
  val laneIndexReg = RegInit(0.U(laneBits.W))
  val previousReg = RegInit(0.U(sampleBits.W))
  val inputReg = Reg(new OffsetBlock(maxBlockSize, codeBits))
  val samplesReg = Reg(Vec(maxBlockSize, UInt(sampleBits.W)))
  val resultReg = Reg(new SampleBlock(maxBlockSize, sampleBits))

  io.in.ready := !busyReg && !resultValidReg
  io.out.valid := resultValidReg
  io.out.bits := resultReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream
  errorValidReg := false.B

  val zeroSamples = VecInit(Seq.fill(maxBlockSize)(0.U(sampleBits.W)))

  when(io.in.fire) {
    val anchor = io.in.bits.base(sampleBits - 1, 0)
    assert(io.in.bits.tag.itemCount >= 1.U &&
      io.in.bits.tag.itemCount <= maxBlockSize.U,
      "BlockDeltaZigZagDecoder: itemCount is outside the bounded block")
    assert(io.in.bits.bitWidth <= codeBits.U,
      "BlockDeltaZigZagDecoder: bitWidth exceeds the delta code width")

    when(io.in.bits.offsets(0) =/= 0.U ||
        io.in.bits.base(codeBits - 1, sampleBits).orR) {
      errorValidReg := true.B
      busyReg := false.B
    }.otherwise {
      inputReg := io.in.bits
      samplesReg := zeroSamples
      samplesReg(0) := anchor
      previousReg := anchor
      laneIndexReg := 1.U
      when(io.in.bits.tag.itemCount === 1.U) {
        resultReg.tag := io.in.bits.tag
        resultReg.samples := zeroSamples
        resultReg.samples(0) := anchor
        resultValidReg := true.B
        busyReg := false.B
      }.otherwise {
        busyReg := true.B
      }
    }
  }

  val currentCode = inputReg.offsets(laneIndexReg)
  val deltaBits = (currentCode >> 1) ^ Fill(codeBits, currentCode(0))
  val reconstructed = extend(previousReg).asSInt + deltaBits.asSInt
  val reconstructedBits = reconstructed.asUInt
  val narrowed = reconstructedBits(sampleBits - 1, 0)
  val inRange = if (signedData) {
    reconstructedBits(codeBits - 1) === reconstructedBits(sampleBits - 1)
  } else {
    !reconstructedBits(codeBits - 1)
  }
  val completedSamples = Wire(Vec(maxBlockSize, UInt(sampleBits.W)))
  completedSamples := samplesReg
  completedSamples(laneIndexReg) := narrowed

  when(busyReg) {
    when(!inRange) {
      busyReg := false.B
      errorValidReg := true.B
    }.otherwise {
      samplesReg(laneIndexReg) := narrowed
      previousReg := narrowed
      when(laneIndexReg +& 1.U >= inputReg.tag.itemCount) {
        resultReg.tag := inputReg.tag
        resultReg.samples := completedSamples
        busyReg := false.B
        resultValidReg := true.B
      }.otherwise {
        laneIndexReg := laneIndexReg + 1.U
      }
    }
  }

  when(io.out.fire) {
    resultValidReg := false.B
  }
}
