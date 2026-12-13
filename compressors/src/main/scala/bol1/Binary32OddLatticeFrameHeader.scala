/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameHeader
 *
 * Validated metadata carried by the fixed 20-byte `BOL1` frame header.
 * - Methods: positiveFiniteNonzero, blockCountRepresentable, valid.
 */

package modularhwcomp.formats.binary32oddlattice

import chisel3._
import chisel3.util._
import modularhwcomp.protocol.{ByteBeat, StreamStatus}

/**
  * Validated metadata carried by the fixed 20-byte `BOL1` frame header.
  *
  * `errorBoundBits` deliberately remains an IEEE-754 binary32 bit pattern.
  * This format boundary checks its representation domain, but does not perform
  * floating-point arithmetic or reinterpret the bound as a host-language
  * value.  Keeping the bits exact makes the record safe to hand to the
  * representation and proof modules that define the odd-lattice candidate.
  */
final class Binary32OddLatticeFrameHeader(val maxBlockSize: Int = 64)
    extends Bundle {
  require(maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 header block capacity must be in [1, 64]")

  val blockSize = UInt(log2Ceil(maxBlockSize + 1).W)
  val errorBoundBits = UInt(32.W)
  val sourceItemCount = UInt(64.W)
}

/** Shared representation-domain predicates for the paired BOL1 boundaries. */
private object Binary32OddLatticeFrameHeaderChecks {
  /** Positive, finite, nonzero binary32: positive normal or subnormal only. */
  def positiveFiniteNonzero(bits: UInt): Bool = {
    require(bits.getWidth == 32,
      "BOL1 error-bound predicate requires one binary32 word")
    !bits(31) && bits(30, 23) =/= "hff".U && bits(30, 0).orR
  }

  /**
    * A UInt32 block index names at most 2^32 blocks (indices 0 through
    * 2^32-1). Therefore a frame of S-item blocks may contain at most
    * S*2^32 source items. The multiplication is an exact shift in UInt64;
    * maxBlockSize is bounded to 64, so the result cannot overflow.
    */
  def blockCountRepresentable(
      sourceItemCount: UInt,
      blockSize: UInt
  ): Bool = {
    require(sourceItemCount.getWidth == 64,
      "BOL1 source-count predicate requires UInt64")
    sourceItemCount <= (blockSize << 32).pad(64)
  }

  def valid(
      header: Binary32OddLatticeFrameHeader,
      maxBlockSize: Int
  ): Bool = {
    header.blockSize =/= 0.U && header.blockSize <= maxBlockSize.U &&
      positiveFiniteNonzero(header.errorBoundBits) &&
      blockCountRepresentable(header.sourceItemCount, header.blockSize)
  }
}

/**
  * Serializes one validated typed command into the exact 20-byte `BOL1`
  * inline frame prefix.
  *
  * Wire grammar (all multi-byte integers are little-endian):
  *
  *   - bytes 0..3: ASCII `B`, `O`, `L`, `1`;
  *   - byte 4: the literal binary32 element width, 32;
  *   - byte 5: block size in [1, 64];
  *   - bytes 6..7: zero flags and zero reserved byte;
  *   - bytes 8..11: positive finite nonzero binary32 error-bound bits;
  *   - bytes 12..19: unsigned source item count (zero is legal).
  *
  * Validation happens on the input handshake before any state becomes active.
  * An unsupported command produces one error pulse and no output byte.  Once a
  * valid command is accepted, all serialized fields are held in registers, so
  * the current byte and both frame markers remain stable under backpressure.
  * Byte zero starts the surrounding codec frame.  Byte 19 ends that frame only
  * for an empty source; a nonempty source continues directly with payload.
  */
class Binary32OddLatticeFrameHeaderSerializer(
    val maxBlockSize: Int = 64
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 serializer block capacity must be in [1, 64]")

  private val HeaderBytes = 20

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(
      new Binary32OddLatticeFrameHeader(maxBlockSize)))
    val out = Decoupled(new ByteBeat(1))
    val done = Output(Bool())
    val error = Valid(StreamStatus())
  })

  private val headerReg = Reg(
    new Binary32OddLatticeFrameHeader(maxBlockSize))
  private val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  private val activeReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val bytes = Wire(Vec(HeaderBytes, UInt(8.W)))
  bytes(0) := 'B'.U
  bytes(1) := 'O'.U
  bytes(2) := 'L'.U
  bytes(3) := '1'.U
  bytes(4) := 32.U
  bytes(5) := headerReg.blockSize
  bytes(6) := 0.U
  bytes(7) := 0.U
  for (index <- 0 until 4) {
    bytes(8 + index) :=
      (headerReg.errorBoundBits >> (8 * index))(7, 0)
  }
  for (index <- 0 until 8) {
    bytes(12 + index) :=
      (headerReg.sourceItemCount >> (8 * index))(7, 0)
  }

  io.in.ready := !activeReg
  io.out.valid := activeReg
  io.out.bits.data := bytes(byteIndexReg)
  io.out.bits.nBytes := 1.U
  io.out.bits.frameStart := byteIndexReg === 0.U
  io.out.bits.frameEnd := headerReg.sourceItemCount === 0.U &&
    byteIndexReg === (HeaderBytes - 1).U
  io.done := io.out.fire && byteIndexReg === (HeaderBytes - 1).U
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.UnsupportedConfig

  // Errors are one-cycle notifications.  The input stays ready, so the next
  // command may be accepted on the following edge without a reset.
  errorValidReg := false.B

  when(io.in.fire) {
    when(Binary32OddLatticeFrameHeaderChecks.valid(
      io.in.bits, maxBlockSize
    )) {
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
  * Strict parser for one 20-byte `BOL1` inline frame prefix.
  *
  * The parser validates byte count, exact frame markers, identity/static
  * bytes, implementation block capacity, and the binary32 bound domain.  It
  * publishes the typed header atomically only after byte 19 is accepted and
  * every check succeeds.  The last header byte ends the surrounding frame iff
  * the decoded source count is zero; otherwise payload follows in that frame.
  * On an early error it reports one malformed-stream pulse, drains the rejected
  * frame through its asserted end marker (or resynchronizes at a fresh start),
  * and returns to byte zero; rejected bytes can never leak partial metadata.
  */
class Binary32OddLatticeFrameHeaderParser(
    val maxBlockSize: Int = 64
) extends Module {
  require(maxBlockSize >= 1 && maxBlockSize <= 64,
    "BOL1 parser block capacity must be in [1, 64]")

  private val HeaderBytes = 20

  val io = IO(new Bundle {
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(
      new Binary32OddLatticeFrameHeader(maxBlockSize))
    val error = Valid(StreamStatus())
  })

  private val bytesReg =
    RegInit(VecInit(Seq.fill(HeaderBytes)(0.U(8.W))))
  private val byteIndexReg = RegInit(0.U(log2Ceil(HeaderBytes).W))
  private val discardingReg = RegInit(false.B)
  private val outReg = Reg(
    new Binary32OddLatticeFrameHeader(maxBlockSize))
  private val outValidReg = RegInit(false.B)
  private val errorValidReg = RegInit(false.B)

  private val byte = io.in.bits.data(7, 0)
  private val expectedStart = byteIndexReg === 0.U
  private val finalHeaderByte = byteIndexReg === (HeaderBytes - 1).U
  private val completedSourceItemCount = Cat(
    byte, bytesReg(18), bytesReg(17), bytesReg(16),
    bytesReg(15), bytesReg(14), bytesReg(13), bytesReg(12))
  private val expectedEnd = finalHeaderByte &&
    completedSourceItemCount === 0.U
  private val markerMalformed =
    io.in.bits.nBytes =/= 1.U ||
      io.in.bits.frameStart =/= expectedStart ||
      io.in.bits.frameEnd =/= expectedEnd
  private val validFreshRestart =
    byteIndexReg =/= 0.U &&
      io.in.bits.nBytes === 1.U &&
      io.in.bits.frameStart &&
      !io.in.bits.frameEnd &&
      byte === 'B'.U

  // Fields whose validity is decidable at their own byte are rejected early;
  // the complete error-bound word is checked when its final byte arrives.
  private val wrongMagic =
    byteIndexReg === 0.U && byte =/= 'B'.U ||
      byteIndexReg === 1.U && byte =/= 'O'.U ||
      byteIndexReg === 2.U && byte =/= 'L'.U ||
      byteIndexReg === 3.U && byte =/= '1'.U
  private val wrongElementBits = byteIndexReg === 4.U && byte =/= 32.U
  private val wrongBlockSize = byteIndexReg === 5.U &&
    (byte === 0.U || byte > maxBlockSize.U)
  private val wrongFlags = byteIndexReg === 6.U && byte =/= 0.U
  private val wrongReserved = byteIndexReg === 7.U && byte =/= 0.U

  private val completedErrorBound = Cat(
    byte, bytesReg(10), bytesReg(9), bytesReg(8))
  private val wrongErrorBound = byteIndexReg === 11.U &&
    !Binary32OddLatticeFrameHeaderChecks.positiveFiniteNonzero(
      completedErrorBound)
  private val wrongSourceCount = finalHeaderByte &&
    !Binary32OddLatticeFrameHeaderChecks.blockCountRepresentable(
      completedSourceItemCount,
      bytesReg(5)
    )
  private val malformed = markerMalformed || wrongMagic ||
    wrongElementBits || wrongBlockSize || wrongFlags || wrongReserved ||
    wrongErrorBound || wrongSourceCount

  io.in.ready := !outValidReg
  io.out.valid := outValidReg
  io.out.bits := outReg
  io.error.valid := errorValidReg
  io.error.bits := StreamStatus.MalformedStream

  errorValidReg := false.B

  when(io.out.fire) {
    outValidReg := false.B
  }

  when(io.in.fire) {
    when(discardingReg) {
      // The current rejected frame owns the stream until its end marker.  A
      // single error was already reported when discard mode was entered.  A
      // fresh start marker is also a legal resynchronization boundary when a
      // damaged frame omitted its end marker; preserve that byte as byte zero
      // when it is itself a valid BOL1 first transfer.
      when(io.in.bits.frameStart) {
        val validRestart = io.in.bits.nBytes === 1.U &&
          !io.in.bits.frameEnd && byte === 'B'.U
        when(validRestart) {
          bytesReg(0) := byte
          byteIndexReg := 1.U
          discardingReg := false.B
        }.otherwise {
          errorValidReg := true.B
          byteIndexReg := 0.U
          discardingReg := !io.in.bits.frameEnd
        }
      }.elsewhen(io.in.bits.frameEnd) {
        discardingReg := false.B
        byteIndexReg := 0.U
      }
    }.elsewhen(validFreshRestart) {
      // A canonical BOL1 start supersedes an unterminated/truncated prefix.
      // Report the abandoned frame exactly once, but retain this accepted
      // transfer as byte zero so the immediately following valid frame is not
      // lost.  Static validation of the remaining bytes proceeds normally.
      bytesReg(0) := byte
      byteIndexReg := 1.U
      outValidReg := false.B
      errorValidReg := true.B
      discardingReg := false.B
    }.elsewhen(malformed) {
      byteIndexReg := 0.U
      outValidReg := false.B
      errorValidReg := true.B
      // A premature or otherwise malformed end already supplies a recovery
      // boundary; all other early failures drain until the frame's end.
      discardingReg := !io.in.bits.frameEnd
    }.otherwise {
      bytesReg(byteIndexReg) := byte
      when(finalHeaderByte) {
        outReg.blockSize := bytesReg(5)
        outReg.errorBoundBits := Cat(
          bytesReg(11), bytesReg(10), bytesReg(9), bytesReg(8))
        outReg.sourceItemCount := completedSourceItemCount
        outValidReg := true.B
        byteIndexReg := 0.U
      }.otherwise {
        byteIndexReg := byteIndexReg + 1.U
      }
    }
  }
}

/** Emits the selected 64-sample-capacity BOL1 serializer RTL. */
object EmitBinary32OddLatticeFrameHeaderSerializer64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeFrameHeaderSerializer(maxBlockSize = 64),
    Array("--target-dir", "build/binary32_odd_lattice_header_serializer64")
  )
}

/** Emits the selected 64-sample-capacity BOL1 parser RTL. */
object EmitBinary32OddLatticeFrameHeaderParser64 extends App {
  (new chisel3.stage.ChiselStage).emitVerilog(
    new Binary32OddLatticeFrameHeaderParser(maxBlockSize = 64),
    Array("--target-dir", "build/binary32_odd_lattice_header_parser64")
  )
}
