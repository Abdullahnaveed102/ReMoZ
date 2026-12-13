/*
 * ReMoZ | shared / lz | LzGreedyTokenizerSpec
 *
 * - Match an independent model across literal and repetitive frames.
 * - Preserve token semantics with the block-RAM candidate table.
 */

package modularhwcomp.families.lz

import chisel3._
import chisel3.util._
import chiseltest._
import modularhwcomp.protocol._
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer
import scala.util.Random

private final case class GoldenLzToken(
    literal: Vector[Int] = Vector.empty,
    offset: Int = 0,
    length: Int = 0,
    start: Boolean = false,
    end: Boolean = false
)

private object LzGreedyTokenGolden {
  private val HashConstant = BigInt("9e3779b1", 16)
  private val Mask32 = (BigInt(1) << 32) - 1

  private def wordAt(source: Seq[Int], position: Int): BigInt =
    (0 until 4).foldLeft(BigInt(0)) { (value, lane) =>
      value | (BigInt(source(position + lane)) << (8 * lane))
    }

  def tokenize(
      source: Seq[Int],
      maxLiteralBytes: Int,
      tableEntries: Int,
      maxOffset: Int,
      searchLookahead: Int,
      reservedTail: Int
  ): Vector[GoldenLzToken] = {
    require(Integer.bitCount(tableEntries) == 1)
    require(searchLookahead >= reservedTail + 4)

    val scanEnd = source.size - searchLookahead
    val candidateMatched = Array.fill(source.size)(false)
    val candidatePosition = Array.fill(source.size)(0)
    val table = Array.fill[Option[(BigInt, Int)]](tableEntries)(None)
    val hashShift = 32 - Integer.numberOfTrailingZeros(tableEntries)

    if (scanEnd >= 0) {
      (0 to scanEnd).foreach { position =>
        val word = wordAt(source, position)
        val hash = (((word * HashConstant) & Mask32) >> hashShift).toInt
        table(hash).foreach { case (priorWord, priorPosition) =>
          val offset = position - priorPosition
          if (priorWord == word && offset > 0 && offset <= maxOffset) {
            candidateMatched(position) = true
            candidatePosition(position) = priorPosition
          }
        }
        table(hash) = Some(word -> position)
      }
    }

    val raw = ArrayBuffer.empty[GoldenLzToken]
    def addLiterals(from: Int, until: Int): Unit = {
      var cursor = from
      while (cursor < until) {
        val next = math.min(cursor + maxLiteralBytes, until)
        raw += GoldenLzToken(literal = source.slice(cursor, next).toVector)
        cursor = next
      }
    }

    var anchor = 0
    var cursor = 0
    val compareEnd = source.size - reservedTail
    while (cursor <= scanEnd) {
      if (candidateMatched(cursor)) {
        val reference = candidatePosition(cursor)
        var length = 0
        while (cursor + length < compareEnd &&
            source(cursor + length) == source(reference + length)) {
          length += 1
        }
        if (length >= 4) {
          addLiterals(anchor, cursor)
          raw += GoldenLzToken(
            offset = cursor - reference,
            length = length
          )
          cursor += length
          anchor = cursor
        } else {
          cursor += 1
        }
      } else {
        cursor += 1
      }
    }
    addLiterals(anchor, source.size)

    raw.zipWithIndex.map { case (token, index) =>
      token.copy(start = index == 0, end = index == raw.size - 1)
    }.toVector
  }
}

/** Test-only composition of the tokenizer with the validating history inverse. */
class LzTokenizerHistoryHarness(
    maxFrameBytes: Int,
    maxLiteralBytes: Int,
    tableEntries: Int,
    useBlockRamCandidateTable: Boolean = false,
    useBlockRamCandidateMetadata: Boolean = false,
    useRegisteredCompareBoundary: Boolean = false,
    useBlockRamSourceStorage: Boolean = false,
    useBlockRamHistory: Boolean = false
) extends Module {
  val io = IO(new Bundle {
    val cfg = Flipped(Decoupled(new LzGreedyConfig))
    val in = Flipped(Decoupled(new ByteBeat(1)))
    val out = Decoupled(new ByteBeat(1))
    val tokenizerResult = Decoupled(new FrameResult(1))
    val historyResult = Decoupled(new FrameResult(1))
  })

  val tokenizer = Module(new LzGreedyTokenizer(
    maxFrameBytes, maxLiteralBytes, tableEntries, minMatchLength = 4,
    useBlockRamCandidateTable = useBlockRamCandidateTable,
    useBlockRamCandidateMetadata = useBlockRamCandidateMetadata,
    useRegisteredCompareBoundary = useRegisteredCompareBoundary,
    useBlockRamSourceStorage = useBlockRamSourceStorage
  ))
  val history = Module(new LzHistoryReplay(
    maxLiteralBytes, historyBytes = maxFrameBytes,
    useBlockRamHistory = useBlockRamHistory
  ))

  val activeReg = RegInit(false.B)
  val tokenizerConfigPendingReg = RegInit(false.B)
  val historyConfigPendingReg = RegInit(false.B)
  val tokenizerDoneReg = RegInit(false.B)
  val historyDoneReg = RegInit(false.B)
  val configReg = Reg(new LzGreedyConfig)

  io.cfg.ready := !activeReg
  when(io.cfg.fire) {
    configReg := io.cfg.bits
    activeReg := true.B
    tokenizerConfigPendingReg := true.B
    historyConfigPendingReg := true.B
    tokenizerDoneReg := false.B
    historyDoneReg := false.B
  }

  tokenizer.io.cfg.valid := tokenizerConfigPendingReg
  tokenizer.io.cfg.bits := configReg
  when(tokenizer.io.cfg.fire) {
    tokenizerConfigPendingReg := false.B
  }

  history.io.cfg.valid := historyConfigPendingReg
  history.io.cfg.bits.contractVersion := ProtocolVersion.current.U
  history.io.cfg.bits.frameId := configReg.frameId
  history.io.cfg.bits.inputCountKnown := false.B
  history.io.cfg.bits.inputItemCount := 0.U
  history.io.cfg.bits.sourceCountKnown := true.B
  history.io.cfg.bits.sourceItemCount := configReg.sourceBytes
  history.io.cfg.bits.elementBits := 8.U
  history.io.cfg.bits.signedData := false.B
  history.io.cfg.bits.flags := 0.U
  when(history.io.cfg.fire) {
    historyConfigPendingReg := false.B
  }

  tokenizer.io.in <> io.in
  history.io.in <> tokenizer.io.out
  io.out <> history.io.out

  io.tokenizerResult.valid := tokenizer.io.result.valid
  io.tokenizerResult.bits := tokenizer.io.result.bits
  tokenizer.io.result.ready := io.tokenizerResult.ready

  io.historyResult.valid := history.io.result.valid
  io.historyResult.bits := history.io.result.bits
  history.io.result.ready := io.historyResult.ready

  val tokenizerResultFire = io.tokenizerResult.fire
  val historyResultFire = io.historyResult.fire
  when(tokenizerResultFire) {
    tokenizerDoneReg := true.B
  }
  when(historyResultFire) {
    historyDoneReg := true.B
  }
  when((tokenizerDoneReg || tokenizerResultFire) &&
      (historyDoneReg || historyResultFire)) {
    activeReg := false.B
  }
}

/** Independent token-model, repeated-frame, and hardware-inverse verification. */
class LzGreedyTokenizerSpec extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "LzGreedyTokenizer"

  private def pokeConfig(
      cfg: LzGreedyConfig,
      frameId: Int,
      sourceBytes: Int,
      maxOffset: Int,
      searchLookahead: Int,
      reservedTail: Int
  ): Unit = {
    cfg.frameId.poke(frameId.U)
    cfg.sourceBytes.poke(sourceBytes.U)
    cfg.maxOffset.poke(maxOffset.U)
    cfg.searchLookaheadBytes.poke(searchLookahead.U)
    cfg.reservedTailBytes.poke(reservedTail.U)
  }

  private def runTokenizer(
      dut: LzGreedyTokenizer,
      frameId: Int,
      source: Seq[Int],
      maxOffset: Int,
      searchLookahead: Int,
      reservedTail: Int
  ): (Vector[GoldenLzToken], BigInt) = {
    pokeConfig(dut.io.cfg.bits, frameId, source.size, maxOffset,
      searchLookahead, reservedTail)
    dut.io.cfg.valid.poke(true.B)
    while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
    dut.clock.step()
    dut.io.cfg.valid.poke(false.B)

    val random = new Random(0x4c5a3000L + frameId)
    val observed = ArrayBuffer.empty[GoldenLzToken]
    var sent = 0
    var status = BigInt(-1)
    var cycles = 0
    dut.io.result.ready.poke(true.B)

    while (status < 0 && cycles < 2000) {
      if (sent < source.size && cycles % 4 != 1) {
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.data.poke(source(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
      } else {
        dut.io.in.valid.poke(false.B)
      }
      dut.io.out.ready.poke(random.nextBoolean().B)

      val inputFire = dut.io.in.valid.peek().litToBoolean &&
        dut.io.in.ready.peek().litToBoolean
      if (dut.io.out.valid.peek().litToBoolean &&
          dut.io.out.ready.peek().litToBoolean) {
        val isLiteral = dut.io.out.bits.kind.peek().litValue ==
          LzTokenKind.Literal.litValue
        val literalLength =
          dut.io.out.bits.literalLength.peek().litValue.toInt
        val payload = dut.io.out.bits.literalData.peek().litValue
        val literal = if (isLiteral) {
          (0 until literalLength).map(index =>
            ((payload >> (8 * index)) & 0xff).toInt).toVector
        } else Vector.empty
        observed += GoldenLzToken(
          literal = literal,
          offset = dut.io.out.bits.offset.peek().litValue.toInt,
          length = dut.io.out.bits.matchLength.peek().litValue.toInt,
          start = dut.io.out.bits.frameStart.peek().litToBoolean,
          end = dut.io.out.bits.frameEnd.peek().litToBoolean
        )
      }
      if (dut.io.result.valid.peek().litToBoolean) {
        status = dut.io.result.bits.status.peek().litValue
        dut.io.result.bits.outputItems(0).expect(observed.size.U)
        dut.io.result.bits.blockCount.expect(observed.size.U)
      }
      dut.clock.step()
      if (inputFire) sent += 1
      cycles += 1
    }

    assert(
      status >= 0 && sent == source.size && cycles < 2000,
      s"frameId=$frameId status=$status sent=$sent sourceBytes=${source.size} " +
        s"tokens=${observed.size} cfgReady=${dut.io.cfg.ready.peek().litToBoolean} " +
        s"inReady=${dut.io.in.ready.peek().litToBoolean}"
    )
    (observed.toVector, status)
  }

  it should "match an independent model across literal and repetitive frames" in {
    val maxFrameBytes = 64
    val maxLiteralBytes = 8
    val tableEntries = 16
    test(new LzGreedyTokenizer(
      maxFrameBytes, maxLiteralBytes, tableEntries, minMatchLength = 4
    )) { dut =>
      val frames = Seq(
        Seq.empty[Int],
        Seq(1, 2, 3),
        (0 until 17).map(index => (index * 37 + 11) & 0xff),
        "abcdabcdabcdXYZ".getBytes("US-ASCII").map(_ & 0xff).toSeq,
        Seq.fill(32)('A'.toInt),
        (0 until 48).map(index => (index * index + 9 * index + 3) & 0xff)
      )

      frames.zipWithIndex.foreach { case (source, index) =>
        val actual = runTokenizer(
          dut,
          frameId = index + 1,
          source = source,
          maxOffset = 64,
          searchLookahead = 4,
          reservedTail = 0
        )
        val expected = LzGreedyTokenGolden.tokenize(
          source, maxLiteralBytes, tableEntries, maxOffset = 64,
          searchLookahead = 4, reservedTail = 0)
        assert(actual._2 == StreamStatus.Success.litValue)
        assert(actual._1 == expected)
      }
    }
  }

  it should "preserve token semantics with the block-RAM candidate table" in {
    val maxLiteralBytes = 8
    val tableEntries = 16
    test(new LzGreedyTokenizer(
      maxFrameBytes = 64,
      maxLiteralBytes = maxLiteralBytes,
      tableEntries = tableEntries,
      minMatchLength = 4,
      useBlockRamCandidateTable = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val frames = Seq(
        "abcdabcdabcdXYZ".getBytes("US-ASCII").map(_ & 0xff).toSeq,
        Seq.fill(32)('A'.toInt),
        (0 until 48).map(index => (index * index + 7 * index + 5) & 0xff)
      )

      frames.zipWithIndex.foreach { case (source, index) =>
        val actual = runTokenizer(
          dut, frameId = 70 + index, source = source,
          maxOffset = 64, searchLookahead = 4, reservedTail = 0)
        val expected = LzGreedyTokenGolden.tokenize(
          source, maxLiteralBytes, tableEntries, maxOffset = 64,
          searchLookahead = 4, reservedTail = 0)
        assert(actual._2 == StreamStatus.Success.litValue)
        assert(actual._1 == expected)
      }
    }
  }

  it should "apply changed maximum-offset policy across repeated frames" in {
    // The four rotations occupy distinct 4-bit hash entries, so only
    // maxOffset determines whether the repeated word at position four matches.
    val source = Seq(1, 1, 1, 2, 1, 1, 1, 2)
    val maxLiteralBytes = 8
    val tableEntries = 16
    test(new LzGreedyTokenizer(
      maxFrameBytes = 32,
      maxLiteralBytes = maxLiteralBytes,
      tableEntries = tableEntries,
      minMatchLength = 4
    )) { dut =>
      Seq(3, 4).zipWithIndex.foreach { case (maxOffset, index) =>
        val actual = runTokenizer(
          dut, frameId = 10 + index, source = source,
          maxOffset = maxOffset, searchLookahead = 4, reservedTail = 0)
        val expected = LzGreedyTokenGolden.tokenize(
          source, maxLiteralBytes, tableEntries, maxOffset,
          searchLookahead = 4, reservedTail = 0)
        assert(actual._2 == StreamStatus.Success.litValue)
        assert(actual._1 == expected)
        assert(actual._1.exists(_.length > 0) == (maxOffset == 4))
      }
    }
  }

  it should "preserve an explicit LZ4-style final literal region" in {
    val maxLiteralBytes = 8
    val tableEntries = 32
    test(new LzGreedyTokenizer(
      maxFrameBytes = 64,
      maxLiteralBytes = maxLiteralBytes,
      tableEntries = tableEntries,
      minMatchLength = 4
    )) { dut =>
      val source =
        ("abcdefgh" * 5 + "TAIL!").getBytes("US-ASCII").map(_ & 0xff).toSeq
      val actual = runTokenizer(
        dut, frameId = 20, source = source, maxOffset = 64,
        searchLookahead = 12, reservedTail = 5)
      val expected = LzGreedyTokenGolden.tokenize(
        source, maxLiteralBytes, tableEntries, maxOffset = 64,
        searchLookahead = 12, reservedTail = 5)
      assert(actual._2 == StreamStatus.Success.litValue)
      assert(actual._1 == expected)
      assert(actual._1.last.literal.takeRight(5) ==
        "TAIL!".map(_.toInt).toVector)
      assert(actual._1.last.end)
    }
  }

  it should "round-trip repeated frames through the validating history inverse" in {
    val maxFrameBytes = 64
    test(new LzTokenizerHistoryHarness(
      maxFrameBytes = maxFrameBytes,
      maxLiteralBytes = 8,
      tableEntries = 32
    )) { dut =>
      val random = new Random(0x4c5a4000L)
      val frames = Seq(
        Seq.empty[Int],
        Seq.fill(31)('Z'.toInt),
        "abcdabcdabcdXYZ".getBytes("US-ASCII").map(_ & 0xff).toSeq,
        Seq.fill(4)((0 until 16).map(_ => random.nextInt(256))).flatten
      )

      frames.zipWithIndex.foreach { case (source, frameIndex) =>
        pokeConfig(dut.io.cfg.bits, frameIndex + 30, source.size,
          maxOffset = maxFrameBytes, searchLookahead = 4, reservedTail = 0)
        dut.io.cfg.valid.poke(true.B)
        while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
        dut.clock.step()
        dut.io.cfg.valid.poke(false.B)

        val observed = ArrayBuffer.empty[Int]
        var sent = 0
        var tokenizerDone = false
        var historyDone = false
        var cycles = 0
        dut.io.tokenizerResult.ready.poke(true.B)
        dut.io.historyResult.ready.poke(true.B)

        while ((!tokenizerDone || !historyDone) && cycles < 10000) {
          if (sent < source.size && cycles % 4 != 1) {
            dut.io.in.valid.poke(true.B)
            dut.io.in.bits.data.poke(source(sent).U)
            dut.io.in.bits.nBytes.poke(1.U)
            dut.io.in.bits.frameStart.poke((sent == 0).B)
            dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
          } else {
            dut.io.in.valid.poke(false.B)
          }
          dut.io.out.ready.poke(random.nextBoolean().B)

          val inputFire = dut.io.in.valid.peek().litToBoolean &&
            dut.io.in.ready.peek().litToBoolean
          if (dut.io.out.valid.peek().litToBoolean &&
              dut.io.out.ready.peek().litToBoolean) {
            observed += dut.io.out.bits.data.peek().litValue.toInt
          }
          if (dut.io.tokenizerResult.valid.peek().litToBoolean) {
            dut.io.tokenizerResult.bits.status.expect(StreamStatus.Success)
            tokenizerDone = true
          }
          if (dut.io.historyResult.valid.peek().litToBoolean) {
            dut.io.historyResult.bits.status.expect(StreamStatus.Success)
            historyDone = true
          }
          dut.clock.step()
          if (inputFire) sent += 1
          cycles += 1
        }

        assert(tokenizerDone && historyDone && sent == source.size)
        assert(cycles < 10000)
        assert(observed.toSeq == source)
      }
    }
  }

  it should "round-trip the block-RAM tokenizer through the history inverse" in {
    val maxFrameBytes = 64
    test(new LzTokenizerHistoryHarness(
      maxFrameBytes = maxFrameBytes,
      maxLiteralBytes = 8,
      tableEntries = 16,
      useBlockRamCandidateTable = true,
      useBlockRamCandidateMetadata = true,
      useRegisteredCompareBoundary = true,
      useBlockRamSourceStorage = true,
      useBlockRamHistory = true
    )).withAnnotations(Seq(VerilatorBackendAnnotation)) { dut =>
      val source =
        "abcdabcdabcdXYZabcd".getBytes("US-ASCII").map(_ & 0xff).toSeq
      val random = new Random(0x4c5a5000L)

      pokeConfig(dut.io.cfg.bits, frameId = 80, sourceBytes = source.size,
        maxOffset = maxFrameBytes, searchLookahead = 4, reservedTail = 0)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)

      val observed = ArrayBuffer.empty[Int]
      var sent = 0
      var tokenizerDone = false
      var historyDone = false
      var cycles = 0
      dut.io.tokenizerResult.ready.poke(true.B)
      dut.io.historyResult.ready.poke(true.B)

      while ((!tokenizerDone || !historyDone) && cycles < 10000) {
        if (sent < source.size && cycles % 4 != 1) {
          dut.io.in.valid.poke(true.B)
          dut.io.in.bits.data.poke(source(sent).U)
          dut.io.in.bits.nBytes.poke(1.U)
          dut.io.in.bits.frameStart.poke((sent == 0).B)
          dut.io.in.bits.frameEnd.poke((sent == source.size - 1).B)
        } else {
          dut.io.in.valid.poke(false.B)
        }
        dut.io.out.ready.poke(random.nextBoolean().B)

        val inputFire = dut.io.in.valid.peek().litToBoolean &&
          dut.io.in.ready.peek().litToBoolean
        if (dut.io.out.valid.peek().litToBoolean &&
            dut.io.out.ready.peek().litToBoolean) {
          observed += dut.io.out.bits.data.peek().litValue.toInt
        }
        if (dut.io.tokenizerResult.valid.peek().litToBoolean) {
          dut.io.tokenizerResult.bits.status.expect(StreamStatus.Success)
          tokenizerDone = true
        }
        if (dut.io.historyResult.valid.peek().litToBoolean) {
          dut.io.historyResult.bits.status.expect(StreamStatus.Success)
          historyDone = true
        }
        dut.clock.step()
        if (inputFire) sent += 1
        cycles += 1
      }

      assert(tokenizerDone && historyDone && sent == source.size)
      assert(cycles < 10000)
      assert(observed.toSeq == source)
    }
  }

  it should "reject unsupported policy and recover from malformed input" in {
    test(new LzGreedyTokenizer(
      maxFrameBytes = 32, maxLiteralBytes = 8,
      tableEntries = 16, minMatchLength = 4
    )) { dut =>
      dut.io.out.ready.poke(true.B)
      dut.io.result.ready.poke(true.B)
      pokeConfig(dut.io.cfg.bits, frameId = 50, sourceBytes = 1,
        maxOffset = 32, searchLookahead = 4, reservedTail = 1)
      dut.io.cfg.valid.poke(true.B)
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.UnsupportedConfig)
      dut.clock.step()

      pokeConfig(dut.io.cfg.bits, frameId = 51, sourceBytes = 1,
        maxOffset = 32, searchLookahead = 4, reservedTail = 0)
      dut.io.cfg.valid.poke(true.B)
      while (!dut.io.cfg.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.cfg.valid.poke(false.B)
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.data.poke(1.U)
      dut.io.in.bits.nBytes.poke(0.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      while (!dut.io.in.ready.peek().litToBoolean) dut.clock.step()
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step()
      dut.io.result.valid.expect(true.B)
      dut.io.result.bits.status.expect(StreamStatus.ProtocolViolation)
      dut.io.result.bits.inputItems.expect(1.U)
      dut.clock.step()

      val recovered = runTokenizer(
        dut, frameId = 52, source = Seq(9, 8, 7),
        maxOffset = 32, searchLookahead = 4, reservedTail = 0)
      assert(recovered._2 == StreamStatus.Success.litValue)
      assert(recovered._1.size == 1)
      assert(recovered._1.head.literal == Vector(9, 8, 7))
    }
  }
}
