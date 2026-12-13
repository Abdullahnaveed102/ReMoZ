/*
 * ReMoZ | bol1 | Binary32OddLatticeFrameCycleCharacterizationSpec
 *
 * - Measure oracle-locked complete forward and inverse frames.
 */

package modularhwcomp.pipelines.binary32proof

import chisel3._
import chiseltest._
import chiseltest.simulator.{VerilatorBackendAnnotation, VerilatorFlags}
import modularhwcomp.protocol.{ProtocolVersion, StreamStatus}
import org.scalatest.flatspec.AnyFlatSpec

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.security.MessageDigest
import scala.jdk.CollectionConverters._
import scala.collection.mutable.ArrayBuffer

/**
  * Gated, cycle-accurate characterization of the complete scalar-byte BOL1 pair.
  *
  * This suite is deliberately separate from ordinary functional regression. It
  * runs only when `RUN_BOL1_FRAME_CYCLE_CHARACTERIZATION=1` and reads a strict
  * tab-separated case manifest named by `BOL1_FRAME_CYCLE_CASE_MANIFEST`.
  * Relative fixture paths are resolved against the manifest's parent directory.
  * The exact manifest header is:
  *
  * `schema_version, case_id, split, dataset_id, artifact_id, view_id,
  * source_path, source_sha256, sample_count, error_bound_decimal,
  * error_bound_bits_hex, block_size, oracle_encoded_path,
  * oracle_encoded_sha256, oracle_reconstructed_path,
  * oracle_reconstructed_sha256, raw_block_count, numeric_block_count,
  * mixed_block_count`.
  *
  * Each row is exercised once in separately instantiated forward and inverse
  * DUTs. The forward run continuously offers source samples while holding byte/result ready high and
  * must match the independent oracle byte for byte. The inverse run consumes
  * the oracle bytes, not bytes produced by the forward RTL, and must match the
  * independent oracle reconstruction word for word. This prevents a shared
  * forward/inverse defect from manufacturing a passing characterization.
  *
  * Cycle zero is the edge that accepts cfg. Every reported event is an edge
  * distance from that edge; inclusive spans are `last - first + 1`. An
  * inter-transfer gap is the difference between successive transfer edges, so
  * adjacent transfers have gap one. Rates are intentionally absent: the Python
  * runner joins these raw integer counts to qualified route evidence.
  *
  * One deterministic `BOL1_FRAME_CYCLE_RESULT|key=value...` record is emitted
  * per row. Its stable core fields are case/count/hash/mode identity;
  * `compressor_*` and `inverse_*` event, span, stall, maximum-gap, commit-tail,
  * rearm, and FrameResult fields; and exact oracle/HW hashes. The marker is
  * printed only after both independently instantiated paths pass.
  *
  * Identity keys, in marker order: `case_id`, `frame_id`, `split`,
  * `dataset_id`, `artifact_id`, `view_id`, `error_bound_decimal`,
  * `error_bound_bits_hex`, `block_size`, `sample_count`, `source_bytes`,
  * `compressed_bytes`, `block_count`, `raw_block_count`,
  * `numeric_block_count`, `mixed_block_count`, `source_sha256`,
  * `oracle_encoded_sha256`, `observed_encoded_sha256`,
  * `oracle_reconstructed_sha256`, `observed_reconstructed_sha256`.
  * Compressor keys (each prefixed `compressor_`):
  * `config_to_first_input_cycles`, `config_to_last_input_cycles`,
  * `config_to_first_output_cycles`, `config_to_last_header_output_cycles`,
  * `config_to_first_payload_output_cycles`, `config_to_last_output_cycles`,
  * `config_to_result_cycles`, `input_span_cycles`, `output_span_cycles`,
  * `header_output_span_cycles`, `payload_output_span_cycles`,
  * `input_stall_cycles`, `output_idle_cycles`, `payload_output_idle_cycles`,
  * `max_input_interfire_gap_cycles`, `max_output_interfire_gap_cycles`,
  * `max_payload_output_interfire_gap_cycles`,
  * `header_to_payload_output_gap_cycles`,
  * `first_block_last_input_to_first_payload_cycles`,
  * `last_input_to_last_output_cycles`, `last_output_to_result_cycles`,
  * `rearm_wait_cycles`, `result_input_items`, `result_output_items`,
  * `result_output_bytes`, `result_block_count`.
  * Inverse keys (each prefixed `inverse_`):
  * `config_to_first_input_cycles`, `config_to_last_input_cycles`,
  * `config_to_last_header_input_cycles`,
  * `config_to_first_payload_input_cycles`, `config_to_first_output_cycles`,
  * `config_to_last_output_cycles`, `config_to_result_cycles`,
  * `input_span_cycles`, `output_span_cycles`, `header_input_span_cycles`,
  * `payload_input_span_cycles`, `input_stall_cycles`, `output_idle_cycles`,
  * `max_input_interfire_gap_cycles`, `max_output_interfire_gap_cycles`,
  * `header_to_payload_input_gap_cycles`,
  * `first_block_last_input_to_first_output_cycles`,
  * `last_input_to_last_output_cycles`, `last_output_to_result_cycles`,
  * `rearm_wait_cycles`, `result_input_items`, `result_output_items`,
  * `result_output_bytes`, `result_block_count`.
  */
class Binary32OddLatticeFrameCycleCharacterizationSpec
    extends AnyFlatSpec with ChiselScalatestTester {
  behavior of "the complete BOL1 frame compressor and inverse"

  private val ManifestSchema = "bol1_frame_cycle_case_manifest_v1.0"
  private val ManifestEnvironment = "BOL1_FRAME_CYCLE_CASE_MANIFEST"
  private val RunEnvironment = "RUN_BOL1_FRAME_CYCLE_CHARACTERIZATION"
  private val FrameIdBaseEnvironment = "BOL1_FRAME_CYCLE_FRAME_ID_BASE"
  private val BlockSize = 64
  private val HeaderBytes = 20
  private val FirstFrameId = sys.env.get(FrameIdBaseEnvironment).map { text =>
    val value = text.toInt
    require(value >= 0 && value <= 0xffff,
      s"$FrameIdBaseEnvironment must be a UInt16 decimal value")
    value
  }.getOrElse(0xb000)

  private val ManifestHeader = Vector(
    "schema_version",
    "case_id",
    "split",
    "dataset_id",
    "artifact_id",
    "view_id",
    "source_path",
    "source_sha256",
    "sample_count",
    "error_bound_decimal",
    "error_bound_bits_hex",
    "block_size",
    "oracle_encoded_path",
    "oracle_encoded_sha256",
    "oracle_reconstructed_path",
    "oracle_reconstructed_sha256",
    "raw_block_count",
    "numeric_block_count",
    "mixed_block_count"
  )

  private final case class CharacterizationCase(
      rowIndex: Int,
      caseId: String,
      split: String,
      datasetId: String,
      artifactId: String,
      viewId: String,
      sourcePath: Path,
      sourceSha256: String,
      sampleCount: Int,
      errorBoundDecimal: String,
      errorBoundBits: BigInt,
      errorBoundBitsHex: String,
      blockSize: Int,
      encodedPath: Path,
      encodedSha256: String,
      reconstructedPath: Path,
      reconstructedSha256: String,
      rawBlockCount: Int,
      numericBlockCount: Int,
      mixedBlockCount: Int,
      sourceWords: Vector[BigInt],
      encodedBytes: Vector[Int],
      reconstructedWords: Vector[BigInt],
      blockLengths: Vector[Int]
  ) {
    val frameId: Int = FirstFrameId + rowIndex
    val blockCount: Int = blockLengths.size
  }

  private final case class FrameResultSnapshot(
      inputItems: BigInt,
      outputItems: BigInt,
      outputBytes: BigInt,
      blockCount: BigInt
  )

  private final case class ForwardMeasurement(
      inputCycles: Vector[Long],
      outputCycles: Vector[Long],
      resultCycle: Long,
      inputStallCycles: Long,
      result: FrameResultSnapshot,
      observedSha256: String,
      rearmWaitCycles: Long
  )

  private final case class InverseMeasurement(
      inputCycles: Vector[Long],
      outputCycles: Vector[Long],
      resultCycle: Long,
      inputStallCycles: Long,
      result: FrameResultSnapshot,
      observedSha256: String,
      rearmWaitCycles: Long
  )

  private final case class ParsedBlocks(
      lengths: Vector[Int],
      rawCount: Int,
      numericCount: Int,
      mixedCount: Int
  )

  private def requireMarkerSafe(value: String, label: String): Unit = {
    require(value.nonEmpty, s"$label must not be empty")
    require(!value.exists(character =>
      character == '|' || character == '=' || character == '\t' ||
        character == '\r' || character == '\n'),
      s"$label contains a marker or TSV delimiter")
  }

  private def parseNonnegativeInt(value: String, label: String): Int = {
    val parsed = value.toInt
    require(parsed >= 0, s"$label must be nonnegative")
    parsed
  }

  private def canonicalSha256(value: String, label: String): String = {
    val canonical = value.toLowerCase
    require(canonical.matches("[0-9a-f]{64}"),
      s"$label must be a lowercase-compatible SHA-256 digest")
    canonical
  }

  private def sha256(payload: Array[Byte]): String =
    MessageDigest.getInstance("SHA-256").digest(payload)
      .map(byte => f"${byte & 0xff}%02x").mkString

  private def resolveFixture(parent: Path, text: String): Path = {
    val path = Paths.get(text)
    val resolved = if (path.isAbsolute) path else parent.resolve(path)
    resolved.toAbsolutePath.normalize
  }

  private def readFixture(
      path: Path,
      expectedSha256: String,
      label: String
  ): Array[Byte] = {
    require(Files.isRegularFile(path), s"$label is not a regular file: $path")
    val payload = Files.readAllBytes(path)
    require(sha256(payload) == expectedSha256,
      s"$label SHA-256 disagrees with the case manifest")
    payload
  }

  private def littleEndianWords(
      payload: Array[Byte],
      expectedWords: Int,
      label: String
  ): Vector[BigInt] = {
    require(payload.length == expectedWords * 4,
      s"$label must contain exactly $expectedWords little-endian UInt32 words")
    Vector.tabulate(expectedWords) { index =>
      val offset = 4 * index
      val word =
        (payload(offset).toLong & 0xffL) |
          ((payload(offset + 1).toLong & 0xffL) << 8) |
          ((payload(offset + 2).toLong & 0xffL) << 16) |
          ((payload(offset + 3).toLong & 0xffL) << 24)
      BigInt(word)
    }
  }

  private def wordsToLittleEndian(words: Seq[BigInt]): Array[Byte] = {
    val payload = new Array[Byte](4 * words.size)
    words.zipWithIndex.foreach { case (word, index) =>
      require(word >= 0 && word < (BigInt(1) << 32),
        "captured reconstructed word must fit UInt32")
      for (byte <- 0 until 4)
        payload(4 * index + byte) = ((word >> (8 * byte)) & 0xff).toByte
    }
    payload
  }

  private def littleUnsigned(
      bytes: IndexedSeq[Int],
      offset: Int,
      count: Int
  ): BigInt = (0 until count).foldLeft(BigInt(0)) { case (value, index) =>
    value | (BigInt(bytes(offset + index) & 0xff) << (8 * index))
  }

  /** Independently discover every canonical block extent in an oracle frame. */
  private def parseBlocks(
      bytes: Vector[Int],
      sampleCount: Int,
      blockSize: Int,
      errorBoundBits: BigInt
  ): ParsedBlocks = {
    require(bytes.length >= HeaderBytes, "oracle frame is shorter than BOL1 header")
    require(bytes.take(4) == Vector('B', 'O', 'L', '1').map(_.toInt),
      "oracle frame has invalid BOL1 magic")
    require(bytes(4) == 32 && bytes(5) == blockSize &&
      bytes(6) == 0 && bytes(7) == 0,
      "oracle frame has noncanonical static header fields")
    require(littleUnsigned(bytes, 8, 4) == errorBoundBits,
      "oracle frame error bound disagrees with the manifest")
    require(littleUnsigned(bytes, 12, 8) == sampleCount,
      "oracle frame source count disagrees with the manifest")

    val lengths = ArrayBuffer.empty[Int]
    var raw = 0
    var numeric = 0
    var mixed = 0
    var cursor = HeaderBytes
    var remaining = sampleCount
    while (remaining > 0) {
      val count = math.min(blockSize, remaining)
      require(cursor + 2 <= bytes.length, "oracle block is truncated before mode/count")
      val mode = bytes(cursor)
      require(bytes(cursor + 1) == count,
        "oracle block item count disagrees with fixed scheduling")
      val length = mode match {
        case 0 =>
          raw += 1
          2 + 4 * count
        case 1 =>
          require(cursor + 13 <= bytes.length,
            "oracle numeric block is truncated before its prefix")
          val width = bytes(cursor + 2)
          require(width <= 64, "oracle numeric width exceeds UInt64")
          numeric += 1
          13 + ((count * width + 7) / 8)
        case 2 =>
          require(cursor + 13 <= bytes.length,
            "oracle mixed block is truncated before its prefix")
          val width = bytes(cursor + 2)
          require(width <= 64, "oracle mixed width exceeds UInt64")
          val bitmapBytes = (count + 7) / 8
          require(cursor + 13 + bitmapBytes <= bytes.length,
            "oracle mixed block is truncated in its bitmap")
          val bypassCount = (0 until bitmapBytes).map { byteIndex =>
            Integer.bitCount(bytes(cursor + 13 + byteIndex) & 0xff)
          }.sum
          val remainder = count & 7
          if (remainder != 0) {
            val terminal = bytes(cursor + 13 + bitmapBytes - 1) & 0xff
            require((terminal >> remainder) == 0,
              "oracle mixed bitmap has nonzero terminal padding")
          }
          require(bypassCount > 0 && bypassCount < count,
            "oracle mixed block must contain numeric and bypass positions")
          mixed += 1
          val numericCount = count - bypassCount
          13 + bitmapBytes + ((numericCount * width + 7) / 8) +
            4 * bypassCount
        case _ =>
          throw new IllegalArgumentException("oracle frame contains unknown block mode")
      }
      require(cursor + length <= bytes.length, "oracle block record is truncated")
      lengths += length
      cursor += length
      remaining -= count
    }
    require(cursor == bytes.length, "oracle frame contains trailing bytes")
    ParsedBlocks(lengths.toVector, raw, numeric, mixed)
  }

  private def loadCases(): Vector[CharacterizationCase] = {
    val pathText = sys.env.getOrElse(ManifestEnvironment,
      throw new IllegalArgumentException(
        s"$ManifestEnvironment is required when $RunEnvironment=1"))
    val manifestPath = Paths.get(pathText).toAbsolutePath.normalize
    require(Files.isRegularFile(manifestPath),
      s"BOL1 cycle case manifest does not exist: $manifestPath")
    val lines = Files.readAllLines(manifestPath, StandardCharsets.UTF_8)
      .asScala.toVector
    require(lines.nonEmpty, "BOL1 cycle case manifest is empty")
    require(lines.head.split("\\t", -1).toVector == ManifestHeader,
      "BOL1 cycle case manifest header is not canonical")
    require(lines.tail.nonEmpty, "BOL1 cycle case manifest has no cases")
    require(!lines.tail.exists(_.isEmpty),
      "BOL1 cycle case manifest contains a blank row")
    require(lines.tail.size <= 0x10000 - FirstFrameId,
      "BOL1 cycle case manifest has too many deterministic frame identifiers")

    val parent = Option(manifestPath.getParent).getOrElse(
      Paths.get(".").toAbsolutePath.normalize)
    val cases = lines.tail.zipWithIndex.map { case (line, rowIndex) =>
      val values = line.split("\\t", -1).toVector
      require(values.size == ManifestHeader.size,
        s"BOL1 cycle manifest row ${rowIndex + 2} has ${values.size} fields, " +
          s"expected ${ManifestHeader.size}")
      val row = ManifestHeader.zip(values).toMap
      require(row("schema_version") == ManifestSchema,
        s"BOL1 cycle manifest row ${rowIndex + 2} has an unsupported schema")
      Seq("case_id", "split", "dataset_id", "artifact_id", "view_id",
        "error_bound_decimal").foreach(field =>
        requireMarkerSafe(row(field), s"row ${rowIndex + 2} $field"))

      val sampleCount = parseNonnegativeInt(
        row("sample_count"), s"row ${rowIndex + 2} sample_count")
      require(sampleCount > 0,
        "cycle characterization requires a nonempty frame")
      val blockSize = parseNonnegativeInt(
        row("block_size"), s"row ${rowIndex + 2} block_size")
      require(blockSize == BlockSize,
        s"cycle characterization requires block_size=$BlockSize")
      val errorHex = row("error_bound_bits_hex").toLowerCase
      require(errorHex.matches("0x[0-9a-f]{8}"),
        "error_bound_bits_hex must be exactly 0x followed by eight hex digits")
      val errorBits = BigInt(errorHex.drop(2), 16)
      val sourceSha = canonicalSha256(
        row("source_sha256"), s"row ${rowIndex + 2} source_sha256")
      val encodedSha = canonicalSha256(
        row("oracle_encoded_sha256"),
        s"row ${rowIndex + 2} oracle_encoded_sha256")
      val reconstructedSha = canonicalSha256(
        row("oracle_reconstructed_sha256"),
        s"row ${rowIndex + 2} oracle_reconstructed_sha256")
      val sourcePath = resolveFixture(parent, row("source_path"))
      val encodedPath = resolveFixture(parent, row("oracle_encoded_path"))
      val reconstructedPath =
        resolveFixture(parent, row("oracle_reconstructed_path"))
      val sourcePayload = readFixture(sourcePath, sourceSha, "source fixture")
      val encodedPayload = readFixture(encodedPath, encodedSha, "encoded fixture")
      val reconstructedPayload = readFixture(
        reconstructedPath, reconstructedSha, "reconstructed fixture")
      val sourceWords = littleEndianWords(
        sourcePayload, sampleCount, "source fixture")
      val reconstructedWords = littleEndianWords(
        reconstructedPayload, sampleCount, "reconstructed fixture")
      val encodedBytes = encodedPayload.iterator.map(_ & 0xff).toVector
      val parsed = parseBlocks(
        encodedBytes, sampleCount, blockSize, errorBits)
      val rawCount = parseNonnegativeInt(
        row("raw_block_count"), s"row ${rowIndex + 2} raw_block_count")
      val numericCount = parseNonnegativeInt(
        row("numeric_block_count"),
        s"row ${rowIndex + 2} numeric_block_count")
      val mixedCount = parseNonnegativeInt(
        row("mixed_block_count"), s"row ${rowIndex + 2} mixed_block_count")
      require((rawCount, numericCount, mixedCount) ==
        (parsed.rawCount, parsed.numericCount, parsed.mixedCount),
        "oracle block-mode counts disagree with the case manifest")
      require(parsed.lengths.size == (sampleCount + blockSize - 1) / blockSize,
        "oracle block count disagrees with fixed block scheduling")

      CharacterizationCase(
        rowIndex,
        row("case_id"),
        row("split"),
        row("dataset_id"),
        row("artifact_id"),
        row("view_id"),
        sourcePath,
        sourceSha,
        sampleCount,
        row("error_bound_decimal"),
        errorBits,
        errorHex,
        blockSize,
        encodedPath,
        encodedSha,
        reconstructedPath,
        reconstructedSha,
        rawCount,
        numericCount,
        mixedCount,
        sourceWords,
        encodedBytes,
        reconstructedWords,
        parsed.lengths
      )
    }
    require(cases.map(_.caseId).distinct.size == cases.size,
      "BOL1 cycle case_id values must be unique")
    cases
  }

  private def span(cycles: Seq[Long]): Long = {
    require(cycles.nonEmpty, "cycle span requires at least one transfer")
    cycles.last - cycles.head + 1L
  }

  private def maximumGap(cycles: Seq[Long]): Long =
    if (cycles.size < 2) 0L
    else cycles.sliding(2).map(pair => pair(1) - pair(0)).max

  private def outputIdleCycles(cycles: Seq[Long]): Long =
    span(cycles) - cycles.size

  private def pokeForwardConfig(
      dut: Binary32OddLatticeFrameCompressor,
      current: CharacterizationCase
  ): Unit = {
    dut.io.cfg.bits.frame.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frame.frameId.poke(current.frameId.U)
    dut.io.cfg.bits.frame.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.inputItemCount.poke(current.sampleCount.U)
    dut.io.cfg.bits.frame.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.frame.sourceItemCount.poke(current.sampleCount.U)
    dut.io.cfg.bits.frame.elementBits.poke(32.U)
    dut.io.cfg.bits.frame.signedData.poke(false.B)
    dut.io.cfg.bits.frame.flags.poke(0.U)
    dut.io.cfg.bits.blockSize.poke(current.blockSize.U)
    dut.io.cfg.bits.errorBoundBits.poke(current.errorBoundBits.U(32.W))
  }

  private def initializeForward(
      dut: Binary32OddLatticeFrameCompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.samples(0).poke(0.U)
    dut.io.in.bits.nSamples.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.cfg.ready.expect(true.B)
  }

  private def measureForward(
      dut: Binary32OddLatticeFrameCompressor,
      current: CharacterizationCase
  ): ForwardMeasurement = {
    dut.io.cfg.ready.expect(true.B)
    pokeForwardConfig(dut, current)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step() // cfg.fire is characterization cycle zero.
    dut.io.cfg.valid.poke(false.B)

    val inputCycles = ArrayBuffer.empty[Long]
    val outputCycles = ArrayBuffer.empty[Long]
    val observed = ArrayBuffer.empty[Int]
    var sent = 0
    var cycle = 1L
    var inputStalls = 0L
    var resultCycle = -1L
    var result: Option[FrameResultSnapshot] = None
    val timeout = math.max(
      1000000L,
      current.sampleCount.toLong * 20000L +
        current.encodedBytes.size.toLong * 1000L)

    while (resultCycle < 0 && cycle <= timeout) {
      val offer = sent < current.sourceWords.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.samples(0).poke(current.sourceWords(sent).U(32.W))
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sent + 1 == current.sourceWords.size).B)
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (offer && !inputFire) inputStalls += 1
      if (inputFire) inputCycles += cycle

      val outputFire = dut.io.out.valid.peek().litToBoolean
      if (outputFire) {
        require(observed.size < current.encodedBytes.size,
          s"${current.caseId}: forward emitted too many bytes")
        dut.io.out.bits.nBytes.expect(1.U)
        dut.io.out.bits.frameStart.expect((observed.isEmpty).B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size + 1 == current.encodedBytes.size).B)
        val byte = dut.io.out.bits.data.peek().litValue.toInt
        require(byte == current.encodedBytes(observed.size),
          s"${current.caseId}: forward byte ${observed.size} differs from oracle")
        observed += byte
        outputCycles += cycle
      }

      val resultFire = dut.io.result.valid.peek().litToBoolean
      if (resultFire) {
        dut.io.result.bits.frameId.expect(current.frameId.U)
        val resultStatus = dut.io.result.bits.status.peek().litValue
        require(resultStatus == StreamStatus.Success.litValue,
          s"${current.caseId}: forward result status=$resultStatus, expected " +
            s"Success, accepted=$sent, observedBytes=${observed.size}")
        dut.io.result.bits.sourceId.expect(740.U)
        val snapshot = FrameResultSnapshot(
          dut.io.result.bits.inputItems.peek().litValue,
          dut.io.result.bits.outputItems(0).peek().litValue,
          dut.io.result.bits.outputBytes(0).peek().litValue,
          dut.io.result.bits.blockCount.peek().litValue)
        require(snapshot.inputItems == current.sampleCount,
          s"${current.caseId}: forward result inputItems=${snapshot.inputItems}, " +
            s"expected ${current.sampleCount}, accepted=$sent, observedBytes=${observed.size}")
        require(snapshot.outputItems == current.encodedBytes.size,
          s"${current.caseId}: forward result outputItems=${snapshot.outputItems}, " +
            s"expected ${current.encodedBytes.size}")
        require(snapshot.outputBytes == current.encodedBytes.size,
          s"${current.caseId}: forward result outputBytes=${snapshot.outputBytes}, expected ${current.encodedBytes.size}")
        require(snapshot.blockCount == current.blockCount,
          s"${current.caseId}: forward result blockCount=${snapshot.blockCount}, expected ${current.blockCount}")
        result = Some(snapshot)
        resultCycle = cycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      cycle += 1
    }

    dut.io.in.valid.poke(false.B)
    require(resultCycle > 0, s"${current.caseId}: forward timed out")
    require(sent == current.sampleCount,
      s"${current.caseId}: forward did not accept every source sample")
    require(observed.toVector == current.encodedBytes,
      s"${current.caseId}: forward frame differs from oracle")
    require(inputCycles.size == current.sampleCount)
    require(outputCycles.size == current.encodedBytes.size)

    var rearm = 0L
    while (!dut.io.cfg.ready.peek().litToBoolean && rearm < 32L) {
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(false.B)
      dut.clock.step()
      rearm += 1
    }
    require(rearm < 32L && dut.io.cfg.ready.peek().litToBoolean,
      s"${current.caseId}: forward did not rearm")
    val observedPayload = observed.iterator.map(_.toByte).toArray
    ForwardMeasurement(
      inputCycles.toVector,
      outputCycles.toVector,
      resultCycle,
      inputStalls,
      result.get,
      sha256(observedPayload),
      rearm)
  }

  private def pokeInverseConfig(
      dut: Binary32OddLatticeFrameDecompressor,
      current: CharacterizationCase
  ): Unit = {
    dut.io.cfg.bits.contractVersion.poke(ProtocolVersion.current.U)
    dut.io.cfg.bits.frameId.poke(current.frameId.U)
    dut.io.cfg.bits.inputCountKnown.poke(true.B)
    dut.io.cfg.bits.inputItemCount.poke(current.encodedBytes.size.U)
    dut.io.cfg.bits.sourceCountKnown.poke(true.B)
    dut.io.cfg.bits.sourceItemCount.poke(current.sampleCount.U)
    dut.io.cfg.bits.elementBits.poke(32.U)
    dut.io.cfg.bits.signedData.poke(false.B)
    dut.io.cfg.bits.flags.poke(0.U)
  }

  private def initializeInverse(
      dut: Binary32OddLatticeFrameDecompressor
  ): Unit = {
    dut.clock.setTimeout(0)
    dut.io.cfg.valid.poke(false.B)
    dut.io.in.valid.poke(false.B)
    dut.io.in.bits.data.poke(0.U)
    dut.io.in.bits.nBytes.poke(1.U)
    dut.io.in.bits.frameStart.poke(false.B)
    dut.io.in.bits.frameEnd.poke(false.B)
    dut.io.out.ready.poke(true.B)
    dut.io.result.ready.poke(true.B)
    dut.clock.step()
    dut.io.cfg.ready.expect(true.B)
  }

  private def measureInverse(
      dut: Binary32OddLatticeFrameDecompressor,
      current: CharacterizationCase
  ): InverseMeasurement = {
    dut.io.cfg.ready.expect(true.B)
    pokeInverseConfig(dut, current)
    dut.io.cfg.valid.poke(true.B)
    dut.clock.step() // cfg.fire is characterization cycle zero.
    dut.io.cfg.valid.poke(false.B)

    val inputCycles = ArrayBuffer.empty[Long]
    val outputCycles = ArrayBuffer.empty[Long]
    val observed = ArrayBuffer.empty[BigInt]
    var sent = 0
    var cycle = 1L
    var inputStalls = 0L
    var resultCycle = -1L
    var result: Option[FrameResultSnapshot] = None
    val timeout = math.max(
      1000000L,
      current.sampleCount.toLong * 20000L +
        current.encodedBytes.size.toLong * 1000L)

    while (resultCycle < 0 && cycle <= timeout) {
      val offer = sent < current.encodedBytes.size
      dut.io.in.valid.poke(offer.B)
      if (offer) {
        dut.io.in.bits.data.poke(current.encodedBytes(sent).U)
        dut.io.in.bits.nBytes.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke(
          (sent + 1 == current.encodedBytes.size).B)
      }

      val inputFire = offer && dut.io.in.ready.peek().litToBoolean
      if (offer && !inputFire) inputStalls += 1
      if (inputFire) inputCycles += cycle

      val outputFire = dut.io.out.valid.peek().litToBoolean
      if (outputFire) {
        require(observed.size < current.reconstructedWords.size,
          s"${current.caseId}: inverse emitted too many samples")
        dut.io.out.bits.nSamples.expect(1.U)
        dut.io.out.bits.frameStart.expect(observed.isEmpty.B)
        dut.io.out.bits.frameEnd.expect(
          (observed.size + 1 == current.reconstructedWords.size).B)
        val word = dut.io.out.bits.samples(0).peek().litValue
        require(word == current.reconstructedWords(observed.size),
          s"${current.caseId}: inverse sample ${observed.size} differs from oracle")
        observed += word
        outputCycles += cycle
      }

      val resultFire = dut.io.result.valid.peek().litToBoolean
      if (resultFire) {
        dut.io.result.bits.frameId.expect(current.frameId.U)
        val resultStatus = dut.io.result.bits.status.peek().litValue
        require(resultStatus == StreamStatus.Success.litValue,
          s"${current.caseId}: inverse result status=$resultStatus, expected " +
            s"Success, acceptedBytes=$sent, reconstructed=${observed.size}")
        dut.io.result.bits.sourceId.expect(741.U)
        val snapshot = FrameResultSnapshot(
          dut.io.result.bits.inputItems.peek().litValue,
          dut.io.result.bits.outputItems(0).peek().litValue,
          dut.io.result.bits.outputBytes(0).peek().litValue,
          dut.io.result.bits.blockCount.peek().litValue)
        require(snapshot.inputItems == current.encodedBytes.size,
          s"${current.caseId}: inverse result inputItems=${snapshot.inputItems}, " +
            s"expected ${current.encodedBytes.size}")
        require(snapshot.outputItems == current.sampleCount,
          s"${current.caseId}: inverse result outputItems=${snapshot.outputItems}, " +
            s"expected ${current.sampleCount}")
        require(snapshot.outputBytes == 0,
          s"${current.caseId}: inverse result outputBytes=${snapshot.outputBytes}, expected 0")
        require(snapshot.blockCount == current.blockCount,
          s"${current.caseId}: inverse result blockCount=${snapshot.blockCount}, expected ${current.blockCount}")
        result = Some(snapshot)
        resultCycle = cycle
      }

      dut.clock.step()
      if (inputFire) sent += 1
      cycle += 1
    }

    dut.io.in.valid.poke(false.B)
    require(resultCycle > 0, s"${current.caseId}: inverse timed out")
    require(sent == current.encodedBytes.size,
      s"${current.caseId}: inverse did not accept every oracle byte")
    require(observed.toVector == current.reconstructedWords,
      s"${current.caseId}: inverse reconstruction differs from oracle")
    require(inputCycles.size == current.encodedBytes.size)
    require(outputCycles.size == current.sampleCount)

    var rearm = 0L
    while (!dut.io.cfg.ready.peek().litToBoolean && rearm < 32L) {
      dut.io.out.valid.expect(false.B)
      dut.io.result.valid.expect(false.B)
      dut.clock.step()
      rearm += 1
    }
    require(rearm < 32L && dut.io.cfg.ready.peek().litToBoolean,
      s"${current.caseId}: inverse did not rearm")
    InverseMeasurement(
      inputCycles.toVector,
      outputCycles.toVector,
      resultCycle,
      inputStalls,
      result.get,
      sha256(wordsToLittleEndian(observed.toVector)),
      rearm)
  }

  private def marker(
      current: CharacterizationCase,
      forward: ForwardMeasurement,
      inverse: InverseMeasurement
  ): String = {
    val forwardFirstPayload = forward.outputCycles(HeaderBytes)
    val forwardFirstBlockLastInput =
      forward.inputCycles(math.min(current.blockSize, current.sampleCount) - 1)
    val inverseFirstPayloadInput = inverse.inputCycles(HeaderBytes)
    val firstBlockLastByteIndex =
      HeaderBytes + current.blockLengths.head - 1
    val inverseFirstBlockLastInput =
      inverse.inputCycles(firstBlockLastByteIndex)

    val fields: Vector[(String, Any)] = Vector(
      "case_id" -> current.caseId,
      "frame_id" -> current.frameId,
      "split" -> current.split,
      "dataset_id" -> current.datasetId,
      "artifact_id" -> current.artifactId,
      "view_id" -> current.viewId,
      "error_bound_decimal" -> current.errorBoundDecimal,
      "error_bound_bits_hex" -> current.errorBoundBitsHex,
      "block_size" -> current.blockSize,
      "sample_count" -> current.sampleCount,
      "source_bytes" -> (4L * current.sampleCount),
      "compressed_bytes" -> current.encodedBytes.size,
      "block_count" -> current.blockCount,
      "raw_block_count" -> current.rawBlockCount,
      "numeric_block_count" -> current.numericBlockCount,
      "mixed_block_count" -> current.mixedBlockCount,
      "source_sha256" -> current.sourceSha256,
      "oracle_encoded_sha256" -> current.encodedSha256,
      "observed_encoded_sha256" -> forward.observedSha256,
      "oracle_reconstructed_sha256" -> current.reconstructedSha256,
      "observed_reconstructed_sha256" -> inverse.observedSha256,

      "compressor_config_to_first_input_cycles" -> forward.inputCycles.head,
      "compressor_config_to_last_input_cycles" -> forward.inputCycles.last,
      "compressor_config_to_first_output_cycles" -> forward.outputCycles.head,
      "compressor_config_to_last_header_output_cycles" ->
        forward.outputCycles(HeaderBytes - 1),
      "compressor_config_to_first_payload_output_cycles" -> forwardFirstPayload,
      "compressor_config_to_last_output_cycles" -> forward.outputCycles.last,
      "compressor_config_to_result_cycles" -> forward.resultCycle,
      "compressor_input_span_cycles" -> span(forward.inputCycles),
      "compressor_output_span_cycles" -> span(forward.outputCycles),
      "compressor_header_output_span_cycles" ->
        span(forward.outputCycles.take(HeaderBytes)),
      "compressor_payload_output_span_cycles" ->
        span(forward.outputCycles.drop(HeaderBytes)),
      "compressor_input_stall_cycles" -> forward.inputStallCycles,
      "compressor_output_idle_cycles" -> outputIdleCycles(forward.outputCycles),
      "compressor_payload_output_idle_cycles" ->
        outputIdleCycles(forward.outputCycles.drop(HeaderBytes)),
      "compressor_max_input_interfire_gap_cycles" ->
        maximumGap(forward.inputCycles),
      "compressor_max_output_interfire_gap_cycles" ->
        maximumGap(forward.outputCycles),
      "compressor_max_payload_output_interfire_gap_cycles" ->
        maximumGap(forward.outputCycles.drop(HeaderBytes)),
      "compressor_header_to_payload_output_gap_cycles" ->
        (forwardFirstPayload - forward.outputCycles(HeaderBytes - 1)),
      "compressor_first_block_last_input_to_first_payload_cycles" ->
        (forwardFirstPayload - forwardFirstBlockLastInput),
      "compressor_last_input_to_last_output_cycles" ->
        (forward.outputCycles.last - forward.inputCycles.last),
      "compressor_last_output_to_result_cycles" ->
        (forward.resultCycle - forward.outputCycles.last),
      "compressor_rearm_wait_cycles" -> forward.rearmWaitCycles,
      "compressor_result_input_items" -> forward.result.inputItems,
      "compressor_result_output_items" -> forward.result.outputItems,
      "compressor_result_output_bytes" -> forward.result.outputBytes,
      "compressor_result_block_count" -> forward.result.blockCount,

      "inverse_config_to_first_input_cycles" -> inverse.inputCycles.head,
      "inverse_config_to_last_input_cycles" -> inverse.inputCycles.last,
      "inverse_config_to_last_header_input_cycles" ->
        inverse.inputCycles(HeaderBytes - 1),
      "inverse_config_to_first_payload_input_cycles" -> inverseFirstPayloadInput,
      "inverse_config_to_first_output_cycles" -> inverse.outputCycles.head,
      "inverse_config_to_last_output_cycles" -> inverse.outputCycles.last,
      "inverse_config_to_result_cycles" -> inverse.resultCycle,
      "inverse_input_span_cycles" -> span(inverse.inputCycles),
      "inverse_output_span_cycles" -> span(inverse.outputCycles),
      "inverse_header_input_span_cycles" ->
        span(inverse.inputCycles.take(HeaderBytes)),
      "inverse_payload_input_span_cycles" ->
        span(inverse.inputCycles.drop(HeaderBytes)),
      "inverse_input_stall_cycles" -> inverse.inputStallCycles,
      "inverse_output_idle_cycles" -> outputIdleCycles(inverse.outputCycles),
      "inverse_max_input_interfire_gap_cycles" ->
        maximumGap(inverse.inputCycles),
      "inverse_max_output_interfire_gap_cycles" ->
        maximumGap(inverse.outputCycles),
      "inverse_header_to_payload_input_gap_cycles" ->
        (inverseFirstPayloadInput - inverse.inputCycles(HeaderBytes - 1)),
      "inverse_first_block_last_input_to_first_output_cycles" ->
        (inverse.outputCycles.head - inverseFirstBlockLastInput),
      "inverse_last_input_to_last_output_cycles" ->
        (inverse.outputCycles.last - inverse.inputCycles.last),
      "inverse_last_output_to_result_cycles" ->
        (inverse.resultCycle - inverse.outputCycles.last),
      "inverse_rearm_wait_cycles" -> inverse.rearmWaitCycles,
      "inverse_result_input_items" -> inverse.result.inputItems,
      "inverse_result_output_items" -> inverse.result.outputItems,
      "inverse_result_output_bytes" -> inverse.result.outputBytes,
      "inverse_result_block_count" -> inverse.result.blockCount
    )
    "BOL1_FRAME_CYCLE_RESULT|" +
      fields.map { case (key, value) => s"$key=$value" }.mkString("|")
  }

  it should "measure oracle-locked complete forward and inverse frames" in {
    assume(
      sys.env.get(RunEnvironment).contains("1"),
      s"run through the BOL1 cycle characterization runner with $RunEnvironment=1")
    val cases = loadCases()
    val forward = ArrayBuffer.empty[ForwardMeasurement]
    test(new Binary32OddLatticeFrameCompressor(maxBlockSize = BlockSize))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        initializeForward(dut)
        cases.foreach(current => forward += measureForward(dut, current))
      }

    val inverse = ArrayBuffer.empty[InverseMeasurement]
    test(new Binary32OddLatticeFrameDecompressor(maxBlockSize = BlockSize))
      .withAnnotations(Seq(
        VerilatorBackendAnnotation,
        VerilatorFlags(Seq("--output-split", "0")))) { dut =>
        initializeInverse(dut)
        cases.foreach(current => inverse += measureInverse(dut, current))
      }

    require(forward.size == cases.size && inverse.size == cases.size)
    cases.indices.foreach { index =>
      val current = cases(index)
      require(forward(index).observedSha256 == current.encodedSha256,
        s"${current.caseId}: captured forward hash differs from oracle")
      require(inverse(index).observedSha256 == current.reconstructedSha256,
        s"${current.caseId}: captured inverse hash differs from oracle")
      println(marker(current, forward(index), inverse(index)))
    }
  }
}
