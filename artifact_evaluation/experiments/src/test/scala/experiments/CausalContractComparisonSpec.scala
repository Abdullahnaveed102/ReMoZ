/*
 * ReMoZ | experiments | CausalContractComparisonSpec
 *
 * - Observe wrong sample grouping in a physically legal production byte connection.
 * - Observe wrong floating classification when equal-width representations are confused.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import chiseltest._
import modularhwcomp.adapters._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.manifest._
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.protocol.{ByteBeat, SampleBeat, CodeBeat}
import org.scalatest.flatspec.AnyFlatSpec

import scala.collection.mutable.ArrayBuffer

/**
  * Controlled causal comparison, not a bug census or whole-codec benchmark.
  * Plain and checked variants have the same physical child IO. Each witness
  * changes only declared meaning. Endpoint probes intentionally model ports,
  * not complete implementations of SPERR/Zstd or the transport modules.
  * Separate runtime experiments below use actual production datapaths.
  */
object CausalContractComparison {
  final case class Case(
      id: String, dimension: String, source: PortContract,
      badSink: PortContract, origin: String, expectedReason: String)

  private def input(format: ScalarFormat): PortContract =
    ScalarFormatTransportContracts.serializer(format).inputs.find(_.name == "in").get
  private def bytes(format: ScalarFormat): PortContract =
    ScalarFormatTransportContracts.serializer(format).outputs.find(_.name == "out").get
  private def output(port: PortContract): PortContract =
    port.copy(name = "out", direction = PortDirection.Output)
  private def sink(port: PortContract): PortContract =
    port.copy(name = "in", direction = PortDirection.Input)
  private val rawBytes = bytes(ScalarFormat.UInt(16))
  private val half = FloatingStoredPatternClassifierContracts.classifier(
    ScalarFormat.binary16).inputs.head
  private val brain = FloatingStoredPatternClassifierContracts.classifier(
    ScalarFormat.BFloat16).inputs.head

  val cases: Vector[Case] = Vector(
    Case("signedness", "numeric-representation", output(input(ScalarFormat.UInt(32))),
      input(ScalarFormat.SInt(32)), "ScalarFormatTransportContracts", "numeric representation"),
    Case("floating-layout", "numeric-representation", output(half), brain,
      "FloatingStoredPatternClassifierContracts", "numeric representation"),
    Case("fixed-point-scale", "numeric-representation",
      output(input(ScalarFormat.Fixed(16, 8, signed = true))),
      input(ScalarFormat.Fixed(16, 4, signed = true)),
      "ScalarFormatTransportContracts", "numeric representation"),
    Case("serialized-scalar-width", "encoded-grammar", bytes(ScalarFormat.UInt(16)),
      ScalarFormatTransportContracts.parser(ScalarFormat.UInt(32)).inputs.head,
      "ScalarFormatTransportContracts", "encoded format mismatch"),
    Case("encoded-format", "encoded-grammar",
      SperrFp32StreamFramingContracts.assembler.outputs.find(_.name == "out").get,
      ZstdCompressedBackendContracts.decoder.inputs.find(_.name == "in").get,
      "SperrFp32StreamFramingContracts/ZstdCompressedBackendContracts", "encoded format mismatch"),
    Case("frame-block-boundary", "framing", rawBytes,
      sink(rawBytes).copy(semantics = rawBytes.semantics.copy(boundary = BoundarySemantics.Block)),
      "ScalarFormatTransportContracts plus controlled boundary mutation", "boundary, or ordering"),
    Case("stream-order", "ordering", rawBytes,
      sink(rawBytes).copy(semantics = rawBytes.semantics.copy(ordering = OrderingSemantics.Unordered)),
      "ScalarFormatTransportContracts plus controlled ordering mutation", "boundary, or ordering"),
    Case("payload-role", "ownership-role", rawBytes,
      sink(rawBytes).copy(semantics = rawBytes.semantics.copy(role = PortRole.Metadata)),
      "ScalarFormatTransportContracts plus controlled ownership-role mutation", "port role mismatch"))

  def data(payload: PayloadType): Data = payload match {
    case PayloadType.Bytes(lanes, _) => new ByteBeat(lanes)
    case PayloadType.Scalar(format, lanes, ScalarEnvelope.FramedSampleBeat) =>
      new SampleBeat(lanes, format.storageBits)
    case PayloadType.Scalar(format, 1, ScalarEnvelope.BareDecoupled) => UInt(format.storageBits.W)
    case other => throw new IllegalArgumentException(s"unsupported test envelope $other")
  }

  // Keep both ends as actual named child IO, so the native condition exercises
  // ownership, direction, registered layout and semantic compatibility together.
  def relayContract(id: String, port: PortContract): ModuleContract = {
    val base = ScalarFormatTransportContracts.serializer(ScalarFormat.UInt(16))
    base.copy(identity = ModuleIdentity.requireValid(s"modularhwcomp.experiment.$id"),
      displayName = s"Controlled endpoint witness $id", inverse = None,
      elaborationParameters = Vector.empty,
      ports = Vector(port.copy(name = "in", direction = PortDirection.Input),
        port.copy(name = "out", direction = PortDirection.Output)))
  }
  class Relay(val selected: PortContract, id: String) extends Module with ContractBoundModule {
    override val nativeModuleContract = relayContract(id, selected)
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(data(selected.payload)))
      val out = Decoupled(data(selected.payload))
    })
    io.out <> io.in
  }

  class ConnectionProbe(witness: Case, checked: Boolean, validControl: Boolean) extends Module {
    private val target = if (validControl) sink(witness.source) else witness.badSink
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(data(witness.source.payload)))
      val out = Decoupled(data(target.payload))
    })
    val producer = Module(new Relay(witness.source, "causal-source"))
    val consumer = Module(new Relay(target, "causal-sink"))
    producer.io.in <> io.in
    io.out <> consumer.io.out
    require(producer.io.out.bits.getWidth == consumer.io.in.bits.getWidth,
      "causal witness must preserve actual payload width")
    if (checked) {
      def entry(key: String, module: Relay): ModuleInstanceEntry = ModuleInstanceEntry(
        ModuleInstanceIdentity.requireForContract(key, module.nativeModuleContract),
        module.nativeModuleContract)
      val p = entry("producer", producer)
      val c = entry("consumer", consumer)
      val ledger = new ContractCheckedConnectionLedger(
        ModuleIdentity.requireValid("modularhwcomp.experiment.causal-comparison"), Vector(p, c))
      ledger.connect(ledger.bindOutput(producer, producer.io.out, p, "out"),
        ledger.bindInput(consumer, consumer.io.in, c, "in"))
      ledger.externallyExposed(p, PortDirection.Input, "in", "controlled experiment input")
      ledger.externallyExposed(c, PortDirection.Output, "out", "controlled experiment output")
      val result = ledger.seal()
      require(result.graph.edgeCount == 1 && result.physicallyShapeVerifiedEndpointCount == 2)
    } else {
      consumer.io.in <> producer.io.out
    }
  }

  /** Actual production serializer/parser: the byte bus conceals sample width. */
  class ScalarTransportProbe(val destinationBits: Int, corruptPayload: Boolean = false) extends Module {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new SampleBeat(1, 16)))
      val out = Decoupled(new SampleBeat(1, destinationBits))
      val error = Output(Bool())
    })
    val serializer = Module(new ScalarFormatLittleEndianSerializer(ScalarFormat.UInt(16)))
    val parser = Module(new ScalarFormatLittleEndianParser(ScalarFormat.UInt(destinationBits)))
    serializer.io.in <> io.in
    parser.io.in <> serializer.io.out
    if (corruptPayload) {
      // An undeclared data-path fault is intentionally beyond elaboration-time
      // checks: metadata cannot prove that hardware honors its own declaration.
      parser.io.in.bits.data := serializer.io.out.bits.data ^ 1.U
    }
    io.out <> parser.io.out
    io.error := serializer.io.error.valid || parser.io.error.valid
  }

  /** Incorrectly interpret UInt32 sample bits as a signed integer operand. */
  class UnsignedToSignedProbe extends Module {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new SampleBeat(1, 32)))
      val out = Decoupled(UInt(32.W))
    })
    val converter = Module(new SignedInt32ToBinary32Rne)
    converter.io.in.valid := io.in.valid
    converter.io.in.bits.valueBits := io.in.bits.samples(0)
    io.in.ready := converter.io.in.ready
    io.out.valid := converter.io.out.valid
    io.out.bits := converter.io.out.bits.storedBits
    converter.io.out.ready := io.out.ready
  }

  class ExplicitEnvelopeRoundTrip extends Module {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new CodeBeat(1, 16)))
      val out = Decoupled(new CodeBeat(1, 16))
      val error = Output(Bool())
    })
    val toSample = Module(new FramedCodeToSampleAdapter(16))
    val toCode = Module(new FramedSampleToCodeAdapter(16))
    toSample.io.in <> io.in
    toCode.io.in <> toSample.io.out
    io.out <> toCode.io.out
    io.error := toSample.io.error.valid || toCode.io.error.valid
  }
}

class CausalContractComparisonSpec extends AnyFlatSpec with ChiselScalatestTester {
  import CausalContractComparison._
  behavior of "causal plain-wire versus native-contract comparison"

  private def emit(label: String)(module: => RawModule): String =
    (new ChiselStage).emitChirrtl(module, Array("--target-dir", s"test_run_dir/causal_contract_elaboration/$label"))
  private def messages(error: Throwable): String =
    Iterator.iterate(error)(_.getCause).takeWhile(_ != null).map(e => Option(e.getMessage).getOrElse("")).mkString("; ")

  cases.foreach { witness =>
    it should s"accept plain wiring but reject the equal-shape ${witness.id} mistake" in {
      assert(emit(s"${witness.id}-plain")(new ConnectionProbe(witness, checked = false, validControl = false)).contains("circuit"))
      val failure = intercept[Exception] {
        emit(s"${witness.id}-native-rejected")(new ConnectionProbe(witness, checked = true, validControl = false))
      }
      val reason = messages(failure)
      assert(reason.contains(witness.expectedReason), s"${witness.id}: $reason")
      assert(!reason.contains("payload shape mismatch"), "not a causal semantic rejection")
      assert(emit(s"${witness.id}-native-control")(new ConnectionProbe(witness, checked = true, validControl = true)).contains("circuit"))
      println(s"CAUSAL_CONTRACT|case=${witness.id}|dimension=${witness.dimension}|plain=accepted|native=rejected|control=accepted|reason=${witness.expectedReason}|origin=${witness.origin}")
    }
  }

  private def transport(destinationBits: Int, corrupt: Boolean = false): Vector[BigInt] = {
    val observed = ArrayBuffer.empty[BigInt]
    test(new ScalarTransportProbe(destinationBits, corrupt)) { dut =>
      val values = Vector(BigInt(0x1122), BigInt(0x3344))
      var sent = 0
      dut.io.in.valid.poke(false.B)
      dut.io.out.ready.poke(false.B)
      for (cycle <- 0 until 100) {
        dut.io.in.valid.poke((sent < values.size).B)
        dut.io.in.bits.samples(0).poke(values(math.min(sent, values.size - 1)).U)
        dut.io.in.bits.nSamples.poke(1.U)
        dut.io.in.bits.frameStart.poke((sent == 0).B)
        dut.io.in.bits.frameEnd.poke((sent == values.size - 1).B)
        dut.io.out.ready.poke((cycle % 4 != 1).B)
        if (dut.io.in.valid.peek().litToBoolean && dut.io.in.ready.peek().litToBoolean) sent += 1
        if (dut.io.out.valid.peek().litToBoolean && dut.io.out.ready.peek().litToBoolean)
          observed += dut.io.out.bits.samples(0).peek().litValue
        dut.io.error.expect(false.B)
        dut.clock.step()
      }
      assert(sent == values.size)
    }
    observed.toVector
  }

  it should "observe wrong sample grouping in a physically legal production byte connection" in {
    val correct = transport(16)
    val wrong = transport(32)
    assert(correct == Vector(BigInt(0x1122), BigInt(0x3344)))
    assert(wrong == Vector(BigInt("33441122", 16)))
    println("CAUSAL_RUNTIME|case=serialized-scalar-width|result=wrong-reconstruction|expected=1122,3344|observed=33441122|datapath=production-serializer-parser|native_scope=rejects-declared-format-mismatch")
  }

  it should "observe wrong floating classification when equal-width representations are confused" in {
    for ((format, isInfinity) <- Vector(ScalarFormat.binary16 -> true, ScalarFormat.BFloat16 -> false)) {
      test(new FloatingStoredPatternClassifier(format)) { dut =>
        dut.io.in.valid.poke(true.B)
        dut.io.in.bits.poke(0x7c00.U)
        dut.io.out.ready.poke(true.B)
        dut.io.out.valid.expect(true.B)
        dut.io.out.bits.isInfinity.expect(isInfinity.B)
        dut.io.out.bits.isNormal.expect((!isInfinity).B)
        dut.clock.step()
      }
    }
    // Independent bit-field fact: 0x7c00 has all five binary16 exponent bits
    // set and a zero fraction; bfloat16's eight-bit exponent is only 248.
    println("CAUSAL_RUNTIME|case=floating-layout|result=wrong-classification|expected=infinity|observed=normal|datapath=production-floating-classifier|native_scope=rejects-declared-format-mismatch")
  }

  it should "observe wrong reconstructed numeric value when unsigned samples enter signed conversion" in {
    test(new UnsignedToSignedProbe) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.samples(0).poke(BigInt("ffffffff", 16).U)
      dut.io.in.bits.nSamples.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.ready.poke(true.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.expect(BigInt("bf800000", 16).U) // -1.0, not unsigned 4294967295 rounded to 2^32.
      assert(java.lang.Float.floatToRawIntBits(4294967295.0f) == 0x4f800000)
      dut.clock.step()
    }
    println("CAUSAL_RUNTIME|case=signedness|result=wrong-numeric-reconstruction|expected=4f800000|observed=bf800000|datapath=production-signed32-to-binary32|native_scope=rejects-declared-format-mismatch")
  }

  it should "preserve data through explicit production envelope adapters under stalls" in {
    val format = ScalarFormat.UInt(16)
    val a = FramedCodeSampleAdapterContracts.codeToSample(format)
    val b = FramedCodeSampleAdapterContracts.sampleToCode(format)
    assert(TypeCompatibility.ports(a.outputs.head, b.inputs.head) == TypeCompatibility.Direct)
    test(new ExplicitEnvelopeRoundTrip) { dut =>
      dut.io.in.valid.poke(true.B)
      dut.io.in.bits.codes(0).poke(0xbeef.U)
      dut.io.in.bits.nCodes.poke(1.U)
      dut.io.in.bits.frameStart.poke(true.B)
      dut.io.in.bits.frameEnd.poke(true.B)
      dut.io.out.ready.poke(false.B)
      dut.io.in.ready.expect(true.B)
      dut.clock.step()
      dut.io.in.valid.poke(false.B)
      dut.clock.step(4)
      dut.io.out.valid.expect(true.B)
      dut.io.out.bits.codes(0).expect(0xbeef.U)
      dut.io.out.bits.frameStart.expect(true.B)
      dut.io.out.bits.frameEnd.expect(true.B)
      dut.io.error.expect(false.B)
      dut.io.out.ready.poke(true.B)
      dut.clock.step()
      dut.io.out.valid.expect(false.B)
    }
    println("CAUSAL_CONTROL|case=explicit-envelope-adapters|result=pass|meaning=production-code-to-sample-to-code-preserves-word-and-frame")
  }

  it should "retain undeclared payload corruption as a runtime error outside static contract checking" in {
    val contract = ScalarFormatTransportContracts.serializer(ScalarFormat.UInt(16))
    val parser = ScalarFormatTransportContracts.parser(ScalarFormat.UInt(16))
    assert(TypeCompatibility.ports(contract.outputs.head, parser.inputs.head) == TypeCompatibility.Direct)
    val corrupted = transport(16, corrupt = true)
    assert(corrupted == Vector(BigInt(0x1023), BigInt(0x3245)))
    println("CAUSAL_LIMIT|case=undeclared-payload-corruption|native=accepted|runtime=oracle-detected|expected=1122,3344|observed=1023,3245|meaning=static-contracts-do-not-prove-datapath-correctness")
  }
}
