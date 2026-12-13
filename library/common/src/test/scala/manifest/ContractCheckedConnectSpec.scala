/*
 * ReMoZ | manifest | ContractCheckedConnectSpec
 *
 * - Wire and record one compatible physical edge with complete accounting.
 * - Reject a semantically incompatible wire before RTL emission.
 */

package modularhwcomp.manifest.registry

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.PrefetchedAddressedByteStore
import modularhwcomp.manifest.{ScalarFormatTransportContracts, StorageContracts}
import modularhwcomp.manifest.schema.{ModuleContract, ModuleIdentity, PortDirection}
import modularhwcomp.protocol.{ByteBeat, CodeBeat}
import org.scalatest.flatspec.AnyFlatSpec

/** Negative and positive elaboration tests for physical contract enforcement. */
class ContractCheckedConnectSpec extends AnyFlatSpec {
  private var capturedEvidence: Option[CheckedPhysicalConnectionGraph] = None

  private val graphIdentity = ModuleIdentity.requireValid(
    "modularhwcomp.test.checked-physical-byte-path")

  private def entry(
      key: String,
      contract: modularhwcomp.manifest.schema.ModuleContract
  ): ModuleInstanceEntry = ModuleInstanceEntry(
    ModuleInstanceIdentity.requireForContract(key, contract), contract)

  private class ByteRelay(
      override val nativeModuleContract: ModuleContract
  ) extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ByteBeat(1)))
      val out = Decoupled(new ByteBeat(1))
    })
    io.out <> io.in
  }

  private class WideByteRelay(
      override val nativeModuleContract: ModuleContract
  ) extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ByteBeat(2)))
      val out = Decoupled(new ByteBeat(2))
    })
    io.out <> io.in
  }

  /** Same flattened width as ByteBeat(1), but the wrong canonical envelope. */
  private class WrongEnvelopeRelay(
      override val nativeModuleContract: ModuleContract
  ) extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new CodeBeat(1, 8)))
      val out = Decoupled(new CodeBeat(1, 8))
    })
    io.out <> io.in
  }

  private class DualOutputByteRelay(
      override val nativeModuleContract: ModuleContract
  ) extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ByteBeat(1)))
      val out = Decoupled(new ByteBeat(1))
      val alternate = Decoupled(new ByteBeat(1))
    })
    io.out <> io.in
    io.alternate.valid := false.B
    io.alternate.bits := 0.U.asTypeOf(io.alternate.bits)
  }

  private class NestedDualOutputByteRelay(
      override val nativeModuleContract: ModuleContract
  ) extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val primary = new Bundle {
        val out = Decoupled(new ByteBeat(1))
      }
      val alternate = new Bundle {
        val out = Decoupled(new ByteBeat(1))
      }
    })
    io.primary.out.valid := false.B
    io.primary.out.bits := 0.U.asTypeOf(io.primary.out.bits)
    io.alternate.out.valid := false.B
    io.alternate.out.bits := 0.U.asTypeOf(io.alternate.out.bits)
  }

  private class CompatibleHarness extends Module {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ByteBeat(1)))
      val out = Decoupled(new ByteBeat(1))
    })

    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val sink = Module(new ByteRelay(sinkEntry.contract))
    source.io.in <> io.in
    io.out <> sink.io.out

    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
    ledger.externallyExposed(
      sourceEntry, PortDirection.Input, "in", "test harness input")
    ledger.inapplicable(
      sourceEntry, PortDirection.Output, "error", "serializer behavior is not modeled")
    ledger.externallyExposed(
      sinkEntry, PortDirection.Output, "out", "test harness output")
    ledger.inapplicable(
      sinkEntry, PortDirection.Output, "error", "parser behavior is not modeled")
    val checkedPhysicalGraph: CheckedPhysicalConnectionGraph = ledger.seal()
    capturedEvidence = Some(checkedPhysicalGraph)
  }

  private class IncompatibleHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary32))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val sink = Module(new ByteRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
  }

  private class IncompleteHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val sink = Module(new ByteRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
    // Deliberately omit both modules' boundary and status endpoints.
    ledger.seal()
  }

  private class WrongOwnerHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val other = Module(new ByteRelay(sourceEntry.contract))
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    ledger.bindOutput(source, other.io.out, sourceEntry, "out")
  }

  private class WrongDirectionHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    ledger.bindOutput(source, source.io.in, sourceEntry, "out")
  }

  private class WrongParameterHarness extends Module {
    val io = IO(new Bundle {})
    private val registered = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val wrongFormat = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary32))
    private val source = Module(new ByteRelay(registered.contract))
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(registered))
    ledger.bindOutput(source, source.io.out, wrongFormat, "out")
  }

  private class DuplicatePhysicalBindingHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    ledger.bindOutput(source, source.io.out, sourceEntry, "out")
    ledger.bindOutput(source, source.io.out, sourceEntry, "out")
  }

  private class CrossLedgerBindingHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val sink = Module(new ByteRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val sourceLedger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    private val sinkLedger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    sourceLedger.connect(
      sourceLedger.bindOutput(source, source.io.out, sourceEntry, "out"),
      sinkLedger.bindInput(sink, sink.io.in, sinkEntry, "in"))
  }

  private class WrongPhysicalWidthHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new ByteRelay(sourceEntry.contract))
    private val sink = Module(new WideByteRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
  }

  /** Both physical endpoints agree with each other but not with their contract. */
  private class IdenticallyWrongByteWidthHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new WideByteRelay(sourceEntry.contract))
    private val sink = Module(new WideByteRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
  }

  /** Both endpoints have ByteBeat(1)'s width but use CodeBeat's field layout. */
  private class EqualWidthWrongEnvelopeHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val sinkEntry = entry(
      "sink.parser",
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16))
    private val source = Module(new WrongEnvelopeRelay(sourceEntry.contract))
    private val sink = Module(new WrongEnvelopeRelay(sinkEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    sink.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry, sinkEntry))
    ledger.connect(
      ledger.bindOutput(source, source.io.out, sourceEntry, "out"),
      ledger.bindInput(sink, sink.io.in, sinkEntry, "in"))
  }

  private class WrongSameOwnerPortNameHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val source = Module(new DualOutputByteRelay(sourceEntry.contract))
    source.io.in.valid := false.B
    source.io.in.bits := 0.U.asTypeOf(source.io.in.bits)
    source.io.out.ready := false.B
    source.io.alternate.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    ledger.bindOutput(source, source.io.alternate, sourceEntry, "out")
  }

  private class WrongNativeContractHarness extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val parserContract =
      ScalarFormatTransportContracts.parser(ScalarFormat.binary16)
    private val source = Module(new ByteRelay(parserContract))
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    ledger.bindOutput(source, source.io.out, sourceEntry, "out")
  }

  private class NestedPhysicalPathHarness(useWrongBranch: Boolean) extends Module {
    val io = IO(new Bundle {})
    private val sourceEntry = entry(
      "source.serializer",
      ScalarFormatTransportContracts.serializer(ScalarFormat.binary16))
    private val source = Module(new NestedDualOutputByteRelay(sourceEntry.contract))
    source.io.primary.out.ready := false.B
    source.io.alternate.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(sourceEntry))
    private val selected =
      if (useWrongBranch) source.io.alternate.out else source.io.primary.out
    ledger.bindOutputAt(
      source, selected, sourceEntry, "out", "primary.out")
  }

  private class ScalarFieldGroupHarness(
      wrongPath: Boolean = false,
      wrongDirection: Boolean = false,
      wrongOwner: Boolean = false,
      duplicateField: Boolean = false,
      omitField: Boolean = false
  ) extends Module {
    val io = IO(new Bundle {})
    private val contract = StorageContracts.prefetchedAddressedByteStore(
      depth = 64, useBlockRam = true, enableSequentialPrefetch = true)
    private val storeEntry = entry("payload-store", contract)
    private val store = Module(new PrefetchedAddressedByteStore(
      depth = 64, useBlockRam = true, enableSequentialPrefetch = true))
    private val other = Module(new PrefetchedAddressedByteStore(
      depth = 64, useBlockRam = true, enableSequentialPrefetch = true))
    for (candidate <- Vector(store, other)) {
      candidate.io.writeEnable := false.B
      candidate.io.writeAddress := 0.U
      candidate.io.writeData := 0.U
      candidate.io.lookupValid := false.B
      candidate.io.lookupAddress := 0.U
      candidate.io.consume := false.B
    }
    private val ledger = new ContractCheckedConnectionLedger(
      graphIdentity, Vector(storeEntry))
    private val writeFields: Vector[(Data, String)] =
      if (wrongDirection) Vector(
        store.io.dataValid -> "writeEnable",
        store.io.writeAddress -> "writeAddress",
        store.io.writeData -> "writeData")
      else if (wrongOwner) Vector(
        other.io.writeEnable -> "writeEnable",
        store.io.writeAddress -> "writeAddress",
        store.io.writeData -> "writeData")
      else if (duplicateField) Vector(
        store.io.writeEnable -> "writeEnable",
        store.io.writeEnable -> "writeAddress",
        store.io.writeData -> "writeData")
      else if (omitField) Vector(
        store.io.writeEnable -> "writeEnable",
        store.io.writeAddress -> "writeAddress")
      else Vector(
        store.io.writeEnable -> "writeEnable",
        store.io.writeAddress -> "writeAddress",
        store.io.writeData -> (if (wrongPath) "lookupAddress" else "writeData"))
    ledger.bindParentOwnedFields(
      store, storeEntry, PortDirection.Input, "write", writeFields,
      "test parent owns writes")
    ledger.bindParentOwnedFields(
      store, storeEntry, PortDirection.Input, "lookup", Vector(
        store.io.lookupValid -> "lookupValid",
        store.io.lookupAddress -> "lookupAddress",
        store.io.consume -> "consume"),
      "test parent owns lookup")
    ledger.bindParentOwnedFields(
      store, storeEntry, PortDirection.Output, "data", Vector(
        store.io.dataValid -> "dataValid",
        store.io.data -> "data"),
      "test parent owns response")
    val evidence = ledger.seal()
    capturedEvidence = Some(evidence)
  }

  behavior of "ContractCheckedConnectionLedger"

  it should "wire and record one compatible physical edge with complete accounting" in {
    capturedEvidence = None
    val chirrtl = (new ChiselStage).emitChirrtl(new CompatibleHarness)
    val evidence = capturedEvidence.getOrElse(
      fail("compatible harness did not publish its checked graph evidence"))
    assert(chirrtl.contains("module CompatibleHarness"))
    assert(evidence.graph.edgeCount == 1)
    assert(evidence.endpointCount == 6)
    assert(evidence.directEndpointCount == 2)
    assert(evidence.externallyExposedEndpointCount == 2)
    assert(evidence.inapplicableEndpointCount == 2)
    assert(evidence.physicallyShapeVerifiedEndpointCount == 2)
    assert(evidence.physicalShapeUnavailableEndpointCount == 0)
  }

  it should "reject a semantically incompatible wire before RTL emission" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new IncompatibleHarness)
    }
    assert(error.getMessage.contains("incompatible"))
    assert(error.getMessage.contains("encoded format mismatch"))
  }

  it should "reject an incomplete endpoint ledger before RTL emission" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new IncompleteHarness)
    }
    assert(error.getMessage.contains("unaccounted physical contract endpoints"))
    assert(error.getMessage.contains("source.serializer.in"))
    assert(error.getMessage.contains("sink.parser.out"))
  }

  it should "reject a port owned by a different physical module" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongOwnerHarness)
    }
    assert(error.getMessage.contains("does not belong to the claimed module instance"))
  }

  it should "reject a physical input bound as a producer output" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongDirectionHarness)
    }
    assert(error.getMessage.contains("physical direction mismatch"))
  }

  it should "reject contract parameters outside the registered instance" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongParameterHarness)
    }
    assert(error.getMessage.contains("does not belong"))
  }

  it should "reject binding one physical port to two endpoints" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new DuplicatePhysicalBindingHarness)
    }
    assert(error.getMessage.contains("already bound"))
  }

  it should "reject endpoints bound by different graph ledgers" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new CrossLedgerBindingHarness)
    }
    assert(error.getMessage.contains("different connection ledger"))
  }

  it should "reject a canonical byte envelope with the wrong physical width" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongPhysicalWidthHarness)
    }
    assert(error.getMessage.contains("physical payload shape mismatch"))
    assert(error.getMessage.contains("ByteBeat(1)"))
    assert(error.getMessage.contains("ByteBeat(width="))
  }

  it should "reject two identically misdeclared canonical byte endpoints" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new IdenticallyWrongByteWidthHarness)
    }
    assert(error.getMessage.contains("physical payload shape mismatch"))
    assert(error.getMessage.contains("source.serializer.out"))
    assert(error.getMessage.contains("ByteBeat(1)"))
  }

  it should "reject an equal-width endpoint with the wrong canonical envelope" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new EqualWidthWrongEnvelopeHarness)
    }
    assert(error.getMessage.contains("physical payload shape mismatch"))
    assert(error.getMessage.contains("source.serializer.out"))
    assert(error.getMessage.contains("CodeBeat"))
  }

  it should "reject a same-owner same-width port with the wrong physical name" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongSameOwnerPortNameHarness)
    }
    assert(error.getMessage.contains("physical port-path mismatch"))
    assert(error.getMessage.contains("alternate"))
  }

  it should "reject a same-shape module whose owned contract differs" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new WrongNativeContractHarness)
    }
    assert(error.getMessage.contains("physical module contract mismatch"))
    assert(error.getMessage.contains("source.serializer.out"))
  }

  it should "accept an explicitly named nested physical path" in {
    val chirrtl = (new ChiselStage).emitChirrtl(
      new NestedPhysicalPathHarness(useWrongBranch = false))
    assert(chirrtl.contains("module NestedPhysicalPathHarness"))
  }

  it should "reject the wrong nested branch even when its leaf name matches" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new NestedPhysicalPathHarness(useWrongBranch = true))
    }
    assert(error.getMessage.contains("physical port-path mismatch"))
    assert(error.getMessage.contains("alternate.out"))
    assert(error.getMessage.contains("primary.out"))
  }

  it should "bind every scalar field of a parent-owned pulse service" in {
    capturedEvidence = None
    val chirrtl = (new ChiselStage).emitChirrtl(new ScalarFieldGroupHarness)
    val evidence = capturedEvidence.getOrElse(
      fail("scalar field harness did not publish checked evidence"))
    assert(chirrtl.contains("module ScalarFieldGroupHarness"))
    assert(evidence.endpointCount == 3)
    assert(evidence.parentOwnedEndpointCount == 3)
    assert(evidence.physicallyBoundEndpointCount == 3)
    assert(evidence.physicalBindings.values.map(_.size).sum == 8)
  }

  it should "reject a wrong scalar field path" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new ScalarFieldGroupHarness(wrongPath = true))
    }
    assert(error.getMessage.contains("physical field-group mismatch"))
    assert(error.getMessage.contains("writeData"))
    assert(error.getMessage.contains("lookupAddress"))
  }

  it should "reject an output field bound to an input endpoint" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new ScalarFieldGroupHarness(wrongDirection = true))
    }
    assert(error.getMessage.contains("physical direction mismatch"))
  }

  it should "reject a scalar field owned by another module" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(new ScalarFieldGroupHarness(wrongOwner = true))
    }
    assert(error.getMessage.contains("does not belong to the claimed module instance"))
  }

  it should "reject duplicate scalar fields within one endpoint" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new ScalarFieldGroupHarness(duplicateField = true))
    }
    assert(error.getMessage.contains("physical field-path mismatch"))
  }

  it should "reject an omitted scalar field from a declared endpoint" in {
    val error = intercept[IllegalArgumentException] {
      (new ChiselStage).emitChirrtl(
        new ScalarFieldGroupHarness(omitField = true))
    }
    assert(error.getMessage.contains("physical field-group mismatch"))
    assert(error.getMessage.contains("writeData"))
  }
}
