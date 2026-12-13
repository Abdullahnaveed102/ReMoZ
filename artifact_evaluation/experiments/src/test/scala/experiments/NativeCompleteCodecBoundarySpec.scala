/*
 * ReMoZ | experiments | NativeCompleteCodecBoundarySpec
 *
 * - Reject equal-byte-width SPM-to-SZp grammar confusion.
 * - Reject equal-storage-width UInt32-to-FP32 interpretation confusion.
 */

package modularhwcomp.experiments.nativecodec

import chisel3._
import chisel3.util._
import modularhwcomp.adapters.BytePacker
import modularhwcomp.api.ScalarFormat
import modularhwcomp.infrastructure.ElasticBuffer
import modularhwcomp.manifest.{BytePackingContracts, ElasticBufferContracts, SparseMapNativeContracts, SzpFp32CodecContracts}
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.sparsemap.SparseMapSimpleIntCompressor
import modularhwcomp.pipelines.szp.SzpFp32Compressor
import modularhwcomp.protocol.SampleBeat
import org.scalatest.flatspec.AnyFlatSpec

/** Real production child ports reject bad composition declarations, including
  * equal-width semantic changes that a raw Chisel connection could accept.
  */
class NativeCompleteCodecBoundarySpec extends AnyFlatSpec {
  private def entry(key: String, contract: ModuleContract): ModuleInstanceEntry =
    ModuleInstanceEntry(ModuleInstanceIdentity.requireForContract(key, contract), contract)
  private class FormatMismatch extends Module {
    val io = IO(new Bundle {})
    val contract = SparseMapNativeContracts.compressor(ScalarFormat.UInt(16), 16, 1)
    val packContract = BytePackingContracts.packer(4, Some(SzpFp32CodecContracts.streamFormatIdentity))
    val producerEntry = entry("compressor", contract)
    val consumerEntry = entry("packer", packContract)
    val compressor = Module(new SparseMapSimpleIntCompressor(16, 16, 1) with ContractBoundModule {
      override val nativeModuleContract = contract
    })
    val packer = Module(new BytePacker(4) with ContractBoundModule {
      override val nativeModuleContract = packContract
    })
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r72.format-negative"),
      Vector(producerEntry, consumerEntry), requireVerifiedPayloadShapes = true)
    ledger.connect(ledger.bindOutput(compressor, compressor.io.out, producerEntry, "out"),
      ledger.bindInput(packer, packer.io.in, consumerEntry, "in"))
  }
  private class NumericMismatch extends Module {
    val io = IO(new Bundle {})
    val contract = SzpFp32CodecContracts.compressor(128)
    val uint = PayloadType.Scalar(ScalarFormat.UInt(32), 1, ScalarEnvelope.FramedSampleBeat)
    val bufferContract = ElasticBufferContracts.buffer(uint, BoundarySemantics.Frame, 2, true)
    val producerEntry = entry("integer-buffer", bufferContract)
    val consumerEntry = entry("floating-compressor", contract)
    val buffer = Module(new ElasticBuffer(new SampleBeat(1, 32), 2, true) with ContractBoundModule {
      override val nativeModuleContract = bufferContract
    })
    val compressor = Module(new SzpFp32Compressor(128, 1) with ContractBoundModule {
      override val nativeModuleContract = contract
    })
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r72.numeric-negative"),
      Vector(producerEntry, consumerEntry), requireVerifiedPayloadShapes = true)
    ledger.connect(ledger.bindOutput(buffer, buffer.io.out, producerEntry, "out"),
      ledger.bindInput(compressor, compressor.io.in, consumerEntry, "in"))
  }
  private class BadConfigLayout(mode: String) extends Module {
    val io = IO(new Bundle {})
    val contract = SzpFp32CodecContracts.compressor(128)
    val instance = entry("compressor", contract)
    val compressor = Module(new SzpFp32Compressor(128, 1) with ContractBoundModule {
      override val nativeModuleContract = contract
    })
    val cfgPayload = contract.ports.find(_.name == "cfg").get.payload
    import PhysicalRecordLayout._
    val layout = mode match {
      case "wrong-width" => bundle(Vector("frame" -> NativeCodecRecordLayouts.command,
        "errorBoundBits" -> UIntLeaf(31)))
      case "wrong-kind" => bundle(Vector("frame" -> NativeCodecRecordLayouts.command,
        "errorBoundBits" -> SIntLeaf(32)))
      case "wrong-order" => bundle(Vector("errorBoundBits" -> UIntLeaf(32),
        "frame" -> NativeCodecRecordLayouts.command))
      case "missing-tag" => bundle(Vector("errorBoundBits" -> UIntLeaf(32)))
    }
    val registry = PhysicalRecordLayoutRegistry.empty.register(cfgPayload, layout)
    val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.experiment.r72.config-negative"),
      Vector(instance), registry, requireVerifiedPayloadShapes = true)
    ledger.bindInput(compressor, compressor.io.cfg, instance, "cfg")
  }

  behavior of "R72 strict real production-codec boundary checks"
  it should "reject equal-byte-width SPM-to-SZp grammar confusion" in {
    val error = intercept[IllegalArgumentException] {
      (new chisel3.stage.ChiselStage).emitChirrtl(new FormatMismatch)
    }
    assert(error.getMessage.toLowerCase.contains("format"))
  }
  it should "reject equal-storage-width UInt32-to-FP32 interpretation confusion" in {
    val error = intercept[IllegalArgumentException] {
      (new chisel3.stage.ChiselStage).emitChirrtl(new NumericMismatch)
    }
    assert(error.getMessage.toLowerCase.contains("scalar") ||
      error.getMessage.toLowerCase.contains("format") ||
      error.getMessage.toLowerCase.contains("numeric representation"))
  }
  for (mode <- Seq("wrong-width", "wrong-kind", "wrong-order", "missing-tag")) {
    it should s"reject $mode in the actual SZp configuration record" in {
      val error = intercept[IllegalArgumentException] {
        (new chisel3.stage.ChiselStage).emitChirrtl(new BadConfigLayout(mode))
      }
      assert(error.getMessage.toLowerCase.contains("payload"))
    }
  }
}
