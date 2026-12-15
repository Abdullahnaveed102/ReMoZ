/*
 * ReMoZ | experiments | R84Bol1PhysicalCompositionSpec
 *
 * - Account the complete frame and nine-child numeric block plus reciprocal block.
 * - Preserve normalized complete-frame FIRRTL with checking enabled or disabled.
 */

package modularhwcomp.experiments

import chisel3._
import chisel3.stage.ChiselStage
import chisel3.util._
import modularhwcomp.manifest._
import modularhwcomp.manifest.registry._
import modularhwcomp.manifest.schema._
import modularhwcomp.pipelines.binary32proof._
import modularhwcomp.protocol.ByteBeat
import org.scalatest.flatspec.AnyFlatSpec
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}

object R84Bol1PhysicalEvidence {
  final case class Row(name: String, graph: CheckedPhysicalConnectionGraph)

  def forward(n: Int = 64, checked: Boolean = true): (String, Vector[Row]) = {
    var dut: Binary32OddLatticeFrameCompressor = null
    val text = (new ChiselStage).emitChirrtl {
      dut = new Binary32OddLatticeFrameCompressor(n, checkPhysicalConnections = checked)
      dut
    }
    val rows = dut.checkedPhysicalComposition.toVector.map(Row("bol1-frame-forward", _)) ++
      dut.checkedBlockComposition.toVector.map(Row("bol1-block-forward", _))
    (text, rows)
  }

  def inverse(n: Int = 64, checked: Boolean = true): (String, Vector[Row]) = {
    var dut: Binary32OddLatticeFrameDecompressor = null
    val text = (new ChiselStage).emitChirrtl {
      dut = new Binary32OddLatticeFrameDecompressor(n, checkPhysicalConnections = checked)
      dut
    }
    val rows = dut.checkedPhysicalComposition.toVector.map(Row("bol1-frame-inverse", _)) ++
      dut.checkedBlockComposition.toVector.map(Row("bol1-block-inverse", _))
    (text, rows)
  }

  def normalize(text: String): String = text.replaceAll("@\\[[^\\n]*?\\]", "")
    .linesIterator.map(_.trim).filter(_.nonEmpty).mkString("\n")

  def write(path: Path, text: String): Unit = {
    Files.createDirectories(path.getParent)
    Files.write(path, text.getBytes(StandardCharsets.UTF_8))
  }

  def export(output: Path): Unit = {
    val rows = forward()._2 ++ inverse()._2
    val header = "case,edges,endpoints,physically_bound_endpoints,physical_shape_verified,parent_owned,externally_exposed,inapplicable\n"
    val body = rows.map { row =>
      val g = row.graph
      Vector(row.name, g.graph.edgeCount, g.endpointCount, g.physicallyBoundEndpointCount,
        g.physicallyShapeVerifiedEndpointCount, g.parentOwnedEndpointCount,
        g.externallyExposedEndpointCount, g.inapplicableEndpointCount).mkString(",")
    }.mkString("\n")
    write(output.resolve("bol1_graph_coverage.csv"), header + body + "\n")
    val endpoints = rows.flatMap { row =>
      row.graph.endpointDispositions.toVector.sortBy { case (endpoint, _) => endpoint.display }.map {
        case (endpoint, disposition) =>
          val shape = row.graph.physicalPayloadShapes.get(endpoint)
          Vector(row.name, endpoint.instance.instanceKey, endpoint.direction.id, endpoint.portName,
            disposition.id, row.graph.physicalBindings.get(endpoint).toVector.flatten.mkString(";"),
            shape.exists(_.verified).toString, disposition.reason.replace(",", ";")).mkString(",")
      }
    }
    write(output.resolve("bol1_endpoint_accounting.csv"),
      "case,instance,direction,port,disposition,physical_path,shape_verified,obligation\n" + endpoints.mkString("\n") + "\n")
    val edges = rows.flatMap { row => row.graph.graph.edges.map { edge =>
      Vector(row.name, edge.producer.instanceKey, edge.outputName,
        edge.consumer.instanceKey, edge.inputName).mkString(",")
    }}
    write(output.resolve("bol1_direct_edges.csv"),
      "case,producer,output,consumer,input\n" + edges.mkString("\n") + "\n")
  }
}

class R84Bol1PhysicalCompositionSpec extends AnyFlatSpec {
  behavior of "R84 actual-port BOL1 composition"

  it should "account the complete frame and nine-child numeric block plus reciprocal block" in {
    val rows = R84Bol1PhysicalEvidence.forward()._2 ++ R84Bol1PhysicalEvidence.inverse()._2
    assert(rows.map(_.graph.graph.edgeCount) == Vector(0, 13, 0, 4))
    rows.foreach { row =>
      val g = row.graph
      assert(g.physicalShapeUnavailableEndpointCount == 0)
      assert(g.directEndpointCount == 2 * g.graph.edgeCount)
      val readyValidEndpoints = g.graph.registry.identities.flatMap(g.graph.registry.entry).flatMap { entry =>
        entry.contract.ports.filter(_.semantics.transfer == TransferProtocol.ReadyValid).map { port =>
          PhysicalEndpoint(entry.identity, port.direction, port.name)
        }
      }.toSet
      assert(g.physicalBindings.keySet == readyValidEndpoints)
      assert(g.physicalPayloadShapes.keySet == readyValidEndpoints)
      assert(g.physicalPayloadShapes.values.forall(_.verified))
    }
    val forward = rows(1).graph.graph
    val oldForward = Binary32OddLatticeBlockCompressorAddressedInstanceGraphs.implementation64.toOption.get
    assert(forward.edges.toSet == oldForward.edges.toSet)
    val inverse = rows(3).graph.graph
    val oldInverse = Binary32OddLatticeBlockPayloadDecompressorAddressedInstanceGraphs.connected64.toOption.get
    assert(inverse.edges.toSet == oldInverse.edges.toSet)
  }

  it should "preserve normalized complete-frame FIRRTL with checking enabled or disabled" in {
    for (n <- Seq(1, 7, 64)) {
      val forwardChecked = R84Bol1PhysicalEvidence.forward(n, checked = true)
      val forwardPlain = R84Bol1PhysicalEvidence.forward(n, checked = false)
      assert(forwardPlain._2.isEmpty)
      assert(R84Bol1PhysicalEvidence.normalize(forwardChecked._1) ==
        R84Bol1PhysicalEvidence.normalize(forwardPlain._1), s"forward capacity $n")
      val inverseChecked = R84Bol1PhysicalEvidence.inverse(n, checked = true)
      val inversePlain = R84Bol1PhysicalEvidence.inverse(n, checked = false)
      assert(inversePlain._2.isEmpty)
      assert(R84Bol1PhysicalEvidence.normalize(inverseChecked._1) ==
        R84Bol1PhysicalEvidence.normalize(inversePlain._1), s"inverse capacity $n")
    }
  }

  private class Relay(override val nativeModuleContract: ModuleContract)
      extends Module with ContractBoundModule {
    val io = IO(new Bundle {
      val in = Flipped(Decoupled(new ByteBeat(1)))
      val out = Decoupled(new ByteBeat(1))
    })
    io.out <> io.in
  }

  private class BoundAccountingHarness(mode: String) extends Module {
    val io = IO(new Bundle {})
    private val ordinary = BytePackingContracts.packer(1)
    private val contract = if (mode == "unknown") ordinary.copy(
      ports = ordinary.ports.map(_.copy(payload = PayloadType.Record("modularhwcomp.test.r84-unknown"))))
      else if (mode == "shape-mismatch") ordinary.copy(
        ports = ordinary.ports.map(_.copy(payload = PayloadType.Bytes(2))))
      else ordinary
    private val entry = Bol1PhysicalComposition.entry("relay", contract)
    private val relay = Module(new Relay(contract))
    relay.io.in.valid := false.B
    relay.io.in.bits := 0.U.asTypeOf(relay.io.in.bits)
    relay.io.out.ready := false.B
    private val ledger = new ContractCheckedConnectionLedger(
      ModuleIdentity.requireValid("modularhwcomp.test.r84-bound-parent"), Vector(entry),
      requireVerifiedPayloadShapes = mode != "unknown")
    private val bound = ledger.bindInput(relay, relay.io.in, entry, "in")
    if (mode == "cross-ledger") {
      val other = new ContractCheckedConnectionLedger(
        ModuleIdentity.requireValid("modularhwcomp.test.r84-other"), Vector(entry))
      other.parentOwned(bound, "must reject foreign token")
    }
    ledger.parentOwned(bound, "test parent drives admission")
    if (mode == "duplicate") ledger.externallyExposed(bound, "must reject double account")
    ledger.externallyExposed(ledger.bindOutput(relay, relay.io.out, entry, "out"), "test output")
    val evidence = ledger.seal()
  }

  it should "retain bound parent and external port shape evidence without inventing edges" in {
    var dut: BoundAccountingHarness = null
    (new ChiselStage).emitChirrtl { dut = new BoundAccountingHarness("good"); dut }
    assert(dut.evidence.graph.edgeCount == 0)
    assert(dut.evidence.physicallyBoundEndpointCount == 2)
    assert(dut.evidence.physicallyShapeVerifiedEndpointCount == 2)
    assert(dut.evidence.parentOwnedEndpointCount == 1)
    assert(dut.evidence.externallyExposedEndpointCount == 1)
  }

  for (mode <- Seq("cross-ledger", "duplicate")) {
    it should s"reject $mode bound endpoint accounting" in {
      val error = intercept[Exception] {
        (new ChiselStage).emitChirrtl(new BoundAccountingHarness(mode))
      }
      val messages = Iterator.iterate[Throwable](error)(_.getCause)
        .takeWhile(_ != null).map(_.toString).mkString(" ")
      assert(messages.contains(if (mode == "cross-ledger") "different connection ledger" else "already accounted"))
    }
  }

  it should "reject a mismatched physical payload before parent ownership accounting" in {
    val error = intercept[Exception] {
      (new ChiselStage).emitChirrtl(new BoundAccountingHarness("shape-mismatch"))
    }
    val messages = Iterator.iterate[Throwable](error)(_.getCause)
      .takeWhile(_ != null).map(_.toString).mkString(" ")
    assert(messages.contains("physical") && messages.contains("in"))
  }

  it should "retain unavailable schemas honestly in non-strict parent bindings" in {
    var dut: BoundAccountingHarness = null
    (new ChiselStage).emitChirrtl { dut = new BoundAccountingHarness("unknown"); dut }
    assert(dut.evidence.physicalShapeUnavailableEndpointCount == 2)
    assert(dut.evidence.physicallyShapeVerifiedEndpointCount == 0)
  }
}

object ExportR84Bol1PhysicalComposition extends App {
  require(args.length == 1, "output directory required")
  R84Bol1PhysicalEvidence.export(Paths.get(args(0)))
}

/** Four fresh emitted RTL controls, isolated from the selected production build paths. */
object EmitR84Bol1CheckedPlain extends App {
  require(args.length == 1, "output directory required")
  val root = Paths.get(args(0))
  for (checked <- Seq(false, true); inverse <- Seq(false, true)) {
    val name = (if (inverse) "inverse" else "forward") + (if (checked) "-checked" else "-plain")
    val target = root.resolve(name)
    Files.createDirectories(target)
    (new ChiselStage).emitVerilog(
      if (inverse) new Binary32OddLatticeFrameDecompressor(checkPhysicalConnections = checked)
      else new Binary32OddLatticeFrameCompressor(checkPhysicalConnections = checked),
      Array("--target-dir", target.toString))
  }
}
