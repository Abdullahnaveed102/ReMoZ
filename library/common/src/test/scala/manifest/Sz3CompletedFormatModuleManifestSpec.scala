/*
 * ReMoZ | manifest | Sz3CompletedFormatModuleManifestSpec
 *
 * - Connect every newly completed forward/inverse boundary.
 */

package modularhwcomp.manifest

import org.scalatest.flatspec.AnyFlatSpec

/** Locks the completed SZ3 format pairs into the typed module graph. */
class Sz3CompletedFormatModuleManifestSpec extends AnyFlatSpec {
  behavior of "the completed SZ3 format manifests"

  it should "connect every newly completed forward/inverse boundary" in {
    import EntropyFormatModuleManifests._
    import Sz3CompletedFormatModuleManifests._
    import ReuseScope._

    val assembler = sz3StagedPayloadAssembler(64, 237, 512)
    val splitter = sz3StagedPayloadSplitter(64, 237, 512, 4096)
    val configWriter = sz3SavedConfigSerializer(4096)
    val configReader = sz3SavedConfigParser(4096, 40)
    val preWriter = sz3PreZstdPayloadWriter(64, 16, 512)
    val preReader = sz3PreZstdPayloadReader(64, 16, 512, 4096)
    val fileWriter = sz3ExternalFileWriter(4096, 4096, 2048)
    val fileReader = sz3ExternalFileReader(4096, 4096, 2048)

    assert(CompositionRules.connect(
      assembler, "out", splitter, "in") == Right(()))
    assert(CompositionRules.connect(
      configWriter, "out", configReader, "in") == Right(()))
    assert(CompositionRules.connect(
      preWriter, "out", preReader, "in") == Right(()))
    assert(CompositionRules.connect(
      fileWriter, "out", fileReader, "in") == Right(()))

    assert(splitter.inverse.contains("Sz3StagedPayloadAssembler"))
    assert(configReader.inverse.contains("Sz3SavedConfigSerializer"))
    assert(preWriter.reuseScope == FormatBoundary("sz3"))
    assert(fileReader.reuseScope == FormatBoundary("sz3"))
  }
}
