/*
 * ReMoZ | manifest | ModuleRegistry
 *
 * Immutable registry used by composition tooling.
 * - Methods: size, identities, resolve.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.manifest.schema.{
  ContractSchema,
  ModuleContract,
  ModuleIdentity,
  TypeCompatibility
}

/** One canonical module contract plus optional historical/search aliases. */
final case class RegistryEntry(
    contract: ModuleContract,
    aliases: Set[ModuleIdentity] = Set.empty
)

final case class RegistryIssue(code: String, message: String) {
  require(code.nonEmpty)
  require(message.nonEmpty)
}

/**
  * Immutable registry used by composition tooling. Textual module identity is
  * global; the existing 16-bit FrameResult.sourceId remains design-local.
  */
final class ModuleRegistry private (
    private val entriesByIdentity: Map[ModuleIdentity, RegistryEntry],
    private val aliasesToIdentity: Map[ModuleIdentity, ModuleIdentity]
) {
  def size: Int = entriesByIdentity.size

  def identities: Vector[ModuleIdentity] =
    entriesByIdentity.keys.toVector.sortBy(_.value)

  def resolve(identityOrAlias: ModuleIdentity): Option[ModuleContract] = {
    val canonical = aliasesToIdentity.getOrElse(identityOrAlias, identityOrAlias)
    entriesByIdentity.get(canonical).map(_.contract)
  }

  def entry(identityOrAlias: ModuleIdentity): Option[RegistryEntry] = {
    val canonical = aliasesToIdentity.getOrElse(identityOrAlias, identityOrAlias)
    entriesByIdentity.get(canonical)
  }

  /** Exact connection check. Adapter-required results are intentionally errors. */
  def connect(
      producerId: ModuleIdentity,
      outputName: String,
      consumerId: ModuleIdentity,
      inputName: String
  ): Either[String, Unit] = {
    for {
      producer <- resolve(producerId).toRight(s"unknown producer module $producerId")
      consumer <- resolve(consumerId).toRight(s"unknown consumer module $consumerId")
      output <- producer.outputs.find(_.name == outputName).toRight(
        s"${producer.identity} has no output named $outputName"
      )
      input <- consumer.inputs.find(_.name == inputName).toRight(
        s"${consumer.identity} has no input named $inputName"
      )
      result <- TypeCompatibility.ports(output, input) match {
        case TypeCompatibility.Direct => Right(())
        case TypeCompatibility.ExplicitAdapterRequired(reason) =>
          Left(s"explicit adapter required: $reason")
        case TypeCompatibility.Incompatible(reason) => Left(s"incompatible ports: $reason")
      }
    } yield result
  }
}

object ModuleRegistry {
  /**
    * Builds a closed registry and reports every identity/schema/inverse error in
    * one pass so external contributors receive actionable feedback.
    */
  def build(entries: Seq[RegistryEntry]): Either[Vector[RegistryIssue], ModuleRegistry] = {
    val issues = Vector.newBuilder[RegistryIssue]
    val canonicalGroups = entries.groupBy(_.contract.identity)

    canonicalGroups.foreach { case (identity, duplicates) =>
      if (duplicates.size > 1)
        issues += RegistryIssue(
          "duplicate-module-identity",
          s"canonical module identity $identity is declared ${duplicates.size} times"
        )
    }

    entries.foreach { entry =>
      ContractSchema.latestModuleContract.accepts(entry.contract.schema).left.foreach { message =>
        issues += RegistryIssue(
          "unsupported-contract-schema",
          s"${entry.contract.identity}: $message"
        )
      }
      if (entry.aliases.contains(entry.contract.identity))
        issues += RegistryIssue(
          "self-alias",
          s"${entry.contract.identity} repeats its canonical identity as an alias"
        )
    }

    val canonical = canonicalGroups.iterator.map { case (identity, grouped) =>
      identity -> grouped.head
    }.toMap
    val aliasGroups = entries.flatMap { entry =>
      entry.aliases.toVector.map(alias => alias -> entry.contract.identity)
    }.groupBy(_._1)

    aliasGroups.foreach { case (alias, mappings) =>
      val targets = mappings.map(_._2).distinct
      if (targets.size > 1)
        issues += RegistryIssue(
          "duplicate-module-alias",
          s"module alias $alias maps to ${targets.mkString(", ")}"
        )
      if (canonical.contains(alias))
        issues += RegistryIssue(
          "alias-collides-with-canonical-identity",
          s"module alias $alias is already a canonical identity"
        )
    }

    canonical.values.foreach { entry =>
      entry.contract.inverse.foreach { inverseId =>
        canonical.get(inverseId) match {
          case None =>
            issues += RegistryIssue(
              "missing-inverse",
              s"${entry.contract.identity} names unregistered inverse $inverseId"
            )
          case Some(inverseEntry)
              if !inverseEntry.contract.inverse.contains(entry.contract.identity) =>
            issues += RegistryIssue(
              "nonreciprocal-inverse",
              s"${entry.contract.identity} and $inverseId do not name each other as inverses"
            )
          case _ =>
        }
      }
    }

    val allIssues = issues.result()
    if (allIssues.nonEmpty) Left(allIssues)
    else {
      val aliases = aliasGroups.iterator.map { case (alias, mappings) =>
        alias -> mappings.head._2
      }.toMap
      Right(new ModuleRegistry(canonical, aliases))
    }
  }
}
