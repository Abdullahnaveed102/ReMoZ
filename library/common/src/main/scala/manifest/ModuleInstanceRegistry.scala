/*
 * ReMoZ | manifest | ModuleInstanceRegistry
 *
 * Instance-level composition registry layered beside ModuleRegistry.
 * - Methods: parse, requireValid, from.
 */

package modularhwcomp.manifest.registry

import modularhwcomp.manifest.schema.{
  CanonicalParameterBinding,
  ContractSchema,
  ModuleContract,
  ModuleIdentity,
  TypeCompatibility
}

/**
  * Canonical elaboration-parameter identity for one module instance.
  *
  * The textual form is a comma-separated, lexicographically sorted list of
  * `name=value` bindings, for example
  * `format=ieee-binary16,lanes=1`. It contains semantic parameter values, not
  * source revisions or moving labels such as `latest`.
  */
final class ParameterSetIdentity private (
    val value: String,
    val bindings: Vector[(String, String)]
) {
  override def equals(other: Any): Boolean = other match {
    case that: ParameterSetIdentity => value == that.value
    case _ => false
  }
  override def hashCode(): Int = value.hashCode
  override def toString: String = value
}

object ParameterSetIdentity {
  private val parameterlessValue = "none"

  def parse(value: String): Either[String, ParameterSetIdentity] = {
    if (value == null || value.isEmpty)
      Left("parameter-set identity cannot be empty")
    else if (value == parameterlessValue)
      Right(new ParameterSetIdentity(parameterlessValue, Vector.empty))
    else {
      val rawBindings = value.split(",", -1).toVector
      val parsed = rawBindings.map { binding =>
        binding.split("=", -1).toVector match {
          case Vector(key, parameterValue) => Right(key -> parameterValue)
          case _ => Left(s"parameter binding '$binding' must contain exactly one '='")
        }
      }
      val parseErrors = parsed.collect { case Left(message) => message }
      if (parseErrors.nonEmpty) Left(parseErrors.mkString("; "))
      else {
        val bindings = parsed.collect { case Right(binding) => binding }
        val validationErrors = bindings.flatMap { case (key, parameterValue) =>
          CanonicalParameterBinding.validate(key, parameterValue).left.toOption
        }
        val keys = bindings.map(_._1)

        if (validationErrors.nonEmpty) Left(validationErrors.mkString("; "))
        else if (keys.distinct.size != keys.size)
          Left("parameter-set identity contains duplicate keys")
        else if (keys != keys.sorted)
          Left("parameter bindings must be sorted lexicographically by key")
        else Right(new ParameterSetIdentity(value, bindings))
      }
    }
  }

  def requireValid(value: String): ParameterSetIdentity =
    parse(value).fold(message => throw new IllegalArgumentException(message), identity)

  /** Builds the one canonical textual identity regardless of input map order. */
  def from(bindings: Map[String, String]): Either[String, ParameterSetIdentity] = {
    if (bindings.isEmpty) parse(parameterlessValue)
    else parse(bindings.toVector.sortBy(_._1).map { case (key, value) =>
      s"$key=$value"
    }.mkString(","))
  }
}

/**
  * Design-local node identity. The module type remains the stable semantic
  * ModuleIdentity; widths and other elaboration choices live only in
  * `parameterSet`.
  */
final class ModuleInstanceIdentity private (
    val instanceKey: String,
    val module: ModuleIdentity,
    val parameterSet: ParameterSetIdentity
) {
  override def equals(other: Any): Boolean = other match {
    case that: ModuleInstanceIdentity =>
      instanceKey == that.instanceKey &&
        module == that.module &&
        parameterSet == that.parameterSet
    case _ => false
  }
  override def hashCode(): Int = (instanceKey, module, parameterSet).hashCode()
  override def toString: String = s"$instanceKey:${module.value}[${parameterSet.value}]"
}

object ModuleInstanceIdentity {
  private val keyPattern = "[a-z][a-z0-9-]*(\\.[a-z][a-z0-9-]*)*"
  private val revisionSuffixPattern = ".*([.-]v[0-9]+)$"

  def create(
      instanceKey: String,
      module: ModuleIdentity,
      parameterSet: ParameterSetIdentity
  ): Either[String, ModuleInstanceIdentity] = {
    if (instanceKey == null || !instanceKey.matches(keyPattern))
      Left(
        s"instance key '$instanceKey' must be a lowercase dot-separated canonical name"
      )
    else if (instanceKey.matches(revisionSuffixPattern))
      Left(s"instance key '$instanceKey' must not contain a revision suffix")
    else if (module == null || parameterSet == null)
      Left("module and parameter-set identities cannot be null")
    else Right(new ModuleInstanceIdentity(instanceKey, module, parameterSet))
  }

  def requireValid(
      instanceKey: String,
      module: ModuleIdentity,
      parameterSet: ParameterSetIdentity
  ): ModuleInstanceIdentity =
    create(instanceKey, module, parameterSet).fold(
      message => throw new IllegalArgumentException(message),
      identity
    )

  /** Derives the only truthful parameter identity from a bound native contract. */
  def createForContract(
      instanceKey: String,
      contract: ModuleContract
  ): Either[String, ModuleInstanceIdentity] = {
    if (contract == null) Left("module contract cannot be null")
    else if (contract.legacy.nonEmpty)
      Left(s"${contract.identity} is a legacy bridge without authoritative parameters")
    else ParameterSetIdentity.from(
      contract.elaborationParameters.map(binding => binding.name -> binding.value).toMap
    ).flatMap(parameterSet => create(instanceKey, contract.identity, parameterSet))
  }

  def requireForContract(
      instanceKey: String,
      contract: ModuleContract
  ): ModuleInstanceIdentity =
    createForContract(instanceKey, contract).fold(
      message => throw new IllegalArgumentException(message),
      identity
    )
}

/** One elaborated node and the typed contract instantiated at that node. */
final case class ModuleInstanceEntry(
    identity: ModuleInstanceIdentity,
    contract: ModuleContract
)

final case class ModuleInstanceRegistryIssue(code: String, message: String) {
  require(code.nonEmpty)
  require(message.nonEmpty)
}

/**
  * Instance-level composition registry layered beside [[ModuleRegistry]].
  *
  * Unlike the type registry, repeated stable module identities are expected:
  * each node is distinguished by its design-local key and canonical parameter
  * set. Connection safety still comes from the instantiated typed contracts.
  */
final class ModuleInstanceRegistry private (
    private val entriesByKey: Map[String, ModuleInstanceEntry]
) {
  def size: Int = entriesByKey.size

  def identities: Vector[ModuleInstanceIdentity] =
    entriesByKey.valuesIterator.map(_.identity).toVector.sortBy(_.instanceKey)

  def entry(identity: ModuleInstanceIdentity): Option[ModuleInstanceEntry] =
    entriesByKey.get(identity.instanceKey).filter(_.identity == identity)

  def connect(
      producerId: ModuleInstanceIdentity,
      outputName: String,
      consumerId: ModuleInstanceIdentity,
      inputName: String
  ): Either[String, Unit] = {
    for {
      producer <- entry(producerId).toRight(s"unknown producer instance $producerId")
      consumer <- entry(consumerId).toRight(s"unknown consumer instance $consumerId")
      output <- producer.contract.outputs.find(_.name == outputName).toRight(
        s"${producer.identity.instanceKey} has no output named $outputName"
      )
      input <- consumer.contract.inputs.find(_.name == inputName).toRight(
        s"${consumer.identity.instanceKey} has no input named $inputName"
      )
      result <- TypeCompatibility.ports(output, input) match {
        case TypeCompatibility.Direct => Right(())
        case TypeCompatibility.ExplicitAdapterRequired(reason) =>
          Left(s"explicit adapter required: $reason")
        case TypeCompatibility.Incompatible(reason) =>
          Left(s"incompatible ports: $reason")
      }
    } yield result
  }
}

object ModuleInstanceRegistry {
  /** Builds an instance graph while reporting all duplicate/schema/type errors. */
  def build(
      entries: Seq[ModuleInstanceEntry]
  ): Either[Vector[ModuleInstanceRegistryIssue], ModuleInstanceRegistry] = {
    val issues = Vector.newBuilder[ModuleInstanceRegistryIssue]
    val keyGroups = entries.groupBy(_.identity.instanceKey)

    keyGroups.foreach { case (key, duplicates) =>
      if (duplicates.size > 1)
        issues += ModuleInstanceRegistryIssue(
          "duplicate-instance-key",
          s"instance key '$key' is declared ${duplicates.size} times"
        )
    }

    entries.foreach { entry =>
      if (entry.identity.module != entry.contract.identity)
        issues += ModuleInstanceRegistryIssue(
          "instance-module-mismatch",
          s"instance ${entry.identity.instanceKey} names ${entry.identity.module}, " +
            s"but its contract is ${entry.contract.identity}"
        )

      ContractSchema.latestModuleContract.accepts(entry.contract.schema).left.foreach { message =>
        issues += ModuleInstanceRegistryIssue(
          "unsupported-contract-schema",
          s"${entry.identity.instanceKey}: $message"
        )
      }

      if (entry.contract.legacy.isEmpty) {
        val expected = entry.contract.elaborationParameters.map(binding =>
          binding.name -> binding.value
        )
        val expectedValue = if (expected.isEmpty) "none" else
          expected.map { case (key, value) => s"$key=$value" }.mkString(",")
        if (entry.identity.parameterSet.bindings != expected)
          issues += ModuleInstanceRegistryIssue(
            "instance-parameter-set-mismatch",
            s"instance ${entry.identity.instanceKey} declares " +
              s"'${entry.identity.parameterSet.value}', but ${entry.contract.identity} " +
              s"requires '$expectedValue'"
          )
      }
    }

    val allIssues = issues.result()
    if (allIssues.nonEmpty) Left(allIssues)
    else Right(new ModuleInstanceRegistry(
      keyGroups.iterator.map { case (key, grouped) => key -> grouped.head }.toMap
    ))
  }
}
