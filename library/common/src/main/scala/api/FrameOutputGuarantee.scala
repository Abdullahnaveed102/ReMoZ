/*
 * ReMoZ | api | FrameOutputGuarantee
 *
 * Describe when a consumer may commit received frame data.
 * - Check whether the producer can meet the required output guarantee.
 */

package modularhwcomp.api

/** When may a downstream user treat frame data as irrevocable? This describes
  * a producer's contract (not its wire layout or its throughput). A consumer
  * that can discard failed prefixes can also accept a stronger producer.
  * Input validation is not a substitute for success of the actual execution.
  */
sealed abstract class FrameOutputGuarantee(val id:String,private val strength:Int) {
  final def satisfies(minimum:FrameOutputGuarantee):Boolean = minimum!=null && strength>=minimum.strength
  final def requireFor(minimum:FrameOutputGuarantee):Unit = require(satisfies(minimum),
    s"frame output guarantee '$id' does not meet consumer requirement '${Option(minimum).map(_.id).getOrElse("unspecified")}'")
}
object FrameOutputGuarantee {
  case object Provisional extends FrameOutputGuarantee("provisional",0)
  case object InputValidated extends FrameOutputGuarantee("input-validated",1)
  case object ExecutionCommitted extends FrameOutputGuarantee("execution-committed",2)
  val all:Vector[FrameOutputGuarantee]=Vector(Provisional,InputValidated,ExecutionCommitted)
}
