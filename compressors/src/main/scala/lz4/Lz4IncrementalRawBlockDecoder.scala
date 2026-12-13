/*
 * ReMoZ | lz4 | Lz4IncrementalRawBlockDecoder
 * Known-extent raw LZ4 alternative.
 */

package modularhwcomp.pipelines.lz4

import modularhwcomp.formats.lz4.Lz4IncrementalBlockParser
import modularhwcomp.families.lz.KnownExtentRawLzDecoder

/** Known-extent raw LZ4 alternative. The parser validates one sequence before
  * releasing it; earlier valid sequences may be delivered before input ends.
  * Output before the terminal result is provisional. Stop supplying the frame
  * after failure; accepting its result releases all private state without
  * requiring an external reset. No L4I1 container or linked board transport.
  */
class Lz4IncrementalRawBlockDecoder(
    val maxBlockBytes: Int=4144, val maxDecodedBytes: Int=4096,
    val tokenLiteralBytes: Int=8, val historyBytes: Int=65536, val moduleId: Int=523,
    val registerHistoryTokens: Boolean=false
) extends KnownExtentRawLzDecoder(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes,historyBytes,
      moduleId,registerHistoryTokens,new Lz4IncrementalBlockParser(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes)) {
  def this(maxBlockBytes:Int,maxDecodedBytes:Int,tokenLiteralBytes:Int,historyBytes:Int,moduleId:Int)=
    this(maxBlockBytes,maxDecodedBytes,tokenLiteralBytes,historyBytes,moduleId,false)
}
