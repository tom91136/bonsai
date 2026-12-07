/*
rule = UnsafeUriParsing
 */
package fix

import org.http4s.MediaType
import org.http4s.Uri

class UnsafeUriParsingSuite {
  def checkErrorPaths(): Unit = {
    val _ = Uri.unsafeFromString("not a valid uri")
    val _ = sttp.model.Uri.unsafeParse("://bad")
    val _ = MediaType.unsafeParse("bad")
  }
}
