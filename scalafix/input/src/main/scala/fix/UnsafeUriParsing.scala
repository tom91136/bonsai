/*
rule = UnsafeUriParsing
 */
package fix

import org.http4s.MediaType
import org.http4s.Uri

object UnsafeUriParsing {
  private val Offline       = "http://archive.invalid"
  private final val BaseUrl = "https://api.example.com"

  object Constants {
    final val ExternalUrl = "https://external.example.com"
  }

  object Other {
    def unsafeFromString(s: String): String = s
    def unsafeParse(s: String): String      = s
  }

  class OpenBase {
    val openUrl: String = "https://open.example.com"
    def parse: Uri      = Uri.unsafeFromString(openUrl)
  }

  def routes(host: String, dynamic: String): Unit = {
    val _ = Uri.unsafeFromString("/web/v1/users/auth/pixiv/callback") // assert: UnsafeUriParsing.unsafe-uri-parsing
    val _ = Uri.unsafeFromString("pixiv://account/login")              /* assert: UnsafeUriParsing.unsafe-uri-parsing
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
parsing a constant string at runtime skips compile-time validation; use http4s's uri"..." interpolator (import org.http4s.syntax.literals.*) instead
*/
    val _ = sttp.model.Uri.unsafeParse(Offline)
    val _ = sttp.model.Uri.unsafeParse("https://example.com")
    val _ = MediaType.unsafeParse("application/json")                  // assert: UnsafeUriParsing.unsafe-uri-parsing
    val _ = Uri.unsafeFromString(BaseUrl)                              // assert: UnsafeUriParsing.unsafe-uri-parsing
    val _ = Uri.unsafeFromString(Constants.ExternalUrl)                // assert: UnsafeUriParsing.unsafe-uri-parsing
    val _ = Uri.unsafeFromString("https://" + "example.com")           // assert: UnsafeUriParsing.unsafe-uri-parsing

    var mutableUrl = "https://mutable.example.com"
    val _          = Uri.unsafeFromString(dynamic)
    val _          = Uri.unsafeFromString(s"https://$host/path")
    val _          = Uri.unsafeFromString(mutableUrl)
    val _          = Other.unsafeFromString("https://other.example.com")
    val _          = Other.unsafeParse("application/json")
  }
}
