/*
rule = RestrictedImports
 */
package net.kurobako.pixivarium

import sttp.client4.StatusCode
import sttp.client4.testing.{ResponseStub, SyncBackendStub} // assert: RestrictedImports.testing-import
import sttp.client4.{testing => sttpTesting}                // assert: RestrictedImports.testing-import
import akka.testkit.TestKit                                // assert: RestrictedImports.testing-import
import org.virtuslab.yaml.YamlError
import org.virtuslab.yaml.internal.*                               // assert: RestrictedImports.internal-import
import org.virtuslab.yaml.internal.load.parse.{Anchor, ParserImpl} // assert: RestrictedImports.internal-import
import net.kurobako.pixivarium.internal.LocalHelper
import org.example.Config.internal.Secret
import org.example.attestation.Marker
import org.example.internalize.Helper

object RestrictedImports {
  val status: StatusCode      = null
  val response: ResponseStub  = null
  val renamed: sttpTesting.ResponseStub = null
  val backend: Any            = SyncBackendStub
  val kit: TestKit            = null
  val err: YamlError          = null
  val helper: Any             = Helper
  val anchor: Anchor          = null
  val parser: ParserImpl      = null
  val local: Any              = LocalHelper
  val secret: String          = Secret
  val marker: Marker          = null
  val internalizeHelper: Any  = null
  val leaked: Any             = null
  // inline suppression covers dependencies whose public API exposes an internal type
  import org.virtuslab.yaml.internal.Helper as SuppressedHelper // scalafix:ok RestrictedImports.internal-import
  val suppressed: Any         = SuppressedHelper
}
