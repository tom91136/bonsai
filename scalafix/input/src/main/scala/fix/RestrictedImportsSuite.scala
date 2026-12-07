/*
rule = RestrictedImports
 */
package net.kurobako.pixivarium

import sttp.client4.testing.{ResponseStub, SyncBackendStub}
import akka.testkit.TestKit
import org.virtuslab.yaml.internal.load.parse.ParserImpl

class RestrictedImportsSuite {
  val response: ResponseStub = null
  val backend: Any           = SyncBackendStub
  val kit: TestKit           = null
  val parser: ParserImpl     = null
}
