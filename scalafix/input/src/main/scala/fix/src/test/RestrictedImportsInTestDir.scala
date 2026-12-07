/*
rule = RestrictedImports
 */
package net.kurobako.pixivarium

import sttp.client4.testing.ResponseStub
import akka.testkit.TestKit
import org.virtuslab.yaml.internal.Helper

object RestrictedImportsInTestDir {
  val response: ResponseStub = null
  val kit: TestKit           = null
  val helper: Any            = Helper
}
