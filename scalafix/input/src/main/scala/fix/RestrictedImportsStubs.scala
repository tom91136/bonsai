/*
rule = RestrictedImports
 */
package sttp.client4 {
  class StatusCode
  package testing {
    class ResponseStub
    object SyncBackendStub
  }
}

package akka.testkit {
  class TestKit
}

package org.virtuslab.yaml {
  class YamlError
  package internal {
    object Helper
    package load.parse {
      class Anchor
      class ParserImpl
    }
  }
}

package net.kurobako.pixivarium.internal {
  object LocalHelper
}

package org.example {
  object Config {
    object internal {
      val Secret = "ok"
    }
  }
  package attestation {
    class Marker
  }
  package internalize {
    class Helper
  }
}
