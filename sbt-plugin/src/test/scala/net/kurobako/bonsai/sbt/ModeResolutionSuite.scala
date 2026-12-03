package net.kurobako.bonsai.sbt

import munit.FunSuite

class ModeResolutionSuite extends FunSuite {
  test("fromEnvironment prefers -Dbonsai.mode over BONSAI_MODE and CI") {
    assertEquals(
      ModeResolution.fromEnvironment(Some("Audit"), Some("relaxed"), ci = true),
      Right(("audit", "from -Dbonsai.mode"))
    )
    assertEquals(
      ModeResolution.fromEnvironment(None, Some("strict"), ci = false),
      Right(("strict", "from BONSAI_MODE"))
    )
    assertEquals(
      ModeResolution.fromEnvironment(None, None, ci = true),
      Right(("strict", "from CI"))
    )
    assertEquals(
      ModeResolution.fromEnvironment(None, None, ci = false),
      Right(("relaxed", "default"))
    )
  }

  test("parse rejects unknown mode names with the source in the error") {
    val error = ModeResolution.parse("fast", "bonsaiCheck")
    assert(error.left.exists(message => message.contains("bonsaiCheck") && message.contains("fast")), error)
  }

  test("mismatch reports when -Dbonsai.mode differs from the active mode") {
    assertEquals(ModeResolution.mismatch("audit", Some("audit")), None)
    assertEquals(ModeResolution.mismatch("relaxed", None), None)
    val found = ModeResolution.mismatch("relaxed", Some("audit"))
    assert(found.exists(message => message.contains("audit") && message.contains("relaxed")), found)
  }

  test("describe names the active mode and its source") {
    assertEquals(
      ModeResolution.describe("relaxed", None, None, ci = false),
      "bonsai: relaxed mode (default)"
    )
    assertEquals(
      ModeResolution.describe("strict", None, None, ci = true),
      "bonsai: strict mode (from CI)"
    )
    assertEquals(
      ModeResolution.describe("audit", None, None, ci = false),
      "bonsai: audit mode (configured in build)"
    )
  }
}
