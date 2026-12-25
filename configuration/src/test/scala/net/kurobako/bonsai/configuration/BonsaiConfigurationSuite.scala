package net.kurobako.bonsai.configuration

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import net.kurobako.bonsai.configuration.BonsaiConfiguration.*

class BonsaiConfigurationSuite extends munit.FunSuite {

  private val directory = FunFixture[Path](
    _ => Files.createTempDirectory("bonsai-configuration-"),
    path => {
      val walk = Files.walk(path)
      try walk.sorted(java.util.Comparator.reverseOrder[Path]()).forEach(entry => Files.delete(entry))
      finally walk.close()
    }
  )

  private def read(path: Path, conf: String): Configuration = {
    val file = path.resolve(".bonsai.conf")
    Files.writeString(file, conf)
    BonsaiConfiguration.read(file.toFile)
  }

  private def failure(path: Path, conf: String): String =
    try fail(s"read ${read(path, conf)}")
    catch { case error: ConfigurationError => error.getMessage }

  directory.test("a project without its own flag takes the build-level library") { path =>
    assertEquals(read(path, "library = true\nprojects.api.wildcards = 1\n").library("api"), Some(true))
  }

  directory.test("a project flag overrides the build-level library") { path =>
    assertEquals(read(path, "library = true\nprojects.api.library = false\n").library("api"), Some(false))
  }

  directory.test("no library flag at either level gives no decision") { path =>
    assertEquals(read(path, "projects.api.wildcards = 1\n").library("api"), None)
  }

  directory.test("a file that does not exist is an empty configuration") { path =>
    val configured = BonsaiConfiguration.read(path.resolve("absent.conf").toFile)
    assertEquals(configured.build, BonsaiConfiguration.Settings(None, None, None, None, None, None, None))
    assertEquals(configured.text, Vector.empty)
    assertEquals(configured.projects, Map.empty[String, Settings])
  }

  directory.test("the build-level settings and lists are read") { path =>
    val configured = read(
      path,
      """disabled = [acyclic, local-throw]
        |enabled = [ExplicitResultTypes]
        |errors = [broad-catch]
        |nonfatal = [identity-token]
        |wildcards = 3
        |baseline = "findings.tsv"
        |purity = "pure.tsv"
        |effects { "demo.io" = [input, output] }
        |concurrent = [demo.WorkerPool.run]
        |generated = ["**/target/generated/**"]
        |hot = ["demo.kernel.**"]
        |reflective = ["demo.rendered.*"]
        |intended = ["demo.A=demo.B"]
        |tiers = [demo.shared]
        |checked = [demo.where]
        |""".stripMargin
    )
    assertEquals(configured.build.disabled, Some(Set("acyclic", "local-throw")))
    assertEquals(configured.build.enabled, Some(Set("ExplicitResultTypes")))
    assertEquals(configured.build.errors, Some(Set("broad-catch")))
    assertEquals(configured.build.nonfatal, Some(Set("identity-token")))
    assertEquals(configured.build.wildcards, Some(3))
    assertEquals(configured.baseline, Some("findings.tsv"))
    assertEquals(configured.purity, Some("pure.tsv"))
    assertEquals(configured.effects, Some(Map("demo.io" -> Set("input", "output"))))
    assertEquals(configured.concurrent, Some(Set("demo.WorkerPool.run")))
    assertEquals(configured.generated, Some(Set("**/target/generated/**")))
    assertEquals(configured.hot, Some(Set("demo.kernel.**")))
    assertEquals(configured.reflective, Some(Set("demo.rendered.*")))
    assertEquals(configured.intended, Some(Set("demo.A=demo.B")))
    assertEquals(configured.tiers, Some(Set("demo.shared")))
    assertEquals(configured.checked, Some(Set("demo.where")))
  }

  directory.test("the modules left out are read by id at the build level only") { path =>
    assertEquals(read(path, "excluded-modules = [broken, docs]\n").excludedModules, Set("broken", "docs"))
    assertEquals(read(path, "").excludedModules, Set.empty[String])
    assert(failure(path, "projects.demo.excluded-modules = [broken]\n").contains("projects.demo.excluded-modules"))
  }

  directory.test("the rules disabled over generated code are read by id, or all of them with *") { path =>
    assertEquals(
      read(path, "generated-disabled = [duplicate-code, \"*\"]\n").generatedDisabled,
      Some(Set("duplicate-code", "*"))
    )
    assertEquals(read(path, "generated = [\"gen/**\"]\n").generatedDisabled, None)
  }

  directory.test("no rule is disabled over generated code unless the configuration lists some") { path =>
    assertEquals(read(path, "").disabledOverGenerated, Set.empty[String])
    assertEquals(read(path, "").analysis(read(path, "").build).generatedDisabled, Set.empty[String])
    assertEquals(read(path, "generated = [\"gen/**\"]\n").disabledOverGenerated, Set.empty[String])
    assertEquals(read(path, "generated-disabled = [duplicate-code]\n").disabledOverGenerated, Set("duplicate-code"))
    assertEquals(read(path, "generated-disabled = [\"*\"]\n").disabledOverGenerated, Set("*"))
    assertEquals(read(path, "generated-disabled = []\n").disabledOverGenerated, Set.empty[String])
  }

  directory.test("bounded members keep the order they are named in") { path =>
    val configured = read(
      path,
      """bounded = [
        |  { member = "demo.Encoding.operands", max = 4, reason = "at most four operands" },
        |  { member = "demo.Encoding.modifiers", max = 2, reason = "at most two modifiers" }
        |]
        |""".stripMargin
    )
    assertEquals(
      configured.bounded,
      Vector(
        Bound("demo.Encoding.operands", 4, "at most four operands"),
        Bound("demo.Encoding.modifiers", 2, "at most two modifiers")
      )
    )
  }

  directory.test("nesting limits are read and others rejected") { path =>
    assertEquals(read(path, "nesting { depth = 4, size = 30 }\n").nesting, Map("depth" -> 4, "size" -> 30))
    assert(failure(path, "nesting { height = 4 }\n").contains("nesting.height"))
  }

  directory.test("a project resolves its own enabled rules over the build's") { path =>
    val configured = read(
      path,
      """enabled = [ExplicitResultTypes]
        |projects.demo { enabled = [] }
        |""".stripMargin
    )
    assertEquals(configured.resolve("demo").enabled, Some(Set.empty[String]))
    assertEquals(configured.resolve("other").enabled, Some(Set("ExplicitResultTypes")))
  }

  directory.test("a project resolves its own settings over the build's") { path =>
    val configured = read(
      path,
      """disabled = [acyclic]
        |errors = [broad-catch]
        |wildcards = 3
        |projects.demo { disabled = [local-throw], library = true }
        |""".stripMargin
    )
    assertEquals(
      configured.resolve("demo"),
      BonsaiConfiguration.Settings(
        Some(Set("local-throw")),
        None,
        Some(Set("broad-catch")),
        None,
        Some(3),
        Some(true),
        None
      )
    )
    assertEquals(configured.resolve("other"), configured.build)
  }

  directory.test("the option fold is read at either level and defaults to none") { path =>
    assertEquals(read(path, "wildcards = 2\n").build.optionFold, None)
    assertEquals(read(path, "option-fold = fold\n").build.optionFold, Some("fold"))
    assertEquals(read(path, "option-fold = map-get-or-else\n").build.optionFold, Some("map-get-or-else"))
    val configured = read(path, "option-fold = fold\nprojects.demo.option-fold = map-get-or-else\n")
    assertEquals(configured.resolve("demo").optionFold, Some("map-get-or-else"))
    assertEquals(configured.resolve("other").optionFold, Some("fold"))
  }

  directory.test("an option fold that is neither spelling fails the read") { path =>
    val message = failure(path, "option-fold = getOrElse\n")
    assert(message.contains("option-fold must be one of fold, map-get-or-else, not getOrElse"), message)
    assert(failure(path, "projects.demo.option-fold = nope\n").contains("projects.demo.option-fold"))
  }

  directory.test("unknown keys fail the read, naming the keys there are") { path =>
    assert(failure(path, "unknown = 1\n").contains("unknown keys unknown"))
    assert(failure(path, "projects.demo.unknown = 1\n").contains("projects.demo.unknown"))
  }

  directory.test("a configuration that does not parse fails the read with the file") { path =>
    val message = failure(path, "disabled = [\n")
    assert(message.startsWith("bonsai: "), message)
    assert(message.contains(".bonsai.conf"), message)
  }

  directory.test("text rules become manifest lines by their index") { path =>
    val configured = read(
      path,
      """text {
        |  exclude = ["docs/**"]
        |  terms = [{ words = [alpha, beta], message = "no", files = ["*.md"] }]
        |  licences { message = "no licences", level = warn }
        |}
        |""".stripMargin
    )
    assertEquals(
      configured.text,
      Vector(
        "text-exclude\tdocs/**",
        "text\t0\tkind\tterms",
        "text\t0\tfiles\t*.md",
        "text\t0\tmessage\tno",
        "text\t0\twords\talpha",
        "text\t0\twords\tbeta",
        "text\t1\tkind\tlicences",
        "text\t1\tlevel\twarn",
        "text\t1\tmessage\tno licences"
      )
    )
  }

  directory.test("text rules reject fields their kind does not take") { path =>
    assert(failure(path, "text.binary { message = x, pattern = y }\n").contains("text.binary.pattern"))
    assert(failure(path, "text.nothing = 1\n").contains("text.nothing"))
    assert(failure(path, "text.terms = [{ words = [\"a\\tb\"], message = x }]\n").contains("tabs or newlines"))
  }

  test("the options name only the findings the analysis knows") {
    val analysis = Analysis(
      Set("duplicate-code", "acyclic"),
      Set("unused-member"),
      Set("huge-method"),
      Map("demo.io" -> Set("output", "input")),
      Set("demo.run"),
      Set("gen/**"),
      Set("duplicate-code", "unspecialised-function", "*"),
      Set("demo.rendered.*"),
      Set("demo.kernel.**"),
      Set("demo.A=demo.B"),
      Set("demo.shared"),
      Vector(Bound("demo.operands", 4, "four operands")),
      Map("size" -> 30, "depth" -> 4)
    )
    val options = analysis.options(
      Set("duplicate-code", "unused-member", "huge-method"),
      Paths.get("/b/base.tsv").toFile,
      Paths.get("/b/pure.tsv").toFile
    )
    assertEquals(
      options,
      Seq(
        "--disable",
        "duplicate-code",
        "--error",
        "unused-member",
        "--warn",
        "huge-method",
        "--baseline",
        "/b/base.tsv",
        "--purity-lock",
        "/b/pure.tsv",
        "--effects",
        "demo.io=input,output",
        "--concurrent",
        "demo.run",
        "--generated",
        "gen/**",
        "--generated-disable",
        "*",
        "--generated-disable",
        "duplicate-code",
        "--reflective",
        "demo.rendered.*",
        "--hot",
        "demo.kernel.**",
        "--intended",
        "demo.A=demo.B",
        "--tier",
        "demo.shared",
        "--bounded",
        "demo.operands",
        "4",
        "four operands",
        "--nesting",
        "--nesting-depth",
        "4",
        "--nesting-size",
        "30"
      )
    )
  }
}
