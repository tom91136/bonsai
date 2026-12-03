package net.kurobako.bonsai.sbt

private[sbt] object ModeResolution {
  val Modes: Seq[String] = Seq("relaxed", "strict", "audit")

  def parse(raw: String, source: String): Either[String, String] = {
    val lowered = raw.trim.toLowerCase(java.util.Locale.ROOT)
    if (Modes.contains(lowered)) Right(lowered)
    else Left(s"$source must be one of ${Modes.mkString(", ")}, not $raw")
  }

  def title(mode: String): String = mode match {
    case "relaxed" => "Relaxed"
    case "strict"  => "Strict"
    case "audit"   => "Audit"
    case other     => other
  }

  def fromEnvironment(property: Option[String], env: Option[String], ci: Boolean): Either[String, (String, String)] =
    property match {
      case Some(raw) => parse(raw, "-Dbonsai.mode").map(_ -> "from -Dbonsai.mode")
      case None      =>
        env match {
          case Some(raw) => parse(raw, "BONSAI_MODE").map(_ -> "from BONSAI_MODE")
          case None      => Right(if (ci) ("strict", "from CI") else ("relaxed", "default"))
        }
    }

  def mismatch(active: String, property: Option[String]): Option[String] =
    property.flatMap(raw =>
      parse(raw, "-Dbonsai.mode") match {
        case Left(error)                             => Some(error)
        case Right(requested) if requested != active =>
          Some(
            s"bonsai: requested $requested mode via -Dbonsai.mode, but the build is loaded in $active mode; " +
              s"restart the sbt server or run 'bonsaiCheck $requested'"
          )
        case Right(_) => None
      }
    )

  def describe(active: String, property: Option[String], env: Option[String], ci: Boolean): String =
    fromEnvironment(property, env, ci) match {
      case Right((expected, source)) if expected == active => s"bonsai: $active mode ($source)"
      case _                                               => s"bonsai: $active mode (configured in build)"
    }
}
