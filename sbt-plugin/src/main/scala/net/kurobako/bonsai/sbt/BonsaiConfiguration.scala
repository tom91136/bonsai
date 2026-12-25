package net.kurobako.bonsai.sbt

import net.kurobako.bonsai.configuration.BonsaiConfiguration as Reader
import sbt.*

/** `.bonsai.conf`, read by the reader the sbt plugin shares with the other tools, which fails the build with its
  * message.
  */
object BonsaiConfiguration {

  type Analysis      = Reader.Analysis
  type Bound         = Reader.Bound
  type Configuration = Reader.Configuration
  type Settings      = Reader.Settings

  val Analysis: Reader.Analysis.type           = Reader.Analysis
  val Bound: Reader.Bound.type                 = Reader.Bound
  val Configuration: Reader.Configuration.type = Reader.Configuration
  val Settings: Reader.Settings.type           = Reader.Settings
  val FileName: String                         = ".bonsai.conf"
  val DefaultBaseline: String                  = Reader.DefaultBaseline
  val DefaultPurity: String                    = Reader.DefaultPurity
  val OptionFolds: Seq[String]                 = Reader.OptionFolds

  def read(file: File): Configuration =
    try Reader.read(file)
    catch { case error: Reader.ConfigurationError => Compat.fail(error.getMessage) }

  def stale(file: File, loaded: Configuration): Option[String] =
    if (scala.util.Try(Reader.read(file)).toOption.contains(loaded)) None
    else Some(s"bonsai: $file changed after the build loaded it; run `reload` to apply it")
}
