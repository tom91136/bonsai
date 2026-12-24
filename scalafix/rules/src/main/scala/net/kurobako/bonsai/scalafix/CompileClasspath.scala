package net.kurobako.bonsai.scalafix

import java.net.URLClassLoader
import scala.meta.io.AbsolutePath

private class CompileClasspath(entries: List[AbsolutePath]) {
  private lazy val loader =
    URLClassLoader(entries.map(_.toURI.toURL).toArray, ClassLoader.getPlatformClassLoader)

  def defines(name: String): Boolean = Option(loader.getResource(s"$name.class")).isDefined

  def close(): Unit = loader.close()
}
