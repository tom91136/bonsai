package net.kurobako.bonsai.scalafix

import java.net.URLClassLoader
import scala.meta.io.AbsolutePath
import scala.util.control.NonFatal

private class CompileClasspath(entries: List[AbsolutePath]) {
  private lazy val loader =
    URLClassLoader(entries.map(_.toURI.toURL).toArray, ClassLoader.getPlatformClassLoader)

  def defines(name: String): Boolean = Option(loader.getResource(s"${name.replace('.', '/')}.class")).isDefined

  def load(name: String): Option[Class[?]] =
    try Some(Class.forName(name, false, loader))
    catch {
      case NonFatal(_) | _: LinkageError => None
    }

  def close(): Unit = loader.close()
}
