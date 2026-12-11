import java.io.File
import java.nio.file.Path

def derivedName(url: String): String =
  url
    .replaceFirst("/+$", "")
    .replaceFirst("\\.git$", "")
    .replaceFirst(".*[:/]([^/]+/[^/]+)$", "$1")
    .replace("/", "__")

def scriptDirectory: Path = Path.of(sys.props("scala.sources").split(File.pathSeparator).head).toAbsolutePath.getParent
