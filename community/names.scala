def derivedName(url: String): String =
  url
    .replaceFirst("/+$", "")
    .replaceFirst("\\.git$", "")
    .replaceFirst(".*[:/]([^/]+/[^/]+)$", "$1")
    .replace("/", "__")
