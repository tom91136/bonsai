/*
rule = FullyQualifiedReference
 */
package fix

import scala.quoted.Quotes

object FullyQualifiedReferenceWildcard {
  object Shadow {
    val Try: Int = 1
  }

  object Disjoint {
    val other: Int = 1
  }

  object FromObject {
    import Shadow.*

    val kept: Int = scala.util.Try(1).getOrElse(0)
  }

  object FromQuotes {
    def check(using quotes: Quotes): Int = {
      import quotes.reflect.*
      val name = TypeRepr.of[Int].show
      scala.util.Try(name.length).getOrElse(0)
    }
  }

  object FromPackage {
    import java.io.*

    val kept: String = File.separator
    val shortened: Long = java.time.Instant.EPOCH.getEpochSecond// assert: FullyQualifiedReference.fully-qualified-reference
  }

  object FromDisjoint {
    import Disjoint.*

    val kept: Int = other
    val shortened: Long = java.time.Instant.EPOCH.getEpochSecond// assert: FullyQualifiedReference.fully-qualified-reference
  }
}
