/*
rule = UnsafeUriParsing
 */
package org.http4s {
  final class Uri
  object Uri {
    def unsafeFromString(s: String): Uri = new Uri
  }
  final class MediaType
  object MediaType {
    def unsafeParse(s: String): MediaType = new MediaType
  }
}

package sttp.model {
  final class Uri
  object Uri {
    def unsafeParse(s: String): Uri = new Uri
  }
}
