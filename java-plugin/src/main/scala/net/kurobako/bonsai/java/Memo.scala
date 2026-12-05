package net.kurobako.bonsai.java

private object Memo {

  /** The value cached for the key, which the cache then holds if it has no answer yet. */
  def apply[K, V](cache: java.util.Map[K, V], key: K)(compute: => V): V =
    if (cache.containsKey(key)) cache.get(key)
    else {
      val value = compute
      cache.put(key, value)
      value
    }
}
