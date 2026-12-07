package net.kurobako.bonsai.analysis

/** A use of a member by `node`, from inside the method `method` when the code is a method the program runs as such: it
  * is the key `Keys` gives that method. A use in a class body or in inline code has none, and is as live as its node. A
  * `feeding` use reads a field only to compute the value a copy or construction gives that field again, and a `bounded`
  * use combines the field with `min` or `max`, which keeps it within a bound.
  */
case class Use(node: String, method: Option[String] = None, feeding: Boolean = false, bounded: Boolean = false)
