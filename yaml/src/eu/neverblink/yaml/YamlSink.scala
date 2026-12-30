package eu.neverblink.yaml

/** Receives a YAML document as events. In a mapping, call [[key]] before each value. The methods
  * throw an `IllegalStateException` if an event is out of order.
  *
  * A tag must be null or a custom tag, such as `!template`. The methods throw an
  * `IllegalArgumentException` for other tags.
  */
trait YamlSink {
  def mappingStart(tag: String = null): Unit
  def mappingEnd(): Unit
  def sequenceStart(tag: String = null): Unit
  def sequenceEnd(): Unit

  /** Adds the key of the next value.
    *
    * Use each key only once in a mapping. For a repeated key, [[YamlBuilder]] keeps the last value.
    * [[YamlWriter]] writes both values, and the reader then refuses the document. The writer
    * doesn't check this, because it would have to keep all keys in memory.
    */
  def key(name: String): Unit

  /** Adds a scalar. Throws an `IllegalArgumentException` if there is no custom tag and `text` is
    * not valid for `kind`.
    *
    * @param text
    *   the text of the value
    * @param kind
    *   the type of the value. With a custom tag, it is ignored and the value is a string.
    * @param tag
    *   a custom tag or null
    */
  def scalar(text: String, kind: YamlKind, tag: String = null): Unit

  /** Adds a string, or a YAML null if `value` is null. */
  final def string(value: String): Unit =
    if (value eq null) nullValue() else scalar(value, YamlKind.Str)

  final def bool(value: Boolean): Unit = scalar(if (value) "true" else "false", YamlKind.Bool)

  final def int(value: Long): Unit = scalar(value.toString, YamlKind.Int)

  final def nullValue(): Unit = scalar("null", YamlKind.Null)

  /** Adds a complete node. */
  final def node(root: Yaml): Unit = {
    if (root eq null) throw new NullPointerException("Use Yaml.nullValue for null")
    // The open collections, and the index of the next child in each. This isn't recursive, because
    // a tree from code can be too deep for the stack.
    var open: Array[Yaml] = null
    var next: Array[Int] = null
    var depth = 0

    var node = root
    while (node ne null) {
      node match {
        case s: Yaml.Scalar => scalar(s.text, s.kind, s.tag)
        case _ =>
          if (open eq null) {
            open = new Array[Yaml](8)
            next = new Array[Int](8)
          } else if (depth == open.length) {
            open = java.util.Arrays.copyOf(open, depth * 2)
            next = java.util.Arrays.copyOf(next, depth * 2)
          }
          open(depth) = node
          next(depth) = 0
          depth += 1
          if (node.isInstanceOf[Yaml.Mapping]) mappingStart(node.tag) else sequenceStart(node.tag)
      }
      node = null
      while ((node eq null) && depth > 0) {
        val top = depth - 1
        val i = next(top)
        next(top) = i + 1
        open(top) match {
          case m: Yaml.Mapping =>
            if (i < m.size) {
              key(m.keyAt(i))
              node = m.valueAt(i)
            } else {
              mappingEnd()
              depth = top
            }
          case s: Yaml.Sequence =>
            if (i < s.size) node = s.valueAt(i)
            else {
              sequenceEnd()
              depth = top
            }
          case _: Yaml.Scalar => depth = top
        }
      }
    }
  }
}

private object YamlSink {

  /** Throws an exception if there can't be a key here. */
  def checkKey(isInMapping: Boolean, afterKey: Boolean): Unit =
    if (!isInMapping) throw new IllegalStateException("A key can only be in a mapping")
    else if (afterKey) throw new IllegalStateException("Expected a value after the key")

  def failEnd(): Nothing = throw new IllegalStateException("There is no open collection to end")

  /** Throws an exception if the open collection can't end.
    *
    * @param isMapping
    *   whether the end event is for a mapping
    * @param isInMapping
    *   whether the open collection is a mapping
    * @param afterKey
    *   whether the last event was a key
    */
  def checkEnd(isMapping: Boolean, isInMapping: Boolean, afterKey: Boolean): Unit =
    if (afterKey) throw new IllegalStateException("Expected a value after the key")
    else if (isMapping != isInMapping)
      throw new IllegalStateException(
        if (isInMapping) "Expected the end of a mapping" else "Expected the end of a sequence",
      )
}
