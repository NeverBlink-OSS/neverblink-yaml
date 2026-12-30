package eu.neverblink.yaml

/** Builds a tree from events. The events must form one complete node. */
final class YamlBuilder extends YamlSink {
  import YamlBuilder.Open

  private val open = new java.util.ArrayDeque[Open]
  private var root: Yaml = null

  override def mappingStart(tag: String = null): Unit = start(isMapping = true, tag)

  override def sequenceStart(tag: String = null): Unit = start(isMapping = false, tag)

  override def mappingEnd(): Unit = end(isMapping = true)

  override def sequenceEnd(): Unit = end(isMapping = false)

  /** Sets the next mapping key. A repeated key keeps its first position and its last value. */
  override def key(name: String): Unit = {
    val top = open.peek
    if ((top eq null) || !top.isMapping || (top.key ne null))
      throw new IllegalStateException("A key can't be here")
    if (name eq null) throw new NullPointerException("A key can't be null")
    top.key = name
  }

  override def scalar(text: String, kind: YamlKind, tag: String = null): Unit = {
    Scalars.requireValid(text, kind, tag)
    add(Yaml.Scalar.make(text, kind.ordinal, tag, 0, 0, 0))
  }

  /** Returns the tree. Throws an exception if the events don't form one complete node. */
  def result(): Yaml = {
    if ((root eq null) || !open.isEmpty) throw new IllegalStateException("The node is not complete")
    root
  }

  private def start(isMapping: Boolean, tag: String): Unit = {
    YamlTag.requireCustom(tag)
    checkValue()
    open.push(new Open(isMapping, tag))
  }

  private def end(isMapping: Boolean): Unit = {
    val top = open.peek
    if ((top eq null) || top.isMapping != isMapping || (top.key ne null))
      throw new IllegalStateException("The end of a collection can't be here")
    open.pop()
    add(top.result())
  }

  /** Checks that a value can be here. */
  private def checkValue(): Unit = {
    val top = open.peek
    if (top eq null) {
      if (root ne null) throw new IllegalStateException("There already is a complete node")
    } else if (top.isMapping && (top.key eq null))
      throw new IllegalStateException("Expected a key before the value")
  }

  private def add(node: Yaml): Unit = {
    checkValue()
    val top = open.peek
    if (top eq null) root = node
    else if (top.isMapping) {
      top.entries.put(top.key, node)
      top.key = null
    } else top.items.add(node)
  }
}

object YamlBuilder {
  private final class Open(val isMapping: Boolean, tag: String) {
    val items: java.util.ArrayList[Yaml] = if (isMapping) null else new java.util.ArrayList[Yaml]
    val entries: java.util.LinkedHashMap[String, Yaml] =
      if (isMapping) new java.util.LinkedHashMap[String, Yaml] else null
    var key: String = null

    def result(): Yaml =
      if (isMapping)
        new Yaml.Mapping(
          entries.keySet.toArray(Yaml.NoKeys),
          entries.values.toArray(Yaml.NoNodes),
          null,
          tag,
          0,
          0,
        )
      else new Yaml.Sequence(items.toArray(Yaml.NoNodes), tag, 0, 0)
  }
}
