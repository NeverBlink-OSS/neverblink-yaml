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
    YamlSink.checkKey((top ne null) && top.isMapping, (top ne null) && (top.key ne null))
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
    if (top eq null) YamlSink.failEnd()
    YamlSink.checkEnd(isMapping, top.isMapping, top.key ne null)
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
      top.keys.add(top.key)
      top.items.add(node)
      top.key = null
    } else top.items.add(node)
  }
}

object YamlBuilder {
  private final class Open(val isMapping: Boolean, tag: String) {
    val keys: java.util.ArrayList[String] = if (isMapping) new java.util.ArrayList[String] else null
    val items = new java.util.ArrayList[Yaml]
    var key: String = null

    def result(): Yaml = {
      val nodes = items.toArray(Yaml.NoNodes)
      if (isMapping) Yaml.Mapping.make(keys.toArray(Yaml.NoKeys), nodes, tag, 0, 0, null)
      else new Yaml.Sequence(nodes, tag, 0, 0)
    }
  }
}
