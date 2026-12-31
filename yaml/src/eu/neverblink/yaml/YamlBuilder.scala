package eu.neverblink.yaml

/** Builds a tree from events. The events must form one complete node. */
final class YamlBuilder extends YamlSink {
  import YamlBuilder.Open

  // The open collections, and used ones after them that are kept for the next collections
  private var frames = new Array[Open](8)
  private var depth = 0
  private var root: Yaml = null

  override def mappingStart(tag: String = null): Unit = start(isMapping = true, tag)

  override def sequenceStart(tag: String = null): Unit = start(isMapping = false, tag)

  override def mappingEnd(): Unit = end(isMapping = true)

  override def sequenceEnd(): Unit = end(isMapping = false)

  /** Sets the next mapping key. A repeated key keeps its first position and its last value. */
  override def key(name: String): Unit = {
    val top = this.top
    YamlSink.checkKey((top ne null) && top.isMapping, (top ne null) && (top.key ne null))
    if (name eq null) throw new NullPointerException("A key can't be null")
    top.key = name
  }

  override def scalar(text: String, kind: YamlKind, tag: String = null): Unit = {
    Scalars.requireValid(text, kind, tag)
    add(Yaml.Scalar.make(text, kind.ordinal, tag, 0, 0, 0))
  }

  private def top: Open = if (depth == 0) null else frames(depth - 1)

  /** Returns the tree. Throws an exception if the events don't form one complete node. */
  def result(): Yaml = {
    if ((root eq null) || depth > 0) throw new IllegalStateException("The node is not complete")
    root
  }

  private def start(isMapping: Boolean, tag: String): Unit = {
    YamlTag.requireCustom(tag)
    checkValue()
    if (depth == frames.length) frames = java.util.Arrays.copyOf(frames, depth * 2)
    if (frames(depth) eq null) frames(depth) = new Open
    frames(depth).start(isMapping, tag)
    depth += 1
  }

  private def end(isMapping: Boolean): Unit = {
    val top = this.top
    if (top eq null) YamlSink.failEnd()
    YamlSink.checkEnd(isMapping, top.isMapping, top.key ne null)
    depth -= 1
    add(top.result())
  }

  /** Checks that a value can be here. */
  private def checkValue(): Unit = {
    val top = this.top
    if (top eq null) {
      if (root ne null) throw new IllegalStateException("There already is a complete node")
    } else if (top.isMapping && (top.key eq null))
      throw new IllegalStateException("Expected a key before the value")
  }

  private def add(node: Yaml): Unit = {
    checkValue()
    val top = this.top
    if (top eq null) root = node else top.add(node)
  }
}

object YamlBuilder {

  /** The maximum size of an array that is kept for the next collection. */
  private final val MaxIdle = 1024

  private final class Open {
    var isMapping = false
    private var tag: String = null
    private var keys = Yaml.NoKeys
    private var items = Yaml.NoNodes
    private var size = 0
    var key: String = null

    def start(isMapping: Boolean, tag: String): Unit = {
      this.isMapping = isMapping
      this.tag = tag
      size = 0
    }

    def add(node: Yaml): Unit = {
      if (size == items.length) items = java.util.Arrays.copyOf(items, math.max(size * 2, 8))
      items(size) = node
      if (isMapping) {
        if (size >= keys.length) keys = java.util.Arrays.copyOf(keys, items.length)
        keys(size) = key
        key = null
      }
      size += 1
    }

    def result(): Yaml = {
      val nodes = if (size == 0) Yaml.NoNodes else java.util.Arrays.copyOf(items, size)
      val node =
        if (isMapping) {
          val names = if (size == 0) Yaml.NoKeys else java.util.Arrays.copyOf(keys, size)
          Yaml.Mapping.make(names, nodes, tag, 0, 0, null)
        } else new Yaml.Sequence(nodes, tag, 0, 0)
      // Release the nodes
      if (items.length > MaxIdle) {
        items = Yaml.NoNodes
        keys = Yaml.NoKeys
      } else {
        java.util.Arrays.fill(items.asInstanceOf[Array[AnyRef]], 0, size, null)
        if (isMapping) java.util.Arrays.fill(keys.asInstanceOf[Array[AnyRef]], 0, size, null)
      }
      tag = null
      node
    }
  }
}
