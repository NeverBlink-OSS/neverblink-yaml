package eu.neverblink.yaml

/** Builds trees from the events of a reader. One array holds the nodes of all open collections.
  * When a collection ends, its nodes are copied out of it.
  */
private[yaml] final class TreeBuilder(reader: YamlReader, options: YamlOptions) {
  import TreeBuilder.*

  private var values = new Array[Yaml](32)
  private var valueCount = 0

  // The keys of the open mappings, and their positions
  private var keys = new Array[String](32)
  private var places = new Array[Long](32)
  private var keyCount = 0

  // The open collections
  private var frames = new Array[Frame](8)
  private var depth = 0

  private var table: Array[Int] = null

  private var anchors: java.util.TreeMap[String, Anchor] = null

  /** The number of nodes read so far, as [[sizeOf]] counts them. An alias counts as all nodes of
    * its anchor.
    */
  private var nodes = 0L
  private var aliasedNodes = 0L

  /** Returns the next document, or null at the end of the input. */
  def next(): Yaml =
    if (reader.next() == YamlEvent.StreamEnd) null
    else {
      nodes = 0
      aliasedNodes = 0
      valueCount = 0
      keyCount = 0
      var event = reader.next()
      while (event != YamlEvent.DocumentEnd) {
        read(event)
        event = reader.next()
      }
      val root = values(0)
      values(0) = null
      release()
      root
    }

  /** Releases memory that the next document may not need. */
  private def release(): Unit = {
    anchors = null
    if (values.length > MaxIdle) values = new Array[Yaml](32)
    if (keys.length > MaxIdle) {
      keys = new Array[String](32)
      places = new Array[Long](32)
    }
    if ((table ne null) && table.length > MaxIdle) table = null
  }

  private def read(event: Int): Unit = {
    val expectsKey = depth > 0 && {
      val top = frames(depth - 1)
      top.isMapping && keyCount - top.keys == valueCount - top.values
    }
    event match {
      case YamlEvent.Scalar => if (expectsKey) addKey() else addValue(scalar())
      case YamlEvent.MappingStart =>
        if (expectsKey) fail("A key can't be a mapping")
        open(isMapping = true)
      case YamlEvent.SequenceStart =>
        if (expectsKey) fail("A key can't be a sequence")
        open(isMapping = false)
      case YamlEvent.Alias =>
        if (!options.aliases) fail("Aliases are not allowed here")
        val anchor = if (anchors eq null) null else anchors.get(reader.text)
        if (anchor eq null) fail("There is no anchor with this name before the alias")
        if (anchor.node eq null) fail("An alias can't refer to a node that contains it")
        nodes += anchor.nodes
        aliasedNodes += anchor.nodes
        if (aliasedNodes > options.maxAliasedNodes)
          fail(s"The aliases repeat more than ${options.maxAliasedNodes} nodes")
        if (depth + anchor.height > options.maxDepth)
          fail(s"Collections are nested deeper than ${options.maxDepth} levels")
        if (expectsKey) {
          if (anchor.isMergeKey) failMergeKey()
          anchor.node match {
            case s: Yaml.Scalar if s.tag ne null => fail("A key can't have a custom tag")
            case s: Yaml.Scalar if s.kind != YamlKind.Null => addKey(s.text)
            case _ => fail("A key must be a scalar other than null")
          }
        } else {
          addValue(anchor.node)
          if (depth > 0) frames(depth - 1).addHeight(anchor.height)
        }
      case _ => close()
    }
  }

  private def addValue(node: Yaml): Unit = {
    if (valueCount == values.length) values = java.util.Arrays.copyOf(values, valueCount * 2)
    values(valueCount) = node
    valueCount += 1
  }

  private def addKey(): Unit = {
    val isPlain = reader.style == YamlStyle.Plain && (reader.tag eq null)
    if (isPlain && reader.text == MergeKey) failMergeKey()
    if (isPlain && (reader.anchor eq null)) {
      // Most keys are plain and need no node
      nodes += sizeOf(reader.text, null)
      if (Scalars.kindOf(reader.text) == Scalars.Null) fail("A key can't be null")
    } else {
      val key = scalar()
      if (key.tag ne null) fail("A key can't have a custom tag")
      if (key.kind == YamlKind.Null) fail("A key can't be null")
    }
    addKey(reader.text)
  }

  private def addKey(key: String): Unit = {
    if (keyCount == keys.length) {
      keys = java.util.Arrays.copyOf(keys, keyCount * 2)
      places = java.util.Arrays.copyOf(places, keyCount * 2)
    }
    keys(keyCount) = key
    places(keyCount) = reader.line.toLong << 32 | reader.column
    keyCount += 1
  }

  private def scalar(): Yaml.Scalar = {
    val text = reader.text
    val tag = reader.tag
    val plain = reader.style == YamlStyle.Plain
    var custom: String = null
    val kind =
      if (tag eq null) if (plain) Scalars.kindOf(text) else Scalars.Str
      else
        tag match {
          case YamlTag.NonSpecific | YamlTag.Str => Scalars.Str
          case YamlTag.Int => checkKind(text, Scalars.Int, "an integer")
          case YamlTag.Float =>
            checkKind(text, Scalars.Float, "a decimal number")
          case YamlTag.Bool => checkKind(text, Scalars.Bool, "a boolean")
          case YamlTag.Null => checkKind(text, Scalars.Null, "null")
          case YamlTag.Seq | YamlTag.Map => fail("The tag doesn't match the value")
          case _ =>
            checkTag(tag)
            custom = tag
            Scalars.Str
        }
    val node = Yaml.Scalar.make(text, kind, custom, reader.line, reader.column, reader.width)
    val size = sizeOf(text, custom)
    nodes += size
    if (reader.anchor ne null) {
      val anchor = newAnchor()
      anchor.complete(node, size, height = 0)
      anchor.isMergeKey = plain && (tag eq null) && text == MergeKey
    }
    node
  }

  private def failMergeKey(): Nothing =
    fail(s"Merge keys are not supported. Quote '$MergeKey' to use it as a key")

  private def checkKind(text: String, kind: Int, name: String): Int = {
    if (!Scalars.isValid(text, kind)) fail(s"Expected $name, because of the tag")
    kind
  }

  private def checkTag(tag: String): Unit =
    if (!options.tags(tag)) fail(s"The tag ${YamlError.quote(tag)} is not allowed here")

  private def open(isMapping: Boolean): Unit = {
    if (depth == frames.length) frames = java.util.Arrays.copyOf(frames, depth * 2)
    var frame = frames(depth)
    if (frame eq null) {
      frame = new Frame
      frames(depth) = frame
    }
    depth += 1
    // The new anchor replaces an earlier one with the same name, even inside of this collection
    frame.anchor = if (reader.anchor eq null) null else newAnchor()
    val tag = reader.tag
    frame.tag = tag match {
      case null | YamlTag.NonSpecific => null
      case YamlTag.Map if isMapping => null
      case YamlTag.Seq if !isMapping => null
      case _ if YamlTag.isStandard(tag) => fail("The tag doesn't match the value")
      case _ =>
        checkTag(tag)
        tag
    }
    frame.isMapping = isMapping
    frame.values = valueCount
    frame.keys = keyCount
    frame.nodes = nodes
    frame.height = 0
    frame.line = reader.line
    frame.column = reader.column
    nodes += sizeOf("", frame.tag)
  }

  private def close(): Unit = {
    depth -= 1
    val frame = frames(depth)
    val from = frame.values
    val children =
      if (from == valueCount) Yaml.NoNodes
      else java.util.Arrays.copyOfRange(values, from, valueCount)
    val node =
      if (frame.isMapping) {
        checkUnique(frame.keys)
        val node =
          if (from == valueCount)
            new Yaml.Mapping(Yaml.NoKeys, children, null, frame.tag, frame.line, frame.column)
          else
            new Yaml.Mapping(
              java.util.Arrays.copyOfRange(keys, frame.keys, keyCount),
              children,
              java.util.Arrays.copyOfRange(places, frame.keys, keyCount),
              frame.tag,
              frame.line,
              frame.column,
            )
        java.util.Arrays.fill(keys.asInstanceOf[Array[AnyRef]], frame.keys, keyCount, null)
        keyCount = frame.keys
        node
      } else new Yaml.Sequence(children, frame.tag, frame.line, frame.column)
    frame.tag = null
    // Clear the used part, so that the array doesn't keep earlier documents in memory
    java.util.Arrays.fill(values.asInstanceOf[Array[AnyRef]], from, valueCount, null)
    valueCount = from
    val height = frame.height + 1
    if (frame.anchor ne null) {
      frame.anchor.complete(node, nodes - frame.nodes, height)
      frame.anchor = null
    }
    if (depth > 0) frames(depth - 1).addHeight(height)
    addValue(node)
  }

  /** Creates an anchor with the name in the reader. It replaces an earlier anchor with the same
    * name.
    */
  private def newAnchor(): Anchor = {
    if (!options.aliases) fail("Anchors are not allowed here")
    // On JS, a hash map is slow if the names were chosen to have the same hash
    if (anchors eq null) anchors = new java.util.TreeMap[String, Anchor]
    val anchor = new Anchor
    anchors.put(reader.anchor, anchor)
    anchor
  }

  /** Fails if two keys at or after index `from` are equal. */
  private def checkUnique(from: Int): Unit = {
    val keys = this.keys
    val n = keyCount - from
    if (n <= Keys.Few) {
      var i = from + 1
      while (i < keyCount) {
        val key = keys(i)
        val hash = key.hashCode
        var j = from
        while (j < i) {
          if (keys(j).hashCode == hash && keys(j) == key) failDuplicate(j, i)
          j += 1
        }
        i += 1
      }
    } else {
      val size = Keys.tableSize(n)
      if ((table eq null) || table.length < size) table = new Array[Int](size)
      else java.util.Arrays.fill(table, 0, size, 0)
      val duplicate = Keys.fill(keys, from, keyCount, table, size)
      if (duplicate == Keys.TooSlow) {
        val order = Keys.sort(keys, from, keyCount)
        var i = 1
        while (i < n) {
          val a = from + order(i - 1)
          val b = from + order(i)
          if (keys(a) == keys(b)) failDuplicate(a, b)
          i += 1
        }
      } else if (duplicate != Keys.Unique)
        failDuplicate(keys.indexOf(keys(duplicate), from), duplicate)
    }
  }

  private def failDuplicate(first: Int, second: Int): Nothing =
    throw YamlError(
      s"The key ${YamlError.quote(keys(second))} is already on line ${places(first) >>> 32}",
      (places(second) >>> 32).toInt,
      places(second).toInt,
    )

  private def fail(problem: String): Nothing = throw YamlError(problem, reader.line, reader.column)
}

private object TreeBuilder {

  final val MergeKey = "<<"

  /** The maximum size of an array that is kept for the next document. */
  final val MaxIdle = 16 * 1024

  /** Returns the size of a node for the limit on aliases, without its children. A long text or tag
    * counts as several nodes.
    */
  def sizeOf(text: String, tag: String): Long =
    1L + text.length / 64 + (if (tag eq null) 0 else tag.length / 64)

  /** An open collection. */
  final class Frame {
    var isMapping = false
    var values = 0
    var keys = 0
    var nodes = 0L
    var anchor: Anchor = null
    var tag: String = null
    var line = 0
    var column = 0

    /** The maximum depth of the collections in this one. */
    var height = 0

    def addHeight(child: Int): Unit = if (child > height) height = child
  }

  /** An anchor. Its node is null until the node is complete. */
  final class Anchor {
    var node: Yaml = null

    /** The number of nodes. An alias counts as all nodes of its anchor. */
    var nodes = 0L

    /** The depth of the collections in the node. It is 0 for a scalar and 1 for an empty
      * collection.
      */
    var height = 0

    /** Whether the node is a plain `<<`. */
    var isMergeKey = false

    def complete(node: Yaml, nodes: Long, height: Int): Unit = {
      this.node = node
      this.nodes = nodes
      this.height = height
    }
  }
}
