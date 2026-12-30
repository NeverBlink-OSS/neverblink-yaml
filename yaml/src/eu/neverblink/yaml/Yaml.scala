package eu.neverblink.yaml

import java.io.{Reader, StringWriter, Writer}

/** A node of a YAML document: a [[Yaml.Scalar]], a [[Yaml.Sequence]] or a [[Yaml.Mapping]]. The
  * keys of mappings are strings, so a tree has the same shape as JSON.
  *
  * Nodes don't change. The methods that edit a node return a new one, which shares the rest with
  * the old one:
  *
  * {{{
  * val schema = Yaml.read(text)
  * schema("classes")("Person")("abstract").asBoolean
  *
  * schema + ("name" -> Yaml.string("123")) - "prefixes"
  * schema.updated("prefixes")(_ + ("ex" -> Yaml.string("https://example.org/")))
  * schema.updatedAt("classes", "Person", "abstract")(_ => Yaml.bool(true))
  * }}}
  *
  * Nodes are equal if they have the same content. Their places in the text and the order of keys
  * don't matter.
  *
  * @param tag
  *   the custom tag of the node, such as `!template`, or null. A document can only have the custom
  *   tags that [[YamlOptions.tags]] allows.
  * @param line
  *   the line where the node starts, from 1, or 0 for a node that was not read from text
  * @param column
  *   the column where the node starts, from 1, in UTF-16 units, or 0
  */
sealed abstract class Yaml(val tag: String, val line: Int, val column: Int) {

  /** Returns the length of a scalar on one line, including its quotes, anchor and tag. Returns 0
    * for other nodes.
    */
  def width: Int = 0

  /** Describes the node for messages, such as `a string`. */
  def typeName: String

  // ---- Reading ----

  /** Returns the value of `key`, or `None` if the node isn't a mapping or doesn't have the key. */
  def get(key: String): Option[Yaml] = None

  /** Returns the item at `index`, or `None` if the node isn't a sequence or doesn't have the index.
    */
  def get(index: Int): Option[Yaml] = None

  /** Returns the value of `key`. Throws a [[YamlError]] with the position of this node if there is
    * no value.
    */
  final def apply(key: String): Yaml = this match {
    case m: Yaml.Mapping =>
      val i = m.indexOf(key)
      if (i < 0) fail(s"The key ${YamlError.quote(key)} is missing")
      m.valueAt(i)
    case _ => fail(s"Expected a mapping but found $typeName")
  }

  /** Returns the item at `index`. Throws a [[YamlError]] with the position of this node if there is
    * no item.
    */
  final def apply(index: Int): Yaml = this match {
    case s: Yaml.Sequence =>
      if (index < 0 || index >= s.size) fail(s"There is no item $index among the ${s.size} items")
      s.valueAt(index)
    case _ => fail(s"Expected a sequence but found $typeName")
  }

  /** Returns the text of a string, number or boolean. The text is the same as in the document, such
    * as `1.0`.
    */
  def asString: Option[String] = None

  def asBoolean: Option[Boolean] = None

  /** Returns the value of an integer, or `None` if it doesn't fit in a `Long`. */
  def asLong: Option[Long] = None

  /** Returns the value of an integer, or `None` if it doesn't fit in an `Int`. */
  final def asInt: Option[Int] = asLong.collect { case n if n.isValidInt => n.toInt }

  /** Returns the `Double` nearest to a number. */
  def asDouble: Option[Double] = None

  /** Returns the exact value of a number. Returns `None` for infinity, NaN, and numbers whose
    * precision or absolute scale is more than [[Yaml.MaxDigits]], or whose text has more than
    * `MaxDigits + 16` characters. Without these limits, a calculation could take up all memory.
    */
  def asBigDecimal: Option[BigDecimal] = None

  final def isNull: Boolean = this match {
    case s: Yaml.Scalar => s.kind == YamlKind.Null
    case _ => false
  }

  /** Follows `path` to a node. A string in the path is a key of a mapping, and an integer is an
    * index of a sequence. If a step has no node, the search stops at the last node before it.
    */
  final def at(path: (String | Int)*): Yaml.Found = {
    var node = this
    var steps = 0
    val it = path.iterator
    while (it.hasNext) {
      val next = it.next() match {
        case key: String => node.get(key)
        case index: Int => node.get(index)
      }
      next match {
        case Some(n) =>
          node = n
          steps += 1
        case _ => return Yaml.Found(node, steps, isWhole = false)
      }
    }
    Yaml.Found(node, steps, isWhole = true)
  }

  // ---- Editing ----

  /** Returns a copy of the mapping with this entry. It replaces an entry with the same key, or is
    * added at the end.
    */
  final def +(entry: (String, Yaml)): Yaml.Mapping = {
    val m = mapping
    val i = m.indexOf(entry._1)
    if (i >= 0) m.withValue(i, entry._2)
    else {
      val n = m.size
      val keys = java.util.Arrays.copyOf(m.keyArray, n + 1)
      val values = java.util.Arrays.copyOf(m.valueArray, n + 1)
      keys(n) = Yaml.nonNull(entry._1)
      values(n) = Yaml.nonNull(entry._2)
      val places = if (m.places eq null) null else java.util.Arrays.copyOf(m.places, n + 1)
      new Yaml.Mapping(keys, values, places, tag, line, column)
    }
  }

  /** Returns a copy of the mapping with these entries. Each is added as with `+`. */
  final def ++(entries: Iterable[(String, Yaml)]): Yaml.Mapping = {
    val m = mapping
    Yaml.Mapping.from(m.entries ++ entries, tag, line, column, m)
  }

  /** Returns a copy of the mapping without `key`. */
  final def -(key: String): Yaml.Mapping = {
    val m = mapping
    val i = m.indexOf(key)
    if (i < 0) m
    else
      new Yaml.Mapping(
        Yaml.without(m.keyArray, i),
        Yaml.without(m.valueArray, i),
        if (m.places eq null) null else m.places.patch(i, Nil, 1),
        tag,
        line,
        column,
      )
  }

  /** Returns a copy of the mapping with `f` applied to the value of `key`. Returns the same mapping
    * if the key is absent.
    */
  final def updated(key: String)(f: Yaml => Yaml): Yaml.Mapping = {
    val m = mapping
    val i = m.indexOf(key)
    if (i < 0) m else m.withValue(i, f(m.valueAt(i)))
  }

  /** Returns a copy of the mapping with `key` renamed. The entry keeps its position. Returns the
    * same mapping if the key is absent. Throws a [[YamlError]] if another entry has the new name.
    */
  final def renameKey(key: String, name: String): Yaml.Mapping = {
    val m = mapping
    val i = m.indexOf(key)
    if (i < 0 || key == name) m
    else {
      if (m.indexOf(name) >= 0) fail(s"There already is a key ${YamlError.quote(name)}")
      val keys = m.keyArray.clone()
      keys(i) = Yaml.nonNull(name)
      new Yaml.Mapping(keys, m.valueArray, m.places, tag, line, column)
    }
  }

  /** Returns a copy of the node with `f` applied to the node at `path`. Throws a [[YamlError]] if
    * there is no node at `path`.
    */
  final def updatedAt(path: (String | Int)*)(f: Yaml => Yaml): Yaml = {
    // Find the nodes on the path, then replace each one, starting with the last
    val nodes = path.scanLeft(this)((node, step) =>
      step match {
        case key: String => node(key)
        case index: Int => node(index)
      },
    )
    path.indices.reverse.foldLeft(Yaml.nonNull(f(nodes.last))) { (changed, i) =>
      (nodes(i), path(i)) match {
        case (m: Yaml.Mapping, key: String) => m.withValue(m.indexOf(key), changed)
        case (s: Yaml.Sequence, index: Int) => s.withValue(index, changed)
        case (node, _) => node
      }
    }
  }

  private def mapping: Yaml.Mapping = this match {
    case m: Yaml.Mapping => m
    case _ => fail(s"Expected a mapping but found $typeName")
  }

  private def fail(problem: String): Nothing = throw YamlError(problem, line, column)

  // ---- Writing ----

  /** Writes the node as YAML. */
  final def write: String = {
    val out = new StringWriter
    // Most nodes written to a string are small
    val writer = new YamlWriter(out, 256)
    writer.node(this)
    writer.flush()
    out.toString
  }

  /** Writes the node as YAML to `out`, and flushes `out` but doesn't close it. */
  final def write(out: Writer): Unit = {
    val writer = new YamlWriter(out)
    writer.node(this)
    writer.flush()
  }

  /** Returns the first 1000 characters of the node as YAML. Use [[write]] for the complete text. */
  final override def toString: String = {
    val out = new Yaml.ShortWriter
    try write(out)
    catch { case Yaml.TooLong => () }
    out.toString
  }

  // ---- Equality ----

  // These methods aren't recursive, because a tree from code can be too deep for the stack

  final override def equals(other: Any): Boolean = other match {
    case that: Yaml => (this eq that) || Yaml.areEqual(this, that)
    case _ => false
  }

  final override def hashCode: Int = Yaml.hash(this)
}

object Yaml {

  /** The maximum precision and absolute scale that [[Yaml.asBigDecimal]] accepts. */
  final val MaxDigits = 1000

  // ---- Parsing ----

  /** Reads one document. Empty input gives a YAML null. More than one document is an error. */
  def parse(text: String, options: YamlOptions = YamlOptions.default): Either[YamlError, Yaml] =
    try new Right(read(text, options))
    catch { case e: YamlError => new Left(e) }

  /** Reads one document as [[parse]] does, but throws a [[YamlError]] on failure. */
  def read(text: String, options: YamlOptions = YamlOptions.default): Yaml =
    single(YamlReader(text, options.maxDepth), options)

  /** Reads one document from `in` as [[read]] does. It reads `in` in parts and doesn't close it. */
  def readFrom(in: Reader, options: YamlOptions = YamlOptions.default): Yaml =
    single(YamlReader.from(in, options.maxDepth), options)

  /** Reads a stream of documents. The iterator reads each document in `hasNext` or `next`, which
    * throw a [[YamlError]] on failure.
    */
  def readAll(text: String, options: YamlOptions = YamlOptions.default): Iterator[Yaml] =
    all(YamlReader(text, options.maxDepth), options)

  /** Reads a stream of documents from `in` as [[readAll]] does. It reads `in` in parts and doesn't
    * close it.
    */
  def readAllFrom(in: Reader, options: YamlOptions = YamlOptions.default): Iterator[Yaml] =
    all(YamlReader.from(in, options.maxDepth), options)

  private def single(reader: YamlReader, options: YamlOptions): Yaml = {
    val root = new TreeBuilder(reader, options).next()
    if (root eq null) Scalar.make("", Scalars.Null, null, 1, 1, 0)
    else {
      if (reader.next() != YamlEvent.StreamEnd)
        throw YamlError("Expected one document but found another", reader.line, reader.column)
      root
    }
  }

  private def all(reader: YamlReader, options: YamlOptions): Iterator[Yaml] = {
    val builder = new TreeBuilder(reader, options)
    Iterator.continually(builder.next()).takeWhile(_ ne null)
  }

  // ---- Making nodes ----

  /** Returns a string. The type stays a string for a text such as `12`. */
  def string(value: String): Scalar = Scalar.make(nonNull(value), Scalars.Str, null, 0, 0, 0)

  def bool(value: Boolean): Scalar =
    Scalar.make(if (value) "true" else "false", Scalars.Bool, null, 0, 0, 0)

  def int(value: Long): Scalar = Scalar.make(value.toString, Scalars.Int, null, 0, 0, 0)

  def int(value: BigInt): Scalar = Scalar.make(value.toString, Scalars.Int, null, 0, 0, 0)

  def float(value: Double): Scalar = {
    val text =
      if (value.isNaN) ".nan"
      else if (value.isInfinite) if (value > 0) ".inf" else "-.inf"
      else value.toString
    makeFloat(text)
  }

  def float(value: BigDecimal): Scalar = makeFloat(value.toString)

  // On JS, 1.0 is written as 1
  private def makeFloat(text: String): Scalar = Scalar.make(
    if (Scalars.kindOf(text) == Scalars.Int) text + ".0" else text,
    Scalars.Float,
    null,
    0,
    0,
    0,
  )

  val nullValue: Scalar = Scalar.make("null", Scalars.Null, null, 0, 0, 0)

  def seq(items: Yaml*): Sequence = Sequence.from(items)

  /** Returns a mapping with the entries in this order. A repeated key keeps its first position and
    * its last value.
    */
  def map(entries: (String, Yaml)*): Mapping = Mapping.from(entries)

  // ---- Nodes ----

  /** A string, number, boolean or null. A scalar with a custom tag is always a string.
    *
    * Equality ignores leading zeros in decimal integers, so `012` equals `12`. It doesn't ignore
    * decimal places, so `1.0` doesn't equal `1.00`.
    *
    * @param text
    *   the text of the value as in the document, without quotes and escapes
    */
  final class Scalar private[Yaml] (
      val text: String,
      tag: String,
      line: Int,
      column: Int,
      // The lowest three bits store the kind. The other bits store the width.
      packed: Int,
  ) extends Yaml(tag, line, column) {
    def kind: YamlKind = YamlKind.of(kindOrdinal)

    private[yaml] def kindOrdinal: Int = packed & 7

    override def width: Int = packed >>> 3

    override def typeName: String = kind match {
      case YamlKind.Null => "null"
      case YamlKind.Bool => "a boolean"
      case YamlKind.Int => "an integer"
      case YamlKind.Float => "a number"
      case YamlKind.Str => "a string"
    }

    override def asString: Option[String] = if (kindOrdinal == Scalars.Null) None else Some(text)

    override def asBoolean: Option[Boolean] =
      if (kindOrdinal == Scalars.Bool) Some(isTrue) else None

    /** Returns the text for equality. It is the same for `012` and `12`. */
    private[Yaml] def comparedText: String = {
      val isNumber = kindOrdinal == Scalars.Int || kindOrdinal == Scalars.Float
      if (isNumber && Scalars.kindOf(text) == kindOrdinal)
        Scalars.portableNumber(text, kindOrdinal)
      else text
    }

    private[Yaml] def isTrue: Boolean = text.charAt(0) == 't' || text.charAt(0) == 'T'

    override def asLong: Option[Long] =
      if (kindOrdinal != Scalars.Int) None
      else if (radix == 10) text.toLongOption
      else
        try Some(java.lang.Long.parseLong(text.substring(2), radix))
        catch { case _: NumberFormatException => None }

    override def asDouble: Option[Double] =
      if (kindOrdinal != Scalars.Int && kindOrdinal != Scalars.Float) None
      else if (radix != 10) Some(Scalars.radixToDouble(text))
      else
        text match {
          case ".inf" | ".Inf" | ".INF" | "+.inf" | "+.Inf" | "+.INF" =>
            Some(Double.PositiveInfinity)
          case "-.inf" | "-.Inf" | "-.INF" => Some(Double.NegativeInfinity)
          case ".nan" | ".NaN" | ".NAN" => Some(Double.NaN)
          case number => number.toDoubleOption
        }

    override def asBigDecimal: Option[BigDecimal] =
      if (
        kindOrdinal != Scalars.Int && kindOrdinal != Scalars.Float || text.length > MaxDigits + 16
      )
        None
      else
        try {
          val value =
            if (radix == 10) new java.math.BigDecimal(text)
            else new java.math.BigDecimal(new java.math.BigInteger(text.substring(2), radix))
          if (value.precision > MaxDigits || value.scale > MaxDigits || value.scale < -MaxDigits)
            None
          else Some(BigDecimal.exact(value))
        } catch { case _: NumberFormatException => None }

    private def radix: Int = Scalars.radix(text)
  }

  object Scalar {
    private final val MaxWidth = Int.MaxValue >>> 2

    private[yaml] def make(
        text: String,
        kind: Int,
        tag: String,
        line: Int,
        column: Int,
        width: Int,
    ): Scalar = {
      // The meaning of the text depends on the custom tag, so don't treat it as a number
      val actualKind = if (tag eq null) kind else Scalars.Str
      new Scalar(text, tag, line, column, (if (width > MaxWidth) 0 else width) << 3 | actualKind)
    }

    /** Returns the scalar for a plain text, such as an integer for `12`. */
    def ofPlain(text: String): Scalar = make(text, Scalars.kindOf(text), null, 0, 0, 0)

    /** Returns a string with a custom tag, such as `!template`. Throws an
      * `IllegalArgumentException` for a standard tag.
      */
    def tagged(tag: String, text: String): Scalar = {
      Scalars.requireValid(text, YamlKind.Str, nonNull(tag))
      make(text, Scalars.Str, tag, 0, 0, 0)
    }

    def unapply(node: Scalar): Some[(String, YamlKind)] = Some((node.text, node.kind))
  }

  /** A list of nodes. */
  final class Sequence private[yaml] (
      private[yaml] val valueArray: Array[Yaml],
      tag: String,
      line: Int,
      column: Int,
  ) extends Yaml(tag, line, column) {
    def size: Int = valueArray.length

    def isEmpty: Boolean = valueArray.length == 0

    def items: IndexedSeq[Yaml] =
      scala.collection.immutable.ArraySeq.unsafeWrapArray(valueArray)

    /** Returns the item at `index`, which must be in the sequence. */
    def valueAt(index: Int): Yaml = valueArray(index)

    override def get(index: Int): Option[Yaml] =
      if (index >= 0 && index < valueArray.length) Some(valueArray(index)) else None

    override def typeName: String = "a sequence"

    /** Returns a copy of the sequence with `f` applied to each item. */
    def map(f: Yaml => Yaml): Sequence =
      new Sequence(valueArray.map(item => nonNull(f(item))), tag, line, column)

    /** Returns a copy of the sequence with `item` added at the end. */
    def :+(item: Yaml): Sequence = {
      val values = java.util.Arrays.copyOf(valueArray, valueArray.length + 1)
      values(valueArray.length) = nonNull(item)
      new Sequence(values, tag, line, column)
    }

    private[Yaml] def withValue(index: Int, value: Yaml): Sequence =
      new Sequence(replaced(valueArray, index, value), tag, line, column)
  }

  object Sequence {
    def from(items: Iterable[Yaml]): Sequence = {
      val values = items.toArray
      values.foreach(nonNull)
      new Sequence(values, null, 0, 0)
    }

    def unapply(node: Sequence): Some[IndexedSeq[Yaml]] = Some(node.items)
  }

  /** A list of entries. All keys are different. */
  final class Mapping private[yaml] (
      private[yaml] val keyArray: Array[String],
      private[yaml] val valueArray: Array[Yaml],
      // The position of each key: the line in the upper half and the column in the lower half. It
      // is null if the keys have no positions.
      private[yaml] val places: Array[Long],
      tag: String,
      line: Int,
      column: Int,
  ) extends Yaml(tag, line, column) {

    // Created on the first search in a large mapping. Two threads may both create it, which is
    // safe.
    private var index: Keys = null

    def size: Int = keyArray.length

    def isEmpty: Boolean = keyArray.length == 0

    def keys: IndexedSeq[String] =
      scala.collection.immutable.ArraySeq.unsafeWrapArray(keyArray)

    /** Returns the entries, in the order of the document. */
    def entries: Iterator[(String, Yaml)] =
      Iterator.tabulate(keyArray.length)(i => (keyArray(i), valueArray(i)))

    /** Calls `f` with the key and value of each entry. It allocates no pairs. */
    inline def foreachEntry(inline f: (String, Yaml) => Unit): Unit = {
      var i = 0
      while (i < size) {
        f(keyAt(i), valueAt(i))
        i += 1
      }
    }

    /** Returns the key of the entry at `index`, which must be in the mapping. */
    def keyAt(index: Int): String = keyArray(index)

    /** Returns the key of the entry at `index` as a string node with the position of the key. */
    def keyNode(index: Int): Scalar =
      Scalar.make(keyArray(index), Scalars.Str, null, keyLine(index), keyColumn(index), 0)

    /** Returns the key of the entry at `index` as a plain scalar with the position of the key. For
      * example, the key `12` is an integer, even if it has quotes in the document.
      */
    def plainKeyNode(index: Int): Scalar = {
      val key = keyArray(index)
      Scalar.make(key, Scalars.kindOf(key), null, keyLine(index), keyColumn(index), 0)
    }

    /** Returns the value of the entry at `index`, which must be in the mapping. */
    def valueAt(index: Int): Yaml = valueArray(index)

    /** Returns the line of the key at `index`, from 1, or 0 if it was not read from text. */
    def keyLine(index: Int): Int = if (places eq null) 0 else (places(index) >>> 32).toInt

    /** Returns the column of the key at `index`, from 1, or 0 if it was not read from text. */
    def keyColumn(index: Int): Int = if (places eq null) 0 else places(index).toInt

    /** Returns the index of the entry with `key`, or -1 if it is absent. */
    def indexOf(key: String): Int = {
      val keys = keyArray
      if (keys.length <= Keys.Few) {
        var i = 0
        while (i < keys.length && keys(i) != key) i += 1
        if (i == keys.length) -1 else i
      } else {
        var index = this.index
        if (index eq null) {
          index = Keys(keys)
          this.index = index
        }
        index.find(keys, key)
      }
    }

    def contains(key: String): Boolean = indexOf(key) >= 0

    override def get(key: String): Option[Yaml] = {
      val i = indexOf(key)
      if (i < 0) None else Some(valueArray(i))
    }

    override def typeName: String = "a mapping"

    /** Returns a copy of the mapping with `f` applied to each entry. The result of `f` is the new
      * value.
      */
    def mapValues(f: (String, Yaml) => Yaml): Mapping = {
      val values = new Array[Yaml](size)
      var i = 0
      while (i < values.length) {
        values(i) = nonNull(f(keyArray(i), valueArray(i)))
        i += 1
      }
      new Mapping(keyArray, values, places, tag, line, column)
    }

    /** Returns a copy of the mapping with only the entries that satisfy `f`. */
    def filter(f: (String, Yaml) => Boolean): Mapping = {
      val kept = keyArray.indices.filter(i => f(keyArray(i), valueArray(i))).toArray
      new Mapping(
        kept.map(keyArray(_)),
        kept.map(valueArray(_)),
        if (places eq null) null else kept.map(places(_)),
        tag,
        line,
        column,
      )
    }

    private[Yaml] def withValue(index: Int, value: Yaml): Mapping =
      new Mapping(keyArray, replaced(valueArray, index, value), places, tag, line, column)
  }

  object Mapping {
    val empty: Mapping = new Mapping(NoKeys, NoNodes, null, null, 0, 0)

    /** Returns a mapping with the entries in this order. A repeated key keeps its first position
      * and its last value.
      */
    def from(entries: IterableOnce[(String, Yaml)]): Mapping = from(entries, null, 0, 0, empty)

    /** Returns a mapping with the entries in this order.
      *
      * @param old
      *   the original mapping. Its entries come first in `entries`, and their keys keep their
      *   positions in the text.
      */
    private[Yaml] def from(
        entries: IterableOnce[(String, Yaml)],
        tag: String,
        line: Int,
        column: Int,
        old: Mapping,
    ): Mapping = {
      val keys = new java.util.ArrayList[String]
      val values = new java.util.ArrayList[Yaml]
      entries.iterator.foreach { (key, value) =>
        keys.add(nonNull(key))
        values.add(nonNull(value))
      }
      make(keys.toArray(NoKeys), values.toArray(NoNodes), tag, line, column, old.places)
    }

    /** Returns a mapping with these entries. A repeated key keeps its first position and its last
      * value. The first keys have the positions in `oldPlaces`, unless it is null.
      */
    private[yaml] def make(
        keys: Array[String],
        values: Array[Yaml],
        tag: String,
        line: Int,
        column: Int,
        oldPlaces: Array[Long],
    ): Mapping = {
      val n = keys.length
      val table = new Array[Int](Keys.tableSize(n))
      var size = n
      if (Keys.fill(keys, 0, n, table, table.length) != Keys.Unique) {
        // Find the repeated keys, which are next to each other when sorted
        val order = Keys.sort(keys, 0, n)
        val isRepeated = new Array[Boolean](n)
        var i = 0
        while (i < n) {
          val first = order(i)
          i += 1
          while (i < n && keys(order(i)) == keys(first)) {
            values(first) = values(order(i))
            isRepeated(order(i)) = true
            i += 1
          }
        }
        size = 0
        i = 0
        while (i < n) {
          if (!isRepeated(i)) {
            keys(size) = keys(i)
            values(size) = values(i)
            size += 1
          }
          i += 1
        }
      }
      new Mapping(
        if (size == n) keys else java.util.Arrays.copyOf(keys, size),
        if (size == n) values else java.util.Arrays.copyOf(values, size),
        if (oldPlaces eq null) null else java.util.Arrays.copyOf(oldPlaces, size),
        tag,
        line,
        column,
      )
    }

    def unapply(node: Mapping): Some[Iterator[(String, Yaml)]] = Some(node.entries)
  }

  /** The result of [[Yaml.at]].
    *
    * @param node
    *   the last existing node on the path
    * @param steps
    *   the number of steps from the root to `node`
    * @param isWhole
    *   whether `node` is at the end of the path
    */
  final case class Found(node: Yaml, steps: Int, isWhole: Boolean)

  // ---- Helpers ----

  private[yaml] val NoNodes = new Array[Yaml](0)
  private[yaml] val NoKeys = new Array[String](0)

  private def nonNull[T <: AnyRef](value: T): T = {
    if (value eq null) throw new NullPointerException("Use Yaml.nullValue for null")
    value
  }

  private def without[T <: AnyRef](array: Array[T], index: Int): Array[T] = {
    val result = java.util.Arrays.copyOf(array, array.length - 1)
    System.arraycopy(array, index + 1, result, index, array.length - index - 1)
    result
  }

  private def replaced(array: Array[Yaml], index: Int, value: Yaml): Array[Yaml] = {
    val result = array.clone()
    result(index) = nonNull(value)
    result
  }

  private def areEqual(a: Yaml, b: Yaml): Boolean = {
    val left = new java.util.ArrayDeque[Yaml]
    val right = new java.util.ArrayDeque[Yaml]
    left.push(a)
    right.push(b)
    while (!left.isEmpty) {
      val x = left.pop()
      val y = right.pop()
      if (x ne y) {
        if (x.tag != y.tag) return false
        x match {
          case s: Scalar =>
            y match {
              case t: Scalar if s.kindOrdinal == t.kindOrdinal =>
                if (s.kindOrdinal == Scalars.Bool) { if (s.isTrue != t.isTrue) return false }
                else if (
                  s.kindOrdinal != Scalars.Null && s.text != t.text && s.comparedText != t.comparedText
                ) return false
              case _ => return false
            }
          case s: Sequence =>
            y match {
              case t: Sequence if s.size == t.size =>
                var i = 0
                while (i < s.size) {
                  left.push(s.valueAt(i))
                  right.push(t.valueAt(i))
                  i += 1
                }
              case _ => return false
            }
          case m: Mapping =>
            y match {
              case n: Mapping if m.size == n.size =>
                var i = 0
                while (i < m.size) {
                  // Usually the order of the keys is the same
                  val j = if (m.keyAt(i) == n.keyAt(i)) i else n.indexOf(m.keyAt(i))
                  if (j < 0) return false
                  left.push(m.valueAt(i))
                  right.push(n.valueAt(j))
                  i += 1
                }
              case _ => return false
            }
        }
      }
    }
    true
  }

  /** Returns the sum of the hashes of all nodes. Each hash includes the path to the node. A sum
    * doesn't depend on the order of keys.
    */
  private def hash(root: Yaml): Int = {
    val nodes = new java.util.ArrayDeque[Yaml]
    val paths = new java.util.ArrayDeque[Integer]
    nodes.push(root)
    paths.push(1)
    var sum = 0
    while (!nodes.isEmpty) {
      val node = nodes.pop()
      val path = paths.pop().intValue
      val content = node match {
        case s: Scalar =>
          if (s.kindOrdinal == Scalars.Null) 1
          else if (s.kindOrdinal == Scalars.Bool) if (s.isTrue) 3 else 2
          else s.comparedText.hashCode * 31 + s.kindOrdinal
        case s: Sequence =>
          var i = 0
          while (i < s.size) {
            nodes.push(s.valueAt(i))
            paths.push(mix(path, i))
            i += 1
          }
          4
        case m: Mapping =>
          var i = 0
          while (i < m.size) {
            nodes.push(m.valueAt(i))
            paths.push(mix(path, m.keyAt(i).hashCode))
            i += 1
          }
          5
      }
      sum += mix(path, if (node.tag eq null) content else mix(content, node.tag.hashCode))
    }
    sum
  }

  private def mix(a: Int, b: Int): Int = {
    val h = (a * 31 + b) * 0x9e3779b9
    h ^ (h >>> 15)
  }

  /** Keeps the first 1000 characters and ignores the others. */
  private final class ShortWriter extends Writer {
    private val sb = new java.lang.StringBuilder

    override def write(chars: Array[Char], from: Int, length: Int): Unit = {
      val space = 1000 - sb.length
      sb.append(chars, from, math.min(length, space))
      if (length > space) {
        sb.append('…')
        throw TooLong
      }
    }

    override def flush(): Unit = ()

    override def close(): Unit = ()

    override def toString: String = sb.toString
  }

  private object TooLong extends RuntimeException(null, null, false, false)
}
