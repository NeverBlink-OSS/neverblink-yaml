package eu.neverblink.yaml

import java.io.Writer
import scala.annotation.switch

/** Writes events to `out` as YAML. Call [[flush]] after the last event.
  *
  * Collections are in block style with an indentation of two spaces. Strings are plain, or in
  * double quotes if they need quotes. PyYAML, which uses YAML 1.1, reads the same data.
  */
final class YamlWriter private (out: Writer, bufferSize: Int, maxBuffer: Int) extends YamlSink {
  import YamlWriter.*

  def this(out: Writer, bufferSize: Int = 4 * 1024) = this(out, bufferSize, bufferSize)

  // It grows to `maxBuffer` before its text goes to `out`
  private var buffer = new Array[Char](math.max(bufferSize, 16))
  private var pos = 0

  /** Whether each open collection is a mapping, innermost last. */
  private var frames = new Array[Boolean](16)
  private var depth = 0

  private var indent = 0

  /** Whether the last text was `- `. The next entry then goes on the same line. */
  private var afterDash = false

  /** The type of a collection without entries so far. If it stays empty, it is written as `[]` or
    * `{}`.
    */
  private var pending = NoPending
  private var pendingTag: String = null

  override def mappingStart(tag: String = null): Unit = start(PendingMapping, tag)

  override def sequenceStart(tag: String = null): Unit = start(PendingSequence, tag)

  /** Whether the last event was a key. */
  private var afterKey = false

  /** Whether there was a value outside of all collections. */
  private var hasRoot = false

  override def mappingEnd(): Unit = end(isMapping = true)

  override def sequenceEnd(): Unit = end(isMapping = false)

  override def key(name: String): Unit = {
    YamlSink.checkKey(isInMapping, afterKey)
    if (name eq null) throw new NullPointerException("A key can't be null")
    val quoted = Scalars.needsQuotes(name)
    // Values can have these, but replacing them in keys could give two equal keys
    if (quoted && !Scalars.hasOnlyPairs(name))
      throw new IllegalArgumentException("A key can't have an unpaired surrogate")
    afterKey = true
    openPending()
    entryStart()
    if (
      name.length > MaxShortKey &&
      (if (quoted) quotedLength(name) else name.length) > YamlReader.MaxKey
    ) {
      put("? ")
      if (quoted) doubleQuoted(name) else put(name)
      put('\n')
      spaces(indent)
    } else if (quoted) doubleQuoted(name)
    else put(name)
    put(':')
  }

  override def scalar(text: String, kind: YamlKind, tag: String = null): Unit = {
    val plainKind = Scalars.requireValid(text, kind, tag)
    addValue()
    openPending()
    valueStart()
    if (tag ne null) {
      put(tagText(tag))
      put(' ')
    }
    if (plainKind == Scalars.Str)
      if (Scalars.needsQuotes(text)) doubleQuoted(text) else put(text)
    else if (kind == YamlKind.Null) put("null")
    else if (kind == YamlKind.Bool) put(text)
    else if (kind == YamlKind.Float && plainKind == Scalars.Int) {
      // Without the tag, this would be read as an integer
      put("!!float ")
      doubleQuoted(text)
    } else put(Scalars.portableNumber(text, kind.ordinal))
    put('\n')
  }

  /** Writes the buffered text to `out`, and flushes `out`. */
  def flush(): Unit = {
    flushBuffer()
    out.flush()
  }

  private def start(kind: Int, tag: String): Unit = {
    YamlTag.requireCustom(tag)
    addValue()
    openPending()
    pending = kind
    pendingTag = tag
  }

  /** Writes the start of the pending collection. Call it before the first entry. */
  private def openPending(): Unit = if (pending != NoPending) {
    if (depth > 0) {
      if (frames(depth - 1)) {
        tagAfterSpace()
        put('\n')
      } else {
        entryStart()
        put('-')
        if (pendingTag ne null) {
          tagAfterSpace()
          put('\n')
        } else afterDash = true
      }
      indent += 2
    } else if (pendingTag ne null) {
      put(tagText(pendingTag))
      put('\n')
    }
    if (depth == frames.length) frames = java.util.Arrays.copyOf(frames, depth * 2)
    frames(depth) = pending == PendingMapping
    depth += 1
    pending = NoPending
    pendingTag = null
  }

  private def tagAfterSpace(): Unit = if (pendingTag ne null) {
    put(' ')
    put(tagText(pendingTag))
  }

  private def isInMapping: Boolean =
    if (pending != NoPending) pending == PendingMapping else depth > 0 && frames(depth - 1)

  /** Checks that a value can be here. */
  private def addValue(): Unit =
    if (isInMapping) {
      if (!afterKey) throw new IllegalStateException("Expected a key before the value")
      afterKey = false
    } else if (depth == 0 && pending == NoPending) {
      if (hasRoot) throw new IllegalStateException("There already is a complete node")
      hasRoot = true
    }

  private def end(isMapping: Boolean): Unit = {
    if (depth == 0 && pending == NoPending) YamlSink.failEnd()
    YamlSink.checkEnd(isMapping, isInMapping, afterKey)
    if (pending != NoPending) {
      pending = NoPending
      valueStart()
      if (pendingTag ne null) {
        put(tagText(pendingTag))
        put(' ')
        pendingTag = null
      }
      put(if (isMapping) "{}" else "[]")
      put('\n')
    } else {
      depth -= 1
      if (depth > 0) indent -= 2
    }
  }

  /** Writes the space or `- ` before a value on the same line. */
  private def valueStart(): Unit = if (depth > 0) {
    if (!frames(depth - 1)) {
      entryStart()
      put('-')
    }
    put(' ')
  }

  private def entryStart(): Unit =
    if (afterDash) {
      put(' ')
      afterDash = false
    } else spaces(indent)

  private def tagText(tag: String): String =
    if (tag.startsWith(YamlTag.Prefix) && isTagSuffix(tag, YamlTag.Prefix.length))
      "!!".concat(tag.substring(YamlTag.Prefix.length))
    else if (tag.startsWith("!") && isTagSuffix(tag, 1)) tag
    else {
      val sb = new java.lang.StringBuilder("!<")
      tag.getBytes(java.nio.charset.StandardCharsets.UTF_8).foreach { b =>
        if (b > 0 && isTagChar(b.toChar)) sb.append(b.toChar)
        else
          sb.append('%')
            .append(Character.forDigit((b >> 4) & 0xf, 16))
            .append(Character.forDigit(b & 0xf, 16))
      }
      sb.append('>').toString
    }

  private def isTagSuffix(tag: String, from: Int): Boolean =
    from < tag.length && (from until tag.length).forall(i => isTagChar(tag.charAt(i)))

  private def isTagChar(c: Char): Boolean =
    c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c >= '0' && c <= '9' || c == '-' || c == '_' ||
      c == '.' || c == ':' || c == '/' || c == '#' || c == '@' || c == '+'

  private def doubleQuoted(s: String): Unit = {
    put('"')
    val length = s.length
    var i = 0
    while (i < length) {
      // Write all characters before the next one that needs an escape
      val from = i
      while (i < length && !needsEscape(s, i)) i += 1
      put(s, from, i)
      if (i < length) {
        val c = s.charAt(i)
        (c: @switch) match {
          case '"' => put("\\\"")
          case '\\' => put("\\\\")
          case '\n' => put("\\n")
          case '\r' => put("\\r")
          case '\t' => put("\\t")
          case '\b' => put("\\b")
          case '\f' => put("\\f")
          case _ =>
            // An unpaired surrogate can't be encoded as UTF-8
            if (Character.isSurrogate(c)) put('\uFFFD')
            else {
              put("\\u")
              var shift = 12
              while (shift >= 0) {
                put(Character.forDigit((c >> shift) & 0xf, 16))
                shift -= 4
              }
            }
        }
        i += 1
      }
    }
    put('"')
  }

  private def needsEscape(s: String, i: Int): Boolean = {
    val c = s.charAt(i)
    c < ' ' || c == '"' || c == '\\' ||
    c >= '\u007F' && (!Scalars.isPrintable(c) || Character.isSurrogate(c) && !Scalars.isPair(s, i))
  }

  private def quotedLength(s: String): Int = {
    var length = 2
    var i = 0
    while (i < s.length) {
      length += (
        if (!needsEscape(s, i)) 1
        else
          s.charAt(i) match {
            case '"' | '\\' | '\n' | '\r' | '\t' | '\b' | '\f' => 2
            case _ => 6
          }
      )
      i += 1
    }
    length
  }

  private def spaces(n: Int): Unit = {
    var i = n
    while (i > 0) {
      put(' ')
      i -= 1
    }
  }

  private def makeSpace(): Unit =
    if (buffer.length < maxBuffer) buffer = java.util.Arrays.copyOf(buffer, buffer.length * 2)
    else flushBuffer()

  private def put(c: Char): Unit = {
    if (pos == buffer.length) makeSpace()
    buffer(pos) = c
    pos += 1
  }

  private def put(s: String): Unit = put(s, 0, s.length)

  private def put(s: String, from: Int, until: Int): Unit = {
    var i = from
    while (i < until) {
      if (pos == buffer.length) makeSpace()
      val n = math.min(until - i, buffer.length - pos)
      s.getChars(i, i + n, buffer, pos)
      pos += n
      i += n
    }
  }

  private def flushBuffer(): Unit = if (pos > 0) {
    out.write(buffer, 0, pos)
    pos = 0
  }
}

object YamlWriter {

  /** Returns the text of the events that `emit` sends to the writer. This needs less memory than a
    * writer with a `StringWriter`.
    */
  def text(emit: YamlSink => Unit): String = {
    val out = new Parts
    // Most nodes written to a string are small
    val writer = new YamlWriter(out, 256, 8 * 1024)
    emit(writer)
    writer.flush()
    out.toString
  }

  /** Keeps the text as a list of strings, and joins them at the end. Unlike a `StringWriter`, it
    * never copies the text to a larger array.
    */
  private final class Parts extends Writer {
    private var first: String = null
    private var parts: java.util.StringJoiner = null

    override def write(chars: Array[Char], from: Int, length: Int): Unit = {
      val part = new String(chars, from, length)
      if (first eq null) first = part
      else {
        if (parts eq null) {
          parts = new java.util.StringJoiner("")
          parts.add(first)
        }
        parts.add(part)
      }
    }

    override def flush(): Unit = ()

    override def close(): Unit = ()

    override def toString: String =
      if (first eq null) "" else if (parts eq null) first else parts.toString
  }

  private final val NoPending = 0
  private final val PendingMapping = 1
  private final val PendingSequence = 2

  /** A safe length for keys. Such a key is within [[YamlReader.MaxKey]] even if each character
    * needs an escape.
    */
  private final val MaxShortKey = (YamlReader.MaxKey - 2) / 6
}
