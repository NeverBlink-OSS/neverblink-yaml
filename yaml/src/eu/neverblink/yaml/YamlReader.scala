package eu.neverblink.yaml

import java.io.Reader
import java.nio.ByteBuffer
import java.nio.charset.CharacterCodingException
import java.nio.charset.StandardCharsets.UTF_8
import scala.annotation.switch

/** Reads YAML 1.2 as a stream of events. Each call of [[next]] reads one event.
  *
  * The reader supports all of YAML 1.2, including anchors, tags and streams of documents. The
  * default nesting limit is 256 levels. A prefix in a `%TAG` directive can have at most 256
  * characters. Use [[Yaml.parse]] to read a document as a tree with the same structure as JSON.
  *
  * The fields of the reader have the details of the last event. The reader keeps the current line,
  * the current scalar and the open collections in memory. It also keeps the tag handles of the
  * document and a cache of short strings.
  *
  * [[next]] throws a [[YamlError]] if the input is not valid YAML. Don't use the reader after an
  * error.
  */
final class YamlReader private (
    private var string: String,
    private var in: Reader,
    maxDepth: Int,
) {
  import YamlReader.*

  // ---- The last event ----

  /** The text of a scalar, or the anchor name of an alias. It is null for other events. */
  var text: String = null

  /** The style of the last scalar: one of the constants in [[YamlStyle]]. */
  var style: Int = 0

  /** The anchor of the last node, or null. */
  var anchor: String = null

  /** The full tag of the last node, such as `tag:yaml.org,2002:int` or `!local`. It is null for a
    * node without a tag.
    */
  var tag: String = null

  /** The line of the event, from 1. A node starts at its anchor or tag if they are on the same line
    * as its content.
    */
  var line: Int = 0

  /** The column of the event in UTF-16 units, from 1. */
  var column: Int = 0

  /** The length of a scalar or alias on one line, including its anchor and tag. It is 0 for other
    * events.
    */
  var width: Int = 0

  /** Whether the document has a `---` for its start event, or a `...` for its end event. */
  var explicit: Boolean = false

  // ---- Input ----

  // The current line and the input after it. Each line ends with `\n`, which replaces `\r` and is
  // added at the end of the input. Loops over a line therefore need no bounds check.
  private var buf: Array[Char] = new Array[Char](
    if (string ne null) math.min(string.length + 2, BufferSize) else BufferSize,
  )
  private var stringPos = 0
  private var limit = 0

  /** The start of the next line. */
  private var nextStart = 0

  // Whether the current line ends with `\r`. A `\n` after it is only read with the next line,
  // because reading could block if the input is a stream that stays open.
  private var afterReturn = false

  // ---- The current line ----

  private var lineNo = 0
  private var lineStart = 0
  private var lineEnd = 0

  /** Whether the line has a character that is only allowed in quotes. */
  private var hasSpecial = false

  /** Whether the line has a `]` or `}` with a `:` after it, so it may have a collection as a key.
    */
  private var mayHaveFlowKey = false

  private var eof = false

  /** The next character to read. */
  private var pos = 0

  /** The number of spaces before the content of the line. After an indicator, as in `- - a`, it is
    * the column of the nested collection.
    */
  private var indent = 0

  /** Whether there is a tab before the content of the line. */
  private var tabbed = false

  /** Whether the line is a document marker: [[NoMarker]], [[StartMarker]] or [[EndMarker]]. */
  private var marker = NoMarker

  /** The empty lines before the current one, and whether there was a comment among them. */
  private var blankLines = 0
  private var sawComment = false

  // ---- Open collections ----

  private var kinds = new Array[Int](16)
  private var indents = new Array[Int](16)
  private var depth = 0

  /** The minimum indentation of lines in the current flow collection. */
  private var flowMin = 0

  /** The position of the outermost flow collection. */
  private var flowLine = 0
  private var flowColumn = 0

  /** Whether the last node in a flow collection ends with a quote or a bracket. A `:` after such a
    * key needs no space.
    */
  private var afterJson = false

  /** The position after the last anchor or tag. */
  private var propertiesLine = 0
  private var propertiesEnd = 0

  // ---- A key that is returned after the start event of its mapping ----

  private var pending = NoPending
  private var pendingText: String = null
  private var pendingStyle = 0
  private var pendingAnchor: String = null
  private var pendingTag: String = null
  private var pendingColumn = 0
  private var pendingWidth = 0

  // ---- Documents ----

  /** Whether the current line is complete and the next one is still unread. */
  private var betweenLines = true

  /** Whether a document may start without `---`, and directives are allowed. */
  private var bare = true

  /** The prefixes of the tag handles from `%TAG` directives, or null if there are none. */
  private var handles: java.util.TreeMap[String, String] = null

  /** A cache of short strings, indexed by a hash of a few characters. Repeated keys and values
    * share one string. It has 64 or 4096 slots.
    */
  private val strings = new Array[String](
    if ((string ne null) && string.length < 4096) 64 else 4096,
  )

  private var builder: java.lang.StringBuilder = null

  /** Reads the next event. Returns one of the constants in [[YamlEvent]]. At the end of the input,
    * each call returns [[YamlEvent.StreamEnd]].
    */
  def next(): Int = {
    text = null
    if (pending != NoPending) nextPending()
    else if (depth == 0) document()
    else {
      anchor = null
      tag = null
      val top = depth - 1
      (kinds(top): @switch) match {
        case BlockMapKey => blockMapKey(indents(top))
        case BlockMapValue =>
          kinds(top) = BlockMapKey
          blockNode(indents(top), Inline, dashAtParent = true)
        case BlockSeq => blockSeqEntry(indents(top))
        case BlockMapExplicitValue =>
          kinds(top) = BlockMapKey
          if (atEntry(indents(top)) && buf(pos) == ':' && isBlank(buf(pos + 1))) {
            pos += 1
            blockNode(indents(top), Compact, dashAtParent = true)
          } else empty()
        case FlowSeqEntry => flowSeqEntry()
        case FlowSeqAfter =>
          if (flowSpace() == ',') {
            pos += 1
            kinds(top) = FlowSeqEntry
            flowSeqEntry()
          } else if (buf(pos) == ']') flowEnd(YamlEvent.SequenceEnd)
          else fail("Expected ',' or ']'")
        case FlowMapKey => flowMapKey()
        case FlowMapColon => flowColon(FlowMapAfter)
        case FlowMapAfter =>
          if (flowSpace() == ',') {
            pos += 1
            kinds(top) = FlowMapKey
            flowMapKey()
          } else if (buf(pos) == '}') flowEnd(YamlEvent.MappingEnd)
          else fail("Expected ',' or '}'")
        case FlowPairKey =>
          kinds(top) = FlowPairColon
          flowNode(entry = false)
        case FlowPairColon => flowColon(FlowPairEnd)
        case FlowPairValue =>
          kinds(top) = FlowPairEnd
          flowNode(entry = false)
        case FlowPairEnd =>
          depth = top
          at(pos)
          YamlEvent.MappingEnd
        case RootAfterMarker =>
          kinds(top) = RootEnd
          blockNode(-1, Inline, dashAtParent = false)
        case RootAtContent =>
          kinds(top) = RootEnd
          blockNode(-1, Fresh, dashAtParent = false)
        case _ => documentEnd()
      }
    }
  }

  // ---- Documents ----

  private def document(): Int = {
    anchor = null
    tag = null
    if (betweenLines) {
      betweenLines = false
      nextContent()
    }
    while (marker == EndMarker) {
      pos += 3
      finishLine()
      bare = true
    }
    if (eof) {
      at(pos)
      return YamlEvent.StreamEnd
    }
    handles = null
    val directives = bare && buf(pos) == '%' && pos == lineStart
    if (directives) readDirectives()
    at(pos)
    explicit = marker == StartMarker
    if (explicit) {
      pos += 3
      push(RootAfterMarker, -1)
    } else if (directives) fail("Expected '---' after the directives")
    else push(RootAtContent, -1)
    YamlEvent.DocumentStart
  }

  private def documentEnd(): Int = {
    if (!eof && marker == NoMarker) fail("Expected the end of the document")
    at(pos)
    explicit = marker == EndMarker
    bare = explicit
    if (explicit) {
      pos += 3
      checkLineEnd()
      // Don't read the next line yet. Reading could block if the input is a stream that stays open.
      betweenLines = true
    }
    depth = 0
    YamlEvent.DocumentEnd
  }

  private def readDirectives(): Unit = {
    var version = false
    while (!eof && buf(pos) == '%' && pos == lineStart) {
      checkUnquoted(pos, lineEnd)
      pos += 1
      val nameStart = pos
      val name = word()
      if (name == "YAML") {
        if (version) fail("There is more than one %YAML directive", nameStart)
        version = true
        skipBlanks()
        val from = pos
        val major = digits()
        if (buf(pos) != '.') fail("Expected a version such as 1.2", from)
        pos += 1
        digits()
        if (!isBlank(buf(pos))) fail("Expected a version such as 1.2", from)
        if (major != "1") fail("This version of YAML is not supported", from)
      } else if (name == "TAG") {
        skipBlanks()
        val from = pos
        val handle = word()
        if (!isHandle(handle)) fail("Expected a tag handle such as '!e!'", from)
        skipBlanks()
        val prefixStart = pos
        val prefix = if (isFlowIndicator(buf(pos))) "" else tagChars(verbatim = true)
        if (prefix.isEmpty || !isBlank(buf(pos))) fail("Expected a tag prefix", prefixStart)
        if (isLongerThan(prefix, MaxTagPrefix))
          fail(s"The tag prefix has more than $MaxTagPrefix characters", prefixStart)
        // On JS, a hash map is slow if the keys were chosen to have the same hash
        if (handles eq null) handles = new java.util.TreeMap[String, String]
        if (handles.put(handle, prefix) ne null) fail("The tag handle is declared twice", from)
      } else {
        // Other directives are reserved, and a reader must ignore them
        if (name.isEmpty) fail("Expected the name of a directive", nameStart)
        while (skipBlanks() != '\n' && buf(pos) != '#') word()
      }
      finishLine()
    }
  }

  /** Reads up to the next blank. */
  private def word(): String = {
    val from = pos
    while (!isBlank(buf(pos))) pos += 1
    new String(buf, from, pos - from)
  }

  private def digits(): String = {
    val from = pos
    while (isDigit(buf(pos))) pos += 1
    if (pos == from) fail("Expected a version such as 1.2")
    new String(buf, from, pos - from)
  }

  private def isHandle(s: String): Boolean =
    s == "!" || s.length >= 2 && s.charAt(0) == '!' && s.charAt(s.length - 1) == '!' && {
      var i = 1
      while (i < s.length - 1 && isWordChar(s.charAt(i))) i += 1
      i == s.length - 1
    }

  // ---- Block collections ----

  /** Returns whether the current line has an entry of a block collection with indentation `n`. */
  private def atEntry(n: Int): Boolean = !eof && marker == NoMarker && indent == n && !tabbed

  private def blockSeqEntry(n: Int): Int =
    if (atEntry(n) && buf(pos) == '-' && isBlank(buf(pos + 1))) {
      pos += 1
      blockNode(n, Compact, dashAtParent = false)
    } else {
      if (indent > n) failIndent(n.toString, indent)
      blockEnd(YamlEvent.SequenceEnd)
    }

  private def blockEnd(event: Int): Int = {
    depth -= 1
    at(pos)
    event
  }

  private def blockMapKey(n: Int): Int =
    if (!atEntry(n)) {
      if (indent >= n && !eof && marker == NoMarker) failIndent(n.toString, indent)
      blockEnd(YamlEvent.MappingEnd)
    } else {
      val top = depth - 1
      val c = buf(pos)
      if (c == '?' && isBlank(buf(pos + 1))) {
        pos += 1
        kinds(top) = BlockMapExplicitValue
        blockNode(n, Compact, dashAtParent = true)
      } else {
        val from = pos
        val startColumn = from - lineStart + 1
        var colon = c == ':' && isBlank(buf(pos + 1))
        if (!colon && (c == '&' || c == '!')) {
          properties(flow = false)
          colon = buf(pos) == ':' && isBlank(buf(pos + 1))
        }
        if (colon) {
          checkKeyLength(from)
          emptyAt(lineNo, startColumn)
          kinds(top) = BlockMapValue
          pos += 1
          YamlEvent.Scalar
        } else {
          val event = (buf(pos): @switch) match {
            case '[' | '{' =>
              if (!mayHaveFlowKey || !isFlowKey(from, block = true)) failKey()
              kinds(top) = BlockMapFlowKey
              val event = flowStart(n)
              startAt(startColumn)
              return event
            case '*' => alias()
            case '"' =>
              doubleQuoted(n + 1)
              YamlEvent.Scalar
            case '\'' =>
              singleQuoted(n + 1)
              YamlEvent.Scalar
            case _ =>
              checkPlainStart(flow = false)
              plainLine()
              YamlEvent.Scalar
          }
          // A quoted key on several lines has no width
          if (width == 0 || !isKey(from)) failKey()
          startAt(startColumn)
          kinds(top) = BlockMapValue
          pos += 1
          event
        }
      }
    }

  /** Returns whether the node that starts at `from` is a key, because a `:` follows it. */
  private def isKey(from: Int): Boolean =
    skipBlanks() == ':' && isBlank(buf(pos + 1)) && {
      checkKeyLength(from)
      true
    }

  private def checkKeyLength(from: Int): Unit =
    if (isTooLongKey(from, pos))
      fail(s"A key without '?' has more than $MaxKey characters", from)

  private def isTooLongKey(from: Int, until: Int): Boolean =
    until - from > MaxKey && Character.codePointCount(buf, from, until - from) > MaxKey

  /** Reads the root node or a node in a block collection.
    *
    * @param n
    *   the indentation of the parent collection
    * @param mode
    *   the position of the node: [[Inline]] after `key:` or `---`, [[Compact]] after `-`, `?` or an
    *   explicit `:`, and [[Fresh]] at the start of a line. A block collection can't start in the
    *   mode [[Inline]].
    * @param dashAtParent
    *   whether a sequence may have the same indentation as the parent collection
    */
  private def blockNode(n: Int, mode: Int, dashAtParent: Boolean): Int = {
    // Whether a block collection can start here
    var collection = mode != Inline
    // The anchor and tag from earlier lines. They belong to the complete node. An anchor or tag on
    // the same line as a key belongs to the key.
    var nodeAnchor: String = null
    var nodeTag: String = null

    if (mode == Fresh) collection = !tabbed
    else {
      val fromLine = lineNo
      val fromColumn = pos - lineStart + 1
      var c = buf(pos)
      while (c == ' ') {
        pos += 1
        c = buf(pos)
      }
      if (c == '\t') {
        // A tab can't be a part of the indentation of a collection
        collection = false
        c = skipBlanks()
      }
      if (c == '\n' || c == '#') {
        finishLine()
        if (isOutside(n, dashAtParent)) {
          return emptyAt(fromLine, fromColumn)
        }
        collection = !tabbed
      }
    }

    var start = pos
    while (buf(pos) == '&' || buf(pos) == '!') {
      properties(flow = false)
      val c = buf(pos)
      if (c == '\n' || c == '#') {
        if (anchor ne null) {
          if (nodeAnchor ne null) fail("A node can't have two anchors", start)
          nodeAnchor = anchor
        }
        if (tag ne null) {
          if (nodeTag ne null) fail("A node can't have two tags", start)
          nodeTag = tag
        }
        anchor = null
        tag = null
        val propertyLine = lineNo
        val propertyColumn = start - lineStart + 1
        finishLine()
        if (isOutside(n, dashAtParent)) {
          anchor = nodeAnchor
          tag = nodeTag
          return emptyAt(propertyLine, propertyColumn)
        }
        collection = !tabbed
        start = pos
      }
    }

    val hasProperties = pos != start
    val startLine = lineNo
    val startColumn = start - lineStart + 1
    val c = buf(pos)
    if ((c == '-' || c == '?' || c == ':') && isBlank(buf(pos + 1))) {
      if (!collection || hasProperties && c != ':') failCollection(c)
      indent = start - lineStart
      if (hasProperties) {
        // An empty key with properties
        checkKeyLength(start)
        emptyAt(lineNo, startColumn)
        pos += 1
        mapping(start, nodeAnchor, nodeTag, YamlEvent.Scalar)
      } else {
        at(start)
        anchor = nodeAnchor
        tag = nodeTag
        if (c == '-') {
          push(BlockSeq, indent)
          YamlEvent.SequenceStart
        } else {
          push(BlockMapKey, indent)
          YamlEvent.MappingStart
        }
      }
    } else
      (c: @switch) match {
        case '[' | '{' =>
          if (collection && mayHaveFlowKey && isFlowKey(start, block = true)) {
            at(start)
            mapping(start, nodeAnchor, nodeTag, FlowPending)
          } else {
            mergeProperties(nodeAnchor, nodeTag, startLine, startColumn)
            flowMin = n + 1
            flowLine = lineNo
            flowColumn = pos - lineStart + 1
            val event = flowStart(n)
            startAt(startColumn)
            event
          }
        case '|' | '>' =>
          mergeProperties(nodeAnchor, nodeTag, startLine, startColumn)
          val event = blockScalar(n)
          startAt(startColumn)
          event
        case '*' =>
          alias()
          if (collection && isKey(start)) {
            pos += 1
            mapping(start, nodeAnchor, nodeTag, YamlEvent.Alias)
          } else {
            if ((nodeAnchor ne null) || (nodeTag ne null))
              fail("An alias can't have an anchor or a tag", start)
            finishLine()
            YamlEvent.Alias
          }
        case '"' | '\'' =>
          if (c == '"') doubleQuoted(n + 1) else singleQuoted(n + 1)
          startAt(startColumn)
          if (collection && width != 0 && isKey(start)) {
            pos += 1
            mapping(start, nodeAnchor, nodeTag, YamlEvent.Scalar)
          } else {
            mergeProperties(nodeAnchor, nodeTag, startLine, startColumn)
            finishLine()
            YamlEvent.Scalar
          }
        case _ =>
          checkPlainStart(flow = false)
          plainLine()
          startAt(startColumn)
          (buf(pos): @switch) match {
            case ':' =>
              if (!collection) fail("A mapping can't start here")
              isKey(start)
              pos += 1
              mapping(start, nodeAnchor, nodeTag, YamlEvent.Scalar)
            case '\n' =>
              mergeProperties(nodeAnchor, nodeTag, startLine, startColumn)
              nextContent()
              if (indent > n && !eof && marker == NoMarker && !sawComment) plainLines(n)
              YamlEvent.Scalar
            case _ =>
              mergeProperties(nodeAnchor, nodeTag, startLine, startColumn)
              finishLine()
              YamlEvent.Scalar
          }
      }
  }

  /** Returns whether the current line is outside of a collection with indentation `n`. */
  private def isOutside(n: Int, dashAtParent: Boolean): Boolean =
    indent <= n && !(dashAtParent && atEntry(n) && buf(pos) == '-' && isBlank(buf(pos + 1))) ||
      eof || marker != NoMarker

  /** Adds the anchor and tag from earlier lines to the ones of the node at `line` and `column`. */
  private def mergeProperties(
      nodeAnchor: String,
      nodeTag: String,
      line: Int,
      column: Int,
  ): Unit = {
    if (nodeAnchor ne null) {
      if (anchor ne null) failAt("A node can't have two anchors", line, column)
      anchor = nodeAnchor
    }
    if (nodeTag ne null) {
      if (tag ne null) failAt("A node can't have two tags", line, column)
      tag = nodeTag
    }
  }

  /** Starts a block mapping at `start`. Its first key was already read, so the event `key` is
    * returned next.
    */
  private def mapping(start: Int, nodeAnchor: String, nodeTag: String, key: Int): Int = {
    keep(key)
    push(if (key == FlowPending) BlockMapFlowKey else BlockMapValue, start - lineStart)
    anchor = nodeAnchor
    tag = nodeTag
    at(start)
    YamlEvent.MappingStart
  }

  /** Saves the event in the fields. The next call of [[next]] returns it. */
  private def keep(event: Int): Unit = {
    pending = event
    pendingText = text
    text = null
    pendingStyle = style
    pendingAnchor = anchor
    pendingTag = tag
    pendingColumn = column
    pendingWidth = width
  }

  private def nextPending(): Int = {
    val event = pending
    pending = NoPending
    anchor = pendingAnchor
    tag = pendingTag
    val keptText = pendingText
    // Release the texts, because they can be large
    pendingAnchor = null
    pendingTag = null
    pendingText = null
    if (event == FlowPending) {
      val start = flowStart(0)
      startAt(pendingColumn)
      start
    } else {
      text = keptText
      style = pendingStyle
      column = pendingColumn
      width = pendingWidth
      event
    }
  }

  // ---- Flow collections ----

  private def flowStart(n: Int): Int = {
    at(pos)
    val c = buf(pos)
    pos += 1
    if (c == '[') {
      push(FlowSeqEntry, n)
      YamlEvent.SequenceStart
    } else {
      push(FlowMapKey, n)
      YamlEvent.MappingStart
    }
  }

  private def flowEnd(event: Int): Int = {
    at(pos)
    pos += 1
    depth -= 1
    afterJson = true
    val parent = kinds(depth - 1)
    if (parent == BlockMapFlowKey) {
      if (skipBlanks() != ':' || !isBlank(buf(pos + 1))) failKey()
      kinds(depth - 1) = BlockMapValue
      pos += 1
    } else if (parent < FirstFlow) finishLine()
    event
  }

  /** Skips space, line breaks and comments in a flow collection. Returns the next character. */
  private def flowSpace(): Char = {
    var c = buf(pos)
    if (isBlank(c) || c == '#') {
      c = skipBlanks()
      if (c == '\n' || c == '#') {
        finishLine()
        checkFlowLine()
        c = buf(pos)
      }
    }
    c
  }

  private def checkFlowLine(): Unit = {
    if (eof) throw YamlError("The collection is not closed", flowLine, flowColumn)
    if (marker != NoMarker) fail("A document marker can't be in a flow collection")
    // The spec requires more indentation for a closing bracket. Formatted JSON often has it below
    // the key, and other parsers accept that.
    if (indent < flowMin) {
      val c = buf(pos)
      if (indent < flowMin - 1 || tabbed || c != ']' && c != '}')
        failIndent(s"at least $flowMin", indent)
    }
  }

  private def flowSeqEntry(): Int = {
    val top = depth - 1
    val c = flowSpace()
    if (c == ']') flowEnd(YamlEvent.SequenceEnd)
    else {
      kinds(top) = FlowSeqAfter
      if (c == ',') fail("Expected a value before ','")
      else if (c == '?' && isBlank(buf(pos + 1))) {
        at(pos)
        pos += 1
        push(FlowPairKey, 0)
        YamlEvent.MappingStart
      } else flowNode(entry = true)
    }
  }

  private def flowMapKey(): Int = {
    val top = depth - 1
    val c = flowSpace()
    if (c == '}') flowEnd(YamlEvent.MappingEnd)
    else {
      kinds(top) = FlowMapColon
      if (c == ',') fail("Expected a key before ','")
      if (c == '?' && isBlank(buf(pos + 1))) pos += 1
      flowNode(entry = false)
    }
  }

  /** Reads the value of a key. Returns an empty scalar if there is no `:`. */
  private def flowColon(after: Int): Int = {
    kinds(depth - 1) = after
    if (flowSpace() == ':' && (afterJson || isFlowBlank(buf(pos + 1)))) {
      pos += 1
      flowNode(entry = false)
    } else empty()
  }

  /** Reads a node in a flow collection.
    *
    * @param entry
    *   whether the node is an entry of a sequence. Such an entry can be a mapping with one key, as
    *   in `[a: 1]`.
    */
  private def flowNode(entry: Boolean): Int = {
    var c = flowSpace()
    val start = pos
    val startLine = lineNo
    // The position of the first anchor or tag on the last line that has one
    var line = lineNo
    var column = pos - lineStart + 1
    while (c == '&' || c == '!') {
      if (line != lineNo) {
        line = lineNo
        column = pos - lineStart + 1
      }
      properties(flow = true)
      c = flowSpace()
    }
    afterJson = false
    val event = c match {
      case '[' | '{' =>
        if (entry && mayHaveFlowKey && startLine == lineNo && isFlowKey(start, block = false)) {
          at(start)
          keep(FlowPending)
          push(FlowPairColon, 0)
          anchor = null
          tag = null
          return YamlEvent.MappingStart
        }
        val event = flowStart(0)
        if (line == this.line) startAt(column)
        return event
      case ',' | ']' | '}' => emptyAt(line, column)
      case '*' => alias()
      case '"' =>
        doubleQuoted(flowMin)
        afterJson = true
        YamlEvent.Scalar
      case '\'' =>
        singleQuoted(flowMin)
        afterJson = true
        YamlEvent.Scalar
      case ':' if isFlowBlank(buf(pos + 1)) => emptyAt(line, column)
      case _ =>
        checkPlainStart(flow = true)
        flowPlain()
        YamlEvent.Scalar
    }
    if (line == this.line) startAt(column)
    if (
      entry && lineNo == startLine && skipBlanks() == ':' &&
      (afterJson || isFlowBlank(buf(pos + 1)))
    ) {
      checkKeyLength(start)
      pos += 1
      keep(event)
      push(FlowPairValue, 0)
      at(start)
      anchor = null
      tag = null
      YamlEvent.MappingStart
    } else event
  }

  /** Returns whether the flow collection at the current position is a key. A key ends on the same
    * line and has a `:` after it. `from` is the start of the key, including its anchor and tag.
    */
  private def isFlowKey(from: Int, block: Boolean): Boolean = {
    // A character has up to two UTF-16 units
    val end = math.min(lineEnd, from + 2 * MaxKey)
    var i = pos
    var open = 0
    // Whether a node can start here. Elsewhere, a quote is a part of a plain scalar.
    var atStart = true
    // Whether the last node ends with a quote or a bracket, so `:` after it needs no space
    var json = false
    while (i < end) {
      val c = buf(i)
      c match {
        case '[' | '{' =>
          open += 1
          atStart = true
        case ']' | '}' =>
          open -= 1
          if (open == 0) {
            i += 1
            while (buf(i) == ' ' || buf(i) == '\t') i += 1
            return buf(i) == ':' && (!block || isBlank(buf(i + 1))) && !isTooLongKey(from, i)
          }
          atStart = false
          json = true
        case ',' =>
          atStart = true
          json = false
        case ' ' | '\t' =>
        case '?' if atStart && isBlank(buf(i + 1)) =>
        case '#' if buf(i - 1) == ' ' || buf(i - 1) == '\t' => return false
        case ':' if json || isFlowBlank(buf(i + 1)) =>
          atStart = true
          json = false
        case '!' if atStart && buf(i + 1) == '<' => while (i < end && buf(i) != '>') i += 1
        case '&' | '!' if atStart => while (!isFlowBlank(buf(i + 1))) i += 1
        case '"' if atStart =>
          i += 1
          while (i < end && buf(i) != '"') i += (if (buf(i) == '\\') 2 else 1)
          atStart = false
          json = true
        case '\'' if atStart =>
          i += 1
          while (i < end && (buf(i) != '\'' || buf(i + 1) == '\''))
            i += (if (buf(i) == '\'') 2 else 1)
          atStart = false
          json = true
        case _ =>
          atStart = false
          json = false
      }
      i += 1
    }
    false
  }

  // ---- Properties and aliases ----

  /** Reads anchors and tags, and the space after them. */
  private def properties(flow: Boolean): Unit =
    while ({
      val from = pos
      if (buf(pos) == '&') {
        if (anchor ne null) fail("A node can't have two anchors")
        anchor = anchorName()
      } else {
        if (tag ne null) fail("A node can't have two tags")
        tag = readTag()
      }
      checkUnquoted(from, pos)
      propertiesLine = lineNo
      propertiesEnd = pos - lineStart + 1
      val c = buf(pos)
      if (!isBlank(c) && !(flow && (c == ',' || c == ']' || c == '}')))
        fail("Expected a space after the anchor or tag")
      val next = skipBlanks()
      next == '&' || next == '!'
    }) {}

  private def anchorName(): String = {
    val from = pos + 1
    var i = from
    while (!isFlowBlank(buf(i))) i += 1
    if (i == from) fail(s"Expected the name of an anchor after '${buf(pos)}'")
    pos = i
    substring(from, i)
  }

  private def alias(): Int = {
    if ((anchor ne null) || (tag ne null)) fail("An alias can't have an anchor or a tag")
    at(pos)
    val from = pos
    text = anchorName()
    checkUnquoted(from, pos)
    width = pos - from
    YamlEvent.Alias
  }

  private def readTag(): String = {
    val from = pos
    if (buf(pos + 1) == '<') {
      pos += 2
      val name = tagChars(verbatim = true)
      if (buf(pos) != '>' || name.isEmpty || name == "!") fail("Expected a tag such as !<!a>", from)
      pos += 1
      name
    } else {
      pos += 1
      while (isWordChar(buf(pos))) pos += 1
      if (buf(pos) == '!') {
        pos += 1
        val handle = substring(from, pos)
        val declared = prefixOf(handle)
        val prefix =
          if (declared ne null) declared
          else if (handle == "!!") YamlTag.Prefix
          else fail("The tag handle is not declared", from)
        val suffix = tagChars(verbatim = false)
        if (suffix.isEmpty) fail("Expected a tag after its handle", from)
        prefix.concat(suffix)
      } else {
        pos = from + 1
        val suffix = tagChars(verbatim = false)
        // `!` alone means that the node is not resolved, even if its handle is declared
        if (suffix.isEmpty) "!"
        else {
          val declared = prefixOf("!")
          if (declared ne null) declared.concat(suffix)
          // Use the text of the tag if it has no escapes, so repeated tags share a string
          else if (pos - from == suffix.length + 1) substring(from, pos)
          else "!".concat(suffix)
        }
      }
    }
  }

  private def prefixOf(handle: String): String = if (handles eq null) null else handles.get(handle)

  /** Reads the characters of a tag and decodes its `%` escapes. */
  private def tagChars(verbatim: Boolean): String = {
    val from = pos
    var escaped = false
    while ({
      val c = buf(pos)
      isWordChar(c) || isTagPunctuation(c, verbatim) || c == '%' && {
        if (hexValue(buf(pos + 1)) < 0 || hexValue(buf(pos + 2)) < 0)
          fail("Expected two hex digits after '%'")
        escaped = true
        true
      }
    }) pos += 1
    if (!escaped) substring(from, pos)
    else {
      val bytes = new Array[Byte](pos - from)
      var n = 0
      var i = from
      while (i < pos) {
        if (buf(i) == '%') {
          bytes(n) = (hexValue(buf(i + 1)) << 4 | hexValue(buf(i + 2))).toByte
          i += 3
        } else {
          bytes(n) = buf(i).toByte
          i += 1
        }
        n += 1
      }
      try UTF_8.newDecoder().decode(ByteBuffer.wrap(bytes, 0, n)).toString
      catch { case _: CharacterCodingException => fail("The tag is not valid UTF-8", from) }
    }
  }

  // ---- Scalars ----

  private def empty(): Int = emptyAt(lineNo, pos - lineStart + 1)

  /** Reads an empty scalar. `line` and `column` are the position of its anchor or tag, if any. */
  private def emptyAt(line: Int, column: Int): Int = {
    text = ""
    style = YamlStyle.Plain
    this.line = line
    this.column = column
    val hasProperties = (anchor ne null) || (tag ne null)
    width = if (hasProperties && propertiesLine == line) propertiesEnd - column else 0
    YamlEvent.Scalar
  }

  /** Fails unless a plain scalar can start here. */
  private def checkPlainStart(flow: Boolean): Unit = {
    val c = buf(pos)
    (c: @switch) match {
      case '-' | '?' | ':' =>
        val next = buf(pos + 1)
        if (isBlank(next) || flow && isFlowIndicator(next)) fail(s"Unexpected '$c'")
      case ',' | '[' | ']' | '{' | '}' | '#' | '&' | '*' | '!' | '|' | '>' | '\'' | '"' | '%' |
          '@' | '`' =>
        fail(s"A plain value can't start with '$c'")
      case '\n' => fail("Expected a value")
      case _ =>
    }
  }

  /** Reads the part of a plain scalar on this line. Stops at a `:`, a `#` or the end of the line.
    */
  private def plainLine(): Unit = {
    val from = pos
    at(from)
    val end = plainEnd(from)
    text = substring(from, end)
    style = YamlStyle.Plain
    width = end - from
  }

  /** Finds the end of a plain scalar on this line, without the space after it. */
  private def plainEnd(from: Int): Int = {
    val buf = this.buf
    var i = from
    var end = from
    while (true) {
      val c = buf(i)
      if (c > ':') {
        i += 1
        end = i
      } else if (c == ' ' || c == '\t') i += 1
      else if (c == '\n' || c == ':' && isBlank(buf(i + 1)) || c == '#' && i > end) {
        pos = i
        checkUnquoted(from, end)
        return end
      } else {
        i += 1
        end = i
      }
    }
    end
  }

  /** Adds the other lines of a plain scalar. The current line must be its second line. */
  private def plainLines(n: Int): Unit = {
    val sb = newBuilder()
    sb.append(text)
    var more = true
    while (more) {
      fold(sb, blankLines)
      val from = pos
      val end = plainEnd(from)
      sb.append(buf, from, end - from)
      if (buf(pos) == ':') fail("A key can't be on more than one line")
      if (buf(pos) == '#') {
        finishLine()
        more = false
      } else {
        nextContent()
        more = indent > n && !eof && marker == NoMarker && !sawComment
      }
    }
    text = finish(sb)
    width = 0
  }

  private def flowPlain(): Unit = {
    val from = pos
    at(from)
    val end = flowPlainEnd(from)
    text = substring(from, end)
    style = YamlStyle.Plain
    width = end - from
    if (buf(pos) == '\n' && nextFlowPlain()) {
      val sb = newBuilder()
      sb.append(text)
      while ({
        fold(sb, blankLines)
        val from = pos
        val end = flowPlainEnd(from)
        sb.append(buf, from, end - from)
        buf(pos) == '\n' && nextFlowPlain()
      }) {}
      text = finish(sb)
      width = 0
    }
  }

  /** Moves to the next line in a flow collection. Returns whether the plain scalar continues there.
    */
  private def nextFlowPlain(): Boolean = {
    nextContent()
    checkFlowLine()
    val c = buf(pos)
    !sawComment && !isFlowIndicator(c) && !(c == ':' && isFlowBlank(buf(pos + 1)))
  }

  private def flowPlainEnd(from: Int): Int = {
    val buf = this.buf
    var i = from
    var end = from
    while (true) {
      val c = buf(i)
      if (c == ' ' || c == '\t') i += 1
      else if (
        c == '\n' || isFlowIndicator(c) || c == ':' && isFlowBlank(buf(i + 1)) ||
        c == '#' && i > end
      ) {
        pos = i
        checkUnquoted(from, end)
        return end
      } else {
        i += 1
        end = i
      }
    }
    end
  }

  /** Adds a folded line break to a scalar: a space, or a line break for each of the `blank` empty
    * lines.
    */
  private def fold(sb: java.lang.StringBuilder, blank: Int): Unit =
    if (blank == 0) sb.append(' ')
    else breaks(sb, blank)

  private def breaks(sb: java.lang.StringBuilder, n: Int): Unit = {
    var i = n
    while (i > 0) {
      sb.append('\n')
      i -= 1
    }
  }

  private def singleQuoted(min: Int): Unit = {
    at(pos)
    val open = pos
    val startLine = lineNo
    style = YamlStyle.SingleQuoted
    var i = pos + 1
    while (buf(i) != '\'' && buf(i) != '\n') i += 1
    if (buf(i) == '\'' && buf(i + 1) != '\'') text = substring(open + 1, i)
    else {
      val sb = newBuilder()
      var from = open + 1
      var more = true
      while (more) {
        if (buf(i) == '\n') {
          sb.append(buf, from, trimEnd(from, i) - from)
          fold(sb, nextQuotedLine(min))
          from = pos
          i = pos
        } else {
          sb.append(buf, from, i - from)
          if (buf(i + 1) == '\'') {
            // The second quote is the first character of the next part
            from = i + 1
            i += 2
          } else more = false
        }
        if (more) while (buf(i) != '\'' && buf(i) != '\n') i += 1
      }
      text = finish(sb)
    }
    pos = i + 1
    width = if (lineNo == startLine) pos - open else 0
  }

  private def doubleQuoted(min: Int): Unit = {
    at(pos)
    val open = pos
    val startLine = lineNo
    style = YamlStyle.DoubleQuoted
    var i = quotedRun(pos + 1)
    if (buf(i) == '"') text = substring(open + 1, i)
    else {
      val sb = newBuilder()
      var from = open + 1
      while (buf(i) != '"') {
        if (buf(i) == '\n') {
          // The space at the end of the line is dropped, but not if it comes from an escape
          sb.append(buf, from, trimEnd(from, i) - from)
          fold(sb, nextQuotedLine(min))
          i = pos
        } else {
          sb.append(buf, from, i - from)
          if (buf(i + 1) == '\n') {
            breaks(sb, nextQuotedLine(min))
            i = pos
          } else i = escape(i + 1, sb)
        }
        from = i
        i = quotedRun(i)
      }
      sb.append(buf, from, i - from)
      text = finish(sb)
    }
    pos = i + 1
    width = if (lineNo == startLine) pos - open else 0
  }

  /** Returns the end of the text from `from` to `until` without trailing space. */
  private def trimEnd(from: Int, until: Int): Int = {
    var end = until
    while (end > from && (buf(end - 1) == ' ' || buf(end - 1) == '\t')) end -= 1
    end
  }

  /** Returns the position of the next special character in double quotes. */
  private def quotedRun(from: Int): Int = {
    val buf = this.buf
    var i = from
    while ({
      val c = buf(i)
      c != '"' && c != '\\' && c != '\n'
    }) i += 1
    i
  }

  /** Moves to the next line with content in a quoted scalar. Returns the number of empty lines
    * before it.
    */
  private def nextQuotedLine(min: Int): Int = {
    var blank = 0
    while (true) {
      if (!advance()) throw YamlError("The quote is not closed", line, column)
      var i = lineStart
      while (buf(i) == ' ') i += 1
      val spaces = i - lineStart
      while (buf(i) == ' ' || buf(i) == '\t') i += 1
      pos = i
      if (i < lineEnd) {
        if (i == lineStart && markerAt(i) != NoMarker) fail("A document marker can't be in quotes")
        if (spaces < min) failIndent(s"at least $min", spaces)
        return blank
      }
      blank += 1
    }
    blank
  }

  /** Adds the character for the escape code at `at`. Returns the position after the escape. */
  private def escape(at: Int, sb: java.lang.StringBuilder): Int = {
    (buf(at): @switch) match {
      case 'n' => sb.append('\n')
      case '"' => sb.append('"')
      case '\\' => sb.append('\\')
      case '/' => sb.append('/')
      case 't' | '\t' => sb.append('\t')
      case 'r' => sb.append('\r')
      case 'b' => sb.append('\b')
      case 'f' => sb.append('\f')
      case '0' => sb.append('\u0000')
      case 'a' => sb.append('\u0007')
      case 'v' => sb.append('\u000B')
      case 'e' => sb.append('\u001B')
      case ' ' => sb.append(' ')
      case 'N' => sb.append('\u0085')
      case '_' => sb.append('\u00A0')
      case 'L' => sb.append('\u2028')
      case 'P' => sb.append('\u2029')
      case 'x' =>
        sb.append(hex(at, 2).toChar)
        return at + 3
      case 'u' =>
        val c = hex(at, 4).toChar
        if (!Character.isSurrogate(c)) {
          sb.append(c)
          return at + 5
        }
        // JSON writes a character outside of the BMP as two escapes
        if (Character.isHighSurrogate(c) && buf(at + 5) == '\\' && buf(at + 6) == 'u') {
          val low = hex(at + 6, 4).toChar
          if (Character.isLowSurrogate(low)) {
            sb.append(c).append(low)
            return at + 11
          }
        }
        fail("The escape is half of a surrogate pair", at - 1)
      case 'U' =>
        val c = hex(at, 8)
        if (c < 0 || c > 0x10ffff || c >= 0xd800 && c <= 0xdfff)
          fail("The escape is not a Unicode character", at - 1)
        sb.appendCodePoint(c)
        return at + 9
      case _ => fail("The escape is not known", at - 1)
    }
    at + 1
  }

  /** Returns the value of the `n` hex digits after position `at`. */
  private def hex(at: Int, n: Int): Int = {
    var value = 0
    var i = at + 1
    while (i <= at + n) {
      val digit = hexValue(buf(i))
      if (digit < 0) fail(s"Expected $n hex digits", at - 1)
      value = value << 4 | digit
      i += 1
    }
    value
  }

  /** Reads a `|` or `>` scalar in a collection with indentation `n`. The end of the input counts as
    * a line break.
    */
  private def blockScalar(n: Int): Int = {
    at(pos)
    val folded = buf(pos) == '>'
    pos += 1
    var chomp = ' '
    var content = -1
    var header = true
    while (header) {
      val c = buf(pos)
      if ((c == '+' || c == '-') && chomp == ' ') {
        chomp = c
        pos += 1
      } else if (c >= '1' && c <= '9' && content < 0) {
        content = math.max(n, 0) + (c - '0')
        pos += 1
      } else header = false
    }
    val from = pos
    if (skipBlanks() == '#') {
      if (pos == from) fail("Expected a space before the comment")
      checkUnquoted(pos, lineEnd)
    } else if (buf(pos) != '\n') fail("Expected the end of the line after '|' or '>'")

    val sb = newBuilder()
    // Line breaks that were read and not yet added
    var waiting = 0
    var hasContent = false
    // Whether the last line starts with a space or a tab, so the breaks next to it are kept
    var wasSpaced = false
    var mostBlank = 0
    var mostBlankLine = 0
    var more = true
    while (more && advance()) {
      var i = lineStart
      val stop = if (content < 0) lineEnd else math.min(lineEnd, lineStart + content)
      while (i < stop && buf(i) == ' ') i += 1
      val spaces = i - lineStart
      if (i == lineEnd) {
        if (content < 0 && spaces > mostBlank) {
          mostBlank = spaces
          mostBlankLine = lineNo
        }
        waiting += 1
      } else if (
        (if (content < 0) spaces <= n else spaces < content) ||
        spaces == 0 && (markerAt(i) != NoMarker || isMarkedStart(i))
      ) {
        more = false
        // Only a comment or an entry of another collection can follow
        if (buf(i) == '\t') {
          pos = i
          if (skipBlanks() == '\n') fail("A tab can't be used as indentation", i)
        }
      } else {
        if (content < 0) {
          content = spaces
          if (mostBlank > spaces)
            throw YamlError(
              "An empty line at the start of the text has more spaces than the first line",
              mostBlankLine,
              spaces + 1,
              "",
            )
        }
        checkUnquoted(i, lineEnd)
        val spaced = buf(i) == ' ' || buf(i) == '\t'
        if (folded && hasContent && !spaced && !wasSpaced) fold(sb, waiting - 1)
        else breaks(sb, waiting)
        sb.append(buf, i, lineEnd - i)
        wasSpaced = spaced
        hasContent = true
        waiting = 1
      }
    }
    if (chomp == '+') breaks(sb, waiting)
    else if (chomp == ' ' && hasContent) sb.append('\n')
    if (!more && !examine()) nextContent()

    text = finish(sb)
    style = if (folded) YamlStyle.Folded else YamlStyle.Literal
    YamlEvent.Scalar
  }

  // ---- Lines ----

  /** Checks that the rest of the line is empty or a comment, and moves to the next content. */
  private def finishLine(): Unit = {
    checkLineEnd()
    nextContent()
  }

  /** Fails unless the rest of the line is empty or a comment. */
  private def checkLineEnd(): Unit = {
    val from = pos
    val c = skipBlanks()
    if (c != '\n') {
      if (c != '#') fail("Expected the end of the line or a comment")
      if (pos == from && pos != lineStart && !isBlank(buf(pos - 1)))
        fail("Expected a space before the comment")
      checkUnquoted(pos, lineEnd)
    }
  }

  /** Moves to the next line with content other than comments. */
  private def nextContent(): Unit = {
    blankLines = 0
    sawComment = false
    while (advance()) if (examine()) return
  }

  /** Finds the content of the current line. Returns false if the line is empty or a comment. */
  private def examine(): Boolean = {
    val buf = this.buf
    // Each document may start with a byte order mark
    if (hasSpecial && buf(lineStart) == '\uFEFF' && (depth == 0 || isMarkedStart(lineStart)))
      lineStart += 1
    var i = lineStart
    while (buf(i) == ' ') i += 1
    indent = i - lineStart
    tabbed = buf(i) == '\t'
    if (tabbed) while (buf(i) == ' ' || buf(i) == '\t') i += 1
    pos = i
    val c = buf(i)
    if (c == '\n') {
      blankLines += 1
      false
    } else if (c == '#') {
      sawComment = true
      checkUnquoted(i, lineEnd)
      false
    } else {
      marker = if (i == lineStart && (c == '-' || c == '.')) markerAt(i) else NoMarker
      true
    }
  }

  /** Returns whether there is a byte order mark at `i`, with a `---` after it. */
  private def isMarkedStart(i: Int): Boolean =
    buf(i) == '\uFEFF' && markerAt(i + 1) == StartMarker

  private def markerAt(i: Int): Int = {
    val c = buf(i)
    if ((c == '-' || c == '.') && buf(i + 1) == c && buf(i + 2) == c && isBlank(buf(i + 3)))
      if (c == '-') StartMarker else EndMarker
    else NoMarker
  }

  /** Loads the next line and checks its characters. Returns false at the end of the input. */
  private def advance(): Boolean = {
    if (afterReturn) {
      afterReturn = false
      if ((nextStart < limit || more()) && buf(nextStart) == '\n') nextStart += 1
    }
    var i = nextStart
    hasSpecial = false
    mayHaveFlowKey = false
    while (true) {
      val buf = this.buf
      val limit = this.limit
      var c = ' '
      while (
        i < limit && {
          c = buf(i)
          c >= ' ' && c < '\u007F' && (c | 0x20) != '}'
        }
      ) i += 1
      if (i == limit) {
        val from = nextStart
        val read = more()
        i -= from - nextStart
        if (!read) {
          if (i == nextStart) {
            // The end of the input is an empty line outside of all collections
            eof = true
            marker = NoMarker
            tabbed = false
            indent = -1
            lineStart = i
            lineEnd = i
            pos = i
            this.buf(i) = '\n'
            lineNo += 1
            return false
          }
          this.buf(i) = '\n'
          return startLine(i, i)
        }
      } else if (c == '\n') {
        return startLine(i, i + 1)
      } else if (c == '\r') {
        buf(i) = '\n'
        afterReturn = true
        return startLine(i, i + 1)
      } else {
        if (c == ']' || c == '}') {
          var j = i + 1
          while (j < limit && (buf(j) == ' ' || buf(j) == '\t')) j += 1
          // The `:` may be in input that wasn't read yet
          if (j == limit || buf(j) == ':') mayHaveFlowKey = true
        } else if (c != '\t') {
          if (c < ' ') failChar(i)
          if (c < '\u00A0') { if (c != '\u0085') hasSpecial = true }
          else if (c >= '\uD800') {
            if (Character.isHighSurrogate(c)) {
              if (i + 1 == limit) {
                val from = nextStart
                more()
                i -= from - nextStart
              }
              if (i + 1 == this.limit || !Character.isLowSurrogate(this.buf(i + 1))) failChar(i)
              i += 1
            } else if (Character.isLowSurrogate(c)) failChar(i)
            else if (c == '\uFEFF' || c >= '\uFFFE') hasSpecial = true
          }
        }
        i += 1
      }
    }
    false
  }

  private def startLine(end: Int, next: Int): Boolean = {
    lineNo += 1
    lineStart = nextStart
    lineEnd = end
    nextStart = next
    true
  }

  /** Reads more input. First moves the unread part of the next line to the start of the buffer.
    * Returns false at the end of the input.
    */
  private def more(): Boolean = {
    if ((string eq null) && (in eq null)) return false
    val kept = limit - nextStart
    if (nextStart > 0) {
      System.arraycopy(buf, nextStart, buf, 0, kept)
      nextStart = 0
      limit = kept
    }
    // Leave space for the line break that is added at the end of the input
    if (kept + 1 >= buf.length) {
      if (buf.length >= MaxBuffer)
        throw YamlError("The line is too long", lineNo + 1, 1, "")
      buf = java.util.Arrays.copyOf(buf, math.min(buf.length.toLong * 2, MaxBuffer.toLong).toInt)
    } else if (buf.length > MaxIdle && kept < buf.length / 8)
      // Release memory after a long line
      buf = java.util.Arrays.copyOf(buf, buf.length / 2)
    val space = buf.length - 1 - kept
    val n =
      if (string ne null) {
        val n = math.min(space, string.length - stringPos)
        string.getChars(stringPos, stringPos + n, buf, kept)
        stringPos += n
        if (stringPos == string.length) string = null
        n
      } else {
        val n = in.read(buf, kept, space)
        if (n < 0) in = null
        n
      }
    if (n > 0) {
      limit = kept + n
      true
    } else if (n == 0 && (in ne null)) more()
    else false
  }

  // ---- Helpers ----

  /** Skips spaces and tabs, and returns the character after them. */
  private def skipBlanks(): Char = {
    var i = pos
    while (buf(i) == ' ' || buf(i) == '\t') i += 1
    pos = i
    buf(i)
  }

  /** Sets the position of the event to `i` on the current line. */
  private def at(i: Int): Unit = {
    line = lineNo
    column = i - lineStart + 1
    width = 0
  }

  /** Moves the start of the event to its anchor or tag. `start` is their column on the same line.
    */
  private def startAt(start: Int): Unit = {
    if (width != 0) width += column - start
    column = start
  }

  private def push(kind: Int, indent: Int): Unit = {
    // The first entry is the document
    if (depth > maxDepth) fail(s"Collections are nested deeper than $maxDepth levels")
    if (depth == kinds.length) {
      kinds = java.util.Arrays.copyOf(kinds, depth * 2)
      indents = java.util.Arrays.copyOf(indents, depth * 2)
    }
    kinds(depth) = kind
    indents(depth) = indent
    depth += 1
  }

  private def newBuilder(): java.lang.StringBuilder = {
    if (builder eq null) builder = new java.lang.StringBuilder
    else builder.setLength(0)
    builder
  }

  /** Returns the text of the builder, and releases it if it is large. */
  private def finish(sb: java.lang.StringBuilder): String = {
    if (sb.length > MaxIdle) builder = null
    sb.toString
  }

  /** Returns the text of the current line from `from` to `until`. Short strings come from the
    * cache.
    */
  private def substring(from: Int, until: Int): String = {
    val length = until - from
    if (length == 0) ""
    else if (length > MaxShared) new String(buf, from, length)
    else {
      // A hash of a few characters is enough, because the complete text is compared after that. The
      // last characters differ most often, as in `name1` and `name2`.
      val buf = this.buf
      val last = until - 1
      var hash = length * 31 + buf(from)
      hash = hash * 31 + buf(from + (length >>> 1))
      hash = hash * 31 + buf(from + (length >>> 2))
      hash = hash * 31 + buf(math.max(last - 3, from))
      hash = hash * 31 + buf(math.max(last - 2, from))
      hash = hash * 31 + buf(math.max(last - 1, from))
      hash = (hash * 31 + buf(last)) * 0x9e3779b9
      val slot = (hash >>> 16) & (strings.length - 1)
      val known = strings(slot)
      if ((known ne null) && known.length == length && isAt(known, from)) known
      else {
        val s = new String(buf, from, length)
        strings(slot) = s
        s
      }
    }
  }

  private def isAt(s: String, from: Int): Boolean = {
    val buf = this.buf
    val length = s.length
    var i = 0
    while (i < length && s.charAt(i) == buf(from + i)) i += 1
    i == length
  }

  /** Fails if the text has a character that is only allowed in quotes. */
  private def checkUnquoted(from: Int, until: Int): Unit = if (hasSpecial) {
    var i = from
    while (i < until) {
      val c = buf(i)
      if (
        c >= '\u007F' && c < '\u00A0' && c != '\u0085' || c == '\uFEFF' ||
        c >= '\uFFFE'
      ) failChar(i)
      i += 1
    }
  }

  private def failChar(i: Int): Nothing = {
    val code = Integer.toHexString(buf(i)).toUpperCase
    // The error has no source text, because the line may be incomplete
    val start = if (i >= nextStart) nextStart else lineStart
    val number = if (i >= nextStart) lineNo + 1 else lineNo
    throw YamlError(
      s"The character U+${"0" * (4 - code.length)}$code is not allowed here",
      number,
      i - start + 1,
      "",
    )
  }

  private def failIndent(expected: String, found: Int): Nothing =
    if (buf(lineStart + found) == '\t') failTab(found)
    else fail(s"Expected an indentation of $expected but found $found")

  private def failTab(spaces: Int): Nothing =
    fail("A tab can't be used as indentation", lineStart + spaces)

  private def failKey(): Nothing = fail("Expected ':' after a key")

  private def failCollection(c: Char): Nothing =
    if (tabbed) failTab(indent)
    else fail(if (c == '-') "A sequence can't start here" else "A mapping can't start here")

  /** Fails with a position that can be on an earlier line. */
  private def failAt(message: String, line: Int, column: Int): Nothing =
    if (line == lineNo) fail(message, lineStart + column - 1)
    else throw YamlError(message, line, column)

  private def fail(message: String): Nothing = fail(message, pos)

  private def fail(message: String, i: Int): Nothing =
    throw YamlError(
      message,
      lineNo,
      math.max(i - lineStart, 0) + 1,
      if (eof) "" else java.nio.CharBuffer.wrap(buf, lineStart, lineEnd - lineStart),
    )
}

object YamlReader {

  /** The default maximum nesting depth of collections. */
  final val DefaultMaxDepth = 256

  /** Creates a reader for a string. */
  def apply(text: String, maxDepth: Int = DefaultMaxDepth): YamlReader = {
    if (text eq null) throw new NullPointerException("The text can't be null")
    new YamlReader(text, null, maxDepth)
  }

  /** Creates a reader for `in`. It reads `in` in parts and doesn't close it. It doesn't catch the
    * exceptions of `in`.
    */
  def from(in: Reader, maxDepth: Int = DefaultMaxDepth): YamlReader = {
    if (in eq null) throw new NullPointerException("The input can't be null")
    new YamlReader(null, in, maxDepth)
  }

  private final val BufferSize = 16 * 1024
  private final val MaxBuffer = Int.MaxValue - 16

  /** The maximum size of a buffer that is kept after its text was read. */
  private final val MaxIdle = 64 * 1024

  /** The maximum length of a string in the cache. Longer strings rarely repeat. */
  private final val MaxShared = 64

  /** The maximum number of characters of a key without `?`, from the YAML spec. */
  private[yaml] final val MaxKey = 1024

  /** Returns whether `s` has more than `max` Unicode characters. */
  private[yaml] def isLongerThan(s: String, max: Int): Boolean =
    s.length > max && (s.length > 2 * max || s.codePointCount(0, s.length) > max)

  /** The maximum length of a tag prefix. Every tag with the prefix has a copy of it. */
  private final val MaxTagPrefix = 256

  private final val NoMarker = 0
  private final val StartMarker = 1
  private final val EndMarker = 2

  private final val NoPending = -1
  private final val FlowPending = -2

  private final val Inline = 0
  private final val Compact = 1
  private final val Fresh = 2

  // The state of an open collection: what comes next in it. States from `FirstFlow` on are for flow
  // collections.
  private final val RootAfterMarker = 0
  private final val RootAtContent = 1
  private final val RootEnd = 2
  private final val BlockMapKey = 3
  private final val BlockMapValue = 4
  private final val BlockMapExplicitValue = 5
  private final val BlockMapFlowKey = 6
  private final val BlockSeq = 7
  private final val FirstFlow = 8
  private final val FlowSeqEntry = 8
  private final val FlowSeqAfter = 9
  private final val FlowMapKey = 10
  private final val FlowMapColon = 11
  private final val FlowMapAfter = 13
  private final val FlowPairKey = 14
  private final val FlowPairColon = 15
  private final val FlowPairValue = 16
  private final val FlowPairEnd = 17

  private def isBlank(c: Char): Boolean = c == ' ' || c == '\n' || c == '\t'

  private def isFlowIndicator(c: Char): Boolean =
    c == ',' || c == '[' || c == ']' || c == '{' || c == '}'

  private def isFlowBlank(c: Char): Boolean = isBlank(c) || isFlowIndicator(c)

  private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'

  private def isWordChar(c: Char): Boolean =
    c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || isDigit(c) || c == '-'

  private def isTagPunctuation(c: Char, verbatim: Boolean): Boolean = (c: @switch) match {
    case '#' | ';' | '/' | '?' | ':' | '@' | '&' | '=' | '+' | '$' | '_' | '.' | '~' | '*' | '\'' |
        '(' | ')' =>
      true
    case ',' | '[' | ']' | '!' => verbatim
    case _ => false
  }

  private def hexValue(c: Char): Int =
    if (isDigit(c)) c - '0'
    else if (c >= 'a' && c <= 'f') c - 'a' + 10
    else if (c >= 'A' && c <= 'F') c - 'A' + 10
    else -1
}
