package eu.neverblink.yaml

/** A problem in a YAML document, and its place.
  *
  * @param problem
  *   what is wrong, without the place
  * @param line
  *   the line, from 1, or 0 if it is not known
  * @param column
  *   the column, from 1, in UTF-16 units, or 0 if it is not known
  * @param source
  *   the text around the place, on one line, with control characters escaped. It is at most
  *   [[YamlError.MaxSource]] characters of the input, and empty if the text is not at hand.
  */
final class YamlError private (
    val problem: String,
    val line: Int,
    val column: Int,
    val source: String,
    sourceColumn: Int,
) extends Exception(null, null, false, false) {

  /** Returns the problem, its place and the text there, with a mark below it. */
  override def getMessage: String = {
    val place = if (line > 0) s"$problem at line $line, column $column" else problem
    if (source.isEmpty) place
    else s"$place\n$source\n${" " * sourceColumn}^"
  }
}

object YamlError {

  /** The most characters of the input that a message quotes. */
  final val MaxSource = 80

  /** @param sourceLine
    *   the whole line of the input, or an empty string
    */
  def apply(problem: String, line: Int = 0, column: Int = 0, sourceLine: String = ""): YamlError = {
    val at = math.min(math.max(column - 1, 0), sourceLine.length)
    val from = math.max(0, math.min(at - MaxSource / 2, sourceLine.length - MaxSource))
    val until = math.min(sourceLine.length, from + MaxSource)
    val sb = new java.lang.StringBuilder
    var mark = 0
    var i = from
    while (i < until) {
      if (i == at) mark = sb.length
      escape(sourceLine.charAt(i), sb)
      i += 1
    }
    if (at >= until) mark = sb.length
    new YamlError(problem, line, column, sb.toString, mark)
  }

  /** `s` in quotes for a message, cut if it is long. */
  private[yaml] def quote(s: String): String = {
    val sb = new java.lang.StringBuilder("'")
    var i = 0
    while (i < s.length && i < MaxSource) {
      escape(s.charAt(i), sb)
      i += 1
    }
    if (i < s.length) sb.append('…')
    sb.append('\'').toString
  }

  // Text from the input must not control the terminal or move the text around it
  private def escape(c: Char, sb: java.lang.StringBuilder): Unit =
    if (c == '\t') sb.append(' ')
    else if (Scalars.isPrintable(c) && !Character.isSurrogate(c) && !isDirectional(c)) sb.append(c)
    else if (Character.isSurrogate(c)) sb.append('?')
    else {
      sb.append("\\u")
      Scalars.appendHex(c, sb)
    }

  /** Returns whether `c` changes the direction of the text around it. */
  private def isDirectional(c: Char): Boolean =
    c >= '\u202A' && c <= '\u202E' || c >= '\u2066' && c <= '\u2069' || c == '\u200E' || c == '\u200F'
}
