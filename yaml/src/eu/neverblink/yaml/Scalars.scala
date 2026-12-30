package eu.neverblink.yaml

import scala.annotation.switch

/** Rules for the text of scalars. The reader and the writer share them. */
private[yaml] object Scalars {
  // The ordinals of YamlKind
  final val Null = 0
  final val Bool = 1
  final val Int = 2
  final val Float = 3
  final val Str = 4

  /** Returns the type of a plain scalar in the core schema of YAML 1.2. */
  def kindOf(s: String): Int = {
    val length = s.length
    if (length == 0) Null
    else
      (s.charAt(0): @switch) match {
        case 'n' | 'N' | '~' => if (isNull(s)) Null else Str
        case 't' | 'T' => if (s == "true" || s == "True" || s == "TRUE") Bool else Str
        case 'f' | 'F' => if (s == "false" || s == "False" || s == "FALSE") Bool else Str
        case '0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' | '+' | '-' | '.' =>
          numberKind(s)
        case _ => Str
      }
  }

  private def isNull(s: String): Boolean = s == "null" || s == "~" || s == "Null" || s == "NULL"

  private def numberKind(s: String): Int = {
    val length = s.length
    val c = s.charAt(0)
    if (c == '0' && length > 2 && (s.charAt(1) == 'x' || s.charAt(1) == 'o')) {
      val isHex = s.charAt(1) == 'x'
      var i = 2
      while (i < length && isDigitOf(s.charAt(i), isHex)) i += 1
      return if (i == length) Int else Str
    }
    val from = if (c == '+' || c == '-') 1 else 0
    var i = skipDigits(s, from)
    val whole = i - from
    if (i == length) return if (whole > 0) Int else Str
    var fraction = 0
    if (s.charAt(i) == '.') {
      val start = i + 1
      i = skipDigits(s, start)
      fraction = i - start
      if (whole + fraction == 0) return if (isSpecialFloat(s, from)) Float else Str
      if (i == length) return Float
    }
    if (whole + fraction > 0 && (s.charAt(i) == 'e' || s.charAt(i) == 'E')) {
      i += 1
      if (i < length && (s.charAt(i) == '+' || s.charAt(i) == '-')) i += 1
      if (i < length && skipDigits(s, i) == length) return Float
    }
    Str
  }

  /** Returns whether the text after the sign is an infinity or NaN. `from` is the index after the
    * sign.
    */
  private def isSpecialFloat(s: String, from: Int): Boolean =
    s.length - from == 4 && {
      val word = s.substring(from + 1)
      word == "inf" || word == "Inf" || word == "INF" ||
      from == 0 && (word == "nan" || word == "NaN" || word == "NAN")
    }

  /** Returns the number `s` in a form that has the same value in YAML 1.1 and 1.2. In YAML 1.1,
    * `012` is octal and `0o17` is a string. A float needs a decimal point, and its exponent needs a
    * sign.
    */
  def portableNumber(s: String, kind: Int): String = {
    val from = if (s.charAt(0) == '+' || s.charAt(0) == '-') 1 else 0
    if (kind == Int) {
      if (s.length > 2 && s.charAt(1) == 'o') octalToHex(s)
      else if (s.length > 2 && s.charAt(1) == 'x') s
      else {
        var i = from
        while (i < s.length - 1 && s.charAt(i) == '0') i += 1
        if (i == from) s else s.substring(0, from).concat(s.substring(i))
      }
    } else if (isSpecialFloat(s, from)) s
    else {
      val point = skipDigits(s, from)
      val hasPoint = point < s.length && s.charAt(point) == '.'
      val exponent = if (hasPoint) skipDigits(s, point + 1) else point
      val needsZero = point == from && from == 1
      val needsSign = exponent < s.length && isDigit(s.charAt(exponent + 1))
      if (hasPoint && !needsZero && !needsSign) s
      else {
        val sb = new java.lang.StringBuilder(s.length + 4)
        sb.append(s, 0, from)
        if (needsZero) sb.append('0')
        sb.append(s, from, exponent)
        if (!hasPoint) sb.append(".0")
        if (exponent < s.length) {
          sb.append(s.charAt(exponent))
          if (needsSign) sb.append('+')
          sb.append(s, exponent + 1, s.length)
        }
        sb.toString
      }
    }
  }

  /** Returns whether a scalar of type `kind` can have a text of type `plainKind`. A float can be
    * written as a decimal integer.
    */
  private def isValid(s: String, plainKind: Int, kind: Int): Boolean =
    plainKind == kind || kind == Float && plainKind == Int && radix(s) == 10

  /** Returns whether a scalar of type `kind` can have the text `s`. */
  def isValid(s: String, kind: Int): Boolean = kind == Str || isValid(s, kindOf(s), kind)

  /** Returns the type of the text as a plain scalar, or [[Str]] for a string or a custom tag.
    * Throws an exception if there can't be a scalar with this text, type and custom tag.
    */
  def requireValid(text: String, kind: YamlKind, tag: String): Int = {
    if (text eq null) throw new NullPointerException("The text of a scalar can't be null")
    YamlTag.requireCustom(tag)
    if ((tag ne null) || kind == YamlKind.Str) Str
    else {
      val plainKind = kindOf(text)
      if (!isValid(text, plainKind, kind.ordinal))
        throw new IllegalArgumentException(
          s"${YamlError.quote(text)} is not valid for the type $kind",
        )
      plainKind
    }
  }

  /** Returns the base of the integer `s`, or 10 for a float. */
  def radix(s: String): Int =
    if (s.length < 3 || s.charAt(0) != '0') 10
    else if (s.charAt(1) == 'x') 16
    else if (s.charAt(1) == 'o') 8
    else 10

  /** Returns the nearest `Double` to a hexadecimal or octal integer, in linear time. */
  def radixToDouble(s: String): Double = {
    val bitsPerDigit = if (radix(s) == 16) 4 else 3
    var i = 2
    while (i < s.length && s.charAt(i) == '0') i += 1
    // The leading digits fit exactly in a Long. The remaining digits determine the shift in bits.
    // If one of them isn't 0, set the lowest bit, so that a value just above a tie is rounded up.
    var bits = 0L
    while (i < s.length && bits >>> 58 == 0) {
      bits = bits << bitsPerDigit | Character.digit(s.charAt(i), 16)
      i += 1
    }
    val shift = (s.length - i).toLong * bitsPerDigit
    while (i < s.length && (bits & 1) == 0) {
      if (s.charAt(i) != '0') bits |= 1
      i += 1
    }
    if (shift > 1023) Double.PositiveInfinity
    else bits.toDouble * java.lang.Double.longBitsToDouble((shift + 1023) << 52)
  }

  private def octalToHex(s: String): String = {
    val reversed = new java.lang.StringBuilder(s.length)
    var bits = 0
    var count = 0
    var i = s.length - 1
    while (i >= 2) {
      bits |= (s.charAt(i) - '0') << count
      count += 3
      if (count >= 4) {
        reversed.append(Character.forDigit(bits & 0xf, 16))
        bits >>= 4
        count -= 4
      }
      i -= 1
    }
    reversed.append(Character.forDigit(bits, 16))
    var length = reversed.length
    while (length > 1 && reversed.charAt(length - 1) == '0') length -= 1
    reversed.setLength(length)
    "0x".concat(reversed.reverse.toString)
  }

  private def skipDigits(s: String, from: Int): Int = {
    var i = from
    while (i < s.length && isDigit(s.charAt(i))) i += 1
    i
  }

  private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'

  private def isDigitOf(c: Char, isHex: Boolean): Boolean =
    if (isHex) isDigit(c) || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F'
    else c >= '0' && c <= '7'

  // ---- Writing ----

  /** Returns whether the string `s` needs quotes in block style. Without them, a parser of YAML 1.2
    * or 1.1 would read another type or text.
    */
  def needsQuotes(s: String): Boolean = {
    val length = s.length
    if (length == 0) return true
    val c0 = s.charAt(0)
    (c0: @switch) match {
      case ' ' | ',' | '[' | ']' | '{' | '}' | '#' | '&' | '*' | '!' | '|' | '>' | '\'' | '"' |
          '%' | '@' | '`' =>
        return true
      case '-' | '?' | ':' =>
        if (length == 1 || s.charAt(1) == ' ') return true
        if (c0 == '-' && (isMarker(s) || isNumberLike(s))) return true
      case '.' => if (isMarker(s) || isNumberLike(s)) return true
      case '+' | '0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' =>
        if (isNumberLike(s)) return true
      case 'n' | 'N' | 't' | 'T' | 'f' | 'F' | 'y' | 'Y' | 'o' | 'O' =>
        if (length <= 5 && isWord(s)) return true
      case '~' => if (length == 1) return true
      case '<' => if (s == "<<") return true
      case '=' => if (length == 1) return true
      case _ =>
    }
    var previous = ' '
    var i = 0
    while (i < length) {
      val c = s.charAt(i)
      if (c <= ' ') {
        if (c < ' ' || previous == ':') return true
      } else if (c == '#') { if (previous == ' ') return true }
      else if (c >= '\u007F' && (!isPrintable(c) || Character.isSurrogate(c) && !isPair(s, i)))
        return true
      previous = c
      i += 1
    }
    previous == ' ' || previous == ':'
  }

  /** Returns whether each surrogate in `s` belongs to a pair. */
  def hasOnlyPairs(s: String): Boolean =
    s.indices.forall(i => !Character.isSurrogate(s.charAt(i)) || isPair(s, i))

  /** Returns whether the surrogate at `i` belongs to a pair. */
  def isPair(s: String, i: Int): Boolean =
    if (Character.isHighSurrogate(s.charAt(i)))
      i + 1 < s.length && Character.isLowSurrogate(s.charAt(i + 1))
    else i > 0 && Character.isHighSurrogate(s.charAt(i - 1))

  /** Returns whether `s` starts with `---` or `...` as a document marker does. */
  private def isMarker(s: String): Boolean = {
    val c = s.charAt(0)
    s.length >= 3 && s.charAt(1) == c && s.charAt(2) == c && (s.length == 3 || s.charAt(3) <= ' ')
  }

  /** Returns whether `s` is a boolean or null in YAML 1.2 or PyYAML. */
  private def isWord(s: String): Boolean = s match {
    case "null" | "Null" | "NULL" | "true" | "True" | "TRUE" | "false" | "False" | "FALSE" | "yes" |
        "Yes" | "YES" | "no" | "No" | "NO" | "on" | "On" | "ON" | "off" | "Off" | "OFF" =>
      true
    case _ => false
  }

  /** Returns whether `s` is a number or a date in YAML 1.1 or 1.2. It also returns true for some
    * similar texts, such as `12:99`.
    */
  private def isNumberLike(s: String): Boolean = numberKind(s) != Str || isYaml11Number(s)

  private def isYaml11Number(s: String): Boolean = {
    val length = s.length
    val from = if (s.charAt(0) == '-' || s.charAt(0) == '+') 1 else 0
    if (from == length) return false
    val c = s.charAt(from)
    if (c == '0' && from + 2 < length) {
      val base = s.charAt(from + 1)
      if (base == 'b' || base == 'x') {
        var i = from + 2
        while (
          i < length && {
            val d = s.charAt(i)
            d == '_' || (if (base == 'x') isDigitOf(d, isHex = true) else d == '0' || d == '1')
          }
        ) i += 1
        return i == length
      }
    }
    if (c == '.') {
      if (from + 1 == length) return false
      if (!isDigit(s.charAt(from + 1))) return isSpecialFloat(s, from)
    } else if (!isDigit(c)) return false
    else if (from == 0 && isDate(s)) return true
    // Digits with `_` between them, and `:` between the parts of a number with the base 60
    var i = from
    while (i < length && (isDigit(s.charAt(i)) || s.charAt(i) == '_' || s.charAt(i) == ':')) i += 1
    if (i < length && s.charAt(i) == '.') {
      i += 1
      while (i < length && (isDigit(s.charAt(i)) || s.charAt(i) == '_')) i += 1
    }
    if (i < length && (s.charAt(i) == 'e' || s.charAt(i) == 'E')) {
      i += 1
      if (i < length && (s.charAt(i) == '+' || s.charAt(i) == '-')) i += 1
      i = skipDigits(s, i)
    }
    i == length
  }

  private def isDate(s: String): Boolean =
    s.length >= 8 && s.charAt(4) == '-' && skipDigits(s, 0) == 4 && {
      var i = 5
      while (
        i < s.length && {
          val c = s.charAt(i)
          isDigit(c) || c == '-' || c == ':' || c == '.' || c == '+' || c == ' ' || c == 'T' ||
          c == 't' || c == 'Z'
        }
      ) i += 1
      i == s.length
    }

  /** Returns whether `c` can be written without an escape. U+0085, U+2028 and U+2029 can't, because
    * they are line breaks in YAML 1.1.
    */
  def isPrintable(c: Char): Boolean =
    c >= ' ' && c < '\u007F' ||
      c >= '\u00A0' && c != '\u2028' && c != '\u2029' && c != '\uFEFF' && c < '\uFFFE'

  def appendHex(c: Char, sb: java.lang.StringBuilder): Unit = {
    var shift = 12
    while (shift >= 0) {
      sb.append(Character.forDigit((c >> shift) & 0xf, 16))
      shift -= 4
    }
  }
}
