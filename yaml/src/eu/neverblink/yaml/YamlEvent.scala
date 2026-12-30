package eu.neverblink.yaml

/** The events that [[YamlReader.next]] returns.
  *
  * A document is a [[DocumentStart]], one node and a [[DocumentEnd]]. A node is a [[Scalar]], an
  * [[Alias]], or a collection: its start event, its nodes and its end event. In a mapping, each key
  * comes before its value.
  */
object YamlEvent {
  final val StreamEnd = 0
  final val DocumentStart = 1
  final val DocumentEnd = 2
  final val MappingStart = 3
  final val MappingEnd = 4
  final val SequenceStart = 5
  final val SequenceEnd = 6
  final val Scalar = 7
  final val Alias = 8
}

/** The styles of a scalar, for [[YamlReader.style]]. */
object YamlStyle {
  final val Plain = 0
  final val SingleQuoted = 1
  final val DoubleQuoted = 2

  /** A `|` scalar. */
  final val Literal = 3

  /** A `>` scalar. */
  final val Folded = 4
}

/** The full names of the standard tags. For example, [[Str]] is the full name of `!!str`. */
object YamlTag {
  final val Prefix = "tag:yaml.org,2002:"
  final val Str = "tag:yaml.org,2002:str"
  final val Int = "tag:yaml.org,2002:int"
  final val Float = "tag:yaml.org,2002:float"
  final val Bool = "tag:yaml.org,2002:bool"
  final val Null = "tag:yaml.org,2002:null"
  final val Seq = "tag:yaml.org,2002:seq"
  final val Map = "tag:yaml.org,2002:map"

  /** The tag `!`. It makes a scalar a string. */
  final val NonSpecific = "!"

  private[yaml] def isStandard(tag: String): Boolean = tag match {
    case NonSpecific | Str | Int | Float | Bool | Null | Seq | Map => true
    case _ => false
  }

  /** Throws an exception if `tag` is neither null nor a valid custom tag. */
  private[yaml] def requireCustom(tag: String): Unit =
    if ((tag ne null) && (tag.isEmpty || isStandard(tag) || !Scalars.hasOnlyPairs(tag)))
      throw new IllegalArgumentException(s"${YamlError.quote(tag)} is not a custom tag")
}
