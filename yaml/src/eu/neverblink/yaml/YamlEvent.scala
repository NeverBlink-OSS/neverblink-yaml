package eu.neverblink.yaml

/** The kinds of events that [[YamlReader.next]] returns.
  *
  * A document is a [[DocumentStart]], one node and a [[DocumentEnd]]. A node is a [[Scalar]], an
  * [[Alias]], or the start of a collection with its content and its end. In a mapping, each key is
  * followed by its value.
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

/** How a scalar was written, in [[YamlReader.style]]. */
object YamlStyle {
  final val Plain = 0
  final val SingleQuoted = 1
  final val DoubleQuoted = 2

  /** A `|` scalar. */
  final val Literal = 3

  /** A `>` scalar. */
  final val Folded = 4
}

/** The full names of the standard tags, which are written as `!!str` and so on. */
object YamlTag {
  final val Prefix = "tag:yaml.org,2002:"
  final val Str = "tag:yaml.org,2002:str"
  final val Int = "tag:yaml.org,2002:int"
  final val Float = "tag:yaml.org,2002:float"
  final val Bool = "tag:yaml.org,2002:bool"
  final val Null = "tag:yaml.org,2002:null"
  final val Seq = "tag:yaml.org,2002:seq"
  final val Map = "tag:yaml.org,2002:map"

  /** The tag `!`, which says that a scalar is a string whatever its text. */
  final val NonSpecific = "!"
}
