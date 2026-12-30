package eu.neverblink.yaml

/** The type of the value of a [[Yaml.Scalar]], as in the core schema of YAML 1.2. */
enum YamlKind {
  case Null, Bool, Int, Float, Str
}

object YamlKind {
  private val all = values

  private[yaml] def of(ordinal: Int): YamlKind = all(ordinal)

  /** Returns the type that YAML gives to a plain scalar with this text. For example, `12` is an
    * [[Int]], and `yes` is a [[Str]].
    */
  def ofPlain(text: String): YamlKind = all(Scalars.kindOf(text))
}
