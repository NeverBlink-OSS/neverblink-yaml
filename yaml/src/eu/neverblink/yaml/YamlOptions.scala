package eu.neverblink.yaml

/** Configures [[Yaml.parse]]. By default, the tree has the same structure as JSON.
  *
  * @param aliases
  *   whether to allow anchors and aliases. The tree has the same node for an alias and its anchor.
  *   An alias of a text with more than 1024 characters can't be a key.
  * @param tags
  *   returns whether to allow a custom tag. For example, `Set("!template")` allows one tag, and
  *   `_ => true` allows all. It gets the full name of a tag, which is `tag:yaml.org,2002:binary`
  *   for `!!binary`. The tag of a node is in [[Yaml.tag]].
  * @param maxDepth
  *   the maximum nesting depth of collections
  * @param maxAliasedNodes
  *   the maximum total number of nodes that the aliases of one document repeat. Without this limit,
  *   a small document could expand to billions of nodes. The limit doesn't include the length of
  *   texts.
  */
final case class YamlOptions(
    aliases: Boolean = false,
    tags: String => Boolean = Set.empty,
    maxDepth: Int = YamlReader.DefaultMaxDepth,
    maxAliasedNodes: Int = 1_000_000,
)

object YamlOptions {
  val default: YamlOptions = YamlOptions()
}
