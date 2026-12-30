package eu.neverblink.yaml

/** Configures [[Yaml.parse]]. By default, the tree has the same structure as JSON.
  *
  * @param aliases
  *   whether to allow anchors and aliases. The tree has the same node for an alias and its anchor.
  * @param tags
  *   returns whether to allow the custom tag with this full name, such as
  *   `tag:yaml.org,2002:binary` for `!!binary`. Use `Set("!template")` to allow one tag, or
  *   `_ => true` to allow all tags.
  * @param maxDepth
  *   the maximum nesting depth of collections
  * @param maxAliasedNodes
  *   the maximum total number of nodes that the aliases of one document repeat. A text or tag
  *   counts as one more node for each 64 characters. Without this limit, a small document could
  *   expand to billions of nodes.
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
