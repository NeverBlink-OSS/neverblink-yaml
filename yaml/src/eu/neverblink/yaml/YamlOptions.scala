package eu.neverblink.yaml

/** What [[Yaml.parse]] accepts. The default is YAML that holds only what JSON can.
  *
  * @param aliases
  *   whether to allow anchors and aliases. An alias stands for the same node as its anchor.
  * @param tags
  *   which custom tags to allow, such as `Set("!template")`, or `_ => true` for all. They are given
  *   by their full names, so `!!binary` is `tag:yaml.org,2002:binary`. The node then has it as its
  *   [[Yaml.tag]].
  * @param maxDepth
  *   the most levels that collections may be nested in
  * @param maxAliasedNodes
  *   the most nodes that all aliases of a document may stand for. Without a limit, a small document
  *   could stand for billions of nodes.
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
