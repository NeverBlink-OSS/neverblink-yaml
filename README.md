# neverblink-yaml

A YAML 1.2 parser and writer for Scala 3, on JVM, JS and Native. It has no dependencies.

- **Correct:** it passes all 402 cases of the official [yaml-test-suite](https://github.com/yaml/yaml-test-suite), including the 94 that must be refused.
- **Safe:** there are limits on the nesting depth and on the number of nodes that aliases repeat. Reading a tree with duplicate keys is an error. Malicious input, such as keys with the same hash, doesn't cause quadratic parsing time.
- **Streaming:** it can read from a `Reader` and write to a `Writer`, without the whole text or tree in memory.
- **As simple as JSON:** a tree has only what JSON has, and mapping keys are strings.

This project started as a fork of the [faster version](https://github.com/plokhotnyuk/scala-yaml) of [scala-yaml](https://github.com/VirtusLab/scala-yaml). VirtusLab wrote scala-yaml, and Andriy Plokhotnyuk made it faster. The API is new and not compatible with scala-yaml.

```scala
mvn"eu.neverblink.yaml::neverblink-yaml::0.1.0"
```

## Read

```scala
import eu.neverblink.yaml.*

val schema = Yaml.read(text) // or Yaml.parse(text), which returns an Either

schema("classes")("Person")("abstract").asBoolean // Some(true)
schema.get("missing")                             // None
schema("name").line                               // where it is in the text
```

By default, anchors, aliases and custom tags are errors in a tree. `YamlOptions` can allow them:

```scala
Yaml.read(text, YamlOptions(aliases = true, tags = Set("!template")))
```

The keys of a mapping are strings. A key that is null or a collection, or has a custom tag, is always an error. The merge key `<<` isn't supported either, but `"<<"` in quotes is a normal key.

`Yaml.readAll` reads a stream of documents, and `Yaml.readFrom` reads from a `java.io.Reader`.

## Change

Trees are immutable. These methods return a new one:

```scala
schema + ("name" -> Yaml.string("123")) - "prefixes"
schema.renameKey("ontology", "concepts")
schema.updated("prefixes")(_ + ("ex" -> Yaml.string("https://example.org/")))
schema.updatedAt("classes", "Person", "abstract")(_ => Yaml.bool(true))
```

## Write

```scala
Yaml.map("name" -> Yaml.string("yes"), "tags" -> Yaml.seq()).write
// name: "yes"
// tags: []
```

There is one style. A string has quotes if a YAML 1.2 parser or PyYAML would read another type without them. Some YAML 1.1 parsers also read plain `y` and `n` as booleans, and the writer doesn't quote these.

## Use events

`YamlReader` reads the events of a document without building a tree. It supports all of YAML 1.2, but a prefix in a `%TAG` directive can have at most 256 characters.

```scala
val reader = YamlReader(text)
var event = reader.next()
while (event != YamlEvent.StreamEnd) {
  if (event == YamlEvent.Scalar) println(s"${reader.line}: ${reader.text}")
  event = reader.next()
}
```

`YamlWriter` writes one document from events. Keys are strings, and there are no aliases. It checks the order of the events, but not whether a key is repeated in a mapping.

```scala
val writer = new YamlWriter(out)
writer.mappingStart()
writer.key("name")
writer.string("yes")
writer.mappingEnd()
writer.flush()
```

## Things to know

- Types follow YAML 1.2. So `yes` and `on` are strings, and `012` is 12.
- A closing `]` or `}` may have the same indentation as its key, as in formatted JSON. The spec requires more indentation, but most parsers accept this too.
- The end of a file counts as a line break in a block scalar (`|` or `>`), as the test suite requires. For example, `"|\n  x"` is read as `"x\n"`, and `"|-\n  x"` as `"x"`. PyYAML reads both as `"x"`.
- The reader keeps the current line in memory, so a document on one line must fit in memory.
- The writer replaces an unpaired surrogate in a value with U+FFFD, and refuses one in a key.

## Work on it

```sh
./mill yaml.jvm.test
./mill yaml.js.test
./mill yaml.native.test  # needs clang, on the PATH or in LLVM_BIN
./mill fuzz.fuzz --seconds 60
./mill benchmark.runJmh
./mill __.reformat
```

The test with PyYAML is skipped if Python or PyYAML is missing.

To release a version, publish a GitHub release with a new tag, such as `v0.1.0`. The release workflow runs the tests and publishes the library to Maven Central.

`yaml/test/yaml-test-suite` is the `data` branch of the test suite at commit `6ad3d2c`, without its indexes by name and tag. It has its own license, in the same folder.
