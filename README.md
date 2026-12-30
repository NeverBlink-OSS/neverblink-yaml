# neverblink-yaml

A YAML 1.2 parser and writer for Scala 3, on JVM, JS and Native. It has no dependencies.

- **Correct:** it passes all 402 cases of the official [yaml-test-suite](https://github.com/yaml/yaml-test-suite), including the 94 that must be refused.
- **Safe:** there are limits on nesting and on what aliases can stand for. Reading takes time in line with the size of the input. Duplicate keys are an error.
- **Streaming:** it can read from a `Reader` and write to a `Writer`, without the whole text or tree in memory.
- **As simple as JSON:** a tree has only what JSON has, and mapping keys are strings.

It started as a fork of [scala-yaml](https://github.com/VirtusLab/scala-yaml) by VirtusLab, from the [faster version](https://github.com/plokhotnyuk/scala-yaml) by Andriy Plokhotnyuk. The API is not compatible with it.

```scala
mvn"eu.neverblink.yaml::neverblink-yaml::<version>"
```

## Read

```scala
import eu.neverblink.yaml.*

val schema = Yaml.read(text) // or Yaml.parse(text), which gives an Either

schema("classes")("Person")("abstract").asBoolean // Some(true)
schema.get("missing")                             // None
schema("name").line                               // where it is in the text
```

By default, aliases, custom tags, and keys that are null or collections are errors. Aliases and tags can be allowed:

```scala
Yaml.read(text, YamlOptions(aliases = true, tags = Set("!template")))
```

`Yaml.readAll` reads a stream of documents, and `Yaml.readFrom` reads from a `java.io.Reader`.

## Change

Trees don't change. These methods give a new one:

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

There is one style. Strings are quoted if any parser, also one for YAML 1.1 such as PyYAML, would read them as something else.

## Use events

`YamlReader` gives the events of any YAML 1.2 document, without a tree. `YamlWriter` takes events and writes them as they come.

## Things to know

- Types follow YAML 1.2. So `yes` and `on` are strings, and `012` is 12.
- A closing `]` or `}` may be right below the key, as in formatted JSON. The spec wants it further in, but most parsers read it.
- A block text (`|` or `>`) at the end of a file ends with a line break even if the file doesn't, as the test suite requires. PyYAML doesn't add one.
- The current line is kept in memory. A large document on one line is not read in parts.
- An unpaired surrogate is written as U+FFFD.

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

`yaml/test/yaml-test-suite` is the `data` branch of the test suite at commit `6ad3d2c`, without its indexes by name and tag. It has its own license, in the same folder.
