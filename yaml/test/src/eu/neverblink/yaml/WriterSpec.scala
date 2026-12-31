package eu.neverblink.yaml

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks

class WriterSpec extends AnyWordSpec, Matchers, ScalaCheckPropertyChecks {
  import YamlGen.*

  private def toJson(node: Yaml): ujson.Value = node match {
    case s: Yaml.Scalar =>
      s.kind match {
        case YamlKind.Null => ujson.Null
        case YamlKind.Bool => ujson.Bool(s.asBoolean.get)
        case YamlKind.Int | YamlKind.Float if s.asDouble.exists(d => !d.isInfinite) =>
          ujson.Num(s.asDouble.get)
        case _ => ujson.Str(s.text)
      }
    case s: Yaml.Sequence => ujson.Arr.from(s.items.map(toJson))
    case m: Yaml.Mapping => ujson.Obj.from(m.entries.map((k, v) => k -> toJson(v)))
  }

  "YamlWriter" should {
    "write nested collections" in {
      Yaml.read(
        "{a: [], b: {}, c: [[], {}, [1, [2]], {d: 1, e: {f: ~}}], g: [{h: [x]}]}",
      ).write shouldBe
        """a: []
          |b: {}
          |c:
          |  - []
          |  - {}
          |  - - 1
          |    - - 2
          |  - d: 1
          |    e:
          |      f: null
          |g:
          |  - h:
          |      - x
          |""".stripMargin
      Yaml.seq().write shouldBe "[]\n"
      Yaml.Mapping.empty.write shouldBe "{}\n"
      Yaml.string("a").write shouldBe "a\n"
    }

    "quote strings that would read back as something else" in {
      val quoted = Seq(
        "",
        " a",
        "a ",
        "a: b",
        "a:",
        "a #b",
        "- a",
        "-",
        "? a",
        "?",
        ": a",
        "---",
        "...",
        "--- a",
        "#a",
        "[a",
        "]",
        "{a",
        "}",
        ",a",
        "&a",
        "*a",
        "!a",
        "|",
        ">",
        "'a",
        "\"a",
        "%a",
        "@a",
        "`a",
        "null",
        "~",
        "true",
        "False",
        "1",
        "-1",
        "1.5",
        ".5",
        ".inf",
        ".nan",
        "0x1F",
        "0o17",
        "1e3",
        "a\nb",
        "a\tb",
        "a\rb",
        "\u0000",
        "\u0085",
        "\u2028",
        "\u2029",
        "\uFEFF",
        "\uFFFE",
        // For YAML 1.1
        "yes",
        "No",
        "ON",
        "off",
        "1_000",
        "0b11",
        "017",
        "1:30",
        "2001-12-14",
        "<<",
        "=",
        "2001-12-14 21:59:43.10 -5",
        "2001-12-14T21:59:43." + "1" * 50,
        "0x_1",
        "1_0.5",
        "190:20:30.15",
      )
      for (s <- quoted) withClue(s"'$s': ")(Yaml.string(s).write should startWith("\""))
    }

    "write other strings plain" in {
      val plain = Seq(
        "a",
        "a b",
        "a:b",
        "a#b",
        "-a",
        "?a",
        ":a",
        "https://example.org/#x",
        "ex:name",
        "1.0.0",
        "v1",
        "1a",
        "a'b",
        "a\"b",
        "a\\b",
        "a, b",
        "a [b]",
        "é",
        "\uD83D\uDE00",
        "nullable",
        "y",
        "n",
        "yes!",
        "----",
        "-x-",
        "...a",
        "+",
        "1-2",
        "2001-12-14x",
        "<",
        "==",
        "0xyz",
        ".a",
      )
      for (s <- plain) withClue(s"'$s': ")(Yaml.string(s).write shouldBe s + "\n")
    }

    "quote keys as it does strings" in {
      Yaml.map(Seq("yes", "1", "a: b", "", "a", "--- a").map(_ -> Yaml.nullValue)*).write shouldBe
        "\"yes\": null\n\"1\": null\n\"a: b\": null\n\"\": null\na: null\n\"--- a\": null\n"
    }

    "write numbers as YAML 1.1 reads them too" in {
      val numbers = Seq(
        "012" -> "12",
        "-007" -> "-7",
        "+08" -> "+8",
        "000" -> "0",
        "0o17" -> "0xf",
        "0o7654321" -> "0x1f58d1",
        "0o0" -> "0x0",
        "0x1F" -> "0x1F",
        "1e3" -> "1.0e+3",
        "1.5E3" -> "1.5E+3",
        "1.e-3" -> "1.e-3",
        ".5" -> ".5",
        "-.5" -> "-0.5",
        "+.5e1" -> "+0.5e+1",
        "12" -> "12",
        "1.50" -> "1.50",
        "-.inf" -> "-.inf",
      )
      for ((text, written) <- numbers) {
        val node = Yaml.read(text)
        withClue(s"$text: ") {
          node.write shouldBe written + "\n"
          Yaml.read(node.write) shouldBe node
          Yaml.read(node.write).asDouble shouldBe node.asDouble
        }
      }
    }

    "write long keys with '?'" in {
      val node = Yaml.map("a" * 1025 -> Yaml.int(1), "\n" * 512 -> Yaml.seq(Yaml.int(2)))
      node.write shouldBe
        s"? ${"a" * 1025}\n: 1\n? \"${"\\n" * 512}\"\n:\n  - 2\n"
      Yaml.read(node.write) shouldBe node
      val short = Yaml.map("a" * 1024 -> Yaml.int(1), "\n" * 511 -> Yaml.int(1))
      short.write should not include "?"
      Yaml.read(short.write) shouldBe short
    }

    "refuse half of a surrogate pair in a key" in {
      an[IllegalArgumentException] should be thrownBy Yaml.map("\uD800" -> Yaml.int(1)).write
    }

    "write a character for half of a surrogate pair" in {
      Yaml.string("a\uD83D").write shouldBe "\"a\uFFFD\"\n"
      Yaml.string("\uDE00\uD83D\uDE00").write shouldBe "\"\uFFFD\uD83D\uDE00\"\n"
    }

    "quote every string that PyYAML reads as another type" in {
      // The patterns of PyYAML's implicit resolvers
      val pyYaml = Seq(
        "yes|Yes|YES|no|No|NO|true|True|TRUE|false|False|FALSE|on|On|ON|off|Off|OFF",
        "[-+]?(?:[0-9][0-9_]*)\\.[0-9_]*(?:[eE][-+][0-9]+)?|\\.[0-9][0-9_]*(?:[eE][-+][0-9]+)?" +
          "|[-+]?[0-9][0-9_]*(?::[0-5]?[0-9])+\\.[0-9_]*|[-+]?\\.(?:inf|Inf|INF)|\\.(?:nan|NaN|NAN)",
        "[-+]?0b[0-1_]+|[-+]?0[0-7_]+|[-+]?(?:0|[1-9][0-9_]*)|[-+]?0x[0-9a-fA-F_]+" +
          "|[-+]?[1-9][0-9_]*(?::[0-5]?[0-9])+",
        "<<|=|~|null|Null|NULL|",
        "[0-9][0-9][0-9][0-9]-[0-9][0-9]-[0-9][0-9]" +
          "|[0-9][0-9][0-9][0-9]-[0-9][0-9]?-[0-9][0-9]?(?:[Tt]|[ \\t]+)[0-9][0-9]?" +
          ":[0-9][0-9]:[0-9][0-9](?:\\.[0-9]*)?(?:[ \\t]*(?:Z|[-+][0-9][0-9]?(?::[0-9][0-9])?))?",
      ).mkString("|").r
      forAll(numberLike, minSuccessful(20000)) { s =>
        if (pyYaml.matches(s)) withClue(s"'$s': ")(Scalars.needsQuotes(s) shouldBe true)
      }
    }

    "write what reads back the same" in {
      forAll(node(4), minSuccessful(3000)) { n =>
        val text = n.write
        val read = Yaml.read(text)
        read shouldBe n
        // Equality ignores the order of keys
        read.write shouldBe text
      }
    }

    "write the same with a small buffer" in {
      forAll(node(3), minSuccessful(500)) { n =>
        val out = new java.io.StringWriter
        val writer = new YamlWriter(out, 1)
        writer.node(n)
        writer.flush()
        out.toString shouldBe n.write
      }
    }

    "return a text of any length" in {
      YamlWriter.text(_ => ()) shouldBe ""
      // The writer splits the text into parts of 8192 characters. A part can end between the two
      // halves of an emoji.
      for (length <- Seq(254, 255, 256, 257, 8190, 8191, 8192, 8193, 16384, 50000))
        for (end <- Seq("a", "é", "€", "😀")) {
          val text = "b" * (length - end.length) + end
          Yaml.string(text).write shouldBe text + "\n"
          Yaml.seq(Yaml.string(text), Yaml.string(text)).write shouldBe s"- $text\n- $text\n"
        }
    }
  }

  "YamlBuilder" should {
    "keep nothing of a collection for the next one" in {
      val sizes = Seq(3, 2000, 0, 1, 9, 8, 0, 1025, 2)
      def make(n: Int, i: Int) =
        if (i % 2 == 0) Yaml.seq((1 to n).map(Yaml.int(_))*)
        else Yaml.map((1 to n).map(k => s"$i-$k" -> Yaml.int(k))*)
      for (shift <- 0 to 1) {
        val all = Yaml.seq(sizes.zipWithIndex.map((n, i) => make(n, i + shift))*)
        val builder = new YamlBuilder
        builder.node(all)
        builder.result() shouldBe all
        builder.result().write shouldBe all.write
      }
    }

    "make the tree of the events" in {
      forAll(node(4), minSuccessful(500)) { n =>
        val builder = new YamlBuilder
        builder.node(n)
        builder.result() shouldBe n
      }
    }

    "refuse events in a wrong order, as the writer does" in {
      def refuse(before: YamlSink => Unit)(event: YamlSink => Unit) =
        for (sink <- Seq(new YamlBuilder, new YamlWriter(new java.io.StringWriter))) {
          before(sink)
          an[IllegalStateException] should be thrownBy event(sink)
          // The event is ignored, so the same one fails again
          an[IllegalStateException] should be thrownBy event(sink)
        }
      // An empty collection, and one with an entry
      val mappings = Seq[YamlSink => Unit](
        _.mappingStart(),
        { sink => sink.mappingStart(); sink.key("a"); sink.sequenceStart(); sink.sequenceEnd() },
      )
      val sequences = Seq[YamlSink => Unit](
        _.sequenceStart(),
        { sink => sink.sequenceStart(); sink.mappingStart(); sink.mappingEnd() },
      )
      for (before <- mappings) {
        refuse(before)(_.string("a"))
        refuse(before)(_.mappingStart())
        refuse(before)(_.sequenceEnd())
        refuse { sink => before(sink); sink.key("b") }(_.key("c"))
        refuse { sink => before(sink); sink.key("b") }(_.mappingEnd())
        refuse { sink => before(sink); sink.mappingEnd() }(_.mappingEnd())
      }
      for (before <- sequences) {
        refuse(before)(_.key("a"))
        refuse(before)(_.mappingEnd())
        refuse { sink => before(sink); sink.sequenceEnd() }(_.string("a"))
      }
      refuse(_ => ())(_.key("a"))
      refuse(_ => ())(_.mappingEnd())
      refuse(_.string("a"))(_.sequenceStart())
    }

    "say why a collection can't end" in {
      def message(sink: YamlSink)(events: YamlSink => Unit) =
        the[IllegalStateException].thrownBy(events(sink)).getMessage
      for (make <- Seq(() => new YamlBuilder, () => new YamlWriter(new java.io.StringWriter))) {
        message(make())(_.mappingEnd()) shouldBe "There is no open collection to end"
        message(make()) { s => s.mappingStart(); s.sequenceEnd() } shouldBe
          "Expected the end of a mapping"
        message(make()) { s => s.sequenceStart(); s.mappingEnd() } shouldBe
          "Expected the end of a sequence"
        message(make()) { s => s.mappingStart(); s.key("a"); s.mappingEnd() } shouldBe
          "Expected a value after the key"
      }
    }

    "refuse to give an incomplete tree" in {
      for (events <- Seq[YamlBuilder => Unit](_ => (), _.sequenceStart(), _.mappingStart())) {
        val builder = new YamlBuilder
        events(builder)
        an[IllegalStateException] should be thrownBy builder.result()
      }
    }

    "refuse a text that is not valid for its type, as the writer does" in {
      def sinks = Seq(new YamlBuilder, new YamlWriter(new java.io.StringWriter))
      val invalid = Seq(
        "" -> YamlKind.Bool,
        "yes" -> YamlKind.Bool,
        "1.5" -> YamlKind.Int,
        "x" -> YamlKind.Float,
        "0x10" -> YamlKind.Float,
        "x" -> YamlKind.Null,
        "1\nb: 2" -> YamlKind.Int,
      )
      for ((text, kind) <- invalid; sink <- sinks)
        withClue(s"$text, $kind: ") {
          an[IllegalArgumentException] should be thrownBy sink.scalar(text, kind)
          sink.scalar(text, kind, "!tag")
        }
      for (sink <- sinks) sink.scalar("12", YamlKind.Float)
      for (sink <- sinks; tag <- Seq(null, "!tag"))
        a[NullPointerException] should be thrownBy sink.scalar(null, YamlKind.Str, tag)
      for (sink <- sinks) a[NullPointerException] should be thrownBy sink.node(null)
      for (sink <- sinks; tag <- Seq("", "!", YamlTag.Int, YamlTag.Map, "!\uD800")) {
        an[IllegalArgumentException] should be thrownBy sink.scalar("1", YamlKind.Int, tag)
        an[IllegalArgumentException] should be thrownBy sink.mappingStart(tag)
        an[IllegalArgumentException] should be thrownBy sink.sequenceStart(tag)
        an[IllegalArgumentException] should be thrownBy Yaml.Scalar.tagged(tag, "1")
      }
    }
  }

  "YamlReader" should {
    "read JSON as a JSON parser does" in {
      forAll(node(4), minSuccessful(2000)) { n =>
        val json = toJson(n)
        for (indent <- Seq(-1, 0, 2)) {
          val text = json.render(indent, escapeUnicode = indent == 0)
          toJson(Yaml.read(text)) shouldBe json
          toJson(Yaml.read(text.replace("\n ", "\n\t"))) shouldBe json
        }
      }
    }

    "read any text or refuse it with a YamlError" in {
      forAll(yamlLike, minSuccessful(20000)) { text =>
        val whole = Events.orError(YamlReader(text))
        Events.orError(YamlReader.from(new Events.Chunks(text, 1))) shouldBe whole
        Yaml.parse(text, YamlOptions(aliases = true, tags = Set("!t"))).foreach { n =>
          Yaml.read(n.write, YamlOptions(tags = Set("!t"))) shouldBe n
        }
      }
    }
  }
}
