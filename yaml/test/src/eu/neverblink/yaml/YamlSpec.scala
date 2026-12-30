package eu.neverblink.yaml

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

class YamlSpec extends AnyWordSpec, Matchers {
  private def problem(text: String, options: YamlOptions = YamlOptions.default): String =
    Yaml.parse(text, options).fold(e => s"${e.problem} at ${e.line}:${e.column}", _.toString)

  private def mapping(node: Yaml): Yaml.Mapping = node match {
    case m: Yaml.Mapping => m
    case other => fail(s"Expected a mapping but found ${other.typeName}")
  }

  private val schema = Yaml.read(
    """name: people
      |prefixes:
      |  ex: https://example.org/
      |classes:
      |  Person:
      |    abstract: true
      |    slots: [id, age]
      |""".stripMargin,
  )

  "Yaml.parse" should {
    "find the types of YAML 1.2" in {
      val types = Seq(
        YamlKind.Null -> Seq("", "~", "null", "Null", "NULL"),
        YamlKind.Bool -> Seq("true", "True", "TRUE", "false", "False", "FALSE"),
        YamlKind.Int -> Seq("0", "-1", "+12", "012", "0x1F", "0o17", "-0"),
        YamlKind.Float ->
          Seq("1.0", ".5", "-.5", "1.", "1e3", "1E-3", "+1.5e+3", ".inf", "-.INF", "+.Inf", ".nan"),
        YamlKind.Str -> Seq(
          "yes",
          "No",
          "on",
          "tRUE",
          "1_000",
          "0b1",
          "0x",
          "0o8",
          "-0x1",
          "1.0.0",
          "2001-12-14",
          "12:30",
          "1e",
          "1e+",
          ".",
          "-.",
          "+",
          "-.nan",
          ".infx",
          "e3",
          ".e3",
        ),
      )
      for ((kind, texts) <- types; text <- texts)
        withClue(s"'$text': ") {
          Yaml.read(s"a: $text")("a") should matchPattern { case Yaml.Scalar(_, `kind`) => }
          YamlKind.ofPlain(text) shouldBe kind
        }
    }

    "take quoted and block text for strings" in {
      for (text <- Seq("'1'", "\"1\"", "!!str 1", "! 1", "|-\n  1"))
        Yaml.read(s"a: $text")("a") shouldBe Yaml.string("1")
    }

    "take document markers in quotes as text, unless a line starts with one" in {
      Yaml.read("'a\n\t--- b\n ...'") shouldBe Yaml.string("a --- b ...")
      problem("'a\n--- b'") shouldBe "A document marker can't be in quotes at 2:1"
      problem("'a\n... '") shouldBe "A document marker can't be in quotes at 2:1"
      Yaml.read("'a\n---b'") shouldBe Yaml.string("a ---b")
    }

    "read all escapes" in {
      Yaml.read(
        "\"\\0\\a\\b\\t\\n\\v\\f\\r\\e\\ \\\"\\/\\\\\\N\\_\\L\\P\\x41\\u0042\\U0001F600\\uD83D\\uDE00\"",
      ) shouldBe Yaml.string(
        "\u0000\u0007\b\t\n\u000B\f\r\u001B \"/\\\u0085\u00A0\u2028\u2029AB\uD83D\uDE00\uD83D\uDE00",
      )
    }

    "read JSON" in {
      Yaml.read("""{"a":[1,-2.5e3,true,null,"x\u00e9"],"b":{"c":{}},"d":[]}""") shouldBe Yaml.map(
        "a" -> Yaml.seq(
          Yaml.int(1),
          Yaml.Scalar.ofPlain("-2.5e3"),
          Yaml.bool(true),
          Yaml.nullValue,
          Yaml.string("xé"),
        ),
        "b" -> Yaml.map("c" -> Yaml.Mapping.empty),
        "d" -> Yaml.seq(),
      )
    }

    "take a closing bracket that is below the key" in {
      Yaml.read("a: {\n  b: [\n    1\n  ],\n}\nc: [\n]") shouldBe Yaml.read("{a: {b: [1]}, c: []}")
      Yaml.read("a:\n  b: [\n    x\n  ]") shouldBe Yaml.read("{a: {b: [x]}}")
      problem(
        "a:\n  b: [\n    x\n]",
      ) shouldBe "Expected an indentation of at least 3 but found 0 at 4:1"
      problem("a: [\nx]") shouldBe "Expected an indentation of at least 1 but found 0 at 2:1"
      problem("a: [\n  x\n], y") shouldBe "Expected the end of the line or a comment at 3:2"
    }

    "give null for an empty document" in {
      for (text <- Seq("", "\n", "# a comment", "---", "\uFEFF"))
        Yaml.read(text) shouldBe Yaml.nullValue
    }

    "refuse what scala-yaml read as something else" in {
      problem("a: \"abc") shouldBe "The quote is not closed at 1:4"
      problem("a: 'abc\nb: 1") shouldBe "Expected an indentation of at least 1 but found 0 at 2:1"
      problem("a: 1\nb: \u0000\nc: 3") shouldBe "The character U+0000 is not allowed here at 2:4"
      problem("a: 1\nb: 2\na: 3") shouldBe "The key 'a' is already on line 1 at 3:1"
      problem("[1]]") shouldBe "Expected the end of the line or a comment at 1:4"
      problem("a: [1, 2") shouldBe "The collection is not closed at 1:4"
      problem("\"\\q\"") shouldBe "The escape is not known at 1:2"
      problem("\"\\") shouldBe "The quote is not closed at 1:1"
      problem("\"\\uD83D\"") shouldBe "The escape is half of a surrogate pair at 1:2"
      problem("a: 1\n---\nb: 2") shouldBe "Expected one document but found another at 2:1"
      Yaml.read("\uFEFFa: 1") shouldBe Yaml.map("a" -> Yaml.int(1))
    }

    "refuse what JSON can't hold, by default" in {
      problem("a: &x 1") shouldBe "Anchors are not allowed here at 1:4"
      problem("a: &x [1]") shouldBe "Anchors are not allowed here at 1:4"
      problem("a: *x") shouldBe "Aliases are not allowed here at 1:4"
      problem("a: !foo 1") shouldBe "The tag '!foo' is not allowed here at 1:4"
      problem("a: !foo {b: 1}") shouldBe "The tag '!foo' is not allowed here at 1:4"
      problem("!foo a: 1") shouldBe "The tag '!foo' is not allowed here at 1:1"
      problem("[a]: 1") shouldBe "A key can't be a sequence at 1:1"
      problem("? {a: 1}\n: 1") shouldBe "A key can't be a mapping at 1:3"
      problem("~: 1") shouldBe "A key can't be null at 1:1"
      problem(": 1") shouldBe "A key can't be null at 1:1"
      problem("<<: 1") should startWith("Merge keys are not supported")
      Yaml.read("\"<<\": 1") shouldBe Yaml.map("<<" -> Yaml.int(1))
    }

    "check standard tags" in {
      Yaml.read("[!!int \"1\", !!float 1, !!bool 'true', !!null '']").toString shouldBe
        "- 1\n- !!float \"1\"\n- true\n- null\n"
      problem("!!int \"1\\nclasses: x\"") shouldBe
        "Expected an integer, because of the tag at 1:1"
      problem("!!map [1]") should startWith("The tag doesn't match")
      problem("!!seq 1") should startWith("The tag doesn't match")
      Yaml.read("!!float 012").asDouble shouldBe Some(12.0)
      for (text <- Seq("0x10", "0o17", "x"))
        problem(s"!!float $text") shouldBe "Expected a decimal number, because of the tag at 1:1"
    }

    "read aliases if they are allowed" in {
      val options = YamlOptions(aliases = true)
      val root = Yaml.read("a: &x [1]\nb: *x\n&k c: 2\nd: {*k : 3}", options)
      root("b") should be theSameInstanceAs root("a")
      root("d") shouldBe Yaml.map("c" -> Yaml.int(3))
      problem("&a [*a]", options) shouldBe
        "An alias can't refer to a node that contains it at 1:5"
      Yaml.readAll("&a 1\n---\n*a", options).next() shouldBe Yaml.int(1)
      a[YamlError] should be thrownBy Yaml.readAll("&a 1\n---\n*a", options).toList
    }

    "resolve an alias to the last anchor before it" in {
      val options = YamlOptions(aliases = true)
      Yaml.read("[&a [ &a inner ], *a]", options) shouldBe Yaml.read("[[inner], inner]")
      Yaml.read("[&a 1, &a 2, *a]", options) shouldBe Yaml.read("[1, 2, 2]")
      problem("&a\n &b 'x\n  y'", options) shouldBe "A node can't have two anchors at 2:2"
      problem("&a\n &b x", options) shouldBe "A node can't have two anchors at 2:2"
      problem("[&a 1, &a [*a]]", options) shouldBe
        "An alias can't refer to a node that contains it at 1:12"
    }

    "check keys with an anchor, and aliases as keys" in {
      val options = YamlOptions(aliases = true, tags = Set("!t"))
      problem("&a <<: 1", options) should startWith("Merge keys are not supported")
      problem("[&a <<, {*a : 1}]", options) should startWith("Merge keys are not supported")
      Yaml.read("[&a <<, *a]", options) shouldBe Yaml.read("[<<, <<]")
      Yaml.read("&a '<<': 1", options) shouldBe Yaml.map("<<" -> Yaml.int(1))
      Yaml.read("[&a '<<', {*a : 1}]", options) shouldBe Yaml.read("['<<', {'<<': 1}]")
      problem("[&a !t key, {*a : 1}]", options) should startWith("A key can't have a custom tag")
      problem("[&a ~, {*a : 1}]", options) should startWith("A key must be a scalar")
      problem("[&a [], {*a : 1}]", options) should startWith("A key must be a scalar")
    }

    "decode escapes in tags" in {
      def tag(text: String) = Yaml.read(text, YamlOptions(tags = _ => true)).tag
      tag("%TAG !e! tag:example.org,%41/\n--- !e!%42 x") shouldBe "tag:example.org,A/B"
      tag("!<tag:example.org,%C3%A9> x") shouldBe "tag:example.org,é"
      tag(Yaml.Scalar.tagged("!\uFFFD", "x").write) shouldBe "!\uFFFD"
      problem("!%FF x") shouldBe "The tag is not valid UTF-8 at 1:2"
      problem("%TAG !e! tag:%4\n--- x") shouldBe "Expected two hex digits after '%' at 1:14"
    }

    "take a byte order mark at the start of each document" in {
      Yaml.readAll("\uFEFFa\n...\n\uFEFF---\nb\n\uFEFF--- c\n...\n\uFEFFd").toList shouldBe
        Seq("a", "b", "c", "d").map(Yaml.string)
      Yaml.readAll("|\na\n\uFEFF--- >\nb\n\uFEFF---\nc").toList shouldBe
        Seq("a\n", "b\n", "c").map(Yaml.string)
      problem("a: \uFEFFb") shouldBe "The character U+FEFF is not allowed here at 1:4"
    }

    "keep the text of a node with a custom tag" in {
      val options = YamlOptions(tags = _ => true)
      for (text <- Seq("!!binary 0123", "!id 0012", "!id 1e3", "!id null", "!id 0o17", "!id")) {
        val node = Yaml.read(text, options)
        node.asString shouldBe Some(text.dropWhile(_ != ' ').trim)
        Yaml.read(node.write, options) shouldBe node
      }
      val builder = new YamlBuilder
      builder.scalar("012", YamlKind.Int, "!id")
      builder.result() shouldBe Yaml.Scalar.tagged("!id", "012")
    }

    "refuse null as input" in {
      a[NullPointerException] should be thrownBy Yaml.parse(null)
      a[NullPointerException] should be thrownBy Yaml.readAllFrom(null)
    }

    "keep the first position and last value of a repeated key" in {
      val entries = Seq("b" -> 1, "a" -> 2, "b" -> 3, "c" -> 4, "a" -> 5, "b" -> 6)
      val nodes = entries.map((key, value) => key -> Yaml.int(value))
      val builder = new YamlBuilder
      builder.mappingStart()
      for ((key, value) <- entries) {
        builder.key(key)
        builder.int(value)
      }
      builder.mappingEnd()
      for (node <- Seq(Yaml.map(nodes*), Yaml.map() ++ nodes, builder.result()))
        node.write shouldBe "b: 6\na: 5\nc: 4\n"
      val read = mapping(Yaml.read("x: 1\n\ny: 2") ++ Seq("y" -> Yaml.int(3), "z" -> Yaml.int(4)))
      (0 until 3).map(read.keyLine) shouldBe Seq(1, 3, 0)
    }

    "treat standard tags the same if all tags are allowed" in {
      val options = YamlOptions(tags = _ => true)
      Yaml.read("!!str 23: value", options) shouldBe Yaml.map("23" -> Yaml.string("value"))
      Yaml.read("!!map {a: !!seq []}", options) shouldBe Yaml.map("a" -> Yaml.seq())
      for (text <- Seq("!!map [1]", "!!seq {a: 1}", "!!int {a: 1}", "!!str [1]", "!!null []"))
        problem(text, options) shouldBe "The tag doesn't match the value at 1:1"
    }

    "give the line of the end" in {
      for ((text, line) <- Seq("a\n" -> 2, "|\n  x\n" -> 3, "|\n  x" -> 3, "'a'\n\n" -> 3)) {
        val reader = YamlReader(text)
        while (reader.next() != YamlEvent.StreamEnd) {}
        withClue(s"$text: ")(reader.line shouldBe line)
      }
    }

    "have a text only for scalars and aliases" in {
      for (text <- Seq("&a a: 1\n? b\n: [c: *a, {d}]", "[a]: 1", "- |\n x\n- 'y\n  z'")) {
        val reader = YamlReader(text)
        var event = reader.next()
        while (event != YamlEvent.StreamEnd) {
          val hasText = event == YamlEvent.Scalar || event == YamlEvent.Alias
          withClue(s"$text, event $event: ")((reader.text ne null) shouldBe hasText)
          event = reader.next()
        }
        reader.text shouldBe null
      }
    }

    "find the end of a collection that is a key" in {
      Yaml.read("[? \"] : value\" : x]") shouldBe Yaml.read("[{'] : value': x}]")
      Events.of(YamlReader("[!<!x]> a]: b")) should include("+SEQ\n=VAL <!x]> :a\n-SEQ\n=VAL :b")
      problem("[[? \"] : value\" : x]: y]") shouldBe "A key can't be a sequence at 1:2"
    }

    "read custom tags if they are allowed" in {
      val options = YamlOptions(tags = Set("!param", "!template"))
      val block = Yaml.read("type: !template http\nport: !param port\nlist: !param [1]", options)
      block("type").tag shouldBe "!template"
      block("type") shouldBe Yaml.Scalar.tagged("!template", "http")
      block("type") should not be Yaml.string("http")
      block("list").tag shouldBe "!param"
      block.write shouldBe "type: !template http\nport: !param port\nlist: !param\n  - 1\n"
      Yaml.read(block.write, options) shouldBe block
      problem("a: !secret x", options) shouldBe "The tag '!secret' is not allowed here at 1:4"
      Yaml.read("!!binary QQ==", YamlOptions(tags = _ => true)).tag shouldBe
        "tag:yaml.org,2002:binary"
    }

    "read a stream of documents one at a time" in {
      val documents = Yaml.readAll("a\n---\nb\n...\nc: [")
      documents.next() shouldBe Yaml.string("a")
      documents.next() shouldBe Yaml.string("b")
      a[YamlError] should be thrownBy documents.next()
      Yaml.readAll("").toList shouldBe Nil
    }

    "return a document that ends with '...' without reading more" in {
      // This reader fails at the end of the text. A stream that stays open would block there.
      final class Open(text: String) extends java.io.Reader {
        private val in = new java.io.StringReader(text)
        override def read(chars: Array[Char], from: Int, length: Int): Int = {
          val n = in.read(chars, from, length)
          if (n < 0) fail("Read more than the documents")
          n
        }
        override def close(): Unit = ()
      }
      for (lineBreak <- Seq("\n", "\r", "\r\n")) {
        val text = "--- a\n...\n--- |\n b\n...\n".replace("\n", lineBreak)
        val documents = Yaml.readAllFrom(new Open(text))
        documents.next() shouldBe Yaml.string("a")
        documents.next() shouldBe Yaml.string("b\n")
      }
      val broken = Yaml.readAll("a\n...\n\u0000")
      broken.next() shouldBe Yaml.string("a")
      a[YamlError] should be thrownBy broken.next()
    }
  }

  "The places of nodes" should {
    "be where the nodes start" in {
      val text = "# c\na:\n  - 'x y'\n  -   b: {c: [1, 23]}\n? d\n: e\n"
      val root = Yaml.read(text)
      def place(node: Yaml) = (node.line, node.column, node.width)
      place(root) shouldBe (2, 1, 0)
      place(root("a")) shouldBe (3, 3, 0)
      place(root("a")(0)) shouldBe (3, 5, 5)
      place(root("a")(1)) shouldBe (4, 7, 0)
      place(root("a")(1)("b")) shouldBe (4, 10, 0)
      place(root("a")(1)("b")("c")(1)) shouldBe (4, 18, 2)
      place(root("d")) shouldBe (6, 3, 1)
      val b = mapping(root("a")(1)("b"))
      (b.keyLine(0), b.keyColumn(0)) shouldBe (4, 11)
      (b.keyNode(0), b.keyNode(0).line) shouldBe (Yaml.string("c"), 4)
      val numbers = mapping(Yaml.read("x: 1\n12: 2"))
      numbers.keyNode(1) shouldBe Yaml.string("12")
      (numbers.plainKeyNode(1), numbers.plainKeyNode(1).line) shouldBe (Yaml.int(12), 2)
    }

    "include the anchor and the tag on the same line" in {
      val options = YamlOptions(aliases = true, tags = _ => true)
      def place(text: String, path: (String | Int)*) = {
        val node = Yaml.read(text, options).at(path*).node
        (node.line, node.column, node.width)
      }
      place("a: !t x y", "a") shouldBe (1, 4, 6)
      place("a: !t &b 'x' # c", "a") shouldBe (1, 4, 9)
      place("a: !t\n  x", "a") shouldBe (2, 3, 1)
      place("a: !t [1]", "a") shouldBe (1, 4, 0)
      place("a: !t |\n  x", "a") shouldBe (1, 4, 0)
      place("a: !t", "a") shouldBe (1, 4, 2)
      place("a: &b  !t  # c\nd: 1", "a") shouldBe (1, 4, 6)
      place("a: &b\n  !t\nd: 1", "a") shouldBe (2, 3, 2)
      place("a:  \nd: 1", "a") shouldBe (1, 3, 0)
      place("[ !t , 1]", 0) shouldBe (1, 3, 2)
      place("[ !t\n, 1]", 0) shouldBe (1, 3, 2)
      place("[ &b\n!t\n, 1]", 0) shouldBe (2, 1, 2)
      place("[ &b\n !t x]", 0) shouldBe (2, 2, 4)
      place("[ &b\n !t [x]]", 0) shouldBe (2, 2, 0)
      place("[ &b !t\n x]", 0) shouldBe (2, 2, 1)
      place("{a: !t}", "a") shouldBe (1, 5, 2)
      place("[!t x, &b [1]]", 0) shouldBe (1, 2, 4)
      place("[!t x, &b [1]]", 1) shouldBe (1, 8, 0)
      val m = mapping(Yaml.read("&a b: 1\n&c d: 2", options))
      (m.keyColumn(0), m.keyColumn(1)) shouldBe (1, 1)
    }

    "be zero for nodes made in code" in {
      val node = Yaml.map("a" -> Yaml.int(1))
      (node.line, node.column, node.keyLine(0), node.keyColumn(0)) shouldBe (0, 0, 0, 0)
    }

    "not matter for equality" in {
      Yaml.read("a: 1\nb: [x]") shouldBe Yaml.read("\n\n{b: ['x'], a: 1}")
      Yaml.read("a: 1\nb: [x]").hashCode shouldBe Yaml.read("{b: [x], a: 1}").hashCode
      Yaml.read("[~, True]") shouldBe Yaml.read("[null, true]")
      Yaml.read("[1, 2]") should not be Yaml.read("[2, 1]")
      Yaml.read("'1'") should not be Yaml.read("1")
      Yaml.read("[012, 0o17, 1e3, -.5]") shouldBe Yaml.read("[12, 0xf, 1.0e+3, -0.5]")
      Yaml.read("[012, 0o17]").hashCode shouldBe Yaml.read("[12, 0xf]").hashCode
      Yaml.read("1.0") should not be Yaml.read("1.00")
      val tagged = Seq("!a", "!b").map(Yaml.Scalar.tagged(_, "x"))
      tagged.distinctBy(_.hashCode).size shouldBe 2
    }
  }

  "Yaml" should {
    "find nodes" in {
      schema("classes")("Person")("slots")(1).asString shouldBe Some("age")
      schema.get("missing") shouldBe None
      schema("name").get("x") shouldBe None
      the[YamlError] thrownBy schema("classes")("Pet") should have message
        "The key 'Pet' is missing at line 5, column 3"
      the[YamlError] thrownBy schema("name")(0) should have message
        "Expected a sequence but found a string at line 1, column 7"
      schema.at("classes", "Person", "slots", 0) shouldBe Yaml.Found(Yaml.string("id"), 4, true)
      val found = schema.at("classes", "Person", "slots", 7, "x")
      (found.steps, found.isWhole, found.node.line, found.node.column) shouldBe (3, false, 7, 12)
    }

    "edit mappings and keep the order" in {
      val m = Yaml.read("{a: 1, b: 2, c: 3}")
      (m + ("b" -> Yaml.string("123"))).write shouldBe "a: 1\nb: \"123\"\nc: 3\n"
      (m + ("d" -> Yaml.bool(true)) - "a").write shouldBe "b: 2\nc: 3\nd: true\n"
      m.renameKey("b", "x").write shouldBe "a: 1\nx: 2\nc: 3\n"
      a[YamlError] should be thrownBy m.renameKey("b", "c")
      m.renameKey("x", "y") shouldBe m
      (m ++ Seq("a" -> Yaml.int(0), "z" -> Yaml.nullValue)).write shouldBe
        "a: 0\nb: 2\nc: 3\nz: null\n"
      m.write shouldBe "a: 1\nb: 2\nc: 3\n"
      a[YamlError] should be thrownBy (Yaml.int(1) + ("a" -> Yaml.int(1)))
    }

    "edit nodes deep in a tree" in {
      val edited = schema
        .updated("prefixes")(_ + ("this" -> Yaml.string("urn:x#")))
        .updatedAt("classes", "Person", "slots", 1)(_ => Yaml.string("birthday"))
      edited.write shouldBe
        """name: people
          |prefixes:
          |  ex: https://example.org/
          |  this: urn:x#
          |classes:
          |  Person:
          |    abstract: true
          |    slots:
          |      - id
          |      - birthday
          |""".stripMargin
      mapping(edited("prefixes")).keys shouldBe Seq("ex", "this")
      a[YamlError] should be thrownBy schema.updatedAt("classes", "Pet")(identity)
    }

    "give the values of scalars" in {
      Yaml.read("0x1F").asInt shouldBe Some(31)
      Yaml.read("0o17").asLong shouldBe Some(15)
      Yaml.read("+12").asLong shouldBe Some(12)
      Yaml.read("9223372036854775808").asLong shouldBe None
      Yaml.read("9223372036854775808").asBigDecimal shouldBe Some(BigDecimal("9223372036854775808"))
      Yaml.read("4294967296").asInt shouldBe None
      Yaml.read("1.50").asBigDecimal shouldBe Some(BigDecimal("1.5"))
      Yaml.read("1.50").asString shouldBe Some("1.50")
      for (text <- Seq(".inf", "+.Inf", ".INF"))
        Yaml.read(text).asDouble shouldBe Some(Double.PositiveInfinity)
      Yaml.read("-.inf").asDouble shouldBe Some(Double.NegativeInfinity)
      Yaml.read(".NaN").asDouble.get.isNaN shouldBe true
      Yaml.read(".nan").asBigDecimal shouldBe None
      Yaml.read("'1'").asLong shouldBe None
      Yaml.read("null").asString shouldBe None
      Yaml.float(1.0).kind shouldBe YamlKind.Float
      Yaml.float(1e300).asDouble shouldBe Some(1e300)
      Yaml.float(BigDecimal(5)).kind shouldBe YamlKind.Float
    }

    "round hexadecimal and octal integers to the nearest double" in {
      def check(digits: String, prefix: String, radix: Int) =
        withClue(s"$prefix$digits: ") {
          val expected = BigDecimal(BigInt(digits, radix)).bigDecimal.toString.toDouble
          Yaml.read(prefix + digits).asDouble shouldBe Some(expected)
        }
      Yaml.read("0x" + "0" * 2000 + "1").asDouble shouldBe Some(1.0)
      Yaml.read("0x1" + "0" * 256).asDouble shouldBe Some(Double.PositiveInfinity)
      Yaml.read("0x" + "f" * 100000).asDouble shouldBe Some(Double.PositiveInfinity)
      // The first two are ties between two doubles, and the third is just above a tie
      for (
        digits <- Seq("20000000000001", "20000000000003", "20000000000001" + "0" * 40 + "1", "0") ++
          Seq("fffffffffffff8", "fffffffffffff7ff", "f" * 255, "7" * 200)
      ) check(digits, "0x", 16)
      for (digits <- Seq("400000000000000001", "4000000000000000010000000001", "7" * 300, "00"))
        check(digits, "0o", 8)
    }

    "find keys in large mappings" in {
      val keys = (1 to 1000).map(i => s"k$i")
      val m = Yaml.Mapping.from(keys.map(k => k -> Yaml.string(k)))
      for (k <- keys) m(k).asString shouldBe Some(k)
      m.get("k0") shouldBe None
      Yaml.read(m.write) shouldBe m
    }
  }
}
