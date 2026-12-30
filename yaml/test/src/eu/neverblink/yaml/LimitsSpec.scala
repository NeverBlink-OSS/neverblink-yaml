package eu.neverblink.yaml

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

/** Tests input that tries to use up memory, time or the stack. */
class LimitsSpec extends AnyWordSpec, Matchers {
  private val deep = YamlOptions(maxDepth = Int.MaxValue - 1)

  private def problem(text: String, options: YamlOptions = YamlOptions.default): String =
    Yaml.parse(text, options).fold(_.problem, _ => "")

  /** Returns a document with `levels` lists of ten items. Each list after the first has ten aliases
    * of the previous list.
    */
  private def nestedAliases(levels: Int): String = {
    val first = Seq.fill(10)("lol").mkString("l0: &a0 [", ",", "]")
    val rest =
      (1 until levels).map(i => Seq.fill(10)(s"*a${i - 1}").mkString(s"l$i: &a$i [", ",", "]"))
    (first +: rest).mkString("\n")
  }

  /** Returns different keys with the same hash code. */
  private def sameHash(n: Int): Seq[String] =
    (0 until n).map(i => (0 until 17).map(b => if ((i >> b & 1) == 0) "Aa" else "BB").mkString)

  "The reader" should {
    "refuse collections nested too deep" in {
      val message = "Collections are nested deeper than 256 levels"
      for (part <- Seq("[", "{a: ", "- ", "[{a: ")) problem(part * 100000) shouldBe message
      for (part <- Seq("[", "{a: ", "- ", "? ", "{? "))
        Events.untilError(YamlReader(part * 100000))._2.map(_.problem) shouldBe Some(message)
      problem("[" * 256 + "]" * 256) shouldBe ""
      problem("[" * 257 + "]" * 257) shouldBe message
      problem("[[1]]", YamlOptions(maxDepth = 1)) shouldBe
        "Collections are nested deeper than 1 levels"
    }

    "refuse aliases that repeat too many nodes" in {
      val options = YamlOptions(aliases = true)
      problem(nestedAliases(9), options) shouldBe "The aliases repeat more than 1000000 nodes"
      problem(nestedAliases(5), options) shouldBe ""
      problem(nestedAliases(5), options.copy(maxAliasedNodes = 1000)) shouldBe
        "The aliases repeat more than 1000 nodes"
      // The limit is only for aliases
      problem("- 1\n" * 2000, options.copy(maxAliasedNodes = 1000)) shouldBe ""
    }

    "count long texts as several nodes in aliases" in {
      val options = YamlOptions(aliases = true, maxAliasedNodes = 1000)
      val message = "The aliases repeat more than 1000 nodes"
      // Each text counts as 100 nodes
      val text = "0" * (99 * 64)
      problem(s"- &a $text\n" + "- *a\n" * 10, options) shouldBe ""
      problem(s"- &a $text\n" + "- *a\n" * 11, options) shouldBe message
      problem(s"- &a $text\n" + "- {*a : 1}\n" * 11, options) shouldBe message
      problem(s"- &a [$text]\n" + "- *a\n" * 10, options) shouldBe message
      for (node <- Seq("x", "[]", "{}"))
        problem(s"- &a !$text $node\n" + "- *a\n" * 11, options.copy(tags = _ => true)) shouldBe
          message
      problem(s"- &a {? $text : 1}\n" + "- *a\n" * 10, options) shouldBe message
    }

    "read short and long lines in turn" in {
      val lines = for (i <- 1 to 40) yield (if (i % 10 == 0) "x y" * 200000 else s"x$i")
      val text = lines.map(line => s"- $line\n- '$line'''\n").mkString
      val expected = Yaml.seq(lines.flatMap(line => Seq(line, line + "'")).map(Yaml.string)*)
      Yaml.read(text) shouldBe expected
      Yaml.readFrom(new java.io.StringReader(text)) shouldBe expected
      Yaml.readAll(s"$text---\n$text").toList shouldBe Seq(expected, expected)
    }

    "count the levels that aliases add" in {
      val options = YamlOptions(aliases = true, maxDepth = 2)
      problem("[&a [1], *a]", options) shouldBe ""
      problem("[&a [1], [*a]]", options) shouldBe "Collections are nested deeper than 2 levels"
      val chain = (1 to 300).map(i => s"- &a$i [*a${i - 1}]\n").mkString("- &a0 []\n", "", "")
      problem(chain, YamlOptions(aliases = true)) shouldBe
        "Collections are nested deeper than 256 levels"
    }

    "refuse a long tag prefix, which each use would repeat" in {
      val options = YamlOptions(tags = _ => true)
      def text(n: Int) = s"%TAG !e! ${"x" * n}\n--- !e!y z"
      problem(text(256), options) shouldBe ""
      problem(text(257), options) shouldBe "The tag prefix has more than 256 characters"
      problem(text(0).replace("e! ", "e! " + "%F0%9F%98%80" * 256), options) shouldBe ""
      problem(text(257).replace("!e!", "!"), options) shouldBe
        "The tag prefix has more than 256 characters"
    }

    "take time in line with the size of the input" in {
      // A simple implementation takes quadratic time for these inputs
      val n = 100000
      val aliases = YamlOptions(aliases = true, tags = Set("!a", "bc"))
      val inputs = Seq[(String, String)](
        "empty lines" -> ("a:" + "\n" * n + " b"),
        "spaces" -> ("a:" + " " * n + "b"),
        "comments" -> ("a: b" + " #" * n),
        "comment lines" -> "#\n" * n,
        "plain lines" -> ("a: b\n" + " c\n" * n),
        "plain words" -> ("a: b" + " c" * n),
        "quoted lines" -> ("\"" + "c \n" * n + "\""),
        "quoted empty lines" -> ("'" + "  \n" * n + "'"),
        "quoted spaces" -> ("\"" + " " * n + "\\\n" + " " * n + "\""),
        "quotes" -> ("'" + "''" * n + "'"),
        "escapes" -> ("\"" + "\\n" * n + "\""),
        "folded lines" -> (">\n" + " x\n\n" * n),
        "literal end" -> ("|+\n x\n" + "\n" * n),
        "flow keys in a line" -> ("[" + "[], " * n + "[a]: x]"),
        "nested flow keys" -> ("[" + ("[" * 200 + "]" * 200 + ", ") * (n / 400) + "[a]: x]"),
        "brackets and spaces" -> ("[" + "[a]  , " * n + "[a]  : x]"),
        "quotes in flow keys" -> ("[" + "[\"a\"], " * (n / 4) + "{}: x]"),
        "tags" -> ("%TAG !b! b\n---\n" + "- !b!c x\n" * (n / 4)),
        "anchors" -> (0 until n / 4).map(i => s"- &a$i x\n- *a$i\n").mkString,
        "anchors with the same hash" -> sameHash(n).map(name => s"- &$name x\n").mkString,
        "tag handles with the same hash" ->
          sameHash(n).map(name => s"%TAG !$name! x\n").mkString("", "", "---\n"),
        "one anchor" -> ("- &a x\n" * (n / 4)),
        "keys" -> (0 until n).map(i => s"k$i: 1\n").mkString,
        "keys with the same hash" -> sameHash(n).map(_ + ": 1\n").mkString,
        "short keys, and long ones with the same hash" ->
          ((0 until n).map(i => s"k$i") ++ sameHash(256).map("x" * 2048 + _))
            .map(key => s"? $key\n: 1\n").mkString,
        "a duplicate at the end" -> (sameHash(n) :+ sameHash(9).last).map(_ + ": 1\n").mkString,
        "documents" -> "--- a\n" * n,
        "document ends" -> "...\n" * n,
      )
      // These errors are at the end of the input
      val errors = Map(
        "flow keys in a line" -> "A key can't be a sequence",
        "nested flow keys" -> "A key can't be a sequence",
        "quotes in flow keys" -> "A key can't be a mapping",
        "brackets and spaces" -> "A key can't be a sequence",
        "a duplicate at the end" -> s"The key '${sameHash(9).last}' is already on line 9",
      )
      for ((name, text) <- inputs) {
        val start = System.nanoTime
        for (input <- Seq(text, text.replace("\n", "\r\n")))
          if (name == "documents") Yaml.readAll(input, aliases).size shouldBe n
          else withClue(s"$name: ")(problem(input, aliases) shouldBe errors.getOrElse(name, ""))
        val seconds = (System.nanoTime - start) / 1e9
        withClue(s"$name: ")(seconds should be < 10.0)
      }
    }

    "not repeat a long line in an error" in {
      val error = Yaml.parse("{\"a\": [" + "1, " * 100000 + "}").left.toOption.get
      error.getMessage.length should be < 300
      error.source.length shouldBe YamlError.MaxSource
      val key = "k" * 100000
      Yaml.parse(s"? $key\n: 1\n? $key\n: 2").left.toOption.get.getMessage.length should be < 300
    }

    "escape what could control a terminal in an error" in {
      // An escape sequence can only come from an escape in quotes
      val key = "\"\\e[31m\\u202E\""
      problem(s"$key: 1\n$key: 2") shouldBe "The key '\\u001b[31m\\u202e' is already on line 1"
      for (c <- "\u061C\u200E\u202E\u2066")
        Yaml.parse(s"a: b$c: c").left.toOption.get.getMessage should not include c.toString
    }

    "say when a key is too long" in {
      val key = "k" * 1025
      problem(s"$key: 1") shouldBe "A key without '?' has more than 1024 characters"
      problem(s"[$key: 1]") shouldBe "A key without '?' has more than 1024 characters"
      problem(s"{$key: 1}") shouldBe ""
      problem(s"? $key\n: 1") shouldBe ""
      problem(s"${"k" * 1024}: 1") shouldBe ""
      // A character outside of the BMP counts once
      val emoji = "\uD83D\uDE00"
      problem(s"${emoji * 1024}: 1") shouldBe ""
      problem(s"[${emoji * 1024}: 1]") shouldBe ""
      problem(s"${emoji * 1025}: 1") shouldBe "A key without '?' has more than 1024 characters"
      // The anchor is a part of the key
      def isRead(text: String) =
        try {
          Events.of(YamlReader(text))
          true
        } catch { case _: YamlError => false }
      for ((start, end) <- Seq("" -> "", "[" -> "]"); key <- Seq("[]", "x")) {
        isRead(s"$start&${"a" * (1022 - key.length)} $key: 1$end") shouldBe true
        isRead(s"$start&${"a" * (1023 - key.length)} $key: 1$end") shouldBe false
      }
      for (text <- Seq("!!str%s: 1", "a: 1\n!!str%s: 1", "[!!str%s: 1]")) {
        isRead(text.replace("%s", " " * 1019)) shouldBe true
        isRead(text.replace("%s", " " * 1020)) shouldBe false
      }
    }
  }

  "A tree" should {
    "need no stack for its depth" in {
      val n = 20000
      val a = Yaml.read("[" * n + "]" * n, deep)
      val b = Yaml.read("- " * (n - 1) + "[]", deep)
      a shouldBe b
      a.hashCode shouldBe b.hashCode
      a.write shouldBe "- " * (n - 1) + "[]\n"
      a.toString.length should be < 1100
    }

    "be made fast from keys with the same hash" in {
      val keys = sameHash(50000)
      val start = System.nanoTime
      val builder = new YamlBuilder
      builder.mappingStart()
      for ((key, i) <- (keys ++ keys).zipWithIndex) {
        builder.key(key)
        builder.int(i)
      }
      builder.mappingEnd()
      val expected = keys.zipWithIndex.map((key, i) => key -> Yaml.int(i + keys.size))
      builder.result() match {
        case m: Yaml.Mapping => m.entries.toSeq shouldBe expected
        case other => fail(s"Expected a mapping but found ${other.typeName}")
      }
      (System.nanoTime - start) / 1e9 should be < 10.0
    }

    "find absent keys fast if the used slots are next to each other" in {
      val n = 20000
      val size = Keys.tableSize(n)
      // Finds keys for the first slots of the table. There are enough numbers to fill nearly all.
      val bySlot = new Array[String](n)
      for (i <- 0 until n * 60) {
        val key = i.toString
        val slot = Keys.slot(key, size - 1)
        if (slot < n) bySlot(slot) = key
      }
      val keys = bySlot.filter(_ ne null)
      keys.length should be > n * 9 / 10
      val m = Yaml.Mapping.from(keys.map(_ -> Yaml.nullValue))
      val start = System.nanoTime
      for (i <- 0 until n * 60) m.contains(s"-$i") shouldBe false
      (System.nanoTime - start) / 1e9 should be < 10.0
    }

    "find keys with the same hash fast" in {
      val keys = sameHash(50000)
      val m = Yaml.Mapping.from(keys.map(_ -> Yaml.nullValue))
      val start = System.nanoTime
      for (key <- keys) m.contains(key) shouldBe true
      m.contains("AaAa") shouldBe false
      (System.nanoTime - start) / 1e9 should be < 10.0
    }

    "not convert numbers that would take up all memory" in {
      for (text <- Seq("1e999999999", "1e-999999999", "1e1001", "1" * 1001, "0x" + "f" * 2000))
        Yaml.read(text).asBigDecimal shouldBe None
      Yaml.read("1e999").asBigDecimal shouldBe Some(BigDecimal("1e999"))
      Yaml.read("1e999999999").asDouble shouldBe Some(Double.PositiveInfinity)
    }
  }
}
