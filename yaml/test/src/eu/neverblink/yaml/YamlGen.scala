package eu.neverblink.yaml

import org.scalacheck.Gen

/** Generates trees and texts that are likely to find errors. */
object YamlGen {
  private val parts = Gen.oneOf(
    "a",
    "b",
    "x y",
    "1",
    "0",
    "-",
    "- ",
    ": ",
    ":",
    "\n",
    "\n  ",
    "\n ",
    "\n    ",
    " ",
    "\t",
    "[",
    "]",
    "{",
    "}",
    ",",
    ", ",
    "\"",
    "'",
    "\"x\"",
    "'y'",
    "|",
    ">",
    "|\n",
    ">\n ",
    "|2-\n",
    "+",
    "#",
    " #",
    "&a ",
    "*a",
    "*a ",
    "!",
    "!!str ",
    "!!int ",
    "!t ",
    "? ",
    "---",
    "--- ",
    "\n---\n",
    "...",
    "\n...\n",
    "%",
    "%TAG !e! x\n",
    "\\",
    "\\n",
    "\\u00",
    "\\x41",
    "~",
    "null",
    "true",
    "<<",
    "=",
    "@",
    "`",
    "\r",
    "\r\n",
    "\u0000",
    "\u2028",
    "\u0085",
    "\uFEFF",
    "\uD83D",
    "\uDE00",
    ".",
    "e",
    "é",
    "a: ",
    "b: ",
  )

  private def texts(most: Int): Gen[String] =
    Gen.choose(0, most).flatMap(Gen.listOfN(_, parts)).map(_.mkString)

  /** Texts similar to YAML. Many of them are invalid. */
  val yamlLike: Gen[String] = texts(12)

  /** Strings with only the characters of numbers and dates. */
  val numberLike: Gen[String] =
    Gen.choose(0, 12).flatMap(Gen.listOfN(_, Gen.oneOf("0123456789-+.:_eExobtTZ aFnf =<~".toSeq)))
      .map(_.mkString)

  // The writer replaces half of a surrogate pair, so it wouldn't read back the same
  private val string: Gen[String] =
    Gen.oneOf(texts(4), numberLike).map(_.filterNot(Character.isSurrogate) + "\uD83D\uDE00")
      .flatMap(s => Gen.oneOf(s, s.dropRight(2)))

  private val scalar: Gen[Yaml] = Gen.frequency(
    6 -> string.map(Yaml.string),
    1 -> Gen.long.map(Yaml.int(_)),
    1 -> Gen.double.map(Yaml.float(_)),
    1 -> Gen.oneOf(true, false).map(Yaml.bool),
    1 -> Gen.const(Yaml.nullValue),
    1 -> Gen.oneOf(".inf", "-.INF", "0x1F", "0o7", "+1", "1.", "1e5").map(Yaml.Scalar.ofPlain),
  )

  /** Scalars without infinity and NaN, because JSON doesn't have them. */
  private val simpleScalar: Gen[Yaml] = Gen.frequency(
    6 -> string.map(Yaml.string),
    1 -> Gen.choose(-1000000L, 1000000L).map(Yaml.int(_)),
    1 -> Gen.oneOf(Yaml.nullValue, Yaml.bool(true), Yaml.bool(false)),
    1 -> Gen.oneOf("012", "-007", "08", "0o17", "0x1F", "1e3", "-.5", "1.5E3", "1.", "2.50")
      .map(Yaml.Scalar.ofPlain),
  )

  def node(depth: Int): Gen[Yaml] = node(depth, scalar)

  def simpleNode(depth: Int): Gen[Yaml] = node(depth, simpleScalar)

  private def node(depth: Int, scalar: Gen[Yaml]): Gen[Yaml] =
    if (depth == 0) scalar
    else {
      val child = Gen.lzy(node(depth - 1, scalar))
      Gen.frequency(
        2 -> scalar,
        2 -> Gen.choose(0, 4).flatMap(Gen.listOfN(_, child)).map(Yaml.seq(_*)),
        3 -> Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.zip(string, child)))
          .map(Yaml.Mapping.from(_)),
      )
    }
}
