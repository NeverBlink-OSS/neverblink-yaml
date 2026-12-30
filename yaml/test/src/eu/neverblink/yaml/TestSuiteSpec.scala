package eu.neverblink.yaml

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

/** Runs the official yaml-test-suite. */
class TestSuiteSpec extends AnyWordSpec, Matchers {

  /** Removes the flow collection markers from the expected events, because the reader doesn't
    * return them.
    */
  private def expected(test: TestSuiteCase): String =
    test.events.linesIterator.map { line =>
      line.stripLeading.replaceFirst("^\\+SEQ \\[\\]", "+SEQ").replaceFirst(
        "^\\+MAP \\{\\}",
        "+MAP",
      )
    }.mkString("", "\n", "\n")

  "YamlReader" should {
    "have all cases of the suite" in {
      TestSuiteCases.all.size shouldBe 402
      TestSuiteCases.all.count(_.isValid) shouldBe 308
    }

    for (test <- TestSuiteCases.all)
      if (test.isValid)
        s"read ${test.id}: ${test.name}" in {
          Events.orError(YamlReader(test.yaml)) shouldBe expected(test)
        }
      else
        s"refuse ${test.id}: ${test.name}" in {
          val (events, error) = Events.untilError(YamlReader(test.yaml))
          // One of them has all events of the other, and the difference in length is known
          val suiteEvents = expected(test)
          if (!WrongEvents(test.id)) {
            (events.startsWith(suiteEvents) || suiteEvents.startsWith(events)) shouldBe true
            events.linesIterator.size - suiteEvents.linesIterator.size shouldBe
              ExtraEvents.getOrElse(test.id, 0)
          }
          error.map(e => s"${e.problem} at ${e.line}:${e.column}") shouldBe Some(Errors(test.id))
        }

    "give the same events and errors when it reads a few characters at a time" in {
      for (test <- TestSuiteCases.all; size <- Seq(1, 2, 3, 7))
        withClue(s"${test.id} by $size: ") {
          Events.orError(YamlReader.from(new Events.Chunks(test.yaml, size))) shouldBe
            Events.orError(YamlReader(test.yaml))
        }
    }

    "read the suite with other line breaks" in {
      // Escaped line breaks and block scalars give `\n` for any of them
      for (test <- TestSuiteCases.all if !test.yaml.contains('\r'); break <- Seq("\r\n", "\r"))
        withClue(s"${test.id}: ") {
          Events.orError(YamlReader(test.yaml.replace("\n", break))) shouldBe
            Events.orError(YamlReader(test.yaml))
        }
    }
  }

  "Yaml.readAll" should {
    "give the same data as the JSON of the suite" in {
      for (test <- TestSuiteCases.all if test.isValid; json <- test.json) {
        val tags = "<([^>]+)>".r.findAllMatchIn(test.events).map(_.group(1)).toSet
        val options = YamlOptions(aliases = true, tags = tags.filterNot(YamlTag.isStandard))
        withClue(s"${test.id}: ") {
          Yaml.readAll(test.yaml, options).map(toJson).toList shouldBe documents(json)
        }
      }
    }
  }

  private def toJson(node: Yaml): ujson.Value = node match {
    case s: Yaml.Scalar =>
      s.kind match {
        case YamlKind.Null => ujson.Null
        case YamlKind.Bool => ujson.Bool(s.asBoolean.get)
        case YamlKind.Int | YamlKind.Float => ujson.Num(s.asDouble.get)
        case YamlKind.Str => ujson.Str(s.text)
      }
    case s: Yaml.Sequence => ujson.Arr.from(s.items.map(toJson))
    case m: Yaml.Mapping => ujson.Obj.from(m.entries.map((k, v) => k -> toJson(v)))
  }

  /** Splits a JSON text with several documents. Only line breaks separate them. */
  private def documents(json: String): List[ujson.Value] = {
    val found = List.newBuilder[ujson.Value]
    var rest = json.trim
    while (rest.nonEmpty) {
      val end = Iterator.iterate(rest.indexOf('\n'))(i => rest.indexOf('\n', i + 1))
        .map(i => if (i < 0) rest.length else i)
        .find(i => i == rest.length || scala.util.Try(ujson.read(rest.substring(0, i))).isSuccess)
        .get
      found += ujson.read(rest.substring(0, end))
      rest = rest.substring(end).trim
    }
    found.result()
  }
}

/** The error and its position for each invalid case of the suite. */
private val Errors = Map(
  "236B" -> "Expected ':' after a key at 3:8",
  "2CMS" -> "A key can't be on more than one line at 3:10",
  "2G84/00" -> "Expected the end of the line after '|' or '>' at 1:6",
  "2G84/01" -> "Expected the end of the line after '|' or '>' at 1:7",
  "3HFZ" -> "Expected the end of the line or a comment at 3:5",
  "4EJS" -> "A tab can't be used as indentation at 3:1",
  "4H7K" -> "Expected the end of the line or a comment at 2:13",
  "4HVU" -> "Expected an indentation of 0 but found 2 at 4:3",
  "4JVG" -> "A node can't have two anchors at 4:3",
  "55WF" -> "The escape is not known at 2:2",
  "5LLU" -> "An empty line at the start of the text has more spaces than the first line at 4:2",
  "5TRB" -> "A document marker can't be in quotes at 3:1",
  "5U3A" -> "A sequence can't start here at 1:6",
  "62EZ" -> "Expected the end of the line or a comment at 2:12",
  "6JTT" -> "The collection is not closed at 2:1",
  "6S55" -> "Expected an indentation of 0 but found 1 at 4:2",
  "7LBH" -> "Expected ':' after a key at 3:4",
  "7MNF" -> "Expected ':' after a key at 3:5",
  "8XDJ" -> "Expected an indentation of 0 but found 2 at 3:3",
  "9C9N" -> "Expected an indentation of at least 1 but found 0 at 3:1",
  "9CWY" -> "Expected ':' after a key at 4:8",
  "9HCY" -> "Expected the end of the document at 2:1",
  "9JBA" -> "Expected a space before the comment at 2:13",
  "9KBC" -> "A mapping can't start here at 1:9",
  "9MAG" -> "Expected a value before ',' at 2:3",
  "9MMA" -> "Expected '---' after the directives at 2:1",
  "9MQT/01" -> "A document marker can't be in quotes at 2:1",
  "B63P" -> "Expected '---' after the directives at 2:1",
  "BD7L" -> "Expected the end of the document at 3:1",
  "BF9H" -> "Expected an indentation of 0 but found 7 at 4:8",
  "BS4K" -> "Expected the end of the document at 2:1",
  "C2SP" -> "Expected the end of the line or a comment at 2:2",
  "CML9" -> "Expected ',' or ']' at 3:3",
  "CQ3W" -> "The quote is not closed at 2:6",
  "CTN5" -> "Expected a value before ',' at 2:12",
  "CVW2" -> "Expected a space before the comment at 2:11",
  "CXX2" -> "A mapping can't start here at 1:14",
  "D49Q" -> "Expected ':' after a key at 3:4",
  "DK4H" -> "Expected ',' or ']' at 3:3",
  "DK95/01" -> "A tab can't be used as indentation at 2:1",
  "DK95/06" -> "A tab can't be used as indentation at 3:3",
  "DMG6" -> "Expected an indentation of 0 but found 1 at 3:2",
  "EB22" -> "Expected the end of the document at 3:1",
  "EW3V" -> "A key can't be on more than one line at 2:4",
  "G5U8" -> "Unexpected '-' at 2:4",
  "G7JE" -> "Expected ':' after a key at 2:2",
  "G9HC" -> "Expected a value at 3:8",
  "GDY7" -> "Expected ':' after a key at 2:9",
  "GT5M" -> "Expected the end of the document at 2:1",
  "H7J7" -> "Expected a value at 2:6",
  "H7TQ" -> "Expected the end of the line or a comment at 1:11",
  "HRE5" -> "The escape is not known at 2:17",
  "HU3P" -> "A key can't be on more than one line at 3:5",
  "JKF3" -> "Expected an indentation of at least 3 but found 0 at 2:1",
  "JY7Z" -> "Expected the end of the line or a comment at 2:17",
  "KS4U" -> "Expected the end of the document at 5:1",
  "LHL4" -> "Expected a space after the anchor or tag at 2:9",
  "MUS6/00" -> "Expected a version such as 1.2 at 1:7",
  "MUS6/01" -> "A plain value can't start with '%' at 3:1",
  "N4JP" -> "Expected an indentation of 0 but found 1 at 3:2",
  "N782" -> "A document marker can't be in a flow collection at 2:1",
  "P2EQ" -> "Expected the end of the line or a comment at 2:11",
  "Q4CL" -> "Expected the end of the line or a comment at 2:17",
  "QB6E" -> "Expected an indentation of at least 1 but found 0 at 3:1",
  "QLJ7" -> "The tag handle is not declared at 4:5",
  "RHX7" -> "A plain value can't start with '%' at 3:1",
  "RXY3" -> "A document marker can't be in quotes at 3:1",
  "S4GJ" -> "Expected the end of the line after '|' or '>' at 2:11",
  "S98Z" -> "An empty line at the start of the text has more spaces than the first line at 4:2",
  "SF5V" -> "There is more than one %YAML directive at 2:2",
  "SR86" -> "An alias can't have an anchor or a tag at 2:10",
  "SU5Z" -> "Expected a space before the comment at 1:13",
  "SU74" -> "An alias can't have an anchor or a tag at 2:4",
  "SY6V" -> "A sequence can't start here at 1:9",
  "T833" -> "Expected ',' or '}' at 4:5",
  "TD5N" -> "Expected the end of the document at 3:1",
  "U44R" -> "Expected an indentation of 2 but found 3 at 3:4",
  "U99R" -> "Expected a space after the anchor or tag at 1:8",
  "VJP3/00" -> "Expected an indentation of at least 1 but found 0 at 2:1",
  "W9L4" -> "An empty line at the start of the text has more spaces than the first line at 3:3",
  "X4QW" -> "Expected a space before the comment at 1:9",
  "Y79Y/000" -> "A tab can't be used as indentation at 2:1",
  "Y79Y/003" -> "A tab can't be used as indentation at 2:1",
  "Y79Y/004" -> "A sequence can't start here at 1:3",
  "Y79Y/005" -> "A sequence can't start here at 1:4",
  "Y79Y/006" -> "A sequence can't start here at 1:3",
  "Y79Y/007" -> "A sequence can't start here at 2:3",
  "Y79Y/008" -> "A mapping can't start here at 1:6",
  "Y79Y/009" -> "A mapping can't start here at 2:6",
  "YJV2" -> "Unexpected '-' at 1:2",
  "ZCZ6" -> "A mapping can't start here at 1:5",
  "ZL4Z" -> "Expected the end of the line or a comment at 2:7",
  "ZVH3" -> "Expected an indentation of 0 but found 1 at 2:2",
  "ZXT5" -> "Expected ',' or ']' at 2:3",
)

/** The number of events that the reader returns before an error, compared to the suite. */
private val ExtraEvents = Map(
  "3HFZ" -> -1,
  "4EJS" -> 1,
  "4H7K" -> -2,
  "62EZ" -> -1,
  "6S55" -> 1,
  "9JBA" -> -1,
  "BD7L" -> 1,
  "BS4K" -> -1,
  "EB22" -> -1,
  "G9HC" -> 1,
  "GT5M" -> 1,
  "JY7Z" -> -1,
  "MUS6/01" -> 1,
  "P2EQ" -> -1,
  "Q4CL" -> -1,
  "SU5Z" -> -1,
  "SY6V" -> 1,
  "T833" -> 1,
  "TD5N" -> 1,
  "Y79Y/004" -> -1,
  "Y79Y/005" -> -1,
  "ZL4Z" -> -1,
)

/** Cases where the input contains a mapping but the suite expects sequence events. */
private val WrongEvents = Set("Y79Y/006", "Y79Y/007", "Y79Y/008", "Y79Y/009")
