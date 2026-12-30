package eu.neverblink.yaml

import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

/** Runs the official yaml-test-suite. */
class TestSuiteSpec extends AnyWordSpec, Matchers {

  /** The expected events, without the marks for flow collections, which the reader doesn't give. */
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
          a[YamlError] should be thrownBy Events.of(YamlReader(test.yaml))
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
    // What a tree can't hold, as JSON can't
    val unsupported =
      Set("A key can't be null", "A key can't be a mapping", "A key can't be a sequence")

    "give the same data as the JSON of the suite" in {
      var compared = 0
      for (test <- TestSuiteCases.all if test.isValid; json <- test.json) {
        val tags = "<([^>]+)>".r.findAllMatchIn(test.events).map(_.group(1)).toSet
        val options = YamlOptions(aliases = true, tags = tags -- YamlTagSets.standard)
        withClue(s"${test.id}: ") {
          try {
            Yaml.readAll(test.yaml, options).map(toJson).toList shouldBe documents(json)
            compared += 1
          } catch {
            case e: YamlError => unsupported should contain(e.problem)
          }
        }
      }
      compared should be > 250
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

  /** Splits the JSON of several documents, which only has line breaks between them. */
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

object YamlTagSets {
  val standard: Set[String] =
    Set(YamlTag.Str, YamlTag.Int, YamlTag.Float, YamlTag.Bool, YamlTag.Null, YamlTag.Seq) +
      YamlTag.Map + YamlTag.NonSpecific
}
