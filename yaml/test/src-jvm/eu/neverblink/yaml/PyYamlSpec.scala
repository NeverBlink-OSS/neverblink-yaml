package eu.neverblink.yaml

import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.charset.StandardCharsets.UTF_8

/** Reads the output of the writer with PyYAML, a YAML 1.1 parser. The tests are skipped if Python
  * or PyYAML is missing, unless `REQUIRE_PYYAML` is set.
  */
class PyYamlSpec extends AnyWordSpec, Matchers {

  // The script returns mappings as lists of pairs, to keep the type and order of the keys
  private val script =
    """import json, sys, yaml
      |class Loader(yaml.SafeLoader): pass
      |def pairs(loader, node):
      |    return {"map": [[loader.construct_object(k, True), loader.construct_object(v, True)]
      |                    for k, v in node.value]}
      |Loader.add_constructor("tag:yaml.org,2002:map", pairs)
      |def read(text):
      |    try: return yaml.load(text, Loader)
      |    except Exception as e: return "ERROR " + str(e)
      |json.dump([read(text) for text in json.load(sys.stdin)], sys.stdout, default=repr)
      |""".stripMargin

  private def run(args: Seq[String], input: String): Option[String] =
    try {
      val process = new ProcessBuilder(args*).redirectError(ProcessBuilder.Redirect.INHERIT).start()
      process.getOutputStream.write(input.getBytes(UTF_8))
      process.getOutputStream.close()
      val output = new String(process.getInputStream.readAllBytes(), UTF_8)
      Option.when(process.waitFor() == 0)(output)
    } catch { case _: java.io.IOException => None }

  private def toJson(node: Yaml): ujson.Value = node match {
    case s: Yaml.Scalar =>
      s.kind match {
        case YamlKind.Null => ujson.Null
        case YamlKind.Bool => ujson.Bool(s.asBoolean.get)
        case YamlKind.Int | YamlKind.Float => ujson.Num(s.asDouble.get)
        case YamlKind.Str => ujson.Str(s.text)
      }
    case s: Yaml.Sequence => ujson.Arr.from(s.items.map(toJson))
    case m: Yaml.Mapping =>
      ujson.Obj("map" -> ujson.Arr.from(m.entries.map((k, v) => ujson.Arr(k, toJson(v)))))
  }

  "PyYAML" should {
    "read the same data as we wrote" in {
      if (run(Seq("python3", "-c", "import yaml"), "").isEmpty) {
        if (sys.env.contains("REQUIRE_PYYAML")) fail("Python or PyYAML is missing")
        cancel("Python or PyYAML is missing")
      }
      val nodes = Gen.listOfN(20000, YamlGen.simpleNode(3))
        .pureApply(Gen.Parameters.default, Seed.random())
      val input = ujson.Arr.from(nodes.map(_.write)).render(escapeUnicode = true)
      val output = run(Seq("python3", "-c", script), input).getOrElse(fail("The script failed"))
      val results = ujson.read(output).arr
      results.size shouldBe nodes.size
      results.zip(nodes).foreach { (read, node) =>
        withClue(s"${node.write}\n")(read shouldBe toJson(node))
      }
    }
  }
}
