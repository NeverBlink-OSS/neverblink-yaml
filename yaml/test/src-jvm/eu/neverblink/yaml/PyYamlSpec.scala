package eu.neverblink.yaml

import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import org.scalatest.matchers.should.Matchers
import org.scalatest.wordspec.AnyWordSpec

import java.nio.file.Files
import java.util.concurrent.TimeUnit

/** Reads the output of the writer with PyYAML, a YAML 1.1 parser. The tests are skipped if Python
  * or PyYAML is missing, unless `REQUIRE_PYYAML` is set.
  */
class PyYamlSpec extends AnyWordSpec, Matchers {

  // The script returns numbers with their type, and mappings as lists of pairs to keep the order
  private val script =
    """import json, sys, yaml
      |class Loader(yaml.SafeLoader): pass
      |class Pairs(list): pass
      |def pairs(loader, node):
      |    return Pairs((loader.construct_object(k, True), loader.construct_object(v, True))
      |                 for k, v in node.value)
      |Loader.add_constructor("tag:yaml.org,2002:map", pairs)
      |def show(value):
      |    if value is None or isinstance(value, (bool, str)): return value
      |    if isinstance(value, int): return {"int": str(value)}
      |    if isinstance(value, float): return {"float": value}
      |    if isinstance(value, Pairs): return {"map": [[show(k), show(v)] for k, v in value]}
      |    if isinstance(value, list): return [show(v) for v in value]
      |    return "OTHER " + repr(value)
      |def read(text):
      |    try: return show(yaml.load(text, Loader))
      |    except Exception as e: return "ERROR " + str(e)
      |json.dump([read(text) for text in json.load(sys.stdin)], sys.stdout)
      |""".stripMargin

  /** Runs a command. Returns its output, or `None` if it is missing or fails. */
  private def run(args: Seq[String], input: String): Option[String] = {
    val folder = Files.createTempDirectory("neverblink-yaml")
    val in = folder.resolve("in")
    val out = folder.resolve("out")
    try {
      Files.writeString(in, input)
      val process = new ProcessBuilder(args*).redirectError(ProcessBuilder.Redirect.INHERIT)
        .redirectInput(in.toFile).redirectOutput(out.toFile).start()
      if (!process.waitFor(2, TimeUnit.MINUTES)) {
        process.destroyForcibly()
        fail(s"${args.head} didn't finish in two minutes")
      }
      Option.when(process.exitValue == 0)(Files.readString(out))
    } catch { case _: java.io.IOException => None }
    finally {
      Files.deleteIfExists(in)
      Files.deleteIfExists(out)
      Files.delete(folder)
    }
  }

  private def toJson(node: Yaml): ujson.Value = node match {
    case s: Yaml.Scalar =>
      s.kind match {
        case YamlKind.Null => ujson.Null
        case YamlKind.Bool => ujson.Bool(s.asBoolean.get)
        case YamlKind.Int => ujson.Obj("int" -> s.asBigDecimal.get.toBigInt.toString)
        case YamlKind.Float => ujson.Obj("float" -> s.asDouble.get)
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
