package eu.neverblink.yaml.fuzz

import com.fasterxml.jackson.databind.{DeserializationFeature, JsonNode, ObjectMapper}
import com.fasterxml.jackson.databind.node.JsonNodeType
import eu.neverblink.yaml.*

import java.io.{Reader, StringReader}
import java.nio.charset.StandardCharsets.UTF_8
import scala.jdk.CollectionConverters.*

/** Checks the library with inputs from Jazzer. An exception is a failure. */
object YamlFuzzer {
  private val options = YamlOptions(aliases = true, tags = Set("!t"), maxAliasedNodes = 10000)

  def fuzzerTestOneInput(data: Array[Byte]): Unit = {
    val text = new String(data, UTF_8)
    checkChunks(text, data.length % 7 + 1)
    checkRoundTrip(text)
    checkString(text)
    checkJson(text)
  }

  /** Checks that the events don't depend on how the input is split. */
  private def checkChunks(text: String, size: Int): Unit = {
    val whole = YamlReader(text)
    val split = YamlReader.from(new Chunks(new StringReader(text), size))
    var isDone = false
    while (!isDone) {
      val result = next(whole)
      check(result == next(split), "The events or errors differ")
      isDone = result.isLeft || result.contains(YamlEvent.StreamEnd)
      check(
        result.isLeft ||
          whole.text == split.text && whole.tag == split.tag && whole.anchor == split.anchor &&
          whole.style == split.style && whole.explicit == split.explicit &&
          whole.line == split.line && whole.column == split.column && whole.width == split.width,
        "The details of an event differ",
      )
    }
  }

  /** Returns the next event, or the error with its position. */
  private def next(reader: YamlReader): Either[(String, Int, Int), Int] =
    try Right(reader.next())
    catch { case e: YamlError => Left((e.problem, e.line, e.column)) }

  private def checkRoundTrip(text: String): Unit =
    Yaml.parse(text, options).foreach { node =>
      val written = node.write
      val read = Yaml.read(written, options)
      check(read == node, "A tree reads back as another one")
      check(read.hashCode == node.hashCode, "Equal trees have different hash codes")
      check(read.write == written, "A tree is written in two ways")
    }

  private def checkString(text: String): Unit = {
    val node = Yaml.map(text -> Yaml.seq(Yaml.string(text)))
    // Invalid UTF-8 is decoded as U+FFFD, so the text has no unpaired surrogates
    check(Yaml.read(node.write) == node, "A string reads back as another one")
  }

  /** Checks that a JSON text is also YAML with the same data. */
  private def checkJson(text: String): Unit = parseJson(text).foreach { json =>
    Yaml.parse(text) match {
      case Right(node) => check(isSame(node, json), "JSON has other data as YAML")
      case Left(e) =>
        check(
          // The limits that JSON doesn't have
          e.problem.startsWith("Collections are nested") || e.problem.contains("is already on") ||
            e.problem.contains("surrogate") || e.problem.startsWith("The character"),
          s"JSON is refused: ${e.getMessage}",
        )
    }
  }

  private val json = new ObjectMapper().enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS)

  private def parseJson(text: String): Option[JsonNode] =
    try Option(json.readTree(text)).filter(_.getNodeType != JsonNodeType.MISSING)
    catch { case _: java.io.IOException => None }

  private def isSame(node: Yaml, json: JsonNode): Boolean = json.getNodeType match {
    case JsonNodeType.NULL => node.isNull
    case JsonNodeType.BOOLEAN => node.asBoolean.contains(json.booleanValue)
    case JsonNodeType.NUMBER => node.asDouble.contains(json.doubleValue)
    case JsonNodeType.STRING =>
      node match {
        case Yaml.Scalar(text, YamlKind.Str) => text == json.textValue
        case _ => false
      }
    case JsonNodeType.ARRAY =>
      node match {
        case Yaml.Sequence(nodes) =>
          nodes.size == json.size && nodes.indices.forall(i => isSame(nodes(i), json.get(i)))
        case _ => false
      }
    case _ =>
      node match {
        case m: Yaml.Mapping =>
          m.size == json.size &&
          json.properties.asScala.forall(e => m.get(e.getKey).exists(isSame(_, e.getValue)))
        case _ => false
      }
  }

  private def check(condition: Boolean, message: String): Unit =
    if (!condition) throw new AssertionError(message)

  private final class Chunks(in: Reader, size: Int) extends Reader {
    override def read(chars: Array[Char], from: Int, length: Int): Int =
      in.read(chars, from, math.min(length, size))

    override def close(): Unit = in.close()
  }
}
