package eu.neverblink.yaml.benchmark

import eu.neverblink.yaml.{Yaml, YamlEvent, YamlReader}
import org.openjdk.jmh.annotations.*
import org.snakeyaml.engine.v2.api.LoadSettings
import org.snakeyaml.engine.v2.api.lowlevel.Compose
import org.virtuslab.yaml.{NodeOps, parseYaml}

import java.io.Writer
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.compiletime.uninitialized

@State(Scope.Benchmark)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Warmup(iterations = 5, time = 1)
@Measurement(iterations = 5, time = 1)
@Fork(1)
class YamlBench {

  /** The path of a YAML file. If it is empty, the benchmark generates a document. */
  @Param(Array(""))
  var file: String = uninitialized

  private var text: String = uninitialized
  private var tree: Yaml = uninitialized
  private var scalaYamlTree: org.virtuslab.yaml.Node = uninitialized

  @Setup
  def setup(): Unit = {
    text =
      if (file.nonEmpty) Files.readString(Path.of(file))
      else
        (1 to 5000).map { i =>
          s"""Class$i:
             |  description: 'The class with the number $i, which has a longer text.'
             |  class_uri: https://example.org/classes/$i
             |  abstract: ${i % 2 == 0}
             |  slots:
             |    - id
             |    - name$i
             |  attributes: {rank: {range: integer, minimum_value: $i}}
             |""".stripMargin
        }.mkString
    tree = Yaml.read(text)
    scalaYamlTree = parseYaml(text).fold(throw _, identity)
  }

  @Benchmark
  def readEvents: Int = {
    val reader = YamlReader(text)
    var n = 0
    while (reader.next() != YamlEvent.StreamEnd) n += 1
    n
  }

  @Benchmark
  def read: Yaml = Yaml.read(text)

  @Benchmark
  def readScalaYaml: Any = parseYaml(text)

  @Benchmark
  def readSnakeYamlEngine: Any = {
    val settings = LoadSettings.builder().setCodePointLimit(Int.MaxValue).build()
    new Compose(settings).composeString(text)
  }

  @Benchmark
  def write(): Unit = tree.write(Writer.nullWriter)

  @Benchmark
  def writeScalaYaml: String = scalaYamlTree.asYaml
}
