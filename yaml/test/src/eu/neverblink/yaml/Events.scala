package eu.neverblink.yaml

import java.io.Reader

/** Converts events to text in the format of yaml-test-suite. */
object Events {
  def of(reader: YamlReader): String = {
    val sb = new StringBuilder("+STR\n")
    var event = reader.next()
    while (event != YamlEvent.StreamEnd) {
      sb.append(show(reader, event)).append('\n')
      event = reader.next()
    }
    sb.append("-STR\n").toString
  }

  /** Returns the events as text, or the first error with its position. */
  def orError(reader: YamlReader): String =
    try of(reader)
    catch { case e: YamlError => s"${e.problem} at ${e.line}:${e.column}" }

  private def show(reader: YamlReader, event: Int): String = {
    val properties = Option(reader.anchor).fold("")(" &" + _) +
      Option(reader.tag).fold("")(tag => s" <$tag>")
    event match {
      case YamlEvent.DocumentStart => if (reader.explicit) "+DOC ---" else "+DOC"
      case YamlEvent.DocumentEnd => if (reader.explicit) "-DOC ..." else "-DOC"
      case YamlEvent.MappingStart => "+MAP" + properties
      case YamlEvent.MappingEnd => "-MAP"
      case YamlEvent.SequenceStart => "+SEQ" + properties
      case YamlEvent.SequenceEnd => "-SEQ"
      case YamlEvent.Alias => "=ALI *" + reader.text
      case YamlEvent.Scalar =>
        val text = reader.text.replace("\\", "\\\\").replace("\n", "\\n").replace("\t", "\\t")
          .replace("\r", "\\r").replace("\b", "\\b")
        s"=VAL$properties ${":'\"|>".charAt(reader.style)}$text"
    }
  }

  /** Returns at most `size` characters for each call of `read`. */
  final class Chunks(text: String, size: Int) extends Reader {
    private var pos = 0

    override def read(chars: Array[Char], from: Int, length: Int): Int =
      if (pos == text.length) -1
      else {
        val n = math.min(math.min(size, length), text.length - pos)
        text.getChars(pos, pos + n, chars, from)
        pos += n
        n
      }

    override def close(): Unit = ()
  }
}
