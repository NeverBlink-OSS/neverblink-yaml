package eu.neverblink.yaml

import java.io.Reader

/** Converts events to text in the format of yaml-test-suite. */
object Events {
  def of(reader: YamlReader): String = {
    val (events, error) = untilError(reader)
    error.foreach(throw _)
    events
  }

  /** Returns the events as text, with the first error and its position at the end. */
  def orError(reader: YamlReader): String = {
    val (events, error) = untilError(reader)
    events + error.fold("")(e => s"${e.problem} at ${e.line}:${e.column}")
  }

  /** Returns the events before the first error, and the error. */
  def untilError(reader: YamlReader): (String, Option[YamlError]) = {
    val sb = new StringBuilder("+STR\n")
    try {
      var event = reader.next()
      while (event != YamlEvent.StreamEnd) {
        sb.append(show(reader, event)).append('\n')
        event = reader.next()
      }
      (sb.append("-STR\n").toString, None)
    } catch { case e: YamlError => (sb.toString, Some(e)) }
  }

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
