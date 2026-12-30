package millbuild

/** Generates Scala source from the files of yaml-test-suite. */
object TestSuite {
  def write(suite: os.Path, target: os.Path): Unit = {
    val cases = os.walk(suite).filter(_.last == "in.yaml").map(_ / os.up).sorted
    def read(dir: os.Path, name: String) =
      if (os.exists(dir / name)) s"Some(${literal(os.read(dir / name))})" else "None"
    val defs = cases.zipWithIndex.map { (dir, i) =>
      s"""  private def case$i = TestSuiteCase(
         |    ${literal(dir.relativeTo(suite).toString)},
         |    ${literal(os.read(dir / "===").trim)},
         |    ${literal(os.read(dir / "in.yaml"))},
         |    ${literal(os.read(dir / "test.event"))},
         |    ${read(dir, "in.json")},
         |    isValid = ${!os.exists(dir / "error")},
         |  )
         |""".stripMargin
    }
    os.write(
      target,
      s"""package eu.neverblink.yaml
         |
         |object TestSuiteCases {
         |  val all: Seq[TestSuiteCase] = Seq(${cases.indices.map(i => s"case$i").mkString(", ")})
         |
         |${defs.mkString("\n")}}
         |""".stripMargin,
    )
  }

  private def literal(s: String): String =
    s.map {
      case '"' => "\\\""
      case '\\' => "\\\\"
      case c if c < ' ' || c > '~' => f"\\u${c.toInt}%04x"
      case c => c.toString
    }.mkString("\"", "", "\"")
}
