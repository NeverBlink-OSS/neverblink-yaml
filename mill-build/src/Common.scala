package millbuild

import mill.*
import mill.javalib.publish.{Developer, License, PomSettings, VersionControl}
import mill.javalib.{PublishModule, TestModule}
import mill.scalajslib.ScalaJSModule
import mill.scalajslib.api.ModuleKind
import mill.scalalib.scalafmt.ScalafmtModule
import mill.scalalib.{DepSyntax, PlatformScalaModule, ScalaModule}
import mill.scalanativelib.ScalaNativeModule

object Version {
  val scala = "3.9.0"
  val scalaJS = "1.23.0"
  val scalaNative = "0.5.14"
}

/** A module that isn't published. */
trait InternalModule extends ScalaModule, ScalafmtModule {
  def scalaVersion = Version.scala

  def scalacOptions = Seq("-release", "17", "-Wunused:all")
}

trait LibraryModule extends InternalModule, PlatformScalaModule, PublishModule {
  override def scalacOptions = Task {
    super.scalacOptions() ++ Option.when(optimize())("-opt")
  }

  /** Returns whether to use the optimizer. It makes compilation slower, so CI only uses it for
    * releases.
    */
  def optimize = Task.Input(
    !Task.env.contains("CI") || Task.env.get("GITHUB_REF_TYPE").contains("tag"),
  )

  /** Returns the version from a `v*` tag, or a snapshot version for other builds. */
  def publishVersion = Task.Input(
    Task.env.get("GITHUB_REF_NAME")
      .filter(name =>
        Task.env.get("GITHUB_REF_TYPE").contains("tag") && name.startsWith("v"),
      )
      .fold("0.1.0-SNAPSHOT")(_.stripPrefix("v")),
  )

  def pomSettings = PomSettings(
    description = "A YAML 1.2 parser and writer for Scala 3 on JVM, JS and Native",
    organization = "eu.neverblink.yaml",
    url = "https://github.com/NeverBlink-OSS/neverblink-yaml",
    licenses = Seq(License.`Apache-2.0`),
    versionControl = VersionControl.github("NeverBlink-OSS", "neverblink-yaml"),
    developers = Seq(
      Developer("NeverBlink", "NeverBlink", "https://neverblink.eu"),
    ),
  )
}

trait LibraryJsModule extends LibraryModule, ScalaJSModule {
  def scalaJSVersion = Version.scalaJS

  def moduleKind = ModuleKind.ESModule
}

trait LibraryNativeModule extends LibraryModule, ScalaNativeModule {
  def scalaNativeVersion = Version.scalaNative

  // With multithreading, the test binaries of Scala Native 0.5.14 crash
  override def nativeMultithreading = Task { Some(false) }
}

trait LibraryTestModule extends ScalaModule, TestModule.ScalaTest, ScalafmtModule {
  def mvnDeps = Seq(
    mvn"org.scalatestplus::scalacheck-1-19::3.2.20.0",
    mvn"com.lihaoyi::ujson::4.4.3",
  )

  override def scalaTestVersion = Task("3.2.20")

  /** Locates the official test suite. JS and Native can't read it from files, so it becomes Scala source. */
  def testSuite = Task.Source(mill.api.BuildCtx.workspaceRoot / "yaml" / "test" / "yaml-test-suite")

  override def generatedSources = Task {
    TestSuite.write(testSuite().path, Task.dest / "TestSuiteCases.scala")
    super.generatedSources() :+ PathRef(Task.dest)
  }
}
