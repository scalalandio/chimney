//> using scala 3.9.0
//> using jvm 26
//> using dep com.kubuszok::scala-cli-md-spec:0.3.0-SNAPSHOT
//> using dep org.tomlj:tomlj:2.2.0

import com.kubuszok.scalaclimdspec.*
import java.io.File
import java.nio.file.Paths
import scala.collection.immutable.ListMap
import scala.jdk.CollectionConverters.*
import scala.util.chaining.*

// Chimney-specific configuration

case class ZensicalConfig(extra: Map[String, String])
object ZensicalConfig {

  /** Reads `[project.extra]` from zensical.toml and flattens it into dotted keys (nested tables) and `[i]` indices
    * (arrays), e.g. `scala.2_13`, `libraries.scala_js`, so that `{{ scala.2_13 }}`-style macros used in the
    * markdown can be interpolated into snippets.
    */
  def parse(cfgFile: File): Either[String, ZensicalConfig] = {
    import org.tomlj.Toml
    def decode(any: Any): Map[String, String] = any match {
      case table: org.tomlj.TomlTable =>
        table.keySet().asScala.toList.flatMap { k =>
          decode(table.get(k)).map { case (k2, v) => if k2.isEmpty then k -> v else s"$k.$k2" -> v }
        }.toMap
      case array: org.tomlj.TomlArray =>
        array.toList().asScala.toList.zipWithIndex.flatMap {
          case (i, idx) => decode(i).map { case (k2, v) => if k2.isEmpty then s"[$idx]" -> v else s"[$idx].$k2" -> v }
        }.toMap
      case other => Map("" -> other.toString)
    }
    for {
      parsed <- scala.util.Try(Toml.parse(Paths.get(cfgFile.getAbsolutePath()))).toEither.left.map(_.toString)
      extra <- scala.util.Try(decode(parsed.getTable("project").getTable("extra"))).toEither.left.map(_.toString)
    } yield ZensicalConfig(extra)
  }
}

class ChimneyExtendedRunner(runner: Runner)(
    chimneyVersion: String,
    zensicalCfg: ZensicalConfig
) extends Runner {

  private val defaultScalaVersion = "2.13.18"

  // scala-cli links Scala.js with its own Scala.js CLI (1.22.x in scala-cli 1.19.0), which cannot read IR emitted by a
  // newer Scala.js (the version Chimney's JS artifacts are built with). Link with the matching CLI - JVM and Native
  // snippets ignore this flag.
  override val extraScalaCliArgs: Vector[String] =
    runner.extraScalaCliArgs ++ Vector("--js-cli-version", zensicalCfg.extra("libraries.scala_js"))

  private val replacePatterns = (zensicalCfg.extra + (raw"chimney_version\(\)" -> chimneyVersion)).map { case (k, v) =>
    (raw"\{\{\s*" + k + raw"\s*\}\}") -> v
  }

  val addDefaultScala: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(
        if content.contains("//> using scala") then content
        else s"//> using scala $defaultScalaVersion\n$content"
      )
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        if files.values.exists(_.content.contains("//> using scala")) then files
        else {
          val (fileName, Snippet.Content.Single(content0)) = files.head
          val content1: Snippet.Content.Single =
            Snippet.Content.Single(s"//> using scala $defaultScalaVersion\n$content0")
          ListMap(fileName -> content1) ++ files.tail
        }
      )
  }

  val interpolateTemplates: Snippet.Content => Snippet.Content = {
    case Snippet.Content.Single(content) =>
      Snippet.Content.Single(replacePatterns.foldLeft(content) { case (s, (k, v)) => s.replaceAll(k, v) })
    case Snippet.Content.Multiple(files) =>
      Snippet.Content.Multiple(
        ListMap.from(files.mapValues(interpolateTemplates(_).asInstanceOf[Snippet.Content.Single]))
      )
  }

  export runner.{docsDir, filter, howToRun, tmpDir}

  extension (snippet: Snippet)
    def adjusted: Snippet =
      // interpolate templates before Default adjustments
      runner.adjusted(snippet.copy(content = interpolateTemplates(snippet.content)))

  extension (snippets: List[Snippet])
    def adjusted: List[Snippet] = runner.adjusted(snippets).map { snippet =>
      // add default Scala but only to those snippets that are already run (adding it before would make all of them run)
      howToRun(snippet) match
        case Runner.Strategy.Ignore(_) => snippet
        case _                         => snippet.copy(content = addDefaultScala(snippet.content))
    }
}

/** Usage:
  *
  * From the project root (if called from other directory, adapt path after PWD accordingly):
  *
  * on CI:
  * {{{
  * # run all tests, use artifacts published locally from current tag (see docs/Justfile `test-snippets`)
  * # NB: under sbt 2.x `print chimney/version` leaks ANSI + a `[success]` line, so strip/grep the version out:
  * sbt --client "publish-local-for-tests"
  * raw="$(sbt -batch -error 'print chimney/version' 2>&1 || true)"
  * chimney_version="$(printf '%s\n' "$raw" | sed -E 's/\x1b\[[0-9;?]*[A-Za-z]//g' | grep -oE '[0-9]+\.[0-9]+\.[0-9]+[A-Za-z0-9.+-]*' | head -1)"
  * scala-cli run scripts/test-snippets.scala -- --extra "chimney-version=$chimney_version" "$PWD/docs/docs"
  * }}}
  *
  * during development:
  * {{{
  * # sbt publish-local-for-tests
  * # fix the version to what sbt generated, fix tmp directory to something to be able to preview generated files
  * scala-cli run scripts/test-snippets.scala -- --extra "chimney-version=1.x.y-n-g1234567-SNAPSHOT" --test-only "supported-transformations.md*" "$PWD/docs/docs" "/var/folders/m_/sm90t09d5591cgz5h242bkm80000gn/T/docs-snippets13141962741435068727"
  * }}}
  */
@main def testChimneySnippets(args: String*): Unit = testSnippets(args.toArray) { cfg =>
  ChimneyExtendedRunner(Runner.Default(cfg))(
    chimneyVersion = cfg
      .extra("chimney-version")
      .trim
      .pipe("\u001b\\[([0-9]+)m".r.replaceAllIn(_, "")) // remove possible console coloring from sbt
      .pipe(raw"(?U)\s".r.replaceAllIn(_, "")) // remove possible ESC characters
      .replaceAll("\u001B\\[0J", ""), // replace this one offending thing
    zensicalCfg = ZensicalConfig
      .parse(File(s"${cfg.docsDir}/../zensical.toml").getAbsoluteFile())
      .fold(s => throw Exception(s), identity)
  )
}
