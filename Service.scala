import cats.effect.IO
import cats.effect.kernel.Resource
import scala.io.Source
import io.circe.parser.decode
import io.circe.Error
import cats.syntax.all.*
import algebra.Monoid
import cats.Show
import cats.effect.std.Console

trait MigrateNotesService:
  def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit]
  def preview(exportedNotesJson: String, outputDir: String): IO[Unit]

object MigrateNotesService:
  def apply(): MigrateNotesService = StreamMigrateNotesService()

///

private class SimpleMigrateNotesService extends MigrateNotesService with MigrateFileOps:
  override def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit] =
    loadNotesDir(exportedNotesJson, outputDir)
      .flatTap(rootDir => clearDir(rootDir.path) *> createDir(rootDir.path))
      .flatMap(rootDir => rootDir.dirs.parFoldMapA(saveFilesInDir(rootDir, _)))
      .flatMap(sum => Console[IO].println(show"🎉 \n$sum"))

  override def preview(exportedNotesJson: String, outputDir: String): IO[Unit] =
    loadNotesDir(exportedNotesJson, outputDir).flatMap(Console[IO].println)

  private def loadNotesDir(exportedNotesJson: String, outputDir: String): IO[NotesRootDir] =
    readNotesFile(exportedNotesJson)
      .nested
      .map(exp => NotesRootDir.make(outputDir, exp.activeNotes))
      .value
      .use(IO.fromEither)

trait MigrateFileOps:
  private val out = Console[IO]

  final def readNotesFile(exportedNotesJson: String): Resource[IO, Either[Error, SimplenoteExport]] =
    Resource
      .fromAutoCloseable(IO.blocking(Source.fromFile(exportedNotesJson)))
      .map(_.getLines().mkString)
      .map(decode[SimplenoteExport])
      .nested
      .map(_.onlyMarkdownNotes)
      .value

  final def clearDir(path: String): IO[Unit] =
    IO.blocking(os.remove.all(os.Path(path))) *> out.println(s"✅ Cleared dir: $path")

  final def createDir(path: String): IO[Unit] =
    IO.blocking(os.makeDir.all(os.Path(path))) *> out.println(s"✅ Created dir: $path")

  final def createFile(path: String, content: String): IO[Summary] =
    (IO.blocking(os.write(os.Path(path), content)) *> out.println(s"✅ Created note: $path"))
      .attempt
      .map(Result.make(path, _).summarize)

  final def saveFilesInDir(rootDir: NotesRootDir, dir: NotesDir): IO[Summary] =
    createDir(dir.path(rootDir)) *> dir.files.parFoldMapA { file =>
      createFile(file.path(rootDir, dir), file.content)
    }

///

private class StreamMigrateNotesService extends MigrateNotesService with MigrateFileStreamOps:
  import fs2.io.file.Files
  import fs2.io.file.Path
  import fs2.text
  import fs2.data.json.jsonpath.literals.*
  import fs2.data.json.literals.*
  import fs2.data.json.jsonpath.filter
  import fs2.data.json
  import fs2.data.json.circe.*

  private val out = Console[IO]

  override def preview(exportedNotesJson: String, outputDir: String): IO[Unit] =
    val indent = " " * 2
    val showOutputDir = out.println(s"🗂️ $outputDir")

    val showFiles = streamNoteFiles(exportedNotesJson, outputDir)
      .parEvalMapUnorderedUnbounded(f => out.println(show"$indent$f"))
      .compile
      .drain

    showOutputDir *> showFiles

  override def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit] =
    streamNoteFiles(exportedNotesJson, outputDir)
    ???

trait MigrateFileStreamOps:
  import fs2.io.file.Files
  import fs2.io.file.Path
  import fs2.data.json.jsonpath.literals.*
  import fs2.data.json.literals.*
  import fs2.data.json.jsonpath.filter
  import fs2.data.json
  import fs2.data.json.circe.*

  final def streamNoteFiles(exportedNotesJson: String, outputDir: String): fs2.Stream[IO, NoteFile2] =
    // We don't want the `trashedNotes`, only the active ones
    val jpath = jsonpath"$$.activeNotes[*]"

    Files[IO]
      .readUtf8(Path(exportedNotesJson))
      .through(json.tokens)
      //
      // `maxNest = 0` is a workaround to fix the error:
      // `DecodingFailure at : Got value '"tag2"' with wrong type, expecting object`.
      // But it shouldn't be necessary.
      .through(filter.deserialize[SimplenoteNote](jpath, maxNest = 0))
      .filter(_.markdown.getOrElse(false))
      .map(NoteFile2.make(outputDir, _))

///

enum Result:
  case Done
  case Fail(path: String, error: Throwable)

  def summarize: Summary = this match
    case Result.Done              => Summary(total = 1, successes = 1, errors = Nil)
    case fail @ Result.Fail(_, _) => Summary(total = 1, successes = 0, errors = List(fail))

object Result:
  def make(path: String, either: Either[Throwable, Unit]): Result =
    either match
      case Left(error) => Result.Fail(path, error)
      case Right(_)    => Result.Done

  given Show[Result] = Show.show {
    case Done              => "✅ Done"
    case Fail(path, error) => s"❌ $path: ${error.getMessage()}"
  }

///

case class Summary(total: Int, successes: Int, errors: List[Result.Fail])

object Summary:
  val empty: Summary = Summary(total = 0, successes = 0, errors = Nil)

  given Monoid[Summary] = Monoid.instance(
    empty,
    (s1, s2) => Summary(s1.total + s2.total, s1.successes + s2.successes, s1.errors ++ s2.errors)
  )

  given Show[Summary] = Show.show { sum =>
    val spaces = " " * 5
    s"""
       | ✔️ Notes migrated: ${sum.total} 
       | ✔️ Successes: ${sum.successes} 
       | ❌ Failures: ${(sum.errors: List[Result]).mkString_("", "\n$spaces", "")}
    """.stripMargin
  }
