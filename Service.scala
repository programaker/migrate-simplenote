import cats.effect.IO
import cats.effect.kernel.Resource
import scala.io.Source
import io.circe.parser.decode
import io.circe.Error
import cats.syntax.all.*
import algebra.Monoid
import cats.Show
import cats.effect.std.Console
import fs2.io.file.Flags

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
  import fs2.Stream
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
    val showFile = (file: NoteFile2) => out.println(show"$indent$file").as(Summary.success)
    val showFiles = processNotes(exportedNotesJson, outputDir)(showFile)
    showOutputDir *> showFiles

  override def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit] =
    val clearOutputDir = clearDir(outputDir)
    val createOutputDir = createDir(outputDir)
    val writeNotes = processNotes(exportedNotesJson, outputDir)(saveFile)
    clearOutputDir *> createOutputDir *> writeNotes

  private def processNotes(exportedNotesJson: String, outputDir: String)(
    f: NoteFile2 => IO[Summary]
  ): IO[Unit] =
    streamNoteFiles(exportedNotesJson, outputDir)
      .parEvalMapUnorderedUnbounded(f)
      .foldMonoid
      .evalMap(out.println)
      .compile
      .drain

trait MigrateFileStreamOps:
  import fs2.Stream
  import fs2.io.file.Files
  import fs2.io.file.Path
  import fs2.data.json.jsonpath.literals.*
  import fs2.data.json.literals.*
  import fs2.data.json.jsonpath.filter
  import fs2.data.json
  import fs2.data.json.circe.*

  private val files = Files[IO]
  private val out = Console[IO]

  final def streamNoteFiles(exportedNotesJson: String, outputDir: String): Stream[IO, NoteFile2] =
    files
      .readUtf8(Path(exportedNotesJson))
      .through(streamSimplenoteNotes)
      .map(NoteFile2.make(outputDir, _))

  final def streamSimplenoteNotes(stream: Stream[IO, String]): Stream[IO, SimplenoteNote] =
    // We don't want the `trashedNotes`, only the active ones
    val jpath = jsonpath"$$.activeNotes[*]"

    stream
      .through(json.tokens)
      //
      // `maxNest = 0` is a workaround to fix the error while reading the test json:
      // `DecodingFailure at : Got value '"tag2"' with wrong type, expecting object`.
      // But it shouldn't be necessary.
      .through(filter.deserialize[SimplenoteNote](jpath, maxNest = 0))

  final def clearDir(path: String) =
    val dir = Path(path)
    files.exists(dir).ifM(files.deleteRecursively(dir), IO.unit) *> out.println(s"➖ Cleared dir: $path")

  final def createDir(path: String): IO[Unit] =
    val dir = Path(path)
    files.exists(dir).ifM(IO.unit, files.createDirectories(dir) *> out.println(s"➕ Created dir: $path"))

  final def saveFile(file: NoteFile2): IO[Summary] =
    val createFileDir = createDir(file.dirPath)

    // For some reason, `.through(files.writeUtf8(...))` short-circuits the Stream when it succeeds.
    // Maybe because `files.writeUtf8(...)` returns a Stream of Nothing?
    // Dunno, but this causes the final summary to be empty, even though all files are created correctly.
    // When there's an error, on the other hand, it chains operations as expected.
    // To solve this weirdness, we need to compile.drain the Stream and summarize the IO
    val writeFileContent = Stream
      .emit(file.content)
      .through(files.writeUtf8(Path(file.path)))
      .compile
      .drain

    (createFileDir *> writeFileContent).attempt.map(Result.make(file.path, _).summarize)

///

enum Result:
  case Done
  case Fail(path: String, error: Throwable)

  def summarize: Summary = this match
    case Result.Done              => Summary.success
    case fail @ Result.Fail(_, _) => Summary.error(fail)

object Result:
  def make[A](path: String, either: Either[Throwable, A]): Result =
    either match
      case Left(error) => Result.Fail(path, error)
      case Right(_)    => Result.Done

  given Show[Result] = Show.show {
    case Done              => "Done"
    case Fail(path, error) => s"$path: ${error.getMessage()}"
  }

///

case class Summary(total: Int, successes: Int, errors: List[Result.Fail]):
  val errorResults: List[Result] = errors

object Summary:
  val empty: Summary = Summary(total = 0, successes = 0, errors = Nil)
  val success: Summary = Summary(total = 1, successes = 1, errors = Nil)
  def error(fail: Result.Fail): Summary = Summary(total = 1, successes = 0, errors = List(fail))

  given Monoid[Summary] = Monoid.instance(
    empty,
    (s1, s2) => Summary(s1.total + s2.total, s1.successes + s2.successes, s1.errors ++ s2.errors)
  )

  given Show[Summary] = Show.show { sum =>
    val spaces = " " * 2
    val sep = s"\n$spaces"

    val z = (count = 0, msg = "")
    val err = sum.errorResults.foldLeft(z)((acc, fail) => (count = acc.count + 1, msg = show"${acc.msg}$sep$fail"))

    s"""Summary:
       | ✔️ Notes processed: ${sum.total} 
       | 😃 Successes: ${sum.successes} 
       | 😢 Failures: ${err.count}${err.msg}
    """.stripMargin
  }
