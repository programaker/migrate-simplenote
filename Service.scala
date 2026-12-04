import cats.effect.IO
import cats.effect.kernel.Resource
import scala.io.Source
import io.circe.parser.decode
import io.circe.Error
import cats.syntax.all.*

trait MigrateNotesService:
  def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit]
  def preview(exportedNotesJson: String, outputDir: String): IO[NotesRootDir]

object MigrateNotesService:
  def apply(): MigrateNotesService = LiveMigrateNotesService()

///

private class LiveMigrateNotesService extends MigrateNotesService with MigrateFileOps:
  override def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit] =
    preview(exportedNotesJson, outputDir)
      .flatTap(rootDir => clearDir(rootDir.path) *> createDir(rootDir.path))
      .flatMap(rootDir => rootDir.dirs.parFlatTraverse(saveFilesInDir(rootDir, _)))
    IO.unit

  override def preview(exportedNotesJson: String, outputDir: String): IO[NotesRootDir] =
    readNotesFile(exportedNotesJson)
      .nested
      .map(exp => NotesRootDir.make(outputDir, exp.activeNotes))
      .value
      .use(IO.fromEither)

///

enum Result:
  case Done(path: String)
  case Fail(path: String, error: Throwable)

object Result:
  def make(path: String, either: Either[Throwable, Unit]): Result =
    either match
      case Left(error) => Result.Fail(path, error)
      case Right(_)    => Result.Done(path)

///

trait MigrateFileOps:
  final def readNotesFile(exportedNotesJson: String): Resource[IO, Either[Error, SimplenoteExport]] =
    Resource
      .fromAutoCloseable(IO.blocking(Source.fromFile(exportedNotesJson)))
      .map(_.getLines().mkString)
      .map(decode[SimplenoteExport])
      .nested
      .map(_.onlyMarkdownNotes)
      .value

  final def clearDir(path: String) =
    IO.blocking(os.remove.all(os.Path(path))).attempt.map(Result.make(path, _))

  final def createDir(path: String) =
    IO.blocking(os.makeDir.all(os.Path(path))).attempt.map(Result.make(path, _))

  final def createFile(path: String, content: String) =
    IO.blocking(os.write(os.Path(path), content)).attempt.map(Result.make(path, _))

  final def saveFilesInDir(rootDir: NotesRootDir, dir: NotesDir) =
    createDir(dir.path(rootDir)) *> dir.files.parTraverse { file =>
      createFile(file.path(rootDir, dir), file.content)
    }
