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
    IO.unit

  override def preview(exportedNotesJson: String, outputDir: String): IO[NotesRootDir] =
    readNotesFile(exportedNotesJson)
      .nested
      .map(exp => NotesRootDir.make(outputDir, exp.activeNotes))
      .value
      .use(IO.fromEither)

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
