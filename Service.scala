import cats.effect.IO
import fs2.io.file.Files
import fs2.io.file.Path
import fs2.text
import fs2.data.json.jsonpath.literals.*
import fs2.data.json.literals.*
import fs2.data.json.jsonpath.filter
import fs2.data.json
import fs2.data.json.circe.*

trait MigrateNotesService:
  def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit]
  def preview(exportedNotesJson: String, outputDir: String): IO[Unit]

object MigrateNotesService:
  def apply(): MigrateNotesService = LiveMigrateNotesService()

private class LiveMigrateNotesService extends MigrateNotesService with MigrateFileOps {
  override def migrateNotes(exportedNotesJson: String, outputDir: String): IO[Unit] =
    IO.unit

  override def preview(exportedNotesJson: String, outputDir: String): IO[Unit] =
    IO.unit
}

///

trait MigrateFileOps {
  final def readNotesFile(exportedNotesJson: String): fs2.Stream[IO, String] =
    Files[IO]
      .readAll(Path(exportedNotesJson))
      .through(text.utf8.decode)

  final def parseNotes(notes: fs2.Stream[IO, String]): fs2.Stream[IO, SimplenoteNote] =
    val jpath = jsonpath"$$.activeNotes[*]"
    notes.through(json.tokens[IO, String]).through(filter.deserialize[SimplenoteNote](jpath))
}
