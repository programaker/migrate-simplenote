import com.monovore.decline.effect.CommandIOApp
import cats.effect.ExitCode
import cats.effect.IO
import com.monovore.decline.Opts
import cats.syntax.all.*
import cats.effect.std.Console

// This works:
// scala run . -- "--exported-notes-json=$HOME/Downloads/simplenote.json" "--output-dir=$HOME/Desktop/Notes" "--dry-run"
object MigrateSimplenoteApp
    extends CommandIOApp(
      name = "migrate-simplenote",
      header = "Migrate Simplenote notes to local MD files from their JSON export",
      version = "1.0.0"
    ):
  override def main: Opts[IO[ExitCode]] =
    MigrateNotesCommand.opts.map { case MigrateNotesCommand(exportedNotesJson, outputDir, dryRun) =>
      val service = MigrateNotesService()
      val out = Console[IO]

      val res = if dryRun then //
        service.preview(exportedNotesJson, outputDir).flatMap(out.println).as(ExitCode.Success)
      else //
        service
          .migrateNotes(exportedNotesJson, outputDir)
          .flatTap(sum => out.println(show"🎉 \n$sum"))
          .as(ExitCode.Success)

      res.handleErrorWith(e => out.errorln(s"❌ ${e.getMessage}").as(ExitCode.Error))
    }

///

case class MigrateNotesCommand(
  exportedNotesJson: String,
  outputDir: String,
  dryRun: Boolean
)
object MigrateNotesCommand:
  val opts: Opts[MigrateNotesCommand] =
    (
      Opts.option[String]("exported-notes-json", help = "Path to the exported Simplenote JSON file"),
      Opts.option[String]("output-dir", help = "Directory where the MD files will be created"),
      Opts.flag("dry-run", help = "Show what would be done without actually doing it").orFalse
    ).mapN(MigrateNotesCommand.apply)
