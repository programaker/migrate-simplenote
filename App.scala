import com.monovore.decline.effect.CommandIOApp
import cats.effect.ExitCode
import cats.effect.IO
import com.monovore.decline.Opts
import cats.syntax.all._

// This works:
// scala run . -- "--exported-notes-json=~/Downloads/simplenote.json" "--output-dir=~/Notes"
object MigrateSimplenoteApp
    extends CommandIOApp(
      name = "migrate-simplenote",
      header = "Migrate Simplenote notes to local MD files from their JSON export",
      version = "1.0.0"
    ) {

  override def main: Opts[IO[ExitCode]] = MigrateNotesCommand.opts.map { cmd =>
    IO.println(s">>> $cmd").as(ExitCode.Success)
  }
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
