import io.circe.Decoder

import java.util.UUID
import cats.Show
import cats.syntax.all.*

case class SimplenoteNote(
  id: String,
  content: String,
  markdown: Option[Boolean],
  tags: Option[List[String]]
) derives Decoder

case class NoteFile(path: String, relativePath: String, dirPath: String, content: String)
object NoteFile {
  given Show[NoteFile] = Show.show(f => "📄" + f.relativePath)

  def make(rootDir: String, note: SimplenoteNote): NoteFile = {
    val ops = new NoteFileOps {}
    val dir = ops.dirName(note)
    val relativePath = s"$dir/${ops.fileName(note)}"
    val path = s"$rootDir/$relativePath"
    val dirPath = s"$rootDir/$dir"
    NoteFile(path, relativePath, dirPath, note.content)
  }
}

trait NoteFileOps {
  final def dirName(note: SimplenoteNote): String =
    note.tags match {
      case None | Some(Nil) => "_untagged"
      case Some(tagsList)   => tagsList.head
    }

  final def fileName(note: SimplenoteNote): String =
    // Notes always start with "# Bla Bla Bla \n...".
    // This makes the filename match Simplenote's note name.
    s"${note.content.slice(1, note.content.indexOf("\n")).trim.replaceAll("[\\\\/:]", "-")}.md"
}
