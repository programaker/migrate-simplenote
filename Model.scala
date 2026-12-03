import io.circe.Decoder

import java.util.UUID
import cats.Show
import cats.syntax.all.*

case class SimplenoteExport(
    activeNotes: List[SimplenoteNote]
) derives Decoder {

  def onlyMarkdownNotes: SimplenoteExport =
    SimplenoteExport(activeNotes.filter(_.markdown.getOrElse(false)))
}

case class SimplenoteNote(
    id: String,
    content: String,
    markdown: Option[Boolean],
    tags: Option[List[String]]
) derives Decoder {

  def dirName: String = tags match
    case None | Some(Nil) => "_untagged"
    case Some(tagsList)   => tagsList.head

  def fileName: String =
    s"${content.slice(1, content.indexOf("\n")).trim}.md"
}

///

case class NotesRootDir(path: String, dirs: List[NotesDir])
object NotesRootDir {
  private val spaces = " " * 2

  given (using Show[NotesDir]): Show[NotesRootDir] = Show.show { root =>
    "🗂️ " + root.path + root.dirs.mkString_(s"\n${spaces}", s"\n${spaces}", "")
  }

  def make(path: String, notes: List[SimplenoteNote]): NotesRootDir = {
    val dirs = notes
      .groupMap(_.dirName)(NoteFile.fromNote)
      .map { case (dirName, files) => NotesDir(dirName, files) }
      .toList

    NotesRootDir(path, dirs)
  }
}

case class NotesDir(name: String, files: List[NoteFile])
object NotesDir {
  private val spaces = " " * 4

  given (using Show[NoteFile]): Show[NotesDir] = Show.show { dir =>
    "📁 " + dir.name + dir.files.mkString_(s"\n${spaces}", s"\n${spaces}", "")
  }
}

case class NoteFile(dir: String, name: String, content: String)
object NoteFile {
  given Show[NoteFile] = Show.show(f => "📄 " + f.name)

  def fromNote(note: SimplenoteNote): NoteFile =
    NoteFile(note.dirName, note.fileName, note.content)
}
