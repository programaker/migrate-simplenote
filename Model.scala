import io.circe.Decoder

import java.util.UUID
import cats.Show
import cats.syntax.all.*
import monocle.syntax.all.*

case class SimplenoteExport(
  activeNotes: List[SimplenoteNote]
) derives Decoder:
  def onlyMarkdownNotes: SimplenoteExport =
    SimplenoteExport(activeNotes.filter(_.markdown.getOrElse(false)))

case class SimplenoteNote(
  id: String,
  content: String,
  markdown: Option[Boolean],
  tags: Option[List[String]]
) derives Decoder:
  def dirName: String = tags match
    case None | Some(Nil) => "_untagged"
    case Some(tagsList)   => tagsList.head

  def fileName: String =
    s"${content.slice(1, content.indexOf("\n")).trim.replaceAll("[\\\\/:]", "-")}.md"

///

case class NotesRootDir(path: String, dirs: List[NotesDir])

object NotesRootDir:
  private val spaces = " " * 2

  given (using Show[NotesDir]): Show[NotesRootDir] = Show.show { root =>
    "🗂️ " + root.path + root.dirs.mkString_(s"\n$spaces", s"\n$spaces", "")
  }

  def make(path: String, notes: List[SimplenoteNote]): NotesRootDir =
    val dirs = notes
      .groupMap(_.dirName)(NoteFile.make)
      .map { case (dirName, files) => NotesDir(dirName, files) }
      .toList

    NotesRootDir(path, dirs)

///

case class NotesDir(name: String, files: List[NoteFile]):
  def path(rootDir: NotesRootDir): String =
    s"${rootDir.path}/$name"

object NotesDir:
  private val spaces = " " * 4

  given (using Show[NoteFile]): Show[NotesDir] = Show.show { dir =>
    "📂" + dir.name + dir.files.mkString_(s"\n$spaces", s"\n$spaces", "")
  }

///

case class NoteFile(name: String, content: String):
  def path(rootDir: NotesRootDir, dir: NotesDir): String =
    s"${dir.path(rootDir)}/$name"

object NoteFile:
  given Show[NoteFile] = Show.show(f => "📄" + f.name)

  def make(note: SimplenoteNote): NoteFile =
    NoteFile(name = note.fileName, content = note.content)

///

case class NoteFile2(path: String, relativePath: String, dirPath: String, content: String)

object NoteFile2:
  given Show[NoteFile2] = Show.show(f => "📄" + f.relativePath)

  def make(rootDir: String, note: SimplenoteNote): NoteFile2 =
    val dir = dirName(note)
    val relativePath = s"$dir/${fileName(note)}"
    val path = s"$rootDir/$relativePath"
    val dirPath = s"$rootDir/$dir"
    NoteFile2(path, relativePath, dirPath, note.content)

  private def dirName(note: SimplenoteNote): String =
    note.tags match
      case None | Some(Nil) => "_untagged"
      case Some(tagsList)   => tagsList.head

  private def fileName(note: SimplenoteNote): String =
    // Notes always start with "# Bla Bla Bla \n...".
    // This makes the filename match Simplenote's note name.
    s"${note.content.slice(1, note.content.indexOf("\n")).trim.replaceAll("[\\\\/:]", "-")}.md"
