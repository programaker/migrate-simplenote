import io.circe.Decoder

import java.util.UUID

case class SimplenoteExport(
    activeNotes: List[SimplenoteNote]
) derives Decoder

case class SimplenoteNote(
    id: UUID,
    content: String,
    tags: Option[List[String]]
) derives Decoder {

  def dirName: String = tags match
    case None | Some(Nil) => "_untagged"
    case Some(tagsList)   => tagsList.head

  def fileName: String =
    content.slice(1, content.indexOf("\n")).trim
}

///

case class NotesRootDir(path: String, dirs: List[NotesDir])
object NotesRootDir {
  def make(path: String, notes: List[SimplenoteNote]): NotesRootDir = {
    val dirs = notes
      .groupMap(_.dirName)(NoteFile.fromNote)
      .map { case (dirName, files) => NotesDir(dirName, files) }
      .toList

    NotesRootDir(path, dirs)
  }
}

case class NotesDir(name: String, files: List[NoteFile])

case class NoteFile(dir: String, name: String, content: String)
object NoteFile:
  def fromNote(note: SimplenoteNote): NoteFile =
    NoteFile(note.dirName, note.fileName, note.content)
