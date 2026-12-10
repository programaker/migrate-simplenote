import munit.CatsEffectSuite
import cats.effect.IO
import cats.syntax.all.*
import java.util.UUID

class MigrateNotesSuite extends CatsEffectSuite:
  val migrateFileOps = new MigrateFileOps {}
  val migrateFileStreamOps = new MigrateFileStreamOps {}

  test("Read Simplenote notes from exported JSON file") {
    val actual = migrateFileOps.readNotesFile("notes.test.json")

    val expected = SimplenoteExport(
      activeNotes = List(
        SimplenoteNote(
          id = "123e4567-e89b-12d3-a456-426614174000",
          content = "# Note 1 content \n\n blah blah blah",
          markdown = Some(true),
          tags = Some(List("tag1", "tag2"))
        ),
        SimplenoteNote(
          id = "123e4567-e89b-12d3-a456-426614174001",
          content = "# Note 2 content \n\n blah blah blah",
          markdown = Some(true),
          tags = None
        )
      )
    )

    actual.use { result =>
      IO(assertEquals(result, Right(expected)))
    }
  }

  test("Generate correct directory name for notes with tags") {
    val noteWithSingleTag = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 1 content \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(List("tag1"))
    )

    val noteWithManyTags = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 1 content \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(List("tag1", "tag2", "tag3"))
    )

    val expectedDirName = "tag1"
    val actualDirName1 = noteWithSingleTag.dirName
    val actualDirName2 = noteWithManyTags.dirName

    assertEquals(actualDirName1, expectedDirName)
    assertEquals(actualDirName2, expectedDirName)
  }

  test("Generate correct directory name for notes without tags") {
    val noteWithoutTags1 = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 2 content \n\n blah blah blah",
      markdown = Some(true),
      tags = None
    )

    val noteWithoutTags2 = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 3 content \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(Nil)
    )

    val expectedDirName = "_untagged"
    val actualDirName1 = noteWithoutTags1.dirName
    val actualDirName2 = noteWithoutTags2.dirName

    assertEquals(actualDirName1, expectedDirName)
    assertEquals(actualDirName2, expectedDirName)
  }

  test("Generate correct file name for notes") {
    val note = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 1 content \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(List("tag1"))
    )

    val expectedFileName = "Note 1 content.md"
    val actualFileName = note.fileName

    assertEquals(actualFileName, expectedFileName)
  }

  test("Generate correct root directory structure from notes") {
    val rootDir = "~/Documents/migrated-notes"

    val notes = List(
      SimplenoteNote(
        id = "123e4567-e89b-12d3-a456-426614174000",
        content = "# Note 1 content \n\n blah blah blah",
        markdown = Some(true),
        tags = Some(List("tag1", "tag2"))
      ),
      SimplenoteNote(
        id = "123e4567-e89b-12d3-a456-426614174001",
        content = "# Note 2 content \n\n blah blah blah",
        markdown = Some(true),
        tags = None
      )
    )

    val expectedRootDir = NotesRootDir(
      path = rootDir,
      dirs = List(
        NotesDir(
          name = "tag1",
          files = List(
            NoteFile(
              name = "Note 1 content.md",
              content = "# Note 1 content \n\n blah blah blah"
            )
          )
        ),
        NotesDir(
          name = "_untagged",
          files = List(
            NoteFile(
              name = "Note 2 content.md",
              content = "# Note 2 content \n\n blah blah blah"
            )
          )
        )
      )
    )

    val actualRootDir = NotesRootDir.make(rootDir, notes)
    assertEquals(actualRootDir, expectedRootDir)
  }

  test("Sanitize file names") {
    val note = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 1 content with /, and :, and \\ \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(List("tag1"))
    )

    val expectedFileName = "Note 1 content with -, and -, and -.md"
    val actualFileName = note.fileName

    assertEquals(actualFileName, expectedFileName)
  }

  test("Stream Simplenote notes from exported JSON file") {
    val actual = migrateFileStreamOps
      .streamNotesFile("./notes.test.json")
      .compile
      .toList

    val expected = List(
      SimplenoteNote(
        id = "123e4567-e89b-12d3-a456-426614174000",
        content = "# Note 1 content \n\n blah blah blah",
        markdown = Some(true),
        tags = Some(List("tag1", "tag2"))
      ),
      SimplenoteNote(
        id = "123e4567-e89b-12d3-a456-426614174001",
        content = "# Note 2 content \n\n blah blah blah",
        markdown = Some(true),
        tags = None
      )
    )

    actual.assertEquals(expected)
  }

  test("frunfles") {
    import fs2.io.file.Files
    import fs2.io.file.Path
    import fs2.data.json.jsonpath.literals.*
    import fs2.data.json.literals.*
    import fs2.data.json.jsonpath.filter
    import fs2.data.json
    import fs2.data.json.circe.*

    val jpath = jsonpath"$$.activeNotes[*]"

    val actual = Files[IO]
      .readUtf8(Path("./notes.test.json"))
      // .readUtf8(Path("/Users/marcelo.gomes/Downloads/simplenote.json"))
      .through(json.tokens)
      .through(filter.deserialize[SimplenoteNote](jpath, maxNest = 0))
      .evalTap(note => IO.println((note.id, note.markdown, note.tags, note.fileName)))
      .compile
      .drain

    assertIO(actual, ())
  }
