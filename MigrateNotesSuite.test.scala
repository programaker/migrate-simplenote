import munit.CatsEffectSuite
import cats.effect.IO
import cats.syntax.all.*
import java.util.UUID

class MigrateNotesSuite extends CatsEffectSuite with MigrateFileStreamOps with NoteFileOps {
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
    val actualDirName1 = dirName(noteWithSingleTag)
    val actualDirName2 = dirName(noteWithManyTags)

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
    val actualDirName1 = dirName(noteWithoutTags1)
    val actualDirName2 = dirName(noteWithoutTags2)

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
    val actualFileName = fileName(note)

    assertEquals(actualFileName, expectedFileName)
  }

  test("Sanitize file names") {
    val note = SimplenoteNote(
      id = s"UUID.randomUUID()",
      content = "# Note 1 content with /, and :, and \\ \n\n blah blah blah",
      markdown = Some(true),
      tags = Some(List("tag1"))
    )

    val expectedFileName = "Note 1 content with -, and -, and -.md"
    val actualFileName = fileName(note)

    assertEquals(actualFileName, expectedFileName)
  }

  test("Stream note files from exported JSON file") {
    val actual = streamNoteFiles(exportedNotesJson = "./notes.test.json", outputDir = "./output")
      .compile
      .toList

    val expected = List(
      NoteFile(
        path = "./output/tag1/Note 1 content.md",
        relativePath = "tag1/Note 1 content.md",
        dirPath = "./output/tag1",
        content = "# Note 1 content \n\n blah blah blah"
      ),
      NoteFile(
        path = "./output/_untagged/Note 2 content.md",
        relativePath = "_untagged/Note 2 content.md",
        dirPath = "./output/_untagged",
        content = "# Note 2 content \n\n blah blah blah"
      ),
      NoteFile(
        path = "./output/_untagged/_Welcome to Simplenote.md",
        relativePath = "_untagged/_Welcome to Simplenote.md",
        dirPath = "./output/_untagged",
        content =
          "__Welcome to Simplenote\n\nSimplenote is an easy way to take notes, create to-do lists, capture ideas, and more..."
      )
    )

    actual.assertEquals(expected)
  }
}
