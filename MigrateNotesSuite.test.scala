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

  test("Stream note files from exported JSON file") {
    val actual = migrateFileStreamOps
      .streamNoteFiles(exportedNotesJson = "./notes.test.json", outputDir = "./output")
      .compile
      .toList

    val expected = List(
      NoteFile2(
        path = "./output/tag1/Note 1 content.md",
        relativePath = "tag1/Note 1 content.md",
        dirPath = "./output/tag1",
        content = "# Note 1 content \n\n blah blah blah"
      ),
      NoteFile2(
        path = "./output/_untagged/Note 2 content.md",
        relativePath = "_untagged/Note 2 content.md",
        dirPath = "./output/_untagged",
        content = "# Note 2 content \n\n blah blah blah"
      ),
      NoteFile2(
        path = "./output/_untagged/_Welcome to Simplenote.md",
        relativePath = "_untagged/_Welcome to Simplenote.md",
        dirPath = "./output/_untagged",
        content =
          "__Welcome to Simplenote\n\nSimplenote is an easy way to take notes, create to-do lists, capture ideas, and more..."
      )
    )

    actual.assertEquals(expected)
  }

  test("frunfles") {
    import fs2.*

    val s1 = Stream(1, 2, 3, 0, 4, 5, 6).covary[IO]
    val f = (i: Int) => 10 / i
    val expected = List(Some(10), Some(5), Some(3), None, Some(2), Some(2), Some(1))

    val ff = (i: Int) => Stream.eval(IO(f(i))).attempt.map(_.toOption)
    val a = s1.flatMap(ff).compile.toList
    a.assertEquals(expected)

    val p: Pipe[IO, Int, Option[Int]] = _.map(f).attempt.map(_.toOption)
    val b = s1.through(p).compile.toList
    b.assertEquals(List(None))

    val c = s1.map(ff).parJoinUnbounded.compile.toList
    c.flatTap(IO.println).assert(_.forall(expected.contains))

    // val s1 = Stream(1, 2, 3).covary[IO] ++
    //   Stream.raiseError[IO](new Exception("bad things!")) ++
    //   Stream(5, 6, 7).covary[IO]
    // val l1 = s1.handleErrorWith(_ => Stream(0)).compile.toList

    // val s2 = Stream(1, 2, 3)
    //   .covary[IO]
    //   .flatMap(_ => Stream.raiseError[IO](new Exception("bad things!")).handleErrorWith(_ => Stream(0)))
    //   .flatMap(_ => Stream(5, 6, 7).covary[IO])
    // val l2 = s2.compile.toList

    // l1.assertEquals(List(1, 2, 3, 0))
    // l2.assertEquals(List(1, 2, 3, 0, 5, 6, 7))
  }
