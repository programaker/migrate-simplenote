import munit.CatsEffectSuite
import cats.effect.IO
import cats.syntax.all.*
import io.circe.parser.decode

class MigrateNotesSuite extends CatsEffectSuite {
  val migrateFileOps = new MigrateFileOps {}

  test("Parse single Simplenote note from JSON") {
    val json =
      """
        |{
        |  "id": "123e4567-e89b-12d3-a456-426614174000",
        |  "content": "Note 1 content",
        |  "tags": ["tag1", "tag2"]
        |}
        |""".stripMargin

    val actual = decode[SimplenoteNote](json)

    val expected = Right(
      SimplenoteNote(
        id = java.util.UUID.fromString("123e4567-e89b-12d3-a456-426614174000"),
        content = "Note 1 content",
        tags = Some(List("tag1", "tag2"))
      )
    )

    (IO.pure(actual), IO.pure(expected)).mapN(assertEquals(_, _))
  }

  test("Stream Simplenote notes from JSON") {
    val json =
      """
        |{
        |  "activeNotes": [
        |    {
        |      "id": "123e4567-e89b-12d3-a456-426614174000",
        |      "content": "Note 1 content",
        |      "tags": ["tag1", "tag2"]
        |    },
        |    {
        |      "id": "123e4567-e89b-12d3-a456-426614174001",
        |      "content": "Note 2 content"
        |    }
        |  ],
        |  "trashedNotes": [
        |    {
        |      "id": "123e4567-e89b-12d3-a456-426614174002",
        |      "content": "Trashed note content",
        |      "tags": ["tag3"]
        |    }   
        |  ]
        |}
        |""".stripMargin

    val actual = migrateFileOps.parseNotes(fs2.Stream.emit(json).covary[IO]).compile.toList

    val expected = List(
      SimplenoteNote(
        id = java.util.UUID.fromString("123e4567-e89b-12d3-a456-426614174000"),
        content = "Note 1 content",
        tags = Some(List("tag1", "tag2"))
      ),
      SimplenoteNote(
        id = java.util.UUID.fromString("123e4567-e89b-12d3-a456-426614174001"),
        content = "Note 2 content",
        tags = None
      )
    )

    (actual, IO.pure(expected)).mapN(assertEquals(_, _))
  }
}
