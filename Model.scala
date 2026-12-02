import java.util.UUID
import io.circe.Decoder
import fs2.data.json.codec.Deserializer
import cats.kernel.Eq

case class SimplenoteNote(
    id: UUID,
    content: String,
    tags: Option[List[String]]
) derives Decoder

///

case class OutRootDir(path: String, dirs: List[OutDir])

case class OutDir(name: String, files: List[OutFile])

case class OutFile(name: String, content: String)
