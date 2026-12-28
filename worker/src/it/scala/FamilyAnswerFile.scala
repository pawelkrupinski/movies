package integration

import org.bson.{BsonDocument, BsonString}
import services.tmdb.{InMemoryTmdbDocuments, TmdbKind}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/** A file of filed family answers, one document a line with its `_id`: an export of prod's `identity_family_answers`, and what
 *  the corpus programs write of the answers they read. */
object FamilyAnswerFile {
  /** The name a country's export goes by: its database's. */
  def exportName(code: String): String = if code == "pl" then "kinowo.jsonl" else s"kinowo_$code.jsonl"

  /** The answers `file` holds, filed in `docs`; none where it is absent. */
  def fileInto(docs: InMemoryTmdbDocuments, file: Path): Unit =
    if Files.exists(file) then docs.put(TmdbKind.Family, Files.readAllLines(file).asScala.toSeq.filter(_.nonEmpty).map { line =>
      val document = BsonDocument.parse(line)
      document.remove("_id").asString.getValue -> document
    })

  /** Every family answer `docs` holds, written to `file` by id. */
  def write(docs: InMemoryTmdbDocuments, file: Path): Unit = {
    val filed = docs.get(TmdbKind.Family, docs.fetchedBefore(TmdbKind.Family, Long.MaxValue).map(_._1)).toSeq.sortBy(_._1)
    Files.writeString(file, filed.map { case (id, document) =>
      val copy = document.clone(); copy.put("_id", new BsonString(id)); copy.toJson }.mkString("", "\n", "\n"))
    ()
  }
}
