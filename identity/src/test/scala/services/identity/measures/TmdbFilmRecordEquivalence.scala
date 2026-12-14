package services.identity.measures

import java.nio.file.{Files, Path, Paths}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** Old reader ([[FrozenTmdbFilmRecord]]) against the wire-DTO one ([[TmdbFilmRecord]]): every value either reads off one
 *  set of answers, rendered whole (a throw is "THREW"). Deleted with the frozen copy once the proof has run. */
object TmdbFilmRecordEquivalence {

  private def film(read: Try[Option[(Film, Option[models.ImdbId])]]): String =
    read.fold(_ => "THREW", _.fold("none") { case (f, imdb) => s"$f cast=${f.cast.map(_.pairs)} imdb=$imdb" })

  private def blocks(answers: Seq[JsValue]): Seq[JsValue] = answers.flatMap(a => (a \ "release_dates").toOption)

  def old(answers: Seq[JsValue]): Seq[String] =
    Seq(film(Try(FrozenTmdbFilmRecord.parse(answers))), Try(FrozenTmdbFilmRecord.cast(answers)).fold(_ => "THREW", _.toString),
      Try(FrozenTmdbFilmRecord.overview(answers)).fold(_ => "THREW", _.map(_.hashes).toString)) ++
      blocks(answers).map(b => s"${FrozenTmdbFilmRecord.releaseCountries(b)}|${FrozenTmdbFilmRecord.releases(b)}|${FrozenTmdbFilmRecord.ofReleaseDates(b)}")

  def current(answers: Seq[JsValue]): Seq[String] =
    Seq(film(Try(TmdbFilmRecord.parse(answers))), Try(TmdbFilmRecord.cast(answers)).fold(_ => "THREW", _.toString),
      Try(TmdbFilmRecord.overview(answers)).fold(_ => "THREW", _.map(_.hashes).toString)) ++
      blocks(answers).map(_.as[TmdbFilmRecordWire.ReleaseDates]).map(b =>
        s"${TmdbReleaseDates.releaseCountries(b)}|${TmdbReleaseDates.releases(b)}|${Certificates.ofReleaseDates(b)}")

  /** Every one-value mutation of `js`: each value (object field or array element) removed, nulled, and swapped for a value
   *  of another JSON type. */
  def mutations(js: JsValue): Seq[JsValue] = js match {
    case JsObject(fields) => fields.toSeq.flatMap { case (k, v) =>
      (JsObject(fields.toSeq.filterNot(_._1 == k)) +: (swaps(v) ++ mutations(v)).map(m => JsObject(fields.toSeq.map { case (k2, v2) => k2 -> (if (k2 == k) m else v2) })))
    }
    case JsArray(items) => items.indices.flatMap { i =>
      JsArray(items.patch(i, Nil, 1)) +: (swaps(items(i)) ++ mutations(items(i))).map(m => JsArray(items.updated(i, m)))
    }
    case _ => Nil
  }

  private def swaps(v: JsValue): Seq[JsValue] = v match {
    case JsNull       => Seq(JsString("x"))
    case _: JsString  => Seq(JsNull, JsNumber(7))
    case _: JsNumber  => Seq(JsNull, JsString("7"))
    case _: JsBoolean => Seq(JsNull, JsString("true"))
    case _: JsArray   => Seq(JsNull, JsString("x"), Json.obj())
    case _: JsObject  => Seq(JsNull, JsString("x"), Json.arr())
  }

  /** The stored records of an export (`{"local": …, "english": …}` per line, as the store files them), old against new:
   *  the lines read, and the ones that differ. */
  def stored(path: Path): (Int, Seq[String]) = {
    val lines = Files.lines(path).iterator.asScala
    var read  = 0
    val diffs = Seq.newBuilder[String]
    lines.foreach { line =>
      val doc = Json.parse(line)
      val answers = Seq("local", "english").flatMap(k => (doc \ k).toOption)
      read += 1
      Seq(answers, answers.take(1), answers.drop(1)).foreach { a =>
        if (old(a) != current(a)) diffs += line.take(200)
      }
    }
    (read, diffs.result())
  }

  /** `identity/Test/runMain services.identity.measures.TmdbFilmRecordEquivalence <export.jsonl>...` */
  def main(args: Array[String]): Unit = {
    val results = args.toSeq.map(p => p -> stored(Paths.get(p)))
    results.foreach { case (p, (read, diffs)) => println(s"$p: $read records, ${diffs.size} differing"); diffs.take(5).foreach(println) }
    println(s"TOTAL ${results.map(_._2._1).sum} records, ${results.map(_._2._2.size).sum} differing")
  }
}

class TmdbFilmRecordEquivalenceSpec extends AnyFlatSpec with Matchers {
  import TmdbFilmRecordEquivalence.*

  private val fixtures: Seq[(String, JsValue)] =
    Files.list(Paths.get("test/resources/fixtures/tmdb")).iterator.asScala.toSeq.sortBy(_.toString)
      .map(p => p.getFileName.toString -> Json.parse(Files.readString(p)))

  private val partner = fixtures.collectFirst { case (name, js) if name == "movie_311_en.json" => js }.toSeq

  private def wrapped(js: JsValue): JsValue = Json.obj("text" -> Json.stringify(js))

  "The wire-DTO TMDB film record" should "read every recorded fixture as the old reader did, alone, wrapped and with a partner" in {
    val sets = fixtures.flatMap { case (_, js) => Seq(Seq(js), Seq(wrapped(js)), Seq(js) ++ partner, partner ++ Seq(js)) }
    sets.count(a => old(a) != current(a)) shouldBe 0
    info(s"${sets.size} answer sets")
  }

  it should "read every one-value mutation of every fixture as the old reader did" in {
    val mutated = fixtures.flatMap { case (name, js) =>
      val all = mutations(js)
      val step = math.max(1, all.size / 4000)   // a big fixture sampled evenly: every step-th mutation
      all.indices.by(step).map(i => name -> all(i))
    }
    val differing = mutated.filter { case (_, js) => old(Seq(js)) != current(Seq(js)) || old(Seq(js) ++ partner) != current(Seq(js) ++ partner) }
    differing.map(_._1).distinct shouldBe empty
    info(s"${mutated.size} mutations of ${fixtures.size} fixtures")
  }
}
