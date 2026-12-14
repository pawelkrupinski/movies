package services.enrichment

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.facebook.AppUsage
import services.identity.TitleRuleRecord
import services.movies.SingleCountryNormalizer
import services.titles.TitleNormalizer
import services.titles.rules.*
import tools.JsonText

import scala.jdk.CollectionConverters.*
import scala.util.Try

/** The old hand readers (frozen below) against the wire-DTO ones: the title-rule record a restore reads, and Facebook's
 *  usage header. Deleted with the frozen copies once the proof has run. */
class CoreJsonEquivalenceSpec extends AnyFlatSpec with Matchers {

  private object Frozen {
    def decode(js: JsObject): Option[TitleRule] = {
      def text(field: String) = (js \ field).asOpt[String]
      val codes = (js \ "countries").asOpt[Seq[String]]
      val known = codes.map(_.flatMap(code => Country.all.find(_.code == code)))
      for {
        id          <- text("id")
        scope       <- text("scope").flatMap(RuleScope.byName)
        pattern     <- text("pattern")
        replacement <- text("replacement")
        reach       <- flagged(js, "all", MatchReach.EveryMatch, MatchReach.FirstMatch)
        order       <- (js \ "rank").asOpt[Int]
        state       <- flagged(js, "enabled", RuleState.Enabled, RuleState.Disabled)
        writes      <- flagged(js, "properName", ReplacementWords.ProperName, ReplacementWords.LanguageWords)
        if codes.map(_.size) == known.map(_.size)
      } yield TitleRule(id = id, scope = scope, cinemaId = (js \ "cinema").asOpt[String].map(TitleRuleKey(_)), pattern = pattern,
        replacement = replacement, reach = reach, order = order, state = state, tag = text("tag"), countries = known.map(_.toSet),
        writes = writes)
    }
    private def flagged[A](js: JsObject, field: String, set: A, unset: A): Option[A] =
      (js \ field).asOpt[Boolean].map(flag => if (flag) set else unset)

    def rules(record: String): Option[Seq[TitleRule]] =
      JsonText.parsed(record).flatMap(_.asOpt[Seq[JsObject]]).flatMap(rows => Some(rows.flatMap(decode)).filter(_.size == rows.size))

    def intValue(v: JsValue): Option[Int] = v match {
      case JsString(s) => s.trim.toIntOption
      case JsNumber(n) => Some(n.toInt)
      case _           => None
    }
    def aggregateRating(node: JsValue): Option[Int] = (node \ "aggregateRating" \ "ratingValue").asOpt[JsValue].flatMap(intValue)

    def usage(header: String): Option[AppUsage] =
      JsonText.parsed(header).collect { case o: JsObject => o }.flatMap(_.values.flatMap(_.asOpt[Int]).maxOption).map(AppUsage(_))
  }

  private def current(record: String, like: TitleNormalizer): Either[String, Option[String]] =
    Try(TitleRuleRecord.normalizer(record, like).map(n => TitleRuleRecord.of(n.rules))).toEither.left.map(_.getClass.getName)
  private def frozen(record: String): Either[String, Option[String]] =
    Try(Frozen.rules(record).map(rules => TitleRuleRecord.of(TitleRuleSet(rules, placeholders = Map.empty)))).toEither.left.map(_.getClass.getName)

  private def mutations(js: JsValue): Seq[JsValue] = js match {
    case JsObject(fields) => fields.toSeq.flatMap { case (k, v) =>
      JsObject(fields.toSeq.filterNot(_._1 == k)) +: (swaps(v) ++ mutations(v)).map(m => JsObject(fields.toSeq.map { case (k2, v2) => k2 -> (if (k2 == k) m else v2) }))
    }
    case JsArray(items) => items.indices.flatMap(i => JsArray(items.patch(i, Nil, 1)) +: (swaps(items(i)) ++ mutations(items(i))).map(m => JsArray(items.updated(i, m))))
    case _ => Nil
  }
  private def swaps(v: JsValue): Seq[JsValue] = v match {
    case JsNull       => Seq(JsString("x"))
    case _: JsString  => Seq(JsNull, JsNumber(7), JsString("ZZ"))
    case _: JsNumber  => Seq(JsNull, JsString("7"), JsNumber(1.5))
    case _: JsBoolean => Seq(JsNull, JsString("true"))
    case _: JsArray   => Seq(JsNull, JsString("x"), Json.obj())
    case _: JsObject  => Seq(JsNull, JsString("x"), Json.arr())
  }

  private val like = SingleCountryNormalizer.titleNormalizer
  private val records: Seq[String] = Country.all.map(country => TitleRuleRecord.of(TitleRuleSet.forCountry(country)))

  "A stored title-rule record" should "restore as the old reader restored it, for every country's record" in {
    records.foreach(record => current(record, like) shouldBe frozen(record))
    records.flatMap(current(_, like).toOption.flatten) should have size records.size
  }

  it should "restore as the old reader did under one-value mutations of a record's rows" in {
    // every mutation of every row counted, an even sample of them checked (each a whole record: all of them would not fit
    // the heap), plus records broken whole
    var checked = 0
    var total   = 0
    records.foreach { record =>
      val rows = Json.parse(record).as[JsArray].value.toVector
      val perRow = rows.map(row => mutations(row).size)
      val all = perRow.sum
      total += all
      val step = math.max(1, all / 4000)
      val sampled = Iterator.range(0, all, step).map { k =>
        val (row, at) = Iterator.from(0).scanLeft((0, k)) { case ((r, left), _) => (r + 1, left - perRow(r)) }.dropWhile { case (r, left) => left >= perRow(r) }.next()
        Json.stringify(JsArray(rows.updated(row, mutations(rows(row))(at))))
      } ++ Iterator(Json.stringify(JsArray(rows.take(3) :+ JsString("x"))), "[]", "{}", "not json", "null")
      sampled.foreach { mutated =>
        checked += 1
        withClue(mutated.take(300)) { current(mutated, like) shouldBe frozen(mutated) }
      }
    }
    info(s"$checked mutated records checked of $total mutations, ${records.size} countries")
  }

  "Facebook's usage header" should "read as the old reader read it, under every one-value mutation" in {
    val header = Json.obj("call_count" -> 28, "total_time" -> 91, "total_cputime" -> 25)
    val headers = (header +: mutations(header)).map(Json.stringify) ++ Seq("", "{}", """["call_count"]""", "null", "7", "{\"call_count\":100}")
    headers.foreach(h => AppUsage.parse(h) shouldBe Frozen.usage(h))
    info(s"${headers.size} headers")
  }

  "A score published as a number or text" should "read as the old intValue read it, for every JSON shape" in {
    val values: Seq[JsValue] = Seq(JsNumber(94), JsNumber(94.7), JsNumber(-3), JsNumber(BigDecimal("1e12")), JsNumber(0), JsString("94"),
      JsString(" 94 "), JsString("9 4"), JsString("n/a"), JsString(""), JsString("94.5"), JsNull, JsBoolean(true), Json.arr(94), Json.obj("v" -> 94))
    values.foreach(v => v.validate(using tools.WireReads.numberOrText).asOpt shouldBe Frozen.intValue(v))
    values.foreach { v =>
      val node = Json.obj("aggregateRating" -> Json.obj("ratingValue" -> v))
      tools.JsonLdNodes.aggregateRating(node) shouldBe Frozen.aggregateRating(node)
    }
    Seq(Json.obj(), Json.obj("aggregateRating" -> JsNull), Json.obj("aggregateRating" -> Json.arr(Json.obj("ratingValue" -> 9))),
      Json.obj("aggregateRating" -> Json.obj()), JsString("x"), Json.arr()).foreach(n => tools.JsonLdNodes.aggregateRating(n) shouldBe Frozen.aggregateRating(n))
  }

  it should "read every JSON-LD node of every recorded page as the old reader did" in {
    val pages = java.nio.file.Files.walk(java.nio.file.Paths.get("test/resources/fixtures")).iterator.asScala
      .filter(p => java.nio.file.Files.isRegularFile(p) && p.toString.endsWith(".html")).toSeq
    val nodes = pages.flatMap(p => tools.JsonLdNodes.of(java.nio.file.Files.readString(p, java.nio.charset.StandardCharsets.ISO_8859_1)).all)
    nodes.count(n => tools.JsonLdNodes.aggregateRating(n) != Frozen.aggregateRating(n)) shouldBe 0
    info(s"${nodes.size} nodes of ${pages.size} pages, ${nodes.count(n => Frozen.aggregateRating(n).isDefined)} rated")
  }

  "RT's scorecard island" should "read as the old reader read it, its score mutated every way" in {
    val islands = java.nio.file.Files.list(java.nio.file.Paths.get("test/resources/fixtures/rottentomatoes")).iterator.asScala.toSeq
      .flatMap(p => services.enrichment.scraping.RottenTomatoesScorecard.blocks(java.nio.file.Files.readString(p)))
    val variants = islands ++ islands.flatMap(island => JsonText.parsed(island).toSeq.flatMap(mutations).map(Json.stringify)) ++
      Seq("""{"criticsScore":{"score":" 7 "}}""", """{"criticsScore":{"score":7.9}}""", "not json", "[]")
    variants.foreach { raw =>
      val old = JsonText.parsed(raw).flatMap(js => (js \ "criticsScore").asOpt[JsObject]).flatMap(c => (c \ "score").asOpt[JsValue]).flatMap(Frozen.intValue)
      services.enrichment.scraping.RottenTomatoesScorecard.scoreIn(raw) shouldBe old
    }
    info(s"${variants.size} islands")
  }
}
