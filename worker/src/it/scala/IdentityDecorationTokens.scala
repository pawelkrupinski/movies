package integration

import play.api.libs.json.Json
import services.identity.{DecorationSegments, DecorationTokens}
import services.identity.measures.{Listing, MeasuredListing, MultiFilmBill}
import services.identity.vocabulary.TitleDecorations
import services.identity.measures.ListingShape
import models.ListingKey
import services.titles.TitleContainment
import tools.{CommandLine, ConvergenceStorage}

import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.util.Try

/**
 * Decoration stripping learned SUPERVISED ([[DecorationTokens]]) from the recorded full corpora: every listing the
 * model matches, its title aligned with its film's titles, labels each word decoration or the film's; a per-word
 * logistic regression is fitted on 80% of the venues and scored on the other 20% (a search title exactly the aligned
 * one); then the edge runs it strips off the UNMATCHED listings are written as proposals for the detector to measure
 * (`IdentityDecorationCandidates --proposals <out>/proposals.tsv`).
 *
 *   sbt "worker/IntegrationTest/runMain integration.IdentityDecorationTokens --out <dir>"   (the detector's environment)
 */
object IdentityDecorationTokens {

  val commandLine: CommandLine = CommandLine("IdentityDecorationTokens", "Learns decoration stripping supervised and writes the detector's proposals.",
    CommandLine.Value("out", "dir", "where the model and proposals.tsv are written (required)"))

  private type Key   = (String, ListingKey)
  private type Taken = Map[Key, DecorationCorpora.Taken]

  /** One training title: a matched listing's venue and raw title, a word each, aligned with its film's titles. */
  private final case class Example(cc: String, venue: String, raw: String, words: IndexedSeq[DecorationTokens.Word], aligned: DecorationTokens.Aligned)

  /** One training title cut into segments, each labelled decoration or not, with the listing it came from. */
  private final case class SegExample(e: Example, segs: IndexedSeq[DecorationSegments.Segment], labels: IndexedSeq[Boolean], key: Key)

  def main(args: Array[String]): Unit = {
    val out  = commandLine.parseOrExit(args).requiredPath("out")
    val storages = new tools.Collected[ConvergenceStorage]
    Files.createDirectories(out)
    try learn(new DecorationCorpora(settings.ProcessConfiguration.resolve(), storages), out)
    finally storages.foreach(s => Try(s.close()))
  }

  /** Reads the corpora and the model's takes, fits the token model and the segment models on the 80% of venues, scores them
   *  on the other 20%, and writes the proposals, the models and the report. */
  private def learn(corpora: DecorationCorpora, out: Path): Unit = {
    val base  = TitleDecorations.resolver
    val taken = corpora.resolveAll(base)
    val spread = wordSpread(corpora, taken)
    val (examples, counts) = trainingExamples(corpora, base, taken)
    val (test, train) = examples.partition(e => heldOut(e.venue))
    val rows  = train.flatMap(e => e.words.indices.map(i => DecorationTokens.features(e.words, i, spread) -> e.aligned.decoration(i)))
    val model = DecorationTokens.fit(rows)
    println(s"fitted on ${train.size} titles (${rows.size} words); weights: " + DecorationTokens.Names.zip(model.weights).map { case (n, w) => s"$n=$w" }.mkString(", "))

    val byCountry = heldOutByCountry(test, model, spread, base)
    // the unmatched listings: the edge runs a model strips, as proposals for the detector
    val unmatched = corpora.byKey.toSeq.filter { case (k, x) => taken(k).film.isEmpty && !double(base, x) }.sortBy(_._2.sortKey)
    val tokenProposals = proposals(base, unmatched)((_, x) => DecorationTokens.words(x.rawTitle).map(ws => model.inner(ws, spread)))

    // ── the SEGMENT model: delimiters, every signal group, and an ablation per group ──
    val segments = new SegmentLearning(corpora, base, taken, examples, unmatched)
    val segReport = segments.fitVariants(out, proposals(base, unmatched))
    val tokenAcc = segments.testFeatures.count { case (x, _) => model.inner(x.e.words, spread) == x.e.aligned.inner }
    val learnedAcc = segments.testFeatures.count { case (x, _) => learnedExact(base, x.e) }
    val noStrip = segments.testFeatures.count { case (x, _) => x.e.aligned.clean }
    LineFile.write(out.resolve("proposals.tsv"), "side\tdecoration\tfilms\tvenues\ttitles", tokenProposals.map(_.productIterator.mkString("\t")))
    val report = Seq(s"examples per country: ${counts.toSeq.sorted.map { case ((cc, k), n) => s"$cc $k $n" }.mkString(", ")}",
      s"train ${train.size} titles, held-out ${test.size} titles (venue split 1 in 5)") ++ byCountry ++
      Seq(s"token model: ${tokenProposals.size} proposal runs → ${out.resolve("proposals.tsv")}",
        s"segment examples: train ${segments.trainSize}, held-out ${segments.testSize} (titles whose film title starts or ends inside a segment, and double bills, left out)",
        s"on the segment held-out set: token model $tokenAcc, learned decorations $learnedAcc, no strip $noStrip of ${segments.testFeatures.size}") ++
      segReport.map(_._2) ++ Seq("segment model (all) top weights by group:") ++ segments.topWeights(segReport.head._3)
    report.foreach(println)
    Files.writeString(out.resolve("report.txt"), report.mkString("", "\n", "\n"))
    Files.writeString(out.resolve("model.json"), Json.prettyPrint(Json.obj("names" -> DecorationTokens.Names, "weights" -> model.weights)) + "\n")
  }

  private def heldOut(venue: String) = Math.floorMod(scala.util.hashing.MurmurHash3.stringHash(venue), 5) == 0

  private def double(base: TitleDecorations, x: Listing) =
    ListingShape.billsSeveral(x) || MultiFilmBill.billsTwoWorks(MeasuredListing(x.title, Some(x.rawTitle), decorations = base))

  /** How widely the corpus uses each word: the venues and films billing it and the record titles holding it, memoised per word. */
  private def wordSpread(corpora: DecorationCorpora, taken: Taken): String => DecorationTokens.Spread = {
    val venuesOf = mutable.HashMap.empty[String, mutable.Set[String]]
    val filmsOf  = mutable.HashMap.empty[String, mutable.Set[(String, Int)]]
    corpora.byKey.foreach { case (k @ (cc, _), x) =>
      (TitleContainment.tokens(x.title) ++ TitleContainment.tokens(x.rawTitle)).distinct.foreach { t =>
        venuesOf.getOrElseUpdate(t, mutable.Set.empty) += x.venue
        filmsOf.getOrElseUpdate(t, mutable.Set.empty) += (cc -> taken(k).cluster)
      }
    }
    val inRecords = mutable.HashMap.empty[String, Int]
    corpora.records.distinct.foreach(r => TitleContainment.tokens(r).distinct.foreach(t => inRecords(t) = inRecords.getOrElse(t, 0) + 1))
    val spreads = mutable.HashMap.empty[String, DecorationTokens.Spread]
    t => spreads.getOrElseUpdate(t,
      DecorationTokens.Spread(venuesOf.get(t).fold(0)(_.size), filmsOf.get(t).fold(0)(_.size), inRecords.getOrElse(t, 0)))
  }

  /** The training titles: each matched listing's (venue, raw title) once, aligned with its film's titles; and how many
   *  titles each country gave, left out as a double bill, unaligned or ambiguous, clean or decorated. */
  private def trainingExamples(corpora: DecorationCorpora, base: TitleDecorations, taken: Taken): (Seq[Example], mutable.Map[(String, String), Int]) = {
    val counts = mutable.Map.empty[(String, String), Int].withDefaultValue(0)
    val examples = corpora.byKey.toSeq.filter { case (k, _) => taken(k).film.startsWith("tmdb:") }
      .map { case (k @ (cc, _), x) => (cc, x.venue, x.rawTitle) -> (k, x) }.toMap.toSeq.sortBy(_._1).flatMap { case ((cc, venue, raw), (k, x)) =>
        val example = if double(base, x) then { counts((cc, "double")) += 1; None }
        else DecorationTokens.words(raw).zip(DecorationTokens.align(raw, taken(k).titles)).map { case (ws, a) => Example(cc, venue, raw, ws, a) }
        if example.isEmpty && !double(base, x) then counts((cc, "unaligned or ambiguous")) += 1
        example.foreach(e => counts((cc, if e.aligned.clean then "clean" else "decorated")) += 1)
        example
      }
    (examples, counts)
  }

  /** Is the learned decorations' search title exactly the aligned one. */
  private def learnedExact(base: TitleDecorations, e: Example): Boolean =
    (Seq(e.raw) ++ base.strip(e.raw)).map(TitleContainment.tokens).exists(_ == e.aligned.inner)

  /** Held-out venues, a line a country: is the search title exactly the aligned one — the model's, stripping nothing, the learned decorations'. */
  private def heldOutByCountry(test: Seq[Example], model: DecorationTokens.Model, spread: String => DecorationTokens.Spread, base: TitleDecorations): Seq[String] = {
    def exact(e: Example, inner: Seq[String]) = inner == e.aligned.inner
    test.groupBy(_.cc).toSeq.sortBy(_._1).map { case (cc, es) =>
      val dec = es.filterNot(_.aligned.clean)
      def rate(xs: Seq[Example], f: Example => Boolean) = if xs.isEmpty then "-" else f"${xs.count(f)}/${xs.size}"
      s"$cc: model ${rate(es, e => exact(e, model.inner(e.words, spread)))} (decorated ${rate(dec, e => exact(e, model.inner(e.words, spread)))}), " +
        s"no strip ${rate(es, e => exact(e, e.words.map(_.token)))}, learned decorations ${rate(es, learnedExact(base, _))} (decorated ${rate(dec, learnedExact(base, _))})"
    }
  }

  /** The edge runs a model strips off the unmatched listings, as proposals for the detector: (side, run, films, venues, listings), most films first. */
  private def proposals(base: TitleDecorations, unmatched: Seq[(Key, Listing)])(innerOf: (Key, Listing) => Option[Seq[String]]) = {
    val known = (r: (String, Seq[String])) => (if r._1 == "prefix" then base.prefixes else base.suffixes)(r._2)
    unmatched.flatMap { case (k, x) =>
      innerOf(k, x).toSeq.flatMap { inner =>
        val tokens = TitleContainment.tokens(x.rawTitle)
        val start  = tokens.indexOfSlice(inner)
        if start < 0 then Nil
        else Seq("prefix" -> tokens.take(start), "suffix" -> tokens.drop(start + inner.size)).filter(_._2.nonEmpty).filterNot(known).map(run => run -> (x.venue, inner))
      }
    }.groupMap(_._1)(_._2).toSeq.map { case ((side, run), seen) => (side, run.mkString(" "), seen.map(_._2).distinct.size, seen.map(_._1).distinct.size, seen.size) }
      .sortBy(r => (-r._3, r._1, r._2))
  }

  /** The segment model: every listing's title cut into segments, what the corpus says of each segment, the labelled examples
   *  of the matched titles split by venue, and a fitted model per signal group left out. */
  private final class SegmentLearning(corpora: DecorationCorpora, base: TitleDecorations, taken: Taken, examples: Seq[Example], unmatched: Seq[(Key, Listing)]) {
    import corpora.{byKey, records}

    private val segKeys = byKey.toSeq.map { case (k, x) => (k, x, DecorationSegments.segments(x.rawTitle)) }
    private val segVenues = mutable.HashMap.empty[String, mutable.Set[String]]
    private val segFilms  = mutable.HashMap.empty[String, mutable.Set[(String, Int)]]
    private val segChains = mutable.HashMap.empty[String, mutable.Set[String]]
    segKeys.foreach { case (k @ (cc, _), x, segs) => segs.toSeq.flatten.map(_.key).distinct.foreach { key =>
      segVenues.getOrElseUpdate(key, mutable.Set.empty) += x.venue
      segFilms.getOrElseUpdate(key, mutable.Set.empty) += (cc -> taken(k).cluster)
      segChains.getOrElseUpdate(key, mutable.Set.empty) += x.venue.takeWhile(_ != ' ')
    } }
    private val recordKeys  = records.iterator.map(r => TitleContainment.tokens(r).mkString(" ")).toSet
    private val recordWords = records.iterator.flatMap(TitleContainment.tokens).toSet
    private val plainKeys   = byKey.values.flatMap(x => Seq(x.title, x.rawTitle)).map(t => TitleContainment.tokens(t).mkString(" ")).toSet
    private val knownKeys   = (base.prefixes ++ base.suffixes).map(_.mkString(" "))
    private val clusterTitles = byKey.toSeq.groupMap { case (k @ (cc, _), _) => (cc, taken(k).cluster) } { case (k, x) => k -> TitleContainment.tokens(x.rawTitle).mkString(" ") }
    // the venue prior: per venue and place, how often the matched titles' segment there was decoration (leave-one-out)
    private val keyOf = byKey.toSeq.map { case (k @ (cc, _), x) => (cc, x.venue, x.rawTitle) -> k }.toMap
    private val segExamples = examples.flatMap(e => DecorationSegments.segments(e.raw).filterNot(DecorationSegments.billsSeveral)
      .flatMap(segs => DecorationSegments.labels(segs, e.aligned).map(l => SegExample(e, segs, l, keyOf((e.cc, e.venue, e.raw))))))
    private val (segTestExamples, segTrainExamples) = segExamples.partition(x => heldOut(x.e.venue))
    private val priorCounts = mutable.HashMap.empty[(String, String), (Int, Int)].withDefaultValue((0, 0))
    segTrainExamples.foreach(x => x.segs.indices.foreach { i =>
      val p = (x.e.venue, DecorationSegments.place(x.segs, i)); val (d, n) = priorCounts(p)
      priorCounts(p) = (d + (if x.labels(i) then 1 else 0), n + 1)
    })
    private val searchOf: (String, String) => Option[Seq[Seq[String]]] = (cc, text) => corpora.answers.get(cc).flatMap(_.search(text))
      .map(_.map(h => TitleContainment.tokens(h.title)))
    private val trainRows = segTrainExamples.flatMap(x => segFeatures(x.key, byKey(x.key), x.segs, Some(x.labels)).zip(x.labels))
    val testFeatures = segTestExamples.map(x => x -> segFeatures(x.key, byKey(x.key), x.segs, None))
    private val unmatchedSegs = unmatched.flatMap { case (k, x) => DecorationSegments.segments(x.rawTitle).filterNot(DecorationSegments.billsSeveral)
      .map(segs => k -> segFeatures(k, x, segs, None).zip(segs)) }.toMap

    val trainSize = segTrainExamples.size
    val testSize  = segTestExamples.size

    /** What the corpus says of one listing's segments — how widely each is billed, a record's title, a sibling's, the venue's prior. */
    private def contextOf(k: Key, x: Listing, own: Option[(String, Boolean)] = None): DecorationSegments.Context =
      new DecorationSegments.Context {
        private val siblings = clusterTitles.getOrElse((k._1, taken(k).cluster), Nil).filterNot(_._1 == k).map(_._2).toSet
        def venues(segment: String) = segVenues.get(segment).fold(0)(_.size)
        def films(segment: String) = segFilms.get(segment).fold(0)(_.size)
        def chainVenues(segment: String) = segChains.get(segment).fold(0)(_.size)
        def knownDecoration(segment: String) = knownKeys(segment)
        def recordTitle(segment: String) = recordKeys(segment)
        def billedPlain(segment: String) = plainKeys(segment)
        def sibling(segment: String) = siblings(segment)
        def recordWordShare(tokens: Seq[String]) = tokens.count(recordWords).toDouble / math.max(1, tokens.size)
        def venuePrior(place: String) = {
          val (d, n) = priorCounts((x.venue, place))
          val (dd, nn) = own.filter(_._1 == place).fold((d, n)) { case (_, dec) => (d - (if dec then 1 else 0), n - 1) }
          (dd + 1.0) / (nn + 2.0)
        }
        val directorWords = x.directors.flatMap(TitleContainment.tokens).filter(_.length >= 3).toSet
        val listingYear = x.year
        val originalTitle = x.originalTitle
        def search(segment: String) = None   // replaced below: the recorded answers are per country
      }

    private def segFeatures(k: Key, x: Listing, segs: IndexedSeq[DecorationSegments.Segment], labels: Option[IndexedSeq[Boolean]]) = {
      segs.indices.map { i =>
        val own = labels.map(l => DecorationSegments.place(segs, i) -> l(i))
        val ctx = contextOf(k, x, own)
        val withSearch = new DecorationSegments.Context {
          export ctx.{venues, films, chainVenues, knownDecoration, recordTitle, billedPlain, sibling, recordWordShare, venuePrior, directorWords,
            listingYear, originalTitle}
          def search(segment: String) = searchOf(k._1, segs(i).text)
        }
        DecorationSegments.features(segs, i, withSearch)
      }
    }

    /** A model fitted per signal group left out (and one with none), each scored on the held-out venues and its proposals written. */
    def fitVariants(out: Path, proposalsOf: ((Key, Listing) => Option[Seq[String]]) => Seq[(String, String, Int, Int, Int)]) = {
      val variants = ("all" -> Set.empty[String]) +: DecorationSegments.Groups.map(g => s"-$g" -> Set(g))
      variants.map { case (name, without) =>
        val m = DecorationSegments.fit(trainRows, without)
        val acc = testFeatures.count { case (x, fs) => m.inner(x.segs, fs) == x.e.aligned.inner }
        val accDec = testFeatures.filterNot(_._1.e.aligned.clean)
        val dec = accDec.count { case (x, fs) => m.inner(x.segs, fs) == x.e.aligned.inner }
        val props = proposalsOf((k, _) => unmatchedSegs.get(k).map(pairs => m.inner(pairs.map(_._2).toIndexedSeq, i => pairs(i)._1)))
        LineFile.write(out.resolve(s"proposals-segments$name.tsv"), "side\tdecoration\tfilms\tvenues\ttitles", props.map(_.productIterator.mkString("\t")))
        if name == "all" then Files.writeString(out.resolve("segment-model.json"), Json.prettyPrint(Json.obj("names" -> m.names, "weights" -> m.weights)) + "\n")
        (name, s"segments $name: held-out exact $acc/${testFeatures.size} (decorated $dec/${accDec.size}); ${props.size} proposal runs", m)
      }
    }

    /** The six heaviest weights of each signal group of the segment model fitted with every group. */
    def topWeights(weights: DecorationSegments.Model): Seq[String] = DecorationSegments.Groups.map { g =>
      val names = DecorationSegments.features(IndexedSeq(DecorationSegments.Segment("x", Seq("x"), "edge", "edge")), 0, contextOf(byKey.keys.head, byKey.values.head))
        .filter(_.group == g).map(_.name).toSet
      s"  $g: " + weights.names.zip(weights.weights).filter(nw => names(nw._1)).sortBy(nw => -math.abs(nw._2)).take(6).map { case (n, w) => f"$n=$w%.2f" }.mkString(", ")
    }
  }
}
