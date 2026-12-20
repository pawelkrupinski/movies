package services.identity

import java.net.URLDecoder
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.text.Normalizer
import java.util.concurrent.{ConcurrentHashMap, ConcurrentLinkedQueue, Executors, TimeUnit}

import scala.jdk.CollectionConverters.*
import scala.util.Try

import models.{Cinema, ListingKey}
import play.api.libs.json.{JsArray, JsValue, Json}
import scripts.{IdentityDrift, IdentityDriftSlicesSpec, IdentitySlice}
import services.identity.measures.Listing
import services.identity.vocabulary.{ListedCast, ProseWords, VenueNames}
import services.movies.ScrapeListing
import tools.{ForwardingHttpFetch, HttpFetch, SliceHttp}

/**
 * METAMORPHIC ARRIVAL FUZZING (flip-analysis N3, an experiment): each real family of a committed slice is given an INVENTED
 * arriving sibling, built from one of its members by a template -- a decorated variant ("<original> - <title>", a namesake's
 * original title), a bare form (one segment of a decorated title), a credited year, a credited director (each the member's
 * own film's, or its top namesake's), a kept copy, a relay/programme banner -- and the family with it is walked over its
 * whole LATTICE, as [[PopulationMonotonicitySpec]] walks a real family (the model's take and the final one). A listing that
 * goes A -> B -> A only when the sibling is in the lattice is a FINDING, shrunk to its smallest witness (the fewest listings
 * in its last population). The retention relation rides beside it: a member replaced by its kept copy moves no other
 * listing's take.
 *
 * The sibling's own questions are answered from the slice's recording, then the country's other slices', and a TMDB search
 * no recording holds from the TMDB search results the country's slices hold (a title or original title equal to the query,
 * the year filtered), an IMDb suggestion as empty; anything else stays a miss (Unknown).
 *
 * `worker/Test/runMain services.identity.ArrivalFuzz [--out FILE] [--threads N] [--max-family N] [--country-root DIR] <slice dir>...`
 */
object ArrivalFuzz {

  final case class Sibling(template: String, from: ListingKey, listing: Listing) {
    def describe: String = {
      val l = listing
      s"$template<${l.rawTitle}${l.year.fold("")(y => s" [$y]")}${if (l.directors.isEmpty) "" else l.directors.mkString(" {", ", ", "}")}" +
        s"${l.originalTitle.fold("")(o => s" orig=$o")}${if (l.isKept) " kept" else ""}>"
    }
  }

  final case class Finding(slice: String, relation: String, sibling: String, from: String, listing: String, stage: String,
                           shape: String, witness: String, minimal: Int) {
    def line: String = Seq(slice, relation, sibling, from, listing, stage, shape, witness, minimal.toString).mkString("\t")
  }

  // ── the answers a sibling's questions read ───────────────────────────────────────────────

  private def norm(s: String): String =
    Normalizer.normalize(s, Normalizer.Form.NFD).replaceAll("\\p{M}", "").toLowerCase(java.util.Locale.ROOT).replaceAll("[^\\p{L}\\p{N}]", "")

  final case class Entry(id: Int, title: String, original: String, year: Option[Int], json: JsValue)

  /** The TMDB search results and credits a country's recordings hold. */
  final class SearchIndex(notes: Map[SliceHttp.Request, SliceHttp.Outcome]) {
    private def bodies(p: String => Boolean): Iterator[(String, String)] = notes.iterator.collect {
      case (r, SliceHttp.Outcome.Body(text)) if r.method == "GET" && p(r.url) => r.url -> text }
    val entries: Seq[Entry] = bodies(_.contains("/3/search/movie?")).flatMap { case (_, text) =>
      Try((Json.parse(text) \ "results").as[JsArray].value.toSeq).getOrElse(Nil).flatMap { r =>
        for { id <- (r \ "id").asOpt[Int]; t <- (r \ "title").asOpt[String] } yield
          Entry(id, t, (r \ "original_title").asOpt[String].getOrElse(t), (r \ "release_date").asOpt[String].flatMap(_.take(4).toIntOption), r)
      }
    }.toSeq.distinctBy(_.id).sortBy(_.id)
    private val byNorm: Map[String, Seq[Entry]] =
      entries.flatMap(e => Seq(norm(e.title) -> e, norm(e.original) -> e)).groupMap(_._1)(_._2).view.mapValues(_.distinctBy(_.id)).toMap
    def named(title: String): Seq[Entry] = byNorm.getOrElse(norm(title), Nil)
    def byId(id: Int): Option[Entry] = entries.find(_.id == id)
    val directors: Map[Int, Seq[String]] = bodies(u => u.contains("append_to_response=credits")).flatMap { case (url, text) =>
      "/3/movie/(\\d+)\\?".r.findFirstMatchIn(url).map(_.group(1).toInt).map(_ ->
        Try((Json.parse(text) \ "credits" \ "crew").as[JsArray].value.toSeq.filter(c => (c \ "job").asOpt[String].contains("Director"))
          .flatMap(c => (c \ "name").asOpt[String])).getOrElse(Nil))
    }.toMap

    private def param(url: String, name: String): Option[String] =
      url.split("[?&]").find(_.startsWith(s"$name=")).map(p => URLDecoder.decode(p.drop(name.length + 1), StandardCharsets.UTF_8))
    /** An answer to a request no recording holds, where one can be made. */
    def answer(url: String): Option[String] =
      if (url.contains("/3/search/movie?")) param(url, "query").map { q =>
        val year = param(url, "year").flatMap(_.toIntOption)
        val hits = named(q).filter(e => year.forall(y => e.year.contains(y)))
        Json.stringify(Json.obj("page" -> 1, "results" -> JsArray(hits.map(_.json)), "total_pages" -> 1, "total_results" -> hits.size))
      }
      else if (url.contains("media-imdb.com/suggestion/")) Some("""{"d":[]}""")
      else None
  }

  /** The slice's recording, the country's beside it, and [[SearchIndex.answer]] for what none holds. */
  final class FuzzFetch(notes: Map[SliceHttp.Request, SliceHttp.Outcome], index: SearchIndex) extends ForwardingHttpFetch {
    private val inner = new SliceHttp.Replaying(notes)
    val made: java.util.Set[String] = ConcurrentHashMap.newKeySet[String]()
    def gaps = inner.gaps
    protected def next(url: String): HttpFetch = inner
    protected def around[T](url: String)(call: HttpFetch => T): T = call(inner)
    private def or(url: String)(read: => String): String =
      try read catch { case e: SliceHttp.SliceLacks => index.answer(url).fold(throw e) { a => made.add(url); a } }
    override def get(url: String): String = or(url)(inner.get(url))
    override def get(url: String, headers: Map[String, String]): String = or(url)(inner.get(url, headers))
  }

  // ── the templates ────────────────────────────────────────────────────────────────────────

  private val Banners = Map("de" -> "Adventskino", "pl" -> "DKF", "uk" -> "NT Live", "us" -> "NT Live", "es" -> "Ciclo")

  def siblings(m: Listing, take: Option[Int], index: SearchIndex, venue: Cinema, normalizer: services.titles.TitleNormalizer,
               country: String): Seq[Sibling] = {
    val t         = m.title
    val namesakes = index.named(t)
    val own       = take.flatMap(id => index.byId(id))
    val other     = namesakes.find(e => !take.contains(e.id))
    def make(template: String, title: String, year: Option[Int] = None, directors: Seq[String] = Nil, original: Option[String] = None) = {
      val (search, proper) = Listing.searchTitlesOf(normalizer.factFree(title), normalizer)
      Sibling(template, m.key, m.copy(cinema = venue, key = ListingKey.Published(venue.displayName, title, year, directors.sorted),
        rawTitle = title, title = normalizer.factFree(title), cleanTitle = ScrapeListing.cleanTitle(venue, title, normalizer)._1,
        year = year, directors = directors.sorted, runtime = None, page = None, originalTitle = original, countries = Nil,
        catalogueIds = Nil, searchTitle = search, poster = None, names = VenueNames.None, words = ProseWords.None, pageFacts = false,
        properTitle = proper, certificate = None, listedCast = ListedCast.None, yearUpperBound = None, performanceYear = None, standing = Listing.Standing.Billed))
    }
    val segments = t.split(" - |: | – ").map(_.trim).filter(_.length >= 3).toSeq
    val decorated = Seq(other, own).flatten.filter(e => norm(e.original) != norm(t)).distinctBy(_.id)
      .map(e => make("decorated", s"${e.original} - $t", original = Some(e.original)))
    val bare      = if (segments.sizeIs >= 2) Seq(segments.last, segments.head).distinct.map(s => make("bare", s)) else Nil
    val years     = Seq(own, other).flatten.flatMap(_.year).distinct.map(y => make("year", t, year = Some(y)))
    val directors = Seq(own, other).flatten.flatMap(e => index.directors.get(e.id).filter(_.nonEmpty)).distinct.map(d => make("director", t, directors = d))
    val kept      = Seq(make("kept", t, m.year, m.directors, m.originalTitle)).map(s => s.copy(listing = s.listing.copy(runtime = m.runtime).asKept))
    val banner    = Banners.get(country).map(b => make("banner", s"$b: $t")).toSeq
    (decorated ++ bare ++ years ++ directors ++ kept ++ banner).distinctBy(_.listing.key)
  }

  // ── the lattice ──────────────────────────────────────────────────────────────────────────

  /** Every A -> B -> A witness (S1 < S2 < S3, each holding `own`) of the lattice of `n` listings, the smallest S3 first. */
  def smallestWitness(n: Int, own: Int, takes: Int => Option[String]): Option[Seq[(Int, String)]] = {
    val vals = PopulationMonotonicity.subsets(n).filter(m => (m & (1 << own)) != 0).flatMap(m => takes(m).map(m -> _))
    def within(a: Int, b: Int) = a != b && (a & ~b) == 0
    val all = for {
      (m1, a) <- vals; (m2, b) <- vals if b != a && within(m1, m2); (m3, c) <- vals if c == a && within(m2, m3)
    } yield Seq(m1 -> a, m2 -> b, m3 -> a)
    all.sortBy(w => (Integer.bitCount(w(2)._1), Integer.bitCount(w(1)._1), w.map(_._1).sum)).headOption
  }

  final class SliceFuzz(dir: Path, countryNotes: Map[SliceHttp.Request, SliceHttp.Outcome], venues: Seq[Cinema], maxFamily: Int, threads: Int,
                        drop: Set[String] = Set.empty) {
    private val read     = IdentitySlice.readSlice(dir)
    private def kept(ls: Seq[Listing]) = ls.filterNot(l => drop(s"${l.venue} | ${l.rawTitle}") || drop(l.venue))
    private val slice    = read.copy(core = kept(read.core), context = kept(read.context))
    private val notes    = countryNotes ++ slice.http
    private val index    = new SearchIndex(notes)
    private val fetch    = new FuzzFetch(notes, index)
    private def readsAt(clock: java.time.Clock) = new IdentitySlice.Reads(slice.country, fetch, fetch.gaps, clock, slice.filed, tools.ProdState.none)
    private val reads    = readsAt(java.time.Clock.fixed(slice.recordedAt, java.time.ZoneOffset.UTC))
    private val lookups  = IdentityDrift.memo(reads)
    private val all      = (slice.core ++ slice.context).sorted.distinctBy(_.key)
    private val inputs   = ResolveInputs.Unpinned
    private val name     = Try(PopulationMonotonicitySpec.relative(dir)).getOrElse(dir.toString)
    private val country  = slice.country.code
    private val venue    = venues.find(v => !all.exists(_.cinema == v)).getOrElse(sys.error(s"$name: no venue left for a sibling"))

    private type Takes = Map[ListingKey, Option[String]]
    private def label(l: Listing) = s"${l.venue} | ${l.rawTitle}"

    /** Both takes of `present` of `family` over `subsets`' corpus. */
    private def bothTakes(subsets: PopulationMonotonicity.Subsets, family: Seq[Listing], present: Seq[Listing]): (Takes, Takes) = {
      val model = subsets.resolve(family.map(_.key).toSet, present)
      val (r, pend) = PopulationMonotonicitySpec.settled(slice.recordedAt, readsAt, lookups, present, model)
      (present.flatMap(l => model.decisionOf.get(l.key).map(d => l.key -> PopulationMonotonicity.takeOf(d))).toMap,
        IdentityDrift.takesOf(r).map { case (k, t) => k -> Option.when(!pend(k))(t.film) })
    }
    private def lattice(subsets: PopulationMonotonicity.Subsets, members: Seq[Listing]): Map[Int, (Takes, Takes)] =
      PopulationMonotonicity.subsets(members.size).filter(_ != 0).map(mask =>
        mask -> bothTakes(subsets, members, members.indices.filter(i => (mask & (1 << i)) != 0).map(members))).toMap
    private def stages = Seq[(String, ((Takes, Takes)) => Takes)]("model" -> (_._1), "final" -> (_._2))

    private def arrival(family: Seq[Listing], s: Sibling): Seq[Finding] = {
      val members = family :+ s.listing
      val subsets = PopulationMonotonicity.Subsets.of(all :+ s.listing, lookups, reads.normalizer, inputs)
      val takes   = lattice(subsets, members)
      val x       = 1 << family.size
      def show(mask: Int) = members.indices.filter(i => (mask & (1 << i)) != 0).map(i => if (i == family.size) "+SIB" else members(i).venue).mkString("{", ", ", "}")
      for {
        (stage, pick) <- stages
        (member, own) <- members.zipWithIndex
        at             = (mask: Int) => takes.get(mask).flatMap(t => pick(t).get(member.key).flatten)
        if own == family.size || PopulationMonotonicity.latticeFlip(members.size, own, m => if ((m & x) != 0) None else at(m)).isEmpty
        witness       <- smallestWitness(members.size, own, at)
      } yield {
        val flip = PopulationMonotonicity.Flip(member.key, -1, witness.map { case (m, t) => Integer.bitCount(m) -> Some(t) })
        Finding(name, "arrival", s.describe, family.find(_.key == s.from).fold(s.from.venue)(label), if (own == family.size) "SIBLING" else label(member),
          stage, flip.shape, witness.map { case (m, t) => s"$t@${show(m)}" }.mkString(" -> "), Integer.bitCount(witness(2)._1))
      }
    }

    /** The retention relation: `m` replaced by its kept copy moves no other listing's take, in any population of `family` holding it. */
    private def retention(family: Seq[Listing], base: Map[Int, (Takes, Takes)], own: Int): Seq[Finding] = {
      val m       = family(own)
      val kept    = m.asKept
      val swapped = family.updated(own, kept)
      val subsets = PopulationMonotonicity.Subsets.of(all.map(l => if (l.key == m.key) kept else l), lookups, reads.normalizer, inputs)
      val masks   = PopulationMonotonicity.subsets(family.size).filter(mask => (mask & (1 << own)) != 0 && Integer.bitCount(mask) >= 2)
      val moved = for {
        mask <- masks
        after = bothTakes(subsets, swapped, swapped.indices.filter(i => (mask & (1 << i)) != 0).map(swapped))
        (stage, pick) <- stages
        other <- family.indices if other != own && (mask & (1 << other)) != 0
        before = pick(base(mask)).get(family(other).key).flatten
        now    = pick(after).get(family(other).key).flatten
        if before.isDefined && now.isDefined && before != now
      } yield (Integer.bitCount(mask), Finding(name, "retention", s"kept-swap<${m.rawTitle}>", label(m), label(family(other)), stage,
        s"${before.get}=>${now.get}", family.indices.filter(i => (mask & (1 << i)) != 0).map(family(_).venue).mkString("{", ", ", "}"), Integer.bitCount(mask)))
      moved.groupBy(f => (f._2.listing, f._2.stage)).values.map(_.minBy(_._1)._2).toSeq
    }

    def run(): (Seq[Finding], Int, Int) = {
      val (whole, walked) = PopulationMonotonicitySpec.coreFamilies(all, slice.core.map(_.key).toSet, lookups, reads.normalizer, inputs)
      val families = walked.map(_.sorted).filter(_.sizeIs <= maxFamily)
      val base     = PopulationMonotonicity.Subsets.of(all, lookups, reads.normalizer, inputs)
      def filmOf(l: Listing): Option[Int] = whole.decisionOf.get(l.key).flatMap(PopulationMonotonicity.takeOf).filter(_.startsWith("tmdb:")).flatMap(_.drop(5).toIntOption)
      val jobs: Seq[() => Seq[Finding]] = families.flatMap { family =>
        lazy val baseLattice = lattice(base, family)
        val sibs = family.flatMap(m => siblings(m, filmOf(m), index, venue, reads.normalizer, country)).distinctBy(_.listing.key)
          .filterNot(s => all.exists(_.key == s.listing.key))
        sibs.map(s => () => arrival(family, s)) ++ family.indices.map(own => () => retention(family, baseLattice, own))
      }
      val out  = new ConcurrentLinkedQueue[Finding]()
      val pool = Executors.newFixedThreadPool(threads)
      try {
        pool.invokeAll(jobs.map(j => (() => { j().foreach(out.add); () }): java.util.concurrent.Callable[Unit]).asJava).asScala.foreach(_.get())
      } finally { pool.shutdown(); pool.awaitTermination(1, TimeUnit.MINUTES) }
      (out.asScala.toSeq.sortBy(_.line), families.size, jobs.size)
    }
  }

  /** The slices `pool` holds, by country: every recorded answer of a country's slices, and the venues they bill at (a
   *  sibling's venue is one of them its own slice does not hold). */
  final class Corpus(pool: Seq[Path]) {
    private def countryOf(d: Path) = Try(IdentitySlice.readSlice(d).country.code).getOrElse("?")
    private lazy val byCountry = pool.distinct.groupBy(countryOf)
    private val notes  = new ConcurrentHashMap[String, Map[SliceHttp.Request, SliceHttp.Outcome]]()
    private val venues = new ConcurrentHashMap[String, Seq[Cinema]]()
    private def notesOf(cc: String) = notes.computeIfAbsent(cc, _ =>
      byCountry.getOrElse(cc, Nil).flatMap(d => Try(SliceHttp.read(d.resolve("http.jsonl.gz"))).getOrElse(Map.empty)).toMap)
    private def venuesOf(cc: String) = venues.computeIfAbsent(cc, _ =>
      byCountry.getOrElse(cc, Nil).flatMap(d => Try { val s = IdentitySlice.readSlice(d); s.core ++ s.context }.getOrElse(Nil))
        .map(_.cinema).distinct.sortBy(_.displayName))
    /** The slice in `dir` fuzzed, `drop` (a venue, or "<venue> | <raw title>") taken out of it first: its findings, how
     *  many families it walked and how many jobs (a sibling's lattice, a member's retention) they took. */
    def fuzz(dir: Path, drop: Set[String] = Set.empty, maxFamily: Int = 5, threads: Int = 4): (Seq[Finding], Int, Int) = {
      val cc = countryOf(dir)
      new SliceFuzz(dir, notesOf(cc), venuesOf(cc), maxFamily, threads, drop).run()
    }
  }

  /** Every committed slice under `root`. */
  def sliceDirs(root: Path): Seq[Path] =
    IdentityDriftSlicesSpec.sliceDirs(root.resolve("drift-slices")) ++ IdentityDriftSlicesSpec.sliceDirs(root.resolve("identity-slices"))

  def main(args: Array[String]): Unit = {
    def opt(n: String) = args.sliding(2).collectFirst { case Array(`n`, v) => v }
    val flags   = Set("--out", "--threads", "--max-family", "--country-root", "--drop")
    val dirs    = args.indices.filter(i => !flags(args(i)) && (i == 0 || !flags(args(i - 1)))).map(i => Path.of(args(i)))
    val threads = opt("--threads").flatMap(_.toIntOption).getOrElse(4)
    val maxFam  = opt("--max-family").flatMap(_.toIntOption).getOrElse(5)
    // "_" for a space: sbt's runMain splits its arguments on spaces
    val drop    = opt("--drop").toSet.flatMap((d: String) => d.replace("_", " ").split(",").toSet)
    val known   = sliceDirs(Path.of(opt("--country-root").getOrElse("test/resources/fixtures")))
    val corpus  = new Corpus(dirs ++ known)
    val os      = java.lang.management.ManagementFactory.getPlatformMXBean(classOf[com.sun.management.OperatingSystemMXBean])
    val lines   = new java.util.ArrayList[String]()
    def say(s: String): Unit = { println(s); lines.add(s); opt("--out").foreach(o => Files.write(Path.of(o), lines)) }
    (if (dirs.isEmpty) known else dirs).foreach { dir =>
      val cpu0 = os.getProcessCpuTime; val wall0 = System.nanoTime
      val result = Try(corpus.fuzz(dir, drop, maxFam, threads))
      val cpu  = (os.getProcessCpuTime - cpu0) / 1e9; val wall = (System.nanoTime - wall0) / 1e9
      result.fold(e => say(f"# $dir: FAILED $e cpu=$cpu%.0fs"), { case (found, families, jobs) =>
        say(f"# $dir: families=$families jobs=$jobs findings=${found.size} cpu=$cpu%.1fs wall=$wall%.1fs")
        found.foreach(f => say(f.line))
      })
    }
  }
}
