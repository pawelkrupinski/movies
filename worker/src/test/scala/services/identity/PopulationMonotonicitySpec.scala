package services.identity

import java.util.concurrent.atomic.AtomicReference
import tools.SpecPool
import scripts.{IdentityDrift, IdentityDriftSlicesSpec}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import models.ListingKey
import scala.util.hashing.MurmurHash3
import scala.jdk.CollectionConverters.*
import scala.util.Try
import services.identity.vocabulary.{RuleId, RuleKind}
import services.identity.measures.{Listing, Resolution}

/**
 * THE POPULATION PROPERTY over REAL families (docs/investigations/2026-11-01-flip-unification.md, stage 1): every
 * committed slice -- the drift slices (`test/resources/fixtures/drift-slices/`, each a listing that once diverged or
 * flipped) and the identity slices (`identity-slices/`, each a pinned case) -- is a recording's family with its corpus
 * context and every answer it reads. Its families' subsets are resolved whole against the slice's context with the
 * absent listings taken out, every answer filed, in the MODEL's take and in the FINAL one (the agreement stage settled
 * over it: what is served) -- a family of at most 7 listings over EVERY subset (every arrival order at once), a larger one
 * along seeded arrival chains ([[walk]]). No listing's decided take may go back to a value it left (A -> B -> A) as
 * listings only ARRIVE: Addams, Keswick, Prima Facie and Torrington flipped so, with nothing departing.
 *
 * Today's A -> B -> A shapes are KNOWN (the `population` rows of `identity-flip-backlog.tsv`), as the flips baseline was on 10-29: a known
 * row passes, a new flip fails, and a known row whose listing no longer flips fails too until its row is removed -- the
 * list only shrinks. Stage 5 of the design (a contested family gives a bare listing no film) is what empties it. A flip
 * the owner struck as an input artefact (`identity-flips-struck.tsv`, [[scripts.IdentityDrift.Struck]]) passes in any
 * slice, which stays as its witness, and is no known row to cure.
 *
 * THE RULE CONTRACT ([[RuleContract]], structural step 4) is held over the same walk, at no resolve of its own: every rule
 * that decides a take declares its kind, a population-independent rule decides a listing one way, the populations kind
 * (i) and (ii) rules decide hold no A -> B -> A (only a non-monotone rule goes back), and no kind (iii) rule decides a
 * namesake-ambiguous listing ([[Walked.breaches]]; not judged against the base: a breach is the change's).
 *
 * THE LANDING CHECK JUDGES IT AGAINST THE CHANGE'S BASE (convergence-reds root cause 2, fix C): with ScalaTest's
 * config map entry [[CandidatesKey]] (the pre-push hook's identity check sets it), a slice whose flips differ from the
 * known rows does not fail here: its rows are written to that directory ([[Candidate]]) and
 * scripts/ci/population-walk-diff walks the same slice with the base's code. Only a flip the base does not have (the
 * listing, the slice and the arrival chain named), or a known row the change cures, refuses the push; what main flips
 * too is main's, said and passed. Without the entry (Main's rows, a laptop run) the known rows judge as above.
 */
abstract class PopulationMonotonicitySpec(part: Int) extends SlicePartSpec(part) {
  import PopulationMonotonicitySpec.*

  // the landing check's candidates directory ([[CandidatesKey]]), read off each test's config map
  private val candidates = new AtomicReference[Option[Path]](None)
  // and the walk's row cache ([[CacheKey]])
  private val cache = new AtomicReference[Option[Path]](None)
  override def withFixture(test: NoArgTest): org.scalatest.Outcome = {
    candidates.set(test.configMap.getOptional[String](CandidatesKey).map(Path.of(_)))
    cache.set(test.configMap.getOptional[String](CacheKey).filter(_.nonEmpty).map(Path.of(_)))
    super.withFixture(test)
  }
  private val known  = Known.read(KnownFile)
  // the struck flips (identity-flips-struck.tsv): an input artefact the owner struck from the backlog, its slices kept
  // as the witness -- their rows of a struck listing pass, neither new nor a known row to cure
  private val struck = IdentityDrift.struck(StruckFile)

  // the two flipping slices the walk on several threads compares (of every part's slices), and this part's of them
  private val flipping = known.map(_.slice).distinct.flatMap(name => sliceDirs.find(dir => relative(dir) == name)).take(2)
  private[identity] val flippingHere = flipping.filter(slices.contains)

  /** Every slice's flips, the slices side by side: each walks its own answers and shares nothing with another. The
   *  slices in the change's countries only (a test of another country cancels before it reads its slice's result), and
   *  the flipping ones the walk on several threads compares. */
  private lazy val found: Map[Path, Try[Walked]] = {
    val inScope = SliceParts.inScope(slices, countriesInScope).toSet
    val dirs    = slices.filter(dir => inScope(dir) || flippingHere.contains(dir))
    val walking = cache.get.fold((dir: Path) => walked(dir))(at => (dir: Path) => Cached.walk(at, dir))
    sideBySide(dirs)(dir => Try(walking(dir)))
  }

  if SliceParts.holdsWholeChecks(part) then {
    // A known row may name a slice another change brings (the #629 Keswick slices land beside this list): it is held once
    // its slice is committed, and said meanwhile, never failed.
    "The known population flips" should "name committed slices, or be said to wait for theirs" in {
      val names = sliceDirs.map(relative).toSet
      known.map(_.slice).filterNot(names).distinct.foreach(slice => info(s"known row(s) for a slice not committed yet: $slice"))
      known.map(_.slice).filter(names) should not be empty
    }

    "The population walk on several threads" should "have flipping slices to compare" in {
      flipping should not be empty
    }
  }

  // The corpus report walks families on every core (IdentityResolveDump): side by side, the same findings as one by one.
  if flippingHere.nonEmpty then
    "The population walk on several threads" should s"find what one thread finds, family for family (part $part)" in {
      flippingHere.foreach(dir => withClue(s"${relative(dir)}: ")(walk(dir, threads = 3) shouldBe found(dir).get.rows))
    }

  slices.foreach { dir =>
    "A real family" should s"take no listing back to a value it left as its listings arrive: ${relative(dir)}" in {
      val (witnessed, rows) = found(dir).get.rows.partition(row => struck.exists(_.covers(countryOf(dir), row.venue, row.rawTitle)))
      if witnessed.nonEmpty then info(s"${witnessed.size} row(s) of struck listings, the slice their witness (identity-flips-struck.tsv)")
      val name  = relative(dir)
      val fresh = rows.filterNot(row => known.exists(_.covers(name, row)))
      val fixed = known.filter(k => k.slice == name && !rows.exists(k.covers(name, _)))
      candidates.get.filter(_ => fresh.nonEmpty || fixed.nonEmpty).foreach { dir =>
        val file = Candidate.write(dir, name, rows, known.filter(_.slice == name))
        info(s"${fresh.size} new and ${fixed.size} cured row(s) against the known list: judged against the change's base (${file.getFileName})")
      }
      if candidates.get.isEmpty then {
        withClue("new A -> B -> A takes along an arrival chain (add a population row to identity-flip-backlog.tsv only with the owner's OK): ")(
          fresh.map(_.line) shouldBe empty)
        withClue("known rows whose listing no longer flips -- remove them from identity-flip-backlog.tsv: ")(
          fixed.map(k => s"${k.venue} | ${k.rawTitle} (${k.note})") shouldBe empty)
      }
    }

    // THE RULE CONTRACT ([[RuleContract]]) over the same walk: no rule decides a take undeclared, a population-independent
    // rule decides a listing one way, only a non-monotone rule goes back, and none decides a namesake-ambiguous listing
    "A real family's rules" should s"keep the kinds they declare as its listings arrive: ${relative(dir)}" in {
      withClue("rule contract breaches (declare the rule's kind in RuleContract, or fix the rule): ")(found(dir).get.breaches shouldBe empty)
    }
  }
}

/** The parts of [[PopulationMonotonicitySpec]] ([[SliceParts]]): each its own class, so the identity shards spread them. */
class PopulationMonotonicityPart1Spec extends PopulationMonotonicitySpec(1)
class PopulationMonotonicityPart2Spec extends PopulationMonotonicitySpec(2)
class PopulationMonotonicityPart3Spec extends PopulationMonotonicitySpec(3)
class PopulationMonotonicityPart4Spec extends PopulationMonotonicitySpec(4)

object PopulationMonotonicitySpec {

  private val Fixtures = Path.of("test", "resources", "fixtures")
  val KnownFile: Path  = Fixtures.resolve("identity-flip-backlog.tsv")
  val StruckFile: Path = Fixtures.resolve("identity-flips-struck.tsv")

  /** How many arrival chains each slice's families walk, and at most how many steps each. */
  val Chains = 8
  val Steps  = 8

  /** Every committed slice: the drift slices and the identity slices. */
  def sliceDirs: Seq[Path] =
    IdentityDriftSlicesSpec.sliceDirs(Fixtures.resolve("drift-slices")) ++ IdentityDriftSlicesSpec.sliceDirs(Fixtures.resolve("identity-slices"))

  def relative(dir: Path): String = Fixtures.relativize(dir).toString

  /** A slice's country: its drift-slices/<cc>/ folder, or its identity slice's `<cc>-` prefix. */
  def countryOf(dir: Path): String = {
    val parts = dir.iterator().asScala.map(_.toString).toSeq
    val at    = parts.indexOf("drift-slices")
    if at >= 0 && at + 1 < parts.size then parts(at + 1) else parts.last.takeWhile(_ != '-')
  }

  /** The config map entry naming the landing check's candidates directory (the class comment). */
  val CandidatesKey = "identity.population.candidates"

  /** The config map entry naming the walk's row cache: `<cache root>/<the walk's digest>` (the pre-push hook's identity
   *  check, from sbt's `identityWalkDigest`: every path the walk's code and data are, the slices and the known list
   *  apart). The class comment of [[Cached]]. */
  val CacheKey = "identity.population.cache"

  /**
   * THE WALK'S ROWS KEPT (the landing check): [[walk]] of a slice is a function of the walk's code and data -- what the
   * cache directory's digest names, `identityWalkDigest` -- and of the slice's own files. Under that directory a slice's
   * rows are kept by its name and the SHA-256 of its files (every file's relative path and bytes) and of the JVM's version
   * and locale; a slice kept is read back, not walked again: the same code over the same data walks to the same rows. A
   * walk that fails is not kept. Judging the rows (the known list, the candidates against the base) is the spec's, every
   * run.
   */
  object Cached {
    def key(dir: Path): String = {
      val digest = java.security.MessageDigest.getInstance("SHA-256")
      def add(s: String): Unit = { val b = s.getBytes(StandardCharsets.UTF_8); digest.update(BigInt(b.length).toByteArray); digest.update(b) }
      add(s"jvm=${Runtime.version} locale=${java.util.Locale.getDefault} charset=${java.nio.charset.Charset.defaultCharset}")
      val files = Files.walk(dir).iterator().asScala.filter(Files.isRegularFile(_)).toSeq.sortBy(f => dir.relativize(f).toString)
      files.foreach { f => add(dir.relativize(f).toString); digest.update(Files.readAllBytes(f)) ; add("") }
      digest.digest().map("%02x".format(_)).mkString
    }

    def fileOf(at: Path, dir: Path): Path =
      at.resolve(s"${Try(relative(dir)).getOrElse(dir.getFileName.toString).replace("/", "__")}-${key(dir)}.tsv")

    private def escape(s: String)   = s.replace("\\", "\\\\").replace("\t", "\\t").replace("\n", "\\n").replace("\r", "\\r")
    private def unescape(s: String) = {
      val out = new StringBuilder; var i = 0
      while i < s.length do {
        if s.charAt(i) == '\\' && i + 1 < s.length then {
          out.append(s.charAt(i + 1) match { case 't' => '\t'; case 'n' => '\n'; case 'r' => '\r'; case c => c }); i += 2
        } else { out.append(s.charAt(i)); i += 1 }
      }
      out.toString
    }
    // version 2: a walk's rows, then its rule-contract breaches (`breach <line>`)
    private val Header = "population-walk-rows 2"
    def encode(walk: Walked): Seq[String] = Header +: (walk.rows.map(r =>
      Seq(r.venue, r.rawTitle, r.shape, r.path, r.stage, r.where).map(escape).mkString("\t")) ++ walk.breaches.map(b => s"breach\t${escape(b)}"))
    def decode(lines: Seq[String]): Option[Walked] =
      if lines.headOption.contains(Header) then {
        val fields             = lines.tail.map(_.split("\t", -1).toSeq.map(unescape))
        val (breaches, rows)   = fields.partition(f => f.size == 2 && f.head == "breach")
        Option.when(rows.forall(_.size == 6))(Walked(rows.map { case Seq(v, t, sh, p, st, w) => Row(v, t, sh, p, st, w) }, breaches.map(_(1))))
      } else None

    /** The walk of the slice in `dir` (its rows and contract breaches), read back from `at` when kept there, else walked
     *  ([[walked]]) and kept. */
    def walk(at: Path, dir: Path, walking: Path => Walked = PopulationMonotonicitySpec.walked(_)): Walked = {
      val file = fileOf(at, dir)
      val kept = Try(Files.readAllLines(file, StandardCharsets.UTF_8).asScala.toSeq).toOption.flatMap(decode)
      kept.getOrElse {
        val found = walking(dir)
        Try {
          Files.createDirectories(at)
          val part = at.resolve(s"${file.getFileName}.${ProcessHandle.current.pid}.${Thread.currentThread.threadId}.part")
          Files.write(part, encode(found).asJava, StandardCharsets.UTF_8)
          Files.move(part, file, java.nio.file.StandardCopyOption.REPLACE_EXISTING, java.nio.file.StandardCopyOption.ATOMIC_MOVE)
        }
        found
      }
    }
  }

  /** A slice the landing check judges against its base: `<dir>/<slice, '/' as '__'>.tsv`, tab-separated -- `slice <name>`,
   *  then a `head <venue> <raw title> <line>` row per flip the change's walk found and a `known <venue> <raw title> <note>`
   *  row per known row of the slice. scripts/ci/population_walk_diff.py reads it. */
  object Candidate {
    def write(dir: Path, slice: String, rows: Seq[Row], known: Seq[Known]): Path = {
      def clean(s: String) = s.replace('\t', ' ').replace('\n', ' ')
      val lines = s"slice\t$slice" +: (rows.map(r => s"head\t${clean(r.venue)}\t${clean(r.rawTitle)}\t${clean(r.line)}") ++
        known.map(k => s"known\t${clean(k.venue)}\t${clean(k.rawTitle)}\t${clean(k.note)}"))
      Files.createDirectories(dir)
      val file = dir.resolve(slice.replace("/", "__") + ".tsv")
      Files.write(file, lines.asJava, StandardCharsets.UTF_8)
    }
  }

  /** One flip found: the listing, its shape, the take it flips in (`model`, or `final`: the model then the agreement
   *  stage settled -- what is served), its path, and where the walk found it (`chain <k>`, or `lattice 2^<n>`). */
  final case class Row(venue: String, rawTitle: String, shape: String, path: String, stage: String, where: String) {
    def line: String = s"$venue | $rawTitle: $path [$stage, $where, $shape]"
  }

  /** A known A -> B -> A take: the slice, the listing, and why it stands. */
  final case class Known(slice: String, venue: String, rawTitle: String, note: String) {
    def covers(name: String, row: Row): Boolean = slice == name && venue == row.venue && rawTitle == row.rawTitle
  }
  object Known {
    /** The backlog's `population` rows (scripts.IdentityDrift.backlog). */
    def read(file: Path): Seq[Known] = IdentityDrift.backlog(file, "population").map { r =>
      if r("slice").trim.isEmpty || r("note").trim.isEmpty then
        sys.error(s"identity-flip-backlog: every population row names the slice, venue, raw title and a NOTE: ${r.values.mkString("|")}")
      Known(r("slice"), r("venue"), r("rawTitle"), r("note"))
    }
  }

  /**
   * The slice in `dir` walked, against its own answers: each family of its core, in TWO takes -- the MODEL's
   * ([[IdentityResolver.resolve]]) and the FINAL one (the model, then a fresh agreement stage settled to its fixpoint,
   * [[scripts.IdentityDrift.whole]]: what is served; Lichtblick "Buddies" and Grünstadt "Titans" flip in it alone).
   *
   *  - a family of at most [[PopulationMonotonicity.ExhaustiveMax]] listings: EXHAUSTIVELY, every subset of its listings
   *    resolved whole with the rest of the slice present ([[PopulationMonotonicity.latticeFlip]]: every arrival order at
   *    once; Buddies is clean on every seed and flips on its 8 subsets);
   *  - a larger one: [[Chains]] seeded arrival chains of at most [[Steps]] steps, the model's against the slice's context
   *    with the absent listings taken out ([[PopulationMonotonicity.report]]), the final one with the rest present (the
   *    nightly explorer walks them further).
   */
  def walk(dir: Path, threads: Int = 1): Seq[Row] = walked(dir, threads).rows

  /** What a walk found: its flips, and its breaches of the rule contract ([[RuleContract]], [[contractBreaches]]). */
  final case class Walked(rows: Seq[Row], breaches: Seq[String])

  /** A listing's take in one population (None while Pending) and the rule that decided it ([[DecidedBy.of]]). */
  final case class Decided(take: Option[String], rule: String)

  /**
   * THE RULE CONTRACT along one listing's populations (`decided`: each population's size or mask, in walk order, and what
   * the listing took there), in one take (`stage`):
   *  - every rule that decided it declares a kind ([[RuleContract.kindOf]]);
   *  - a population-independent rule (i) decided it the same way wherever it decided it;
   *  - the populations a kind (i) or (ii) rule decided hold no A -> B -> A (`flips`: [[PopulationMonotonicity.latticeFlip]]
   *    over a family's lattice, [[PopulationMonotonicity.returns]] along a chain): only a kind (iii) rule may go back.
   */
  def contractBreaches(listing: String, stage: String, decided: Seq[(Int, Decided)], flips: Seq[(Int, String)] => Boolean): Seq[String] = {
    def said(what: String) = s"$listing: $what [$stage]"
    val ruled      = decided.collect { case (at, Decided(Some(take), rule)) => (at, take, rule) }
    val undeclared = ruled.map(_._3).distinct.filter(rule => RuleContract.kindOf(RuleId(rule)).isEmpty).map(rule => said(s"rule $rule declares no kind"))
    val varying    = ruled.filter(r => RuleContract.kindOf(RuleId(r._3)).contains(RuleKind.PopulationIndependent)).groupMap(_._3)(_._2)
      .collect { case (rule, takes) if takes.distinct.sizeIs > 1 => said(s"population-independent rule $rule took ${takes.distinct.sorted.mkString(" and ")}") }
    val held       = ruled.filter(r => RuleContract.kindOf(RuleId(r._3)).exists(_ != RuleKind.NonMonotone))
    val reversed   = Option.when(flips(held.map(r => r._1 -> r._2)))(said(s"went back under kind (i)/(ii) rules ${held.map(_._3).distinct.sorted.mkString(", ")}"))
    undeclared ++ varying.toSeq.sorted ++ reversed
  }

  /** The whole resolve of a slice's listings `all`, and its families holding a `core` listing and another, smallest family id
   *  first: the families a walk of the slice walks. */
  def coreFamilies(all: Seq[Listing], core: Set[ListingKey], lookups: IdentityLookups, normalizer: services.titles.TitleNormalizer,
                   inputs: ResolveInputs): (Resolution, Seq[Seq[Listing]]) = {
    val whole = IdentityResolver.resolve(all, lookups, normalizer, inputs)
    (whole, PopulationMonotonicity.multiListingFamilies(all, whole.familyOf, core).map(_._2))
  }

  /** The FINAL resolve of `present` over its `model` resolve: a fresh agreement stage settled over it from the recording's
   *  moment (`readsAt` that clock) -- what is served -- and which of its listings are still Pending there. */
  def settled(recordedAt: java.time.Instant, readsAt: java.time.Clock => scripts.IdentitySlice.Reads, lookups: IdentityLookups,
              present: Seq[Listing], model: Resolution): (Resolution, Set[ListingKey]) = {
    val clock = new tools.MutableClock(recordedAt)
    val r     = scripts.IdentityDrift.whole(readsAt(clock), present, clock, scripts.IdentityDrift.WholeLookups(lookups, _ => None),
      resolved = Some(model), log = false)
    (r, scripts.IdentityDrift.pendingOf(r.decisions))
  }

  /** A listing's take in each population of a family, in the model and in the final stage. */
  private type Takes = Map[ListingKey, Decided]
  private type BothTakes = (Takes, Takes)

  /** The two takes a walk compares, each picked from a population's [[BothTakes]]. */
  private val Stages = Seq[(String, BothTakes => Takes)]("model" -> (_._1), "final" -> (_._2))

  /** A small family's population: its index among the small families and its mask of present members. */
  private type LatticeJob = (Int, Int)
  /** A large family's population along one chain: the family's index, the chain's, and the prefix's size. */
  private type ChainJob = (Int, Int, Int)

  def walked(dir: Path, threads: Int = 1): Walked = {
    val replayed  = ReplayedSlice(dir)
    import replayed.{slice, reads, lookups}
    val all       = replayed.listings
    val inputs    = ResolveInputs.Unpinned
    val (_, families) = coreFamilies(all, slice.core.map(_.key).toSet, lookups, reads.normalizer, inputs)
    val (small, large) = families.partition(_.sizeIs <= PopulationMonotonicity.ExhaustiveMax)
    val resolving = new PopulationResolving(replayed, all, inputs, threads)
    val latticeTakes = resolving.lattices(small)
    // the large families: seeded arrival chains (the report's: its seed, its cut), both takes along each
    val chains     = large.indices.map(f => PopulationMonotonicity.chains(large(f), MurmurHash3.stringHash(large(f).head.sortKey).toLong, Chains, Steps))
    val chainTakes = resolving.chains(large, chains)
    Walked((latticeRows(small, latticeTakes) ++ chainRows(large, chains, chainTakes)).distinctBy(r => (r.venue, r.rawTitle)).sortBy(r => (r.rawTitle, r.venue)),
      (latticeContract(small, latticeTakes) ++ chainContract(large, chains, chainTakes) ++ resolving.namesakeBreaches).distinct.sorted)
  }

  /** The populations a walk resolves, each family's subsets and chains, both takes of each ([[PopulationMonotonicity.Subsets]]:
   *  the rest of the slice fixed), and the namesake-ambiguous listings a kind (iii) rule decided in any of them
   *  ([[RuleContract.namesakeBreaches]]). */
  private final class PopulationResolving(replayed: ReplayedSlice, all: Seq[Listing], inputs: ResolveInputs, threads: Int) {
    import replayed.{lookups, reads, readsAt}
    private val subsets   = PopulationMonotonicity.Subsets.of(all, lookups, reads.normalizer, inputs)
    private val namesakes = new java.util.concurrent.ConcurrentLinkedQueue[String]()

    def namesakeBreaches: Seq[String] = namesakes.asScala.toSeq

    private def noteNamesakes(r: Resolution, stage: String): Unit =
      RuleContract.namesakeBreaches(r).foreach { case (key, rule) => namesakes.add(s"${key.venue} | ${key.rawTitle}: namesake-ambiguous, decided by kind (iii) rule $rule [$stage]") }

    // both takes of `present` of `family`'s listings: the model's, and the final one -- the model's resolve, then a fresh
    // stage settled over it (Pending: None) -- each with the rule that decided it
    private def bothTakes(family: Seq[Listing], present: Seq[Listing]): BothTakes = {
      val model = subsets.resolve(family.map(_.key).toSet, present)
      val (r, pend) = settled(replayed.slice.recordedAt, readsAt, lookups, present, model)
      noteNamesakes(model, "model")
      noteNamesakes(r, "final")
      (present.flatMap(l => model.decisionOf.get(l.key).map(d => l.key -> Decided(PopulationMonotonicity.takeOf(d), DecidedBy.of(d, l.key)))).toMap,
        scripts.IdentityDrift.takesOf(r).map { case (k, t) => k -> Decided(Option.when(!pend(k))(t.film), r.decisionOf.get(k).fold("")(DecidedBy.of(_, k))) })
    }

    // every family's subsets resolved, side by side on `threads` (each resolve builds its own scope and stage)
    private def resolved[A](jobs: Seq[A])(run: A => BothTakes): Map[A, BothTakes] =
      if threads <= 1 then jobs.map(j => j -> run(j)).toMap
      else {
        SpecPool.usingContext(threads) { ec =>
          jobs.zip(scripts.ParallelTasks.all(jobs)(run)(using ec)).toMap
        }
      }

    /** The small families: every subset of each, by (family, mask). */
    def lattices(small: Seq[Seq[Listing]]): Map[LatticeJob, BothTakes] = {
      val jobs = small.indices.flatMap(f => PopulationMonotonicity.subsets(small(f).size).filter(_ != 0).map(f -> _))
      resolved(jobs) { case (f, mask) => bothTakes(small(f), small(f).indices.filter(i => (mask & (1 << i)) != 0).map(small(f))) }
    }

    /** The large families: the prefixes of each chain, by (family, chain, size). */
    def chains(large: Seq[Seq[Listing]], chains: Seq[Seq[Seq[Seq[Listing]]]]): Map[ChainJob, BothTakes] = {
      // a chain's prefix of a size is one subset per chain: keyed by family, chain and size
      val keyed = chains.indices.flatMap(f => chains(f).zipWithIndex.flatMap { case (chain, c) => chain.map(prefix => (f, c, prefix.size) -> prefix) }).toMap
      // and resolved once per POPULATION, the family's listings present in whatever order a chain brought them (a resolve
      // sorts its listings): every chain's last prefix is the whole family, one resolve for all [[Chains]] of them
      def population(job: ChainJob) = (job._1, keyed(job).map(_.key).toSet)
      val jobs  = keyed.keys.toSeq.sorted
      val takes = resolved(jobs.distinctBy(population)) { case job @ (f, _, _) => bothTakes(large(f), keyed(job)) }
        .map { case (job, both) => population(job) -> both }
      jobs.map(job => job -> takes(population(job))).toMap
    }
  }

  private def latticeRows(small: Seq[Seq[Listing]], takes: Map[LatticeJob, BothTakes]): Seq[Row] =
    small.zipWithIndex.flatMap { case (members, f) =>
      def label(mask: Int) = members.indices.filter(i => (mask & (1 << i)) != 0).map(members(_).venue).mkString("{", ", ", "}")
      for
        (stage, pick) <- Stages
        (member, own) <- members.zipWithIndex
        witness       <- PopulationMonotonicity.latticeFlip(members.size, own, mask => pick(takes((f, mask))).get(member.key).flatMap(_.take))
      yield {
        val flip = PopulationMonotonicity.Flip(member.key, -1, witness.map { case (m, t) => Integer.bitCount(m) -> Some(t) })
        Row(member.venue, member.rawTitle, flip.shape, witness.map { case (m, t) => s"$t@${label(m)}" }.mkString(" -> "), stage,
          s"lattice 2^${members.size}")
      }
    }

  private def chainRows(large: Seq[Seq[Listing]], chains: Seq[Seq[Seq[Seq[Listing]]]], takes: Map[ChainJob, BothTakes]): Seq[Row] =
    for
      (stage, pick)  <- Stages
      f              <- large.indices
      (chain, c)     <- chains(f).zipWithIndex
      member         <- large(f)
      sequence        = chain.flatMap(prefix => pick(takes((f, c, prefix.size))).get(member.key).map(prefix.size -> _.take))
      if PopulationMonotonicity.returns(sequence.map(_._2))
    yield {
      val flip = PopulationMonotonicity.Flip(member.key, c, sequence)
      Row(member.venue, member.rawTitle, flip.shape, flip.path, stage, s"chain $c")
    }

  // the rule contract, over the same populations: every subset of a small family, every chain of a large one
  private def latticeContract(small: Seq[Seq[Listing]], takes: Map[LatticeJob, BothTakes]): Seq[String] = for
    (stage, pick) <- Stages
    (members, f)  <- small.zipWithIndex
    (member, own) <- members.zipWithIndex
    masks          = PopulationMonotonicity.subsets(members.size).filter(m => (m & (1 << own)) != 0)
    breach        <- contractBreaches(s"${member.venue} | ${member.rawTitle}", stage, masks.flatMap(m => pick(takes((f, m))).get(member.key).map(m -> _)), held => {
                       val byMask = held.toMap
                       PopulationMonotonicity.latticeFlip(members.size, own, byMask.get).isDefined
                     })
  yield breach

  private def chainContract(large: Seq[Seq[Listing]], chains: Seq[Seq[Seq[Seq[Listing]]]], takes: Map[ChainJob, BothTakes]): Seq[String] = for
    (stage, pick) <- Stages
    f             <- large.indices
    (chain, c)    <- chains(f).zipWithIndex
    member        <- large(f)
    breach        <- contractBreaches(s"${member.venue} | ${member.rawTitle}", stage, chain.flatMap(prefix => pick(takes((f, c, prefix.size))).get(member.key).map(prefix.size -> _)),
                       held => PopulationMonotonicity.returns(held.map(h => Some(h._2))))
  yield breach

  /** `PopulationMonotonicitySpec [--cache <dir>] [slice dir...]`: each slice's flips as TSV rows of the known file (every
   *  slice without arguments) -- what a known row is written from. `--cache` is the walk's row cache ([[Cached]], the
   *  spec's [[CacheKey]]): the pre-push hook's flipbacklog check passes the identity area's, so a slice the change brings
   *  is walked once between the two. */
  def main(args: Array[String]): Unit = report(args.toSeq).foreach(println)

  /** [[main]]'s lines, each slice walked by `walking` (read back from `--cache` when kept there). */
  def report(args: Seq[String], walking: Path => Walked = walked(_)): Seq[String] = {
    val (cache, rest) = args match {
      case "--cache" +: at +: more => (Some(Path.of(at)), more)
      case _                       => (None, args)
    }
    val walk = cache.fold(walking)(at => (dir: Path) => Cached.walk(at, dir, walking))
    val dirs = if rest.isEmpty then sliceDirs else rest.map(Path.of(_))
    def name(dir: Path) = Try(relative(dir)).getOrElse(dir.toString)
    dirs.flatMap { dir =>
      val started = System.nanoTime()
      val result  = Try(walk(dir))
      val seconds = (System.nanoTime() - started) / 1e9
      result.fold(e => Seq(s"# ${name(dir)}: FAILED $e"), w =>
        f"# ${name(dir)}: ${w.rows.size} flip(s) in $seconds%.1fs" +:
          (w.rows.map(r => s"${name(dir)}\t${r.venue}\t${r.rawTitle}\t${r.shape}: ${r.stage} ${r.path} [${r.where}]") ++
            // the rule contract's breaches (the spec's "A real family's rules" test): scripts/ci/population_walk_diff.py
            // refuses them where it judges a slice on the known rows alone
            w.breaches.map(b => s"# ${name(dir)}: BREACH ${b.replace('\n', ' ')}")))
    }
  }
}
