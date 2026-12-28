package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import services.identity.FilmTable.F
import services.movies.SingleCountryNormalizer
import services.identity.vocabulary.{Pin, PinClaim, PinConstraints, TitleDecorations}
import services.identity.measures.{EvidenceNode, IdentityMeasures, Listing}
import services.identity.vocabulary.{NodeId, RateBounds, ResolverEdge}
import models.TmdbId

/** The group vote ([[ClusterVoting.vote]]) over a cluster the test names, so the solver's split — which no recording
 *  reproduces — is given rather than hoped for. */
class ClusterVotingSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val uk = models.Cinema.all.filter(c => models.City.forCinema(c).exists(_.country.language.getCountry == "GB")).take(40)
  private val day = java.time.LocalDate.of(2027, 3, 14)

  private def scraped(venue: models.Cinema, raw: String, runtime: Option[Int] = None, ids: Map[String, String] = Map.empty): Listing =
    Listing.of(venue, models.CinemaMovie(models.Movie(raw, runtimeMinutes = runtime), venue, None, None, None, Nil, Nil,
      Seq(models.Showtime(day.atTime(18, 0), None)), externalIds = ids), normalizer)


  /** The stages over `listings` and a film table of `records`, and the voting over them. */
  private final class Family(listings: Seq[Listing], records: Seq[F], tmdbNumbered: Boolean = true,
                             calibration: IdentityCalibration = IdentityCalibration.resolver, pins: Seq[Pin] = Nil) {
    val stages = new ResolveStages(listings, new FilmTable(records, normalizer, tmdbNumbered), normalizer,
      ResolveInputs(PinConstraints(pins), calibration, TitleDecorations.None))
    val voting = new ClusterVoting(stages.scoring, stages.families, stages.acceptance)
    def node(l: Listing): EvidenceNode = stages.generation.nodes.find(_.listings.exists(_.key == l.key)).get
  }

  /** UK "Notre-Dame de Paris", prod mirror 2026-11-07: Magic Lantern Tywyn's billing [107′] took the 1956 Hunchback alone
   *  and Leiston's "Ballet - Notre-Dame de Paris" withdrew it (a screen namesake of the house's work). The solver put it
   *  in one cluster with Riverside's bare billing and Plough Torrington's [90′] and Quad Derby's [125′], which took
   *  nothing alone. The films the cluster votes, over a film table numbered by TMDB's ids or not (`tmdbNumbered`: the
   *  agreement's `FamilyLookups`), Magic Lantern's billing carrying `lanternIds`. */
  private def notreDameVotes(tmdbNumbered: Boolean = true, lanternIds: Map[String, String] = Map.empty, members: Seq[String] = Seq("lantern", "riverside", "plough", "quad"), balleted: Boolean = true, creditedMembers: Boolean = false): Seq[Int] = {
    val records = Seq(
      F(11594, "The Hunchback of Notre Dame", 1956, "Jean Delannoy", 115, 6.0, original = Some("Notre-Dame de Paris")),
      F(56759, "Notre-Dame de Paris", 1998, "Gilles Amado", 175, 1.2),
      F(484261, "Notre Dame de Paris", 2017, "Someone Else", 127, 1.1),
      F(18987, "The Hunchback of Notre Dame", 1923, "Wallace Worsley", 120, 1.6),
      F(1523791, "Notre-Dame de Paris", 1997, "Another Director", 160, 0.5),
      F(28892, "Etoile", 1989, "Peter Del Monte", 98, 0.8, alternatives = Seq("Notre-Dame de Paris")),
      F(790330, "La Scala Ballet: Notre-Dame de Paris", 2013, "Roland Petit", 110, 0.6))
    val ballet   = scraped(uk(0), "Ballet - Notre-Dame de Paris") +:
      uk.slice(1, 4).map(scraped(_, "Opéra De Paris Ballet - Notre-Dame de Paris"))
    val lantern   = scraped(uk(4), "Notre-Dame De Paris", runtime = Some(107), ids = lanternIds)
    val riverside = scraped(uk(5), "Notre-Dame de Paris")
    val plough    = scraped(uk(6), "Notre-Dame de Paris", runtime = Some(90))
    val quad      = scraped(uk(7), "Notre-Dame De Paris (Cert. TBC)", runtime = Some(125))
    val credited  = FilmTable.listing(uk(8), "Notre-Dame de Paris", None, Some("Jean Delannoy"), Some(115))
    val hunchback = scraped(uk(9), "Notre-Dame de Paris - The Hunchback of Notre Dame")
    // the same billing stating where the film is from: a fact, though no record states one to compare
    val french    = FilmTable.listing(uk(10), "Notre-Dame de Paris - The Hunchback of Notre Dame").copy(countries = Seq("FR"))
    val listings  = (if (balleted) ballet else Nil) ++ Seq(lantern, riverside, plough, quad) ++ (if (creditedMembers) Seq(credited) else Nil) ++
      (if (members.contains("hunchback")) Seq(hunchback) else Nil) ++ (if (members.contains("french")) Seq(french) else Nil)
    val family = new Family(listings, records, tmdbNumbered)
    import family.{node, stages}
    import stages.{acceptance, families}
    val withdrawn = node(lantern)
    val scope     = families.scopeOf(withdrawn)
    // the premise: Magic Lantern took the Hunchback alone and a sibling withdrew it; Plough and Quad took nothing alone
    if (balleted) withClue((scope.of(withdrawn).take(3).map(NodeCandidates.CandidateScore.of(_, IdentityCalibration.resolver).render) ++ acceptance.refusals(scope.of(withdrawn)).map(_.toString)).mkString("\n"))(scope.takenAlone(withdrawn).map(_._1._1.candidate.tmdbId) shouldBe Some(TmdbId(11594)))
    if (balleted) families.bestOf.get(withdrawn.id) shouldBe empty
    if (balleted) Seq(plough, quad).map(node).flatMap(n => scope.takenAlone(n).map(taken => n.id -> (taken._1._1.candidate.tmdbId, taken._2))) shouldBe empty
    val cluster = members.map(Map("credited" -> credited, "lantern" -> lantern, "riverside" -> riverside, "plough" -> plough, "quad" -> quad,
      "hunchback" -> hunchback, "french" -> french)).map(node).distinct
    (family.voting.vote(cluster, scope).map(_._2._1).distinct).map(_.value)
  }

  "A cluster voting a film one member was withdrawn from" should "not vote it back on that member's evidence" in {
    notreDameVotes() should not contain 11594
  }

  it should "not read a TMDB-keyed feed's link as keeping it where the films are a family's own numbers, which no TMDB id names" in {
    // the agreement's family resolves number their films themselves (FamilyLookups): a Cineamo id that happens to be
    // the Hunchback's number links nothing, and the withdrawal stands
    notreDameVotes(tmdbNumbered = false, lanternIds = Map("cineamo" -> "11594m")) should not contain 11594
  }

  it should "vote it when the withdrawn member's own feed links the film, whatever the denial" in {
    // DE Bali-Kino's "Nosferatu", Cineamo-linked to Eggers' film beside the ballet billing denying it: the link stands
    notreDameVotes(lanternIds = Map("cineamo" -> "11594m")) shouldBe Seq(11594)
    notreDameVotes(lanternIds = Map("cineamo" -> "11594m"), members = Seq("lantern")) shouldBe Seq(11594)
  }

  it should "vote it for the members that were not withdrawn from it, and for none of the members when the ballet withdrew it" in {
    // the control: without the ballet billings nothing is withdrawn, and Magic Lantern's billing [107′] votes the Hunchback
    notreDameVotes(members = Seq("lantern"), balleted = false) shouldBe Seq(11594)
    notreDameVotes(members = Seq("lantern", "riverside", "plough"), balleted = false) shouldBe Seq(11594)
    // every member stating a fact was withdrawn from it, a bare one beside them stating none
    notreDameVotes(members = Seq("lantern")) shouldBe empty
    notreDameVotes(members = Seq("lantern", "riverside")) shouldBe empty
    // a bare member whose title alone would take the film on its own pool does not answer the denial either
    notreDameVotes(members = Seq("hunchback")) shouldBe Seq(11594)
    notreDameVotes(members = Seq("lantern", "hunchback")) shouldBe empty
    // one withdrawn beside one that is not: the rest votes the film back only on its own evidence, which (90′) does not carry it
    notreDameVotes(members = Seq("lantern", "plough")) shouldBe empty
    notreDameVotes(members = Seq("riverside", "plough", "quad")) shouldBe empty
  }

  it should "vote it back when the members not withdrawn carry it on their own pooled evidence" in {
    // a billing stating its country, taking nothing alone, beside Magic Lantern's withdrawn one
    notreDameVotes(members = Seq("french")) shouldBe Seq(11594)
    notreDameVotes(members = Seq("lantern", "french")) shouldBe Seq(11594)
  }

  it should "vote it when a sibling of the family keeps it by its own match, which a denial of the ballet billings does not withdraw" in {
    // UK recording 573: Savoy's uncredited billings beside the credited ones that take the film
    notreDameVotes(members = Seq("lantern", "riverside"), creditedMembers = true) shouldBe Seq(11594)
    notreDameVotes(members = Seq("lantern", "riverside", "plough", "credited"), creditedMembers = true) shouldBe Seq(11594)
  }

  "A cluster whose member a sibling's own facts withdrew from a film" should "still vote it: the sibling says only that it is another film" in {
    // DE "Glaube" [2025], withdrawn from the 2025 film by a sibling's "Glaube" [1998] taking nothing alone
    val (node, sibling) = (FilmTable.listing(uk(0), "Glaube", Some(2025)), FilmTable.listing(uk(1), "Glaube", Some(1998)))
    val family = new Family(Seq(node, sibling), Seq(F(1, "Glaube", 2025, "Anna Regisseurin", 100)))
    val (withdrawn, scope) = (family.node(node), family.stages.families.scopeOf(family.node(node)))
    // the premise: it took the film alone, and the sibling's denial withdrew it
    scope.takenAlone(withdrawn).map(_._1._1.candidate.tmdbId) shouldBe Some(TmdbId(1))
    family.stages.families.bestOf.get(withdrawn.id) shouldBe empty
    family.voting.vote(Seq(withdrawn), scope).map(_._2._1.value) shouldBe Seq(1)
  }

  // ── the title family of a facts-free cluster ([[ClusterVoting.familyMajority]], [[ClusterVoting.unanimous]]) ──────────
  private def listed(title: String, venues: Range, year: Option[Int] = None, director: Option[String] = None): Seq[Listing] =
    venues.map(i => FilmTable.listing(uk(i), title, year, director))

  /** A bare "Sense and Sensibility" and the 2026 film's and the 1995 film's billings, each at its venues. */
  private def senseListings(bare: Range, modern: Range, old: Range): (Seq[Listing], Seq[Listing], Seq[Listing]) =
    (listed("Sense and Sensibility", bare), listed("Sense and Sensibility", modern, Some(2026), Some("Oakley")),
      listed("Sense and Sensibility", old, Some(1995), Some("Ang Lee")))

  private def titleEdges(cluster: EvidenceNode, siblings: EvidenceNode*): Seq[ResolverEdge] =
    siblings.map(sibling => ResolverEdge(cluster.id, sibling.id, must = true, 2, "same-title"))

  private def percent(bound: Double) = measures.ResolverDecision.percent(bound)
  private def accepting(taken: (Seq[Listing], Int)*)(implicit family: Family): Map[NodeId, TmdbId] =
    taken.map { case (listings, film) => family.node(listings.head).id -> TmdbId(film) }.toMap

  /** The shipped calibration with its show-ratings cut at `probability`. */
  private def cutAt(probability: Double): IdentityCalibration = {
    val shipped = IdentityCalibration.resolver
    shipped.copy(scopes = shipped.scopes.updatedWith(IdentityMeasures.ListingFilm)(_.map(scope =>
      scope.copy(thresholds = scope.thresholds.updated("showRatings", IdentityCalibration.Threshold(probability))))))
  }

  private val sense = Seq(F(1, "Sense and Sensibility", 2026, "Oakley", 120), F(2, "Sense and Sensibility", 1995, "Ang Lee", 135))

  /** `familyMajority` of the cluster of the bare `bare` listings, over every node of the family and the title links from
   *  the cluster to each of `linked`. */
  private def majorityOf(bare: Seq[Listing], linked: Seq[Seq[Listing]], taken: (Seq[Listing], Int)*)(implicit family: Family) = {
    val cluster = bare.map(family.node).distinct
    family.voting.familyMajority(cluster, family.stages.generation.nodes, accepting(taken*),
      linked.flatMap(l => titleEdges(cluster.head, family.node(l.head))))
  }

  "A facts-free cluster's title family" should "vote its majority film, the cluster's own venue counted against it" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 13, 13 until 15)
    implicit val family: Family = new Family(bare ++ modern ++ old, sense)
    val bound = RateBounds.lower95(12, 15)
    majorityOf(bare, Seq(modern, old), modern -> 1, old -> 2) shouldBe
      Some((TmdbId(1), bound, s"title family's majority film ${TmdbId(1)}: 12 of 15 venue(s), at least ${percent(bound)}"))
  }

  it should "count a cluster venue that is also a majority venue once" in {
    val (bare, modern, old) = senseListings(1 until 2, 1 until 13, 13 until 15)
    implicit val family: Family = new Family(bare ++ modern ++ old, sense)
    majorityOf(bare, Seq(modern, old), modern -> 1, old -> 2).map(_._3) shouldBe
      Some(s"title family's majority film ${TmdbId(1)}: 12 of 14 venue(s), at least ${percent(RateBounds.lower95(12, 14))}")
  }

  it should "take no majority film a split family does not clearly back" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 5, 5 until 8)
    implicit val family: Family = new Family(bare ++ modern ++ old, sense)
    majorityOf(bare, Seq(modern, old), modern -> 1, old -> 2) shouldBe None
  }

  it should "need two films backed to settle it by a majority, however many" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 13, 13 until 15)
    val third               = listed("Sense and Sensibility", 15 until 16, Some(2000), Some("Third"))
    implicit val family: Family = new Family(bare ++ modern ++ old ++ third, sense)
    majorityOf(bare, Seq(modern, old, third), modern -> 1, old -> 2, third -> 3).map(_._3) shouldBe
      Some(s"title family's majority film ${TmdbId(1)}: 12 of 16 venue(s), at least ${percent(RateBounds.lower95(12, 16))}")
  }

  it should "pick the film of more venues, not fewer" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 3, 3 until 15)
    implicit val family: Family = new Family(bare ++ modern ++ old, sense)
    majorityOf(bare, Seq(modern, old), modern -> 1, old -> 2).map(_._1) shouldBe Some(TmdbId(2))
  }

  it should "count only the siblings a title link joins to it that took a film alone, a season's billing apart" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 13, 13 until 15)
    val season   = listed("RBO Sezon Kinowy 2026-27: Sense and Sensibility", 15 until 30)
    val unlinked = listed("Sense and Sensibility", 30 until 40, Some(1996), Some("Someone"))
    implicit val family: Family = new Family(bare ++ modern ++ old ++ season ++ unlinked, sense)
    family.node(season.head).evidence.measured.seasonYear should not be empty
    val cluster = family.node(bare.head)
    val edges   = titleEdges(cluster, family.node(modern.head), family.node(old.head), family.node(season.head))
    val accepted = accepting(modern -> 1, old -> 2, season -> 2, unlinked -> 2)
    val majority = (taken: Map[NodeId, TmdbId]) => family.voting.familyMajority(Seq(cluster), family.stages.generation.nodes, taken, edges).map(_._3)
    majority(accepted) shouldBe Some(s"title family's majority film ${TmdbId(1)}: 12 of 15 venue(s), at least ${percent(RateBounds.lower95(12, 15))}")
    // siblings that took nothing alone back no film
    majority(accepted - family.node(old.head).id - family.node(modern.head).id) shouldBe None
  }

  it should "take no majority film one member of the cluster denies, the others not" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 13, 13 until 15)
    val spelt = listed("Sense & Sensibility", 15 until 16)
    def majority(pins: Seq[Pin]) = {
      implicit val family: Family = new Family(bare ++ spelt ++ modern ++ old, sense, pins = pins)
      val cluster = (bare ++ spelt).map(family.node).distinct
      cluster should have size 2
      family.voting.familyMajority(cluster, family.stages.generation.nodes, accepting(modern -> 1, old -> 2),
        Seq(modern, old).flatMap(l => titleEdges(cluster.head, family.node(l.head)))).map(_._1)
    }
    majority(Nil) shouldBe Some(TmdbId(1))
    majority(Seq(Pin(spelt.map(_.key), PinClaim.NeverFilm(TmdbId(1)), "spec", "another film", java.time.Instant.EPOCH))) shouldBe None
  }

  it should "take no film by a majority when the cluster publishes a fact, whether one member or every member does" in {
    val (bare, facts) = (listed("Sense and Sensibility", 0 until 1), listed("Sense and Sensibility", 15 until 16, Some(2026)))
    val (modern, old) = (listed("Sense and Sensibility", 1 until 13, Some(2026), Some("Oakley")), listed("Sense and Sensibility", 13 until 15, Some(1995), Some("Ang Lee")))
    implicit val family: Family = new Family(bare ++ facts ++ modern ++ old, sense)
    val taken = accepting(modern -> 1, old -> 2)
    val edges = Seq(modern, old).flatMap(l => titleEdges(family.node(bare.head), family.node(l.head)))
    def majority(cluster: Seq[Listing]) = family.voting.familyMajority(cluster.map(family.node), family.stages.generation.nodes, taken, edges)
    majority(bare) should not be empty
    majority(bare ++ facts) shouldBe None
    majority(facts) shouldBe None
  }

  // DE "Mein Sommer mit Nonna" beside eleven venues' "Gioia mia - Mein Sommer mit Nonna"
  private val nonna = Seq(F(1, "Gioia mia", 2025, "Maria Rossi", 100, original = Some("Gioia mia"), alternatives = Seq("Mein Sommer mit Nonna")))
  private val bareNonna = "Mein Sommer mit Nonna"
  private val carrier   = "Gioia mia - Mein Sommer mit Nonna"

  /** `familyMajority` of the bare `title`, its title-linked siblings none: whoever carries its title speaks for it. */
  private def unanimousOf(bare: Seq[Listing], taken: Seq[(Seq[Listing], Int)], linked: Seq[Seq[Listing]] = Nil, records: Seq[F] = nonna,
                          extra: Seq[Listing] = Nil, calibration: IdentityCalibration = IdentityCalibration.resolver): Option[(TmdbId, Double, String)] = {
    implicit val family: Family = new Family(bare ++ taken.flatMap(_._1) ++ linked.flatten ++ extra, records, calibration = calibration)
    majorityOf(bare, linked, taken*)
  }

  private def unanimousMessage(film: Int, carried: Int, total: Int) =
    s"title family's unanimous film ${TmdbId(film)}: carried by $carried of $total venue(s), at least ${percent(RateBounds.lower95(carried, total))}"

  "A facts-free cluster's unanimous title family" should "vote the one film its carrying siblings took, the cluster's venue counted against it" in {
    val taken = Seq(listed(carrier, 1 until 12) -> 1)
    unanimousOf(listed(bareNonna, 0 until 1), taken) shouldBe
      Some((TmdbId(1), RateBounds.lower95(11, 12), unanimousMessage(1, 11, 12)))
  }

  it should "take no film of one carrying venue" in {
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 2) -> 1)) shouldBe None
  }

  it should "need two carrying venues, whatever the rating cut" in {
    // under the shipped cut no share of two venues clears it; a calibration cutting lower lets two carry it, and one not
    val lowCut = cutAt(0.2)
    RateBounds.lower95(2, 3) should be > 0.2
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 3) -> 1), calibration = lowCut).map(_._3) shouldBe Some(unanimousMessage(1, 2, 3))
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 2) -> 1), calibration = lowCut) shouldBe None
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 3) -> 1)) shouldBe None
  }

  it should "need a share of its venues whose lower bound clears the rating cut" in {
    // 3 of 4 venues' lower bound is below the cut, 4 of 5's above it
    unanimousOf(listed(bareNonna, 0 until 2), Seq(listed(carrier, 2 until 4) -> 1)) shouldBe None
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 5) -> 1)).map(_._3) shouldBe Some(unanimousMessage(1, 4, 5))
  }

  it should "not count a title-linked sibling that carries no title of the cluster's among the venues carrying it" in {
    // a linked billing of the film that does not carry the bare title (it joined by an edge) votes the film
    // but is no venue carrying the bare title: it counts in the total only
    val linked = listed("Gioia mia", 12 until 14)
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 12) -> 1, linked -> 1), Seq(linked)).map(_._3) shouldBe
      Some(unanimousMessage(1, 11, 14))
  }

  it should "be broken by a sibling that took another film, but not by one a season names" in {
    val carried = listed(carrier, 1 until 12)
    val other   = listed(carrier, 12 until 13, director = Some("Maria Rossi"))
    val season  = listed("Sezon 2025-26: Gioia mia - Mein Sommer mit Nonna", 13 until 14)
    unanimousOf(listed(bareNonna, 0 until 1), Seq(carried -> 1, other -> 2)) shouldBe None
    unanimousOf(listed(bareNonna, 0 until 1), Seq(carried -> 1, season -> 2)).map(_._3) shouldBe Some(unanimousMessage(1, 11, 12))
  }

  it should "vote no film a sibling's own facts deny" in {
    // the film is 2025; a carrying billing stating 1995 denies it
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 12, Some(1995)) -> 1)) shouldBe None
  }

  it should "vote a one-word title only for the film it is the very title of" in {
    val music = Seq(F(1, "Musik", 2025, "Maria Rossi", 100))
    unanimousOf(listed("Musik", 0 until 1), Seq(listed("Gioia - Musik", 1 until 12) -> 1), records = music).map(_._3) shouldBe Some(unanimousMessage(1, 11, 12))
    // the film's original or an alternative title, whole, is its title as well
    val original    = Seq(F(1, "Gioia", 2025, "Maria Rossi", 100, original = Some("Musik")))
    val alternative = Seq(F(1, "Gioia", 2025, "Maria Rossi", 100, alternatives = Seq("Musik")))
    Seq(original, alternative).foreach(records =>
      unanimousOf(listed("Musik", 0 until 1), Seq(listed("Gioia - Musik", 1 until 12) -> 1), records = records).map(_._3) shouldBe Some(unanimousMessage(1, 11, 12)))
    // a film only the carrying title names, "Musik" a piece of it, is another film's; so is one no record answers for
    val carried = Seq(F(3, "Gioia", 2025, "Maria Rossi", 100, alternatives = Seq("Gioia - Musik")))
    unanimousOf(listed("Musik", 0 until 1), Seq(listed("Gioia - Musik", 1 until 12) -> 3), records = carried) shouldBe None
    unanimousOf(listed("Musik", 0 until 1), Seq(listed("Gioia - Musik", 1 until 12) -> 99), records = music) shouldBe None
  }

  it should "vote a title of two words for the film its siblings carry it for, whether or not it is the film's own title" in {
    unanimousOf(listed("Sommer Nonna", 0 until 1), Seq(listed("Gioia mia - Sommer Nonna", 1 until 12) -> 1)).map(_._3) shouldBe
      Some(unanimousMessage(1, 11, 12))
  }

  it should "not read a one-word title as the very title of a film no record answers for" in {
    unanimousOf(listed("Musik", 0 until 1), Seq(listed("Gioia - Musik", 1 until 12) -> 99), records = Nil) shouldBe None
  }

  it should "read a one-word title of EVERY member of the cluster" in {
    val music = Seq(F(1, "Musik", 2025, "Maria Rossi", 100))
    unanimousOf(listed("Musik", 0 until 1) ++ listed("Musikk", 12 until 13), Seq(listed("Gioia - Musik", 1 until 12) -> 1), records = music) shouldBe None
  }

  it should "take no film while ANY member's title names another film its searches found, and carry any one member's title" in {
    val namesake = nonna :+ F(5, "Zufall", 1999, "Someone Else", 90)
    val cluster  = listed(bareNonna, 0 until 1) ++ listed("Zufall", 12 until 13)
    unanimousOf(cluster, Seq(listed(carrier, 1 until 12) -> 1), records = namesake) shouldBe None
    unanimousOf(cluster, Seq(listed(carrier, 1 until 12) -> 1), records = nonna).map(_._3) shouldBe Some(unanimousMessage(1, 11, 13))
  }

  it should "count a film no sibling of the title family took nor carried as no sibling at all" in {
    val stranger = listed("Another Film Altogether", 12 until 14)
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 12) -> 1, stranger -> 2)).map(_._3) shouldBe Some(unanimousMessage(1, 11, 12))
  }

  it should "vote no film while the cluster's own title names another one its searches found" in {
    val namesake = nonna :+ F(5, "Mein Sommer mit Nonna", 1999, "Someone Else", 90)
    unanimousOf(listed(bareNonna, 0 until 1), Seq(listed(carrier, 1 until 12) -> 1), records = namesake) shouldBe None
  }

  // ── the films a title family backs, and the votes a resolve reads ([[ClusterVoting.ownBacked]], [[ClusterVoting.contested]], [[ClusterVoting.votes]]) ──
  /** A bare cluster at venue 0 beside two films' siblings, a bare sibling, a season's billing and an unlinked one. */
  private final class SplitFamily {
    val bare     = listed("Sense and Sensibility", 0 until 1)
    val modern   = listed("Sense and Sensibility", 1 until 4, Some(2026), Some("Oakley"))
    val old      = listed("Sense and Sensibility", 4 until 6, Some(1995), Some("Ang Lee"))
    val season   = listed("RBO Sezon Kinowy 2026-27: Sense and Sensibility", 7 until 9)
    val unlinked = listed("Sense and Sensibility", 9 until 11, Some(1996), Some("Someone"))
    val noFilm   = listed("Sense and Sensibility", 11 until 13, Some(1997), Some("Nobody"))
    implicit val family: Family = new Family(bare ++ modern ++ old ++ season ++ unlinked ++ noFilm, sense)
    val cluster = family.node(bare.head)
    val members = family.stages.generation.nodes
    val accepted = accepting(modern -> 1, old -> 2, season -> 2, unlinked -> 2)
    val edges = Seq(modern, old, season, noFilm).flatMap(l => titleEdges(cluster, family.node(l.head))) ++
      titleEdges(family.node(unlinked.head), family.node(noFilm.head))
    val backed = Map(TmdbId(1) -> modern.map(_.venue).toSet, TmdbId(2) -> old.map(_.venue).toSet)
  }

  "The films a facts-free cluster's title family backs by its siblings' own statements" should "be each film with the venues of the linked siblings that took it" in {
    val split = new SplitFamily
    import split._
    family.voting.ownBacked(Seq(cluster), members, accepted, edges) shouldBe backed
    // a link drawn from the sibling's side joins it as well
    family.voting.ownBacked(Seq(cluster), members, accepted, edges.map(e => e.copy(a = e.b, b = e.a))) shouldBe backed
  }

  it should "be none for a cluster that publishes a fact" in {
    val split = new SplitFamily
    import split._
    val withFact = family.node(modern.head)
    family.voting.ownBacked(Seq(cluster, withFact), members, accepted, edges) shouldBe empty
    family.voting.ownBacked(Seq(withFact), members, accepted, edges) shouldBe empty
  }

  it should "leave out a sibling no title link joins to the cluster" in {
    val split = new SplitFamily
    import split._
    family.voting.ownBacked(Seq(cluster), members, accepted, edges.filterNot(_.b == family.node(old.head).id)) shouldBe backed - TmdbId(2)
  }

  "A cluster whose family backs two films" should "be contested, each of its listings naming both films' venues" in {
    val split = new SplitFamily
    import split._
    family.voting.contested(Seq(Seq(cluster)), members, accepted, edges) shouldBe bare.map(_.key -> backed)
    family.voting.contested(Seq(Seq(cluster)), members, accepted - family.node(old.head).id, edges) shouldBe empty
  }

  "The votes of a resolve's unaccepted clusters" should "follow the title family's majority for a facts-free cluster and the pooled evidence for the rest" in {
    val (bare, modern, old) = senseListings(0 until 1, 1 until 13, 13 until 15)
    val peerListing = listed("Sense and Sensibility", 15 until 16, Some(2026))
    implicit val family: Family = new Family(bare ++ modern ++ old ++ peerListing, sense)
    val cluster = family.node(bare.head)
    val peer    = family.node(peerListing.head)
    val members = family.stages.generation.nodes
    val scope   = family.stages.families.scopeOf(peer)
    val edges   = titleEdges(cluster, family.node(modern.head), family.node(old.head))
    val bound   = RateBounds.lower95(12, 15)
    val votes   = family.voting.votes(Seq(Seq(cluster), Seq(peer)), members, accepting(modern -> 1, old -> 2), edges, scope)
    votes(cluster.id) shouldBe ResolverDecisions.Vote(TmdbId(1), bound, Some(s"title family's majority film ${TmdbId(1)}: 12 of 15 venue(s), at least ${percent(bound)}"))
    votes.keySet shouldBe Set(cluster.id, peer.id)
    votes(peer.id) shouldBe ResolverDecisions.Vote(TmdbId(1), votes(peer.id).probability, None)
  }

  "A cluster whose best film a member's own evidence denies" should "be split: the denying members drop out, the rest vote the film their own facts carry" in {
    val (carrying, denying, other) = (listed("Sense and Sensibility", 0 until 4, Some(2026), Some("Oakley")),
      listed("Sense and Sensibility", 4 until 5, Some(1995)), listed("Sense and Sensibility", 5 until 6, Some(1996)))
    implicit val family: Family = new Family(carrying ++ denying ++ other, sense)
    def votes(listings: Seq[Listing]*) = {
      val cluster = listings.map(l => family.node(l.head))
      family.voting.vote(cluster, family.stages.families.scopeOf(cluster.head)).map { case (id, (film, _)) => id -> film.value }
    }
    val carryingId = family.node(carrying.head).id
    votes(carrying) shouldBe Seq(carryingId -> 1)
    votes(carrying, denying) shouldBe Seq(carryingId -> 1)
    votes(carrying, denying, other) shouldBe Seq(carryingId -> 1)
    // no member denies a film the cluster's pool carries: all of them vote it
    votes(denying, other).map(_._2) shouldBe Seq(2, 2)
  }

  it should "let the rest vote the film only when their own pooled facts carry it" in {
    // a bare billing beside one pinned as never the 2026 film though its facts are that film's: the rest is the bare
    // billing, which takes the film on its title and the ranking alone, carrying no fact of its own
    val (bare, pinned) = (listed("Sense and Sensibility", 0 until 1), listed("Sense and Sensibility", 1 until 2, Some(2026), Some("Oakley")))
    val family  = new Family(bare ++ pinned, Seq(F(1, "Sense and Sensibility", 2026, "Oakley", 120, 50.0), F(2, "Sense and Sensibility", 1995, "Ang Lee", 135, 5.0)),
      pins = Seq(Pin(pinned.map(_.key), PinClaim.NeverFilm(TmdbId(1)), "spec", "another film", java.time.Instant.EPOCH)))
    val cluster = Seq(family.node(bare.head), family.node(pinned.head))
    val scope   = family.stages.families.scopeOf(cluster.head)
    family.voting.vote(cluster.take(1), scope).map(_._2._1) shouldBe Seq(TmdbId(1))
    family.voting.vote(cluster, scope) shouldBe empty
  }

  it should "not be split when the cluster's pooled facts do not carry the film" in {
    // one carrying billing beside one stating a year no record has: the pool's facts are half the denier's
    val (carrying, denying) = (listed("Sense and Sensibility", 0 until 1, Some(2026), Some("Oakley")), listed("Sense and Sensibility", 1 until 2, Some(1990)))
    val family  = new Family(carrying ++ denying, sense)
    val cluster = Seq(family.node(carrying.head), family.node(denying.head))
    val scope   = family.stages.families.scopeOf(cluster.head)
    scope.pooled(cluster).headOption.map(best => (best.candidate.tmdbId, best.denied)) shouldBe Some((TmdbId(1), true))
    family.voting.vote(cluster, scope) shouldBe empty
    family.voting.vote(cluster.take(1), scope).map(_._2._1) shouldBe Seq(TmdbId(1))
  }

  // "Trzy kolory": a lecture credited to the director, its title naming none of his films
  private val colours = Seq(F(10, "Niebieski", 1993, "Krzysztof Kieslowski", 98, 5.0, searched = false),
    F(11, "Czerwony", 1994, "Krzysztof Kieslowski", 99, 4.0, searched = false), F(12, "Bialy", 1994, "Krzysztof Kieslowski", 91, 3.0, searched = false))

  private def lectureVotes(records: Seq[F], year: Option[Int], runtime: Option[Int]): Seq[(Int, Double)] = {
    val lecture = Seq(FilmTable.listing(uk(0), "Wyklad o kolorach", year, Some("Krzysztof Kieslowski"), runtime))
    val family  = new Family(lecture, records)
    val cluster = Seq(family.node(lecture.head))
    family.voting.vote(cluster, family.stages.families.scopeOf(cluster.head)).map { case (_, (film, probability)) => film.value -> probability }
  }

  "A cluster of members that took nothing alone" should "vote the film their pooled facts carry" in {
    // a year beside a runtime, each too little alone, both the director's 1994 film
    val (year, runtime) = (FilmTable.listing(uk(0), "Wyklad o kolorach", Some(1994), Some("Krzysztof Kieslowski")),
      FilmTable.listing(uk(1), "Wyklad o kolorach", None, Some("Krzysztof Kieslowski"), Some(101)))
    val family  = new Family(Seq(year, runtime), colours)
    val cluster = Seq(family.node(year), family.node(runtime))
    val scope   = family.stages.families.scopeOf(cluster.head)
    cluster.flatMap(scope.takenAlone) shouldBe empty
    family.voting.vote(cluster, scope).map(_._2._1.value) shouldBe Seq(11, 11)
  }

  "A film only a credited director's filmography reached" should "be voted only when every rival's facts fit worse and its calibration rates lower" in {
    lectureVotes(colours, Some(1993), Some(98)).map(_._1) shouldBe Seq(10)
    // two films alike in every fact the listing states cannot be told apart by it
    val twins = colours :+ F(13, "Niebieski II", 1993, "Krzysztof Kieslowski", 98, 5.0, searched = false)
    lectureVotes(twins, Some(1993), Some(98)) shouldBe empty
  }

  it should "be voted beside a rival its facts fit equally that the calibration rates lower" in {
    // "Niebieskim" inflects the film's title without naming it (no veto of the director's other 1993 film beside it), and
    // the little-known "Kolor" fits the lecture's facts exactly as well: only the ranking prior rates it lower
    val lecture = FilmTable.listing(uk(0), "Wyklad o Niebieskim", Some(1993), Some("Krzysztof Kieslowski"), Some(98))
    val family  = new Family(Seq(lecture), Seq(F(10, "Niebieski", 1993, "Krzysztof Kieslowski", 98, 5.0, searched = false),
      F(13, "Kolor", 1993, "Krzysztof Kieslowski", 98, 0.3, searched = false)))
    val cluster = Seq(family.node(lecture))
    family.voting.vote(cluster, family.stages.families.scopeOf(cluster.head)).map(_._2._1.value) shouldBe Seq(10)
  }

  // the director's 1994 film rated highest, though his little-known 1993 one fits the lecture's facts better
  private val fitsBetter = Seq(F(10, "Niebieski", 1993, "Krzysztof Kieslowski", 110, 5.0, searched = false),
    F(13, "Kolor", 1993, "Krzysztof Kieslowski", 98, 0.3, searched = false), F(11, "Czerwony", 1994, "Krzysztof Kieslowski", 99, 4.0, searched = false))

  it should "not be voted when one rival fits better, however many fit worse" in {
    lectureVotes(fitsBetter, Some(1993), Some(98)) shouldBe empty
    // a rival fitting worse and rated lower beside it changes nothing
    lectureVotes(fitsBetter :+ F(12, "Bialy", 1993, "Krzysztof Kieslowski", 104, 0.2, searched = false), Some(1993), Some(98)) shouldBe empty
  }

  "A film a member's own title search returned" should "be voted though a rival the walk reached fits the facts better" in {
    val returned = fitsBetter.map(f => if (f.id == 11) f.copy(title = "Czerwony wyklad o kolorach", searched = true) else f)
    lectureVotes(returned, Some(1993), Some(98)).map(_._1) shouldBe Seq(11)
  }

  "A film one member's title names" should "be voted for the whole cluster, though the others' titles name none" in {
    val lecture = FilmTable.listing(uk(0), "Wyklad o kolorach", Some(1993), Some("Krzysztof Kieslowski"), Some(98))
    val red     = FilmTable.listing(uk(1), "Czerwony", Some(1993), None, Some(98))
    val family  = new Family(Seq(lecture, red), fitsBetter.map(f => if (f.id == 11) f.copy(searched = true) else f))
    val cluster = Seq(family.node(lecture), family.node(red))
    family.voting.vote(cluster, family.stages.families.scopeOf(cluster.head)).map(_._2._1.value) shouldBe Seq(11, 11)
  }
}
