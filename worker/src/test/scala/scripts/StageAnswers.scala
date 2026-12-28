package scripts

import models.Country
import services.identity.*

import services.identity.agreement.{AgreementStage, AgreementStageComposition}
import tools.CatalogueFill
import tools.OlderRefTypes.FilmIds.{RefImdbId, RefTmdbId}

import java.util.concurrent.ConcurrentHashMap
import scala.annotation.nowarn
import scala.jdk.CollectionConverters.*
import scala.util.Try
import scala.util.control.NonFatal

/**
 * What one SETTLED agreement stage reads its answers from, and how its open questions get answered: the family answers
 * filed in `docs` first (a [[FamilyAnswerStore]] over them, keyed as production's `identity_family_answers`), the
 * [[StageAnswers.Sources]] for the rest — a recording's sites (`IdentityDrift.recorded`), or the real sites asked live
 * (`services.identity.WhatIfAnswers`). The sources differ only at that seam: every question is asked, filed, attempted
 * and given up on here, as production's queue and memory do it.
 */
@nowarn("msg=unused import")
open class StageAnswers(answering: StageAnswers.Sources, docs: StageAnswers.Documents, clock: java.time.Clock,
                   /** An IMDb id's TMDB film as a store holds its find, ahead of the sources' ([[IdentityDrift.WholeLookups.found]]). */
                   found: RefImdbId => Option[Option[RefTmdbId]]) {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*
  // VoterFamily, in either package a ref keeps it: services.identity.agreement before 2026-11-20, services.identity since.
  import services.identity.agreement.*

  val store     = services.identity.OlderRefs.familyAnswerStore[FamilyAnswerStore](docs, clock)
  val posters   = new PosterAnswerStore(store, clock)
  val catalogue = new CatalogueFill(store, clock, answering.fetch)
  private val hashing = new PosterHashing(new services.sharecards.EgressPosterDownload(answering.fetch), new services.sharecards.VipsPosterShrinker(binary = None),
    answering.posterImages, answering.country.language.getLanguage)
  private val failures = new ConcurrentHashMap[(VoterFamily, String), Integer]()
  /** The catalogue questions whose ask failed, and how often: the family questions' [[failures]] for the catalogue, as
   *  production's memory records any failed ask (`AgreementAsker.asking` -> `QuestionMemory.failed`). Without it a
   *  question the recording cannot answer (a Wikidata id it never met: a gap, read as `{}`) was never attempted, its
   *  cluster never settled, and every settle ran its 60 rounds (Identity family explorer #5, DE). */
  private val catalogueFailures = new ConcurrentHashMap[CatalogueQuestion, Integer]()
  /** The family questions an ask of this stage filed: answered, given up on by nothing. */
  private val answered = ConcurrentHashMap.newKeySet[(VoterFamily, String)]()
  /** How many attempts were marked: production's memory's marks (`QuestionMemory.marks`), which the stage reads to
   *  tell an attempt since its last apply. */
  private val marks = new java.util.concurrent.atomic.AtomicLong
  /** What a round tried to answer and could not: attempted, as production's memory records a failed ask — a cluster
   *  waiting on it settles ([[AgreementStage.settles]]). An answer filed is attempted by itself. */
  def attempted(question: Question): Boolean = question match {
    case Question.Family(family, asked) => failures.containsKey((family, asked))
    case Question.Catalogue(asked)      => catalogueFailures.containsKey(asked)
    case _                              => false
  }
  /** Asked and come to an outcome -- answered (filed, or a durable non-answer) or failed: production's memory's
   *  `attempted`, what the model's input gate waits on (`IdentityDrift.Worker`). */
  def tried(question: Question): Boolean = question match {
    case Question.Family(family, asked) =>
      answered.contains((family, asked)) || failures.containsKey((family, asked)) || released.contains((family, asked))
    case Question.Catalogue(asked)      => catalogueFailures.containsKey(asked)
    case _                              => false
  }
  /** Answered or given up on, as production's memory reads it (`QuestionMemory.givenUp`): a family question that
   *  failed fewer than [[tools.AgreementQuestionRounds.Attempts]] times in a row is in its backoff, and a take settled
   *  past it is Pending until it is filed or unreachable (the owner, 2026-10-31). */
  def givenUp(question: Question): Boolean = question match {
    case Question.Family(family, asked) => StageAnswers.givenUp(answered.contains((family, asked)), Option(failures.get((family, asked))).map(_.intValue))
    case Question.Catalogue(asked)      => StageAnswers.givenUp(answered = false, Option(catalogueFailures.get(asked)).map(_.intValue))
    case _                              => true
  }
  def unreachable: Set[(VoterFamily, String)] = failures.asScala.filter(_._2 >= tools.AgreementQuestionRounds.Attempts).keySet.toSet
  /** The catalogue questions given up on as unreachable: asked no more, as [[unreachable]]'s family questions. */
  def unreachableCatalogue: Set[CatalogueQuestion] =
    catalogueFailures.asScala.filter(_._2 >= tools.AgreementQuestionRounds.Attempts).keySet.toSet
  def tmdbOf(imdb: RefImdbId): Answer[Option[RefTmdbId]] = found(imdb).fold(answering.find(imdb))(Answer.Known(_))
  def stage(lookups: IdentityLookups, verdicts: services.identity.agreement.AgreementVerdicts, budgets: Boolean,
            keys: services.identity.agreement.AgreementKeys = new services.identity.agreement.InMemoryAgreementKeys,
            askNow: AgreementStage.AskNow = AgreementStage.AskNow.Never,
            /** What the stage reads its answers' changes from: the store's own, or over them the index of per-search
             *  filings a harness stage routes its searches' filings by (`IdentityDrift.Worker`). */
            changes: AnswerChanges = store): AgreementStage =
    AgreementStageComposition(AgreementStageComposition.Sources(answering.families.map(f => f -> store.answers(f)).toMap,
      venuePages = lookups, tmdb = lookups, tmdbOf = tmdbOf, stored = verdicts, clock = clock, normalizer = answering.normalizer,
      // the wiring's agreement policy by name: it moved from IdentityProjectionWiring to AgreementWiring (2026-11-20),
      // and this tool file compiles into refs from before
      identities = services.identity.OlderRefs.call(services.identity.OlderRefs.projectionWiring, "identities", answering.country.code)
        .get.asInstanceOf[Seq[VoterFamily]],
      listedOn = services.identity.OlderRefs.call(services.identity.OlderRefs.projectionWiring, "listedOn", answering.country.code)
        .get.asInstanceOf[Option[VoterFamily]], changes = changes, posters = posters,
      catalogue = catalogue.answers, attempted = attempted, givenUp = givenUp, attemptsMarked = Some(() => marks.get), keys = keys),
      AgreementStageComposition.Effects(askNow = askNow), overrides = if budgets then Set.empty else Set(AgreementStageComposition.Override.Unbudgeted))
  /** The family questions the stage's last apply left open, none given up as unreachable. */
  def askable(stage: AgreementStage): Set[(VoterFamily, String)] =
    Question.families(stage.wanted) -- unreachable
  /** Whether the stage's last apply left something to answer. */
  def open(stage: AgreementStage): Boolean =
    askable(stage).nonEmpty || askableCatalogue(stage).nonEmpty || stage.wanted.exists { case Question.Poster(_) => true; case _ => false }
  /** The catalogue questions the stage's last apply left open, none given up as unreachable. */
  def askableCatalogue(stage: AgreementStage): Set[CatalogueQuestion] =
    stage.wanted.collect { case Question.Catalogue(q) => q } -- unreachableCatalogue
  /** What the stage's last apply left open, for a settle round's line. */
  def described(stage: AgreementStage): String =
    s"${askable(stage).size} question(s), ${stage.wanted.count(_.isInstanceOf[Question.Poster])} poster(s), " +
      s"${askableCatalogue(stage).size} catalogue question(s) open, backlog ${stage.backlog}"
  /** One round of the queue's work: the stage's open questions answered — a held filed answer released, the rest
   *  asked of the sources — its posters hashed and its catalogue questions filed. */
  def answer(stage: AgreementStage, release: String => Boolean): Unit = {
    val open = StageAnswers.asks(store, askable(stage).toSeq, release)
    tools.ConcurrentAsks.each(stage.wanted.toSeq.collect { case Question.Poster(q) => q }, atOnce = 8)(q => posters.file(q, Try(hashing.of(q)).getOrElse(Nil)))
    fileCatalogue(askableCatalogue(stage))
    file(open)
  }
  /** `questions` asked of the catalogue and filed; each whose ask failed marked attempted, as a failed family ask is. */
  def fileCatalogue(questions: Iterable[CatalogueQuestion]): Unit = {
    val failed = catalogue.failedOf(questions)
    failed.foreach(question => catalogueFailures.merge(question, 1, (a, b) => a + b))
    if failed.nonEmpty then { val _ = marks.incrementAndGet() }
  }
  /** The family questions a stage asks INLINE ([[AgreementStage.AskNow]]): answered before its apply reads them again,
   *  as the worker's inline asks answer them ([[services.agreementasks.InlineFamilyAsks]]) — else a take the worker
   *  reads its answers for at its first apply waited here for the queue's next round, served the model's film meanwhile. */
  def inline(release: String => Boolean): AgreementStage.AskNow = (questions, _) => fileNow(questions, release)
  /** `questions`' family questions answered now -- a held filed answer released, the rest asked of the sources: an
   *  inline ask's, and the input gate's asks ahead of the queue (`IdentityDrift.Worker`). */
  def fileNow(questions: Set[Question], release: String => Boolean): Unit = {
    val open = (Question.families(questions) -- unreachable).toSeq.sortBy { case (f, q) => (f.ordinal, q) }
    // a question whose held filed answer `release` files is answered by that answer: attempted, as the worker's memory has it
    file(StageAnswers.asks(store, open, release, onReleased = question => { released.add(question); () }))
  }
  /** The family questions a [[fileNow]] answered by releasing their held filed answer. */
  private val released = ConcurrentHashMap.newKeySet[(VoterFamily, String)]()
  /** One family question filed as a round files it, unless the store holds it already: what a sub-population's
   *  settle asked, read again alone ([[services.identity.agreement.FamilyFinalReads.AnswerOracle]]). */
  def fileOne(family: VoterFamily, asked: String): Unit =
    if store.wanted(FamilyAnswerStore.questionId(family, asked)) then file(Seq(family -> asked))
  private def file(open: Seq[(VoterFamily, String)]): Unit =
    tools.ConcurrentAsks.inLanes(open.groupBy(_._1).values, 4) { case question @ (family, asked) =>
      try { FamilyAnswerFiling.file(store, family, answering.sources(family), asked); answered.add(question); () }
      catch { case NonFatal(_) => failures.merge(question, 1, (a, b) => a + b); marks.incrementAndGet(); () }
    }
}

@nowarn("msg=unused import")
object StageAnswers {
  import services.identity.vocabulary.*
  import services.identity.measures.*
  // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
  // 2026-11-18, services.identityadapters since).
  import services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*
  // VoterFamily, in either package a ref keeps it: services.identity.agreement before 2026-11-20, services.identity since.
  import services.identity.agreement.*

  /** The store the family answers are filed in (a type alias: the constructor's signature sits outside both scopes). */
  type Documents = TmdbDocuments

  /** Where a stage's open questions are asked: the country's families and their sites, the fetch posters and the
   *  catalogue are read through, and TMDB's finds and posters. A recording's (`IdentityDrift.recorded`) or the live
   *  sites' (`services.identity.WhatIfAnswers`); a family missing from `sources` is a failed ask. */
  trait Sources {
    def country: Country
    def normalizer: services.titles.TitleNormalizer
    def families: Seq[VoterFamily]
    def sources: Map[VoterFamily, FamilySource]
    def fetch: tools.HttpFetch
    def posterImages(tmdbId: RefTmdbId): Seq[clients.TmdbClient.PosterImage]
    def find(imdb: RefImdbId): Answer[Option[RefTmdbId]]
  }

  /** The replay's give-up of a family question, as production's memory's (`QuestionMemory.givenUp`): answered, never
   *  failed, or failed [[tools.AgreementQuestionRounds.Attempts]] times -- unreachable. One failed fewer times is in its
   *  backoff, and a take settled past it is Pending (the owner, 2026-10-31). */
  def givenUp(answered: Boolean, failures: Option[Int]): Boolean =
    answered || failures.forall(_ >= tools.AgreementQuestionRounds.Attempts)

  /** Which of the family questions `open` a round asks the sources: none `release` files (a held filed answer),
   *  nor one whose answer the store holds fresh — skipped, as production's asker skips it
   *  ([[services.agreementasks.AgreementAsker]], `Fresh`). A wait lists the gaps it met while their answers were
   *  held, and keeps listing them once filed; asked again, the recording's answer replaced the filed one, which no whole
   *  resolve ever reads (PL "LALKA / DOLLY", seed 2, run 3154: RT's filed "Lalka Dolly" search read again as no hits). */
  def asks(store: FamilyAnswerStore, open: Seq[(VoterFamily, String)], release: String => Boolean,
           /** Told each question `release` answered. */
           onReleased: ((VoterFamily, String)) => Unit = _ => ()): Seq[(VoterFamily, String)] =
    open.filter { case asked @ (family, question) =>
      val id = FamilyAnswerStore.questionId(family, question)
      if release(id) then { onReleased(asked); false } else store.wanted(id)
    }

  /** Applies until the stage asks nothing and holds no backlog — answering between applies: what a round could not
   *  answer is attempted, and the clusters waiting on it settle as production's do. */
  def settle(stage: AgreementStage, apply: () => Resolution, answers: StageAnswers, clock: tools.MutableClock, release: String => Boolean,
             rounds: Int = 60, log: Boolean = true): Resolution = {
    var now = apply()
    var n   = 0
    def quiet = !answers.open(stage) && !stage.backlog
    while !quiet && n < rounds do {
      n += 1
      if log then System.err.println(s"[identity-drift] settle round $n: ${answers.described(stage)}")
      answers.answer(stage, release); clock.advance(java.time.Duration.ofMinutes(1)); now = apply()
    }
    if !quiet then System.err.println(s"[identity-drift] the stage did not settle in $rounds rounds: ${answers.described(stage)}")
    now
  }

}
