package services.identity.vocabulary

import models.{ListingKey, TmdbId}

/**
 * One thing a decision depends on, as its RECEIPT names it: every external read is a [[Question]], read in one of the
 * ways the decision reads it — a family's answer, whether the question memory holds an attempt of it, a lookup through
 * the venues' store or TMDB's lookups (a film's record read for its facts, its release day, its cast or its
 * description) — and the one input no question answers, the year. A receipt is `Map[Dependency, Long]`: each dependency
 * with the digest of what the decision read of it, nothing there yet too (docs/design/identity-no-drift.md).
 *
 * It names its dependency only: what the outcome MEANS is the reader's. The one codec ([[Dependency.encode]],
 * [[Dependency.parse]]) is what a receipt is stored and fed by — total both ways, a stored id no dependency has kept as
 * [[Dependency.Unparsed]], which never stands.
 */
enum Dependency derives CanEqual {
  /** A question's answer, as the store filing it holds it: a family's question ([[Question.Family]]). */
  case Answer(question: Question.Family)
  /** Whether the question memory holds an attempt of `question` (the settle rule reads it: an attempt is evidence of no
   *  answer). */
  case Attempted(question: Question)
  /** `question` as a lookup through `via` reads it: a search ([[Question.Candidate]]), a venue's detail page
   *  ([[Question.VenuePage]]), or one `aspect` of a film's TMDB record ([[Question.FilmRecord]]). */
  case Lookup(via: Dependency.Via, aspect: Dependency.Aspect, question: Question)
  /** A question asked, read again when its answer is filed — a correction's posters, finds and family questions. */
  case Asked(question: Question)
  /** The year a release is read as current by. */
  case Year
  /** A stored id no dependency has (a receipt from before its form): read as moved, so what holds it never stands. */
  case Unparsed(id: String)

  /** The id a filing of what this dependency reads comes on the answers' changes as: a family's answer and a question
   *  asked by the question's own id ([[Question.id]]), a TMDB record (by any lookup of it) as its record's id, a TMDB
   *  search as its own ([[Dependency.searchId]], whichever lookups read it: docs/design/search-filing-ids.md). What nothing
   *  files is named by its encoding, which no filing matches. Held once made: the dirty index asks it of every kept
   *  receipt's every read on each apply a filing came before (`Memo.unfiled`), and making it afresh each time -- a
   *  search's id, a family question's -- was a quarter of a DE agreement tick's allocation (2026-12-03, 104 MB). */
  lazy val filing: String = this match {
    case Answer(Question.Family(family, text)) => Question.familyId(family, text)
    case Asked(question)  => question.id.getOrElse(Dependency.encode(this))
    case Lookup(_, _, Question.FilmRecord(film)) => Question.recordId(film)
    case Lookup(_, _, Question.Candidate(query)) => Dependency.searchId(query)
    case _                                       => Dependency.encode(this)
  }

  /** The kind of answer it reads, for a log line: a lookup's host, aspect and question kind (`lookup-tmdb-Answer-Candidate`),
   *  else its own case (`Answer`, `Asked`, `Year`). */
  def kindLabel: String = this match {
    case Lookup(via, aspect, question) => s"lookup-${via.label}-$aspect-${question.productPrefix}"
    case other                         => other.productPrefix
  }

  /** The question a read of an answer, an attempt or a lookup names (a re-read of it is asked again when it moves); none for
   *  a question merely asked, the year and an unparsed id. */
  def readQuestion: Option[Question] = this match {
    case Answer(question)       => Some(question)
    case Attempted(question)    => Some(question)
    case Lookup(_, _, question) => Some(question)
    case _                      => None
  }

  /** Is it a read of TMDB's that a filing of a record or a search comes as ([[filing]])? */
  def readsTmdb: Boolean = this match {
    case Lookup(_, _, Question.FilmRecord(_) | Question.Candidate(_)) => true
    case _                                                           => false
  }
}

object Dependency {
  /** Which lookups a [[Dependency.Lookup]] went through: the venues' store, or TMDB's (the store, else live). */
  enum Via(val label: String) derives CanEqual {
    case Venues extends Via("venues")
    case Tmdb   extends Via("tmdb")
  }
  /** Which of a question's answers a lookup read: the answer itself (a search's hits, a detail page, a film's record), or
   *  a film record's release day, cast or description. */
  enum Aspect {
    case Answer, Release, Cast, Overview
  }

  /** THE digest of what a read of any dependency saw, recorded and compared alike: every kind is read as an answer — a
   *  lookup's or a family's as it came, an attempt as [[AttemptMade]] or [[AttemptNotMade]], the year as [[yearRead]], nothing there yet as
   *  `Unknown` — and digested by its text. One function, so the form a receipt records is the form a re-read compares
   *  (docs/design/identity-no-drift.md, "One dependency index": the year recorded as its bare text never read equal).
   *  64 bits ([[tools.Digest.murmur64]]): stable across runs, as a stored digest must be. */
  def digest(answer: services.identity.vocabulary.Answer[?]): Long = tools.Digest.murmur64(answer.toString)
  /** A question attempted, as an [[Attempted]] read reads it. Its text is what the receipts already stored digest. */
  val AttemptMade: services.identity.vocabulary.Answer[String] = services.identity.vocabulary.Answer.Known("true")
  /** A question not attempted yet, as an [[Attempted]] read reads it. Its text is what the receipts already stored digest. */
  val AttemptNotMade: services.identity.vocabulary.Answer[String] = services.identity.vocabulary.Answer.Known("false")
  /** The year, as a [[Year]] read reads it. */
  def yearRead(year: Int): services.identity.vocabulary.Answer[String] = services.identity.vocabulary.Answer.Known(year.toString)
  /** What a read of a question none answered digests to: an answer filed no longer matches it. */
  val Unanswered: Long = digest(services.identity.vocabulary.Answer.Unknown)

  /** A search's own filing id: its question as a receipt names a TMDB lookup of it (`tmdb|candidates|<queryId>`) —
   *  [[Dependency.filing]]'s, the same whichever lookups read it. */
  def searchId(query: CandidateQuery): String = SearchPrefix + queryId(query)
  /** What every [[searchId]] begins with. */
  val SearchPrefix: String = s"${Via.Tmdb.label}|candidates|"
  /** The search a [[searchId]] names. */
  def searchOf(id: String): Option[CandidateQuery] = parse(id) match {
    case Lookup(Via.Tmdb, Aspect.Answer, Question.Candidate(query)) => Some(query)
    case _                                                         => None
  }

  /** A search as a receipt names it: its sort key with the kind's NUL a colon, readable in a stored receipt. */
  def queryId(query: CandidateQuery): String = replacedFirst(query.sortKey, '\u0000', ':')
  /** The search a [[queryId]] names. */
  def queryOf(id: String): Option[CandidateQuery] = CandidateQuery.fromSortKey(replacedFirst(id, ':', '\u0000'))
  /** `text` with its first `from` made `to`: no pattern compiled, as `replaceFirst` does on every call -- every kept
   *  receipt's searches are named so on each apply that files anything (DE 2026-12-03: a fifth of a quiet tick). */
  private def replacedFirst(text: String, from: Char, to: Char): String = {
    val at = text.indexOf(from.toInt)
    if at < 0 then text else { val chars = text.toCharArray; chars(at) = to; new String(chars) }
  }

  private val YearId    = "clock"
  private val TriedId   = "tried"
  private val AskedId   = "asked"
  private val Kinds     = Map("film" -> Aspect.Answer, "release" -> Aspect.Release, "cast" -> Aspect.Cast, "overview" -> Aspect.Overview)
  private val KindOf    = Kinds.map(_.swap)

  /** The one encoding of a dependency: a family's answer as its question's id (`<family>|<kind>|<text>`), an attempt as
   *  `tried|<question id>`, a question asked as `asked|<question id>`, a lookup as `<via>|<kind>|<argument>` (`detail`
   *  by the listing's stored key, `candidates` by [[queryId]], `film`/`release`/`cast`/`overview` by the TMDB id), the
   *  year as `clock`. The form receipts were stored under before they were typed, but a detail page's: by its listing's
   *  key, not its place among the cluster's. */
  def encode(dependency: Dependency): String = dependency match {
    case Answer(Question.Family(family, text)) => Question.familyId(family, text)
    case Attempted(question) => s"$TriedId|${question.id.getOrElse("?")}"
    case Asked(question)     => s"$AskedId|${question.id.getOrElse("?")}"
    case Year                => YearId
    case Unparsed(id)        => id
    case Lookup(via, aspect, question) => s"${via.label}|${lookupId(aspect, question)}"
  }
  /** A lookup's kind and argument, as [[encode]] writes them after its `via`. */
  private def lookupId(aspect: Aspect, question: Question): String = question match {
    case Question.VenuePage(listing) => s"detail|${ListingKey.serialised(listing)}"
    case Question.Candidate(query)   => s"candidates|${queryId(query)}"
    case Question.FilmRecord(film)   => s"${KindOf(aspect)}|$film"
    case other                       => s"?|${other.id.getOrElse("?")}"
  }

  /** The dependency `id` encodes ([[encode]]); one it does not, [[Unparsed]]. */
  def parse(id: String): Dependency = id.split("\\|", 3) match {
    case Array(YearId) => Year
    case Array(TriedId, rest*)  => Question.parse(rest.mkString("|")).fold(Unparsed(id))(Attempted(_))
    case Array(AskedId, rest*)  => Question.parse(rest.mkString("|")).fold(Unparsed(id))(Asked(_))
    case Array(label, kind, argument) => Via.values.find(_.label == label).fold(answerOrUnparsed(id))(lookupOf(_, kind, argument, id))
    case _ => answerOrUnparsed(id)
  }
  private def lookupOf(via: Via, kind: String, argument: String, id: String): Dependency = kind match {
    case "detail"     => ListingKey.parse(argument).fold(Unparsed(id))(key => Lookup(via, Aspect.Answer, Question.VenuePage(key)))
    case "candidates" => queryOf(argument).fold(Unparsed(id))(query => Lookup(via, Aspect.Answer, Question.Candidate(query)))
    case _            => (Kinds.get(kind), argument.toIntOption) match {
      case (Some(aspect), Some(film)) => Lookup(via, aspect, Question.FilmRecord(TmdbId(film)))
      case _                          => Unparsed(id)
    }
  }
  private def answerOrUnparsed(id: String): Dependency =
    Question.parse(id).collect { case family: Question.Family => Answer(family) }.getOrElse(Unparsed(id))
}
