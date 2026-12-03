package services.identity.agreement

import scala.collection.mutable

import services.identity.measures.{FallbackIds, Listing, PosterEvidence}
import services.identity.vocabulary.{Answer, PosterHash, PosterQuestion, Question}

/** The posters' answers a decision holds (`held`: [[PosterKeys]], whether one was given up on read of `held` itself),
 *  the question memory's say on each, and what a decision reads of them: a poster's answer by the settle rule
 *  ([[read]]), a cluster's venue posters' distances to its films ([[distances]]). */
final class PosterReading(val held: HeldAnswers) {
  import PosterKeys.{Film, Fresh, Venue}

  def venue(url: String): Answer[Option[PosterHash]]  = held(Venue(url))
  def film(tmdbId: Int): Answer[Seq[PosterHash]]      = held(Film(tmdbId))
  def fresh(question: PosterQuestion): Boolean        = held(Fresh(question))
  /** `question`'s answer read by the settle rule ([[Agreement.settledBy]]): one attempted and not answered fails. */
  def settled[A](question: Question, answer: Answer[A]): Answer[A] =
    Agreement.settledBy(asked => held(HeldAnswers.Attempted(asked)))(question, answer)

  /** The answers to `questions` held a round at once, with what reading each may read beside it: its freshness, and
   *  the question memory's say on it ([[read]]) -- a round, not three. */
  def hold(questions: Seq[PosterQuestion]): Unit =
    held.hold(questions.flatMap(question => Seq(answerKey(question), Fresh(question), HeldAnswers.Attempted(Question.Poster(question)))))

  /** `answer`, as held, to the poster `question`, the question noted in `asked` while it is `Unknown` or stale: a
   *  stale answer is read, and asked again; one attempted and not answered is read as `absent` (the settle rule, then
   *  [[Answer.failedAs]]). */
  def read[A](question: PosterQuestion, answer: Answer[A], absent: => A, asked: mutable.Set[Question]): Answer[A] = {
    if (answer == Answer.Unknown || !fresh(question)) asked += Question.Poster(question)
    settled(Question.Poster(question), answer).failedAs(absent)
  }

  /** The nearest each of the cluster's candidates (named by `candidates`) and `also`, the film the families agree on,
   *  comes to each of its venue posters -- none where no listing shows one, or there is no TMDB (`hasTmdb`); `Unknown`,
   *  each poster not hashed yet noted in `asked`, while one is not. Read over the posters held, each round of them held
   *  at once ([[hold]]). A candidate numbering another edition than a listing showing a poster is
   *  not compared ([[PosterEvidence.editionsApart]]), its record read by `recordOf`. */
  def distances(hasTmdb: Boolean, recordOf: Int => Option[services.identity.measures.Film])(
      id: String, digest: Long, listings: Seq[Listing], showing: Seq[Listing], also: Option[Int], asked: mutable.Set[Question],
      candidates: (String, Long, Seq[Listing]) => Seq[Int]): Answer[Seq[Map[Int, Option[Int]]]] = {
    val urls = PosterEvidence.urlsShown(showing)
    if (urls.isEmpty || !hasTmdb) Answer.Known(Nil)
    else {
      hold(urls.map(PosterQuestion.Venue(_)))
      val venue = urls.map(url => url -> read(PosterQuestion.Venue(url), this.venue(url), None, asked))
      if (venue.exists(_._2 == Answer.Unknown)) Answer.Unknown
      else {
        val shown: Seq[PosterHash] = venue.flatMap(_._2.answered.flatten)
        if (shown.isEmpty) Answer.Known(Nil)
        else filmDistances(id, digest, listings, showing, also, shown, asked, candidates, recordOf)
      }
    }
  }

  /** The nearest each candidate of the cluster `id` (at `digest`) and `also` come to each venue poster `shown`
   *  -- a candidate numbering another edition than a listing showing a poster left out; `Unknown`, each poster not hashed
   *  yet noted in `asked`, while one is not. */
  private def filmDistances(id: String, digest: Long, listings: Seq[Listing], shows: Seq[Listing], also: Option[Int], shown: Seq[PosterHash],
                            asked: mutable.Set[Question], candidates: (String, Long, Seq[Listing]) => Seq[Int],
                            recordOf: Int => Option[services.identity.measures.Film]): Answer[Seq[Map[Int, Option[Int]]]] = {
    val showing = shows.filter(_.poster.isDefined)
    def apart(film: Int) = recordOf(film).exists(record => showing.exists(PosterEvidence.editionsApart(_, record)))
    val films  = (candidates(id, digest, listings).filterNot(apart) ++ also.filterNot(FallbackIds.isFallback)).distinct
    hold(films.map(PosterQuestion.Film(_)))
    val filmHashes = films.map(film => film -> read(PosterQuestion.Film(film), this.film(film), Nil, asked))
    if (filmHashes.exists(_._2 == Answer.Unknown)) Answer.Unknown
    else Answer.Known(shown.map(poster => filmHashes.map { case (film, answer) => film -> PosterEvidence.nearest(Seq(poster), answer.answered.getOrElse(Nil)) }.toMap))
  }

  private def answerKey(question: PosterQuestion): PosterKeys.PosterKey[? <: Answer[?]] = question match {
    case PosterQuestion.Venue(url)   => Venue(url)
    case PosterQuestion.Film(tmdbId) => Film(tmdbId)
  }
}

object PosterReading {
  /** What `decide` comes to over the posters `source`'s answers hold and the question memory's say, each read of
   *  `source` once ([[HeldAnswers.decided]]): one unit of work's posters, read before it decides. */
  private[agreement] def decided[R](source: KeySource)(decide: PosterReading => R): R =
    HeldAnswers.decided[HeldAnswers.SourcedKey[?, KeySource], R](_.readIn(source))(held => decide(new PosterReading(held)))
}
