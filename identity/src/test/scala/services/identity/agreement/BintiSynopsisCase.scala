package services.identity.agreement

import models.{ImdbId, TmdbId}
import services.identity.IdentityLookups
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ProseWords, VoterFamily}

/** PL Janosik "edukacja MH: Binti" (identity-unmatched capture): IMDb, Wikidata and Filmweb agree on Shamte's 2021 film; the
 *  venue's page describes Migom's 2019 one -- a girl in Belgium who meets Elias. The synopsis refusing an agreement, as
 *  AgreementStageSpec reads it and LateInputEquivalenceSpec answers it late. */
object BintiSynopsisCase {
  val shamte: Film = Film("Binti", Some("Binti"), Nil, Some(2021), Some(98), Some(Seq("Seko Shamte")), None, None)
  val migom: Film  = Film("Binti", Some("Binti"), Nil, Some(2019), Some(90), Some(Seq("Frederike Migom")), None, None)

  /** What each agreeing family holds: Shamte's film. */
  val records: Seq[(VoterFamily, Map[String, SourceRecord])] = Seq(
    VoterFamily.Imdb    -> Map("tt11867140" -> SourceRecord(shamte, Map("imdb" -> "tt11867140"))),
    VoterFamily.Wiki    -> Map("Q108940090" -> SourceRecord(shamte, Map("imdb" -> "tt11867140", "tmdb" -> "855156"))),
    VoterFamily.Filmweb -> Map("10016218" -> SourceRecord(shamte)))

  /** The TMDB film an IMDb id names: Shamte's. */
  def tmdbOf(imdb: ImdbId): Answer[Option[TmdbId]] = Answer.Known(Option.when(imdb == ImdbId("tt11867140"))(TmdbId(855156)))

  private val page = "Binti, nastoletnia imigrantka nielegalnie mieszkająca w Belgii, nie pamięta Konga. Gdy poznaje Eliasa, młodego obrońcę praw zwierząt."
  private val overviews = Map(
    855156 -> "Four Tanzanian women are unknowingly connected through their ability to persevere extreme hardships in the city of Dar-es-Salaam.",
    577285 -> "Binti is a 12-year-old girl of Congolese origin. Binti meets Elias and befriends her, so they can stay in Belgium.")

  /** TMDB's two "Binti"s, the TMDB description of each film `described`, and the venue's page. */
  def lookups(described: Int => Boolean = _ => true): IdentityLookups = new IdentityLookups {
    def hasDetail(listing: Listing): Boolean = true
    def detail(listing: Listing) = Answer.Known(Some(DetailFacts(None, Nil, None, None, synopsis = Some(page))))
    def candidates(query: CandidateQuery) = query match {
      case CandidateQuery.Title(title) if title.equalsIgnoreCase("Binti") =>
        Answer.Known(Seq(Hit(TmdbId(855156), "Binti", Some("Binti"), Some(2021), 1.5), Hit(TmdbId(577285), "Binti", Some("Binti"), Some(2019), 1.1)))
      case _ => Answer.Known(Nil)
    }
    def film(tmdbId: TmdbId) = Answer.Known(Map(TmdbId(855156) -> shamte, TmdbId(577285) -> migom).get(tmdbId))
    override def overview(tmdbId: TmdbId) = Answer.Known(overviews.get(tmdbId.value).filter(_ => described(tmdbId.value)).map(text => ProseWords.ofDescription(Seq(text))))
  }
}
