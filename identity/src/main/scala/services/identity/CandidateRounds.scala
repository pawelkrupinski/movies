package services.identity

import models.TmdbId
import services.identity.measures.{Evidence, EvidenceNode, Listing}
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, NodeId, PinConstraints, TitleDecorations}

/** Stage A's answers, gathered from `source` in ROUNDS before anything decides (docs/design/resolver-answer-snapshot.md):
 *  the listings' venue pages, then every node's searches, then the record of every hit -- each round one
 *  [[AnswerSource.fetch]], its questions a pure function of the listings and the rounds before it. What
 *  [[CandidateGeneration]] decides over. */
private[identity] final class CandidateRounds(source: AnswerSource, pins: PinConstraints, decorations: TitleDecorations) {
  /** The rounds over `ordered`, the listings in the order they are walked: a region's evidence is its `corpus`'s where
   *  the corpus holds the listing. */
  def of(ordered: Seq[Listing], corpus: Option[CorpusContext]): CandidateRounds.Gathered = {
    val pages     = source.fetch(AnswerSource.Questions(pages = ordered))
    val nodes     = nodesOf(ordered, pages, corpus)
    val queriesOf = nodes.map(node => node.id -> CandidateQueries.of(node.evidence)).toMap
    val asked     = queriesOf.values.flatten.toSeq.distinct.sorted
    val searched  = pages ++ source.fetch(AnswerSource.Questions(searches = asked))
    val records   = source.fetch(AnswerSource.Questions(records = recordsAsked(queriesOf, searched.searches)))
    CandidateRounds.Gathered(nodes, queriesOf, asked, searched ++ records, source.numbersFilmsByTmdbId)
  }

  /** Round 1's reading: each listing's evidence -- the corpus's, where it holds the listing, else its own merged with
   *  its venue page -- and the listings with identical evidence as one node. A pinned listing is a node of its own kind:
   *  identical evidence under different pins is not one question any more. */
  def nodesOf(ordered: Seq[Listing], pages: AnswerSnapshot, corpus: Option[CorpusContext]): Seq[EvidenceNode] =
    ordered.map(listing => listing -> corpus.flatMap(_.evidenceOf(listing)).getOrElse(
        Evidence.of(listing, pages.page(listing).flatten.flatMap(_.answered.flatten), decorations)))
      .groupBy { case (listing, evidence) => CandidateGeneration.nodeKey(listing, evidence, pins) }.values.toSeq
      .collect { case group @ ((_, evidence) +: _) => new EvidenceNode(evidence, group.map(_._1).sorted) }
      .sortBy(_.id)

  /** Round 3's questions: the film every answered search names, each once, sorted. */
  private def recordsAsked(queriesOf: Map[NodeId, Seq[CandidateQuery]], answers: Map[CandidateQuery, Answer[Seq[Hit]]]): Seq[TmdbId] =
    queriesOf.values.flatten.flatMap(query => answers(query).answered.getOrElse(Nil)).map(_.tmdbId).toSeq.distinct.sorted
}

private[identity] object CandidateRounds {
  /** What the rounds gathered: the nodes the listings make, each node's searches, every search asked (sorted), and the
   *  answers -- with how the source numbers its films. */
  final case class Gathered(nodes: Seq[EvidenceNode], queriesOf: Map[NodeId, Seq[CandidateQuery]], asked: Seq[CandidateQuery],
                            snapshot: AnswerSnapshot, numbersFilmsByTmdbId: Boolean)
}
