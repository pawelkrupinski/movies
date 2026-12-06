package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, IdentityMeasures, ListingShape, MeasuredListing}
import services.identity.vocabulary.{PinConstraints, TitleDecorations}
import services.titles.{TitleContainment, TitleNormalizer}
import services.titles.billing.DecorationWords
import tools.{Equivalence, UnmatchedClusters}

/**
 * The listing text forms' equivalence phase (docs/design/listing-text-forms.md, stage 1): every (listing, film) pair the
 * resolve scores over the five unmatched-cluster captures and every drift slice is read by the measures that now take
 * each side's works, edition words and title words once ([[measures.WorkMeasures.ListingWorks]],
 * [[measures.WorkMeasures.FilmWorks]], [[MeasuredListing.editionWords]], [[Film.titleWords]]) and by a copy of them as
 * they read the titles per pair before (frozen below) -- every answer byte-identical. The copy and this spec go once the
 * stage has landed.
 */
class TitleWorksEquivalenceSpec extends AnyFlatSpec with Matchers {
  import TitleWorksEquivalenceSpec.*

  "every scored (listing, film) pair of the captures and drift slices" should "be read alike by the once-read forms and the per-pair copy" in {
    val captures = models.Country.all.map(UnmatchedClusters.fixturePath).filter(java.nio.file.Files.exists(_)).map(UnmatchedClusters.read)
    captures.size shouldBe 5
    val stages = captures.map(capture => () => new ResolveStages(capture.listings, new UnmatchedClusters.Replay(capture),
        TitleNormalizer.forCountry(capture.country), IdentityCalibration.resolver, IdentityResolver.Mutation.None, PinConstraints(Nil),
        TitleDecorations.resolver)) ++
      scripts.IdentityDriftSlicesSpec.AllSlices.map { dir => () =>
        val corpus = FamilyConvergence.sliceCorpus(dir, "")
        new ResolveStages(corpus.listings, corpus.lookups, corpus.reads.normalizer, IdentityCalibration.resolver, IdentityResolver.Mutation.None,
          PinConstraints(Nil), TitleDecorations.resolver)
      }
    val pairs = stages.flatMap { build =>
      val resolve = build()
      val nodes   = resolve.generation.nodes
      val own     = nodes.flatMap(resolve.families.scoredOf)
      val pooled  = nodes.groupBy(resolve.families.scopeOf).toSeq.flatMap { case (scope, members) => scope.pooled(members) }
      (own ++ pooled).map(scored => (scored.listing, scored.candidate.film))
    }.distinct
    val verdict = Equivalence.assertEquivalent(pairs, frozen, current, minimum = 10000,
      show = (pair: (MeasuredListing, Film)) => s"${pair._1.rawTitle.getOrElse(pair._1.title)} / ${pair._2.titled}")
    info(s"${verdict.compared} pairs, ${verdict.distinct} distinct readings")
  }
}

object TitleWorksEquivalenceSpec {
  private type Pair = (MeasuredListing, Film)

  private def current(pair: Pair): Seq[String] = {
    val (l, f) = pair
    Seq(s"titleIsWorkOf ${IdentityMeasures.titleIsWorkOf(l, f)}", s"originalTitleIsWorkOf ${IdentityMeasures.originalTitleIsWorkOf(l, f)}",
      s"billsWorkOf ${IdentityMeasures.billsWorkOf(l, f)}", s"billsWorksOfTwoTitles ${IdentityMeasures.billsWorksOfTwoTitles(l, f)}",
      s"sharesWork ${IdentityMeasures.sharesWork(l, f)}", s"billsAnEdition ${DecorationWords.editionBilled(l.editionWords, f.titleWords)}",
      s"showsOwnRecord ${ListingShape.showsOwnRecord(l.rawTitle.getOrElse(l.title), f)}")
  }

  private def frozen(pair: Pair): Seq[String] = {
    val (l, f) = pair
    Seq(s"titleIsWorkOf ${Frozen.workNamedBy(l.ownTitles, f)}", s"originalTitleIsWorkOf ${Frozen.workNamedBy(l.originalTitle.toSeq, f)}",
      s"billsWorkOf ${Frozen.workNamedBy(l.ownTitles.flatMap(Frozen.leadingWork), f)}", s"billsWorksOfTwoTitles ${Frozen.billsWorksOfTwoTitles(l, f)}",
      s"sharesWork ${Frozen.sharesWork(l, f)}", s"billsAnEdition ${Frozen.billsAnEdition(l.ownTitles, f.titles)}",
      s"showsOwnRecord ${Frozen.showsOwnRecord(l.rawTitle.getOrElse(l.title), f)}")
  }

  /** The measures as they read each pair's titles before, frozen. */
  private object Frozen {
    import IdentityMeasures.key
    private val SubtitleDash = """\s+[-–—]\s+""".r
    private def workOf(t: String): Option[String] =
      SubtitleDash.findFirstMatchIn(t).map(m => t.substring(0, m.start).trim).filter(w => TitleContainment.tokens(w).sizeIs >= 2)
    def workNamedBy(titles: Seq[String], f: Film): Option[Int] = {
      val own = titles.map(key).filter(_.nonEmpty).toSet
      f.ownTitles.flatMap(leadingWork).find(w => own(key(w))).map(w => TitleContainment.tokens(w).size)
    }
    def billsWorksOfTwoTitles(l: MeasuredListing, f: Film): Boolean = {
      val works = f.titles.map(title => workOf(title).map(key).getOrElse(""))
      l.ownTitles.exists { own =>
        SubtitleDash.split(own).toSeq.map(key) match {
          case Seq(first, second) if first.nonEmpty && second.nonEmpty && first != second =>
            val (a, b) = (works.indexOf(first), works.indexOf(second))
            a >= 0 && b >= 0 && a != b
          case _ => false
        }
      }
    }
    private val WorkSubtitle = """\s*[,:]\s+|\s+[-–—]\s+""".r
    def leadingWork(t: String): Option[String] = WorkSubtitle.findFirstMatchIn(t).map(m => t.substring(0, m.start).trim)
    def sharesWork(l: MeasuredListing, f: Film): Boolean = {
      val works = f.ownTitles.flatMap(workOf).map(key).toSet
      l.ownTitles.flatMap(workOf).map(key).exists(works)
    }
    def billsAnEdition(titles: Seq[String], filmTitles: Seq[String]): Boolean = {
      val filmWords = filmTitles.iterator.flatMap(TitleContainment.tokens).toSet
      titles.iterator.flatMap(TitleContainment.tokens).exists(word => DecorationWords.EditionWords(word) && !filmWords(word))
    }
    private val ShowWords = ListingShape.ShowWords
    def showsOwnRecord(billed: String, film: Film): Boolean =
      film.titles.exists(title => TitleContainment.tokens(title).exists(ShowWords)) &&
        TitleContainment.tokens(billed).exists(word => ShowWords(word))
  }
}
