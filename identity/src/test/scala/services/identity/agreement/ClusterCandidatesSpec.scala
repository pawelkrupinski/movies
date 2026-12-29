package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, NoFilmLookups}
import ratchets.testsupport.ThePoint.thePoint

import scala.collection.mutable

/** The candidates a cluster's evidence reaches, kept between applies ([[ClusterCandidates]]): what filed since a version
 *  is read once an apply, however many clusters checked at it that apply meets, and again in the next. */
class ClusterCandidatesSpec extends AnyFlatSpec with Matchers {
  "the filings since a version" should "be read once a pass by the candidates it keeps, and again in the next pass" in {
    val asked   = mutable.Buffer.empty[Long]
    val changes = new AnswerChanges { def changedSince(version: Long): Option[Set[String]] = { asked += version; Some(Set.empty) } }
    val pipeline = PinnedStage(HeldFamilyAnswers.silent, NoFilmLookups, new InMemoryAgreementVerdicts, changes = changes).pipeline
    val listings = Seq(FilmTable.listing(KinoMuza, "Lalka"))
    def pass(version: Long)(clusters: String*): Unit = {
      pipeline.opened(version, AgreementStage.Apply.Later)
      clusters.foreach(id => pipeline.candidates.clusters.read(id, 7L, listings))
    }
    pass(1)("first", "second")      // read afresh and checked at version 1: no filing asked
    pass(2)("first")                // checked at 1, read at 2: the filings since 1 asked
    val afterSecond = asked.toSeq
    pass(3)("second")               // checked at 1 still, read at 3 in a pass of its own: the filings since 1 asked again
    thePoint {
      (afterSecond, asked.toSeq) shouldBe ((Seq(1L), Seq(1L, 1L)))
    }
  }
}
