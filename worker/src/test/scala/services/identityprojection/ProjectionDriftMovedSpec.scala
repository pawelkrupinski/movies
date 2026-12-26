package services.identityprojection

import models.{ImdbId, KinoApollo, KinoMuza, Multikino, Rialto, CinemaCityKinepolis, MovieRecord, SourceData, Source}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a drift line says of a film it missed: its own fields by name, then the sources whose slots differ, the first few named. */
class ProjectionDriftMovedSpec extends AnyFlatSpec with Matchers {
  private def slots(sources: (Source, String)*) = sources.map { case (source, title) => source -> SourceData(title = Some(title)) }.toMap
  private def record(sources: (Source, String)*): MovieRecord = MovieRecord(data = slots(sources*))

  "A film that moved" should "name its own fields, then each source whose slot differs, in name order" in {
    val was = MovieRecord(imdbId = Some(ImdbId("tt1")), data = slots(KinoMuza -> "a", Rialto -> "same"))
    val now = MovieRecord(imdbId = Some(ImdbId("tt2")), data = slots(KinoMuza -> "b", Rialto -> "same", KinoApollo -> "new"))
    ProjectionDrift.moved(was, now) shouldBe "imdbId KinoApollo KinoMuza"
  }

  it should "name a slot only one side holds, whichever side" in {
    ProjectionDrift.moved(record(), record(KinoMuza -> "a")) shouldBe "KinoMuza"
    ProjectionDrift.moved(record(KinoMuza -> "a"), record()) shouldBe "KinoMuza"
  }

  it should "name the first three sources and count the rest" in {
    val three = Seq[Source](KinoApollo, KinoMuza, Rialto)
    val four  = three :+ CinemaCityKinepolis
    ProjectionDrift.moved(record(), record(three.map(_ -> "a")*)) shouldBe "KinoApollo KinoMuza Rialto"
    ProjectionDrift.moved(record(), record(four.map(_ -> "a")*)) shouldBe "CinemaCityKinepolis KinoApollo KinoMuza +1 slots"
    ProjectionDrift.moved(record(), record((four :+ Multikino).map(_ -> "a")*)) shouldBe "CinemaCityKinepolis KinoApollo KinoMuza +2 slots"
  }

  it should "be its key alone when no field and no slot differs" in {
    ProjectionDrift.moved(record(KinoMuza -> "a"), record(KinoMuza -> "a")) shouldBe "key"
  }
}
