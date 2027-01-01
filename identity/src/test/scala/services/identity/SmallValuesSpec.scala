package services.identity

import models.TmdbId
import org.bson.{BsonArray, BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Candidate, CreditRelation, FallbackIds, Film, MeasuredListing, StageWorkId, TmdbGenreId}
import services.identity.vocabulary.{CandidateQuery, CatalogueId, CatalogueLinkPages, CatalogueLinks, ClasspathResource, PosterAnswers, PosterQuestion}
import services.identity.vocabulary.Denial

/** The small readings the resolver's values give of themselves: ids, genres, fallbacks, links, posters' paths, names. */
class SmallValuesSpec extends AnyFlatSpec with Matchers {

  "a film's genres" should "be the TMDB ids its bits hold" in {
    val drama = Film("Lalka", genreBits = Film.genreBitsOf(Seq(TmdbGenreId(18), TmdbGenreId(28))))
    drama.genreIds shouldBe Set(TmdbGenreId(18), TmdbGenreId(28))
    Film.genreIdsOf(Film.genreBitsOf(Seq(TmdbGenreId(18)))) shouldBe Set(TmdbGenreId(18))
    Film("Lalka").genreIds shouldBe empty
  }

  "typed ids" should "unwrap to what they hold" in {
    TmdbGenreId(18).value shouldBe 18
    StageWorkId("Q123").value shouldBe "Q123"
  }

  "a candidate" should "be a fallback when its id is a fallback source's, not TMDB's" in {
    Candidate(FallbackIds.of(FallbackIds.Source.Imdb, 64570).get, Film("Lalka")).isFallback shouldBe true
    Candidate(TmdbId(64570), Film("Lalka")).isFallback shouldBe false
  }

  "a scored candidate" should "be takeable unless it is denied or a film no rule takes" in {
    val plain = PlainScored(Candidate(TmdbId(1), Film("Lalka")), 0.5, Map.empty, denial = None, MeasuredListing("Lalka"), rank = Some(1))
    plain.takeable shouldBe true
    plain.copy(denial = Some(Denial("a pin"))).takeable shouldBe false
    plain.copy(untaken = Some("a short beside its feature")).takeable shouldBe false
  }

  "a credit" should "be ASCII when every character is" in {
    CreditRelation.isAscii("Jan Kowalski") shouldBe true
    CreditRelation.isAscii("Jan Kowalski-Łukasiewicz") shouldBe false
  }

  "a director's credit" should "lose a trailing IMDb disambiguator, and nothing else" in {
    CandidateQuery.personName("Jan Kowalski (II)") shouldBe "Jan Kowalski"
    CandidateQuery.personName("Jan Kowalski (mix)") shouldBe "Jan Kowalski (mix)"
  }

  "a catalogue's links in a page" should "name the film one of them links, none when it links two" in {
    val one = """<a href="https://letterboxd.com/film/lalka-1968/">x</a><a href="https://letterboxd.com/film/lalka-1968/">y</a>"""
    CatalogueLinks.of(one, Set("letterboxd")) shouldBe Seq(CatalogueId("letterboxd", "lalka-1968"))
    CatalogueLinks.of(one + """<a href="https://letterboxd.com/film/other/">z</a>""", Set("letterboxd")) shouldBe empty
    CatalogueLinks.of(one, Set("rt")) shouldBe empty
  }

  "a catalogue page declaration" should "be the one covering the page's host" in {
    val alamo = CatalogueLinkPages(Set("alamo.example"), Set("imdb"))
    val other = CatalogueLinkPages(Set("other.example"), Set("rt"))
    CatalogueLinks.pagesOf(" https://other.example/film/1 ", Seq(alamo, other)) shouldBe Some(other)
    CatalogueLinks.pagesOf("https://nowhere.example/film/1", Seq(alamo, other)) shouldBe None
  }

  "a table's lines" should "be trimmed, with blank lines and comments left out" in {
    ClasspathResource.rows(Iterator("  a\tb  ", "", "   ", "# note", "c")).toSeq shouldBe Seq("a\tb", "c")
  }

  "a build artefact the classpath lacks" should "fail at its first use, naming its path" in {
    the[IllegalStateException] thrownBy ClasspathResource.requiredJson[Map[String, Int]]("no-such-artefact.json") should have message
      "no-such-artefact.json is not on the classpath: the build generates it (build.sbt)"
    the[IllegalStateException] thrownBy ClasspathResource.stamp("no-such-stamp") should have message
      "services/identity/no-such-stamp-version.txt is not on the classpath: the build generates it (build.sbt)"
  }

  "a poster answer" should "read nothing as given up and every answer as fresh unless it says otherwise" in {
    PosterAnswers.Silent.unread(PosterQuestion.Venue("https://x/p.jpg")) shouldBe false
    PosterAnswers.Silent.fresh(PosterQuestion.Film(TmdbId(1))) shouldBe true
  }

  "a family's answers" should "read every answer as fresh unless they say otherwise, and a recording's as fresh whatever it records" in {
    import services.identity.agreement.{FamilyAnswers, HeldFamilyAnswers, RecordingAnswers, SourceHit, SourceRecord}
    import services.identity.vocabulary.{Answer, VoterFamily}
    val unanswered = new FamilyAnswers {
      def family: VoterFamily = VoterFamily.Imdb
      def titled(text: String): Answer[Seq[SourceHit]] = Answer.Unknown
      def directedBy(name: String) = titled(name)
      def record(id: String): Answer[Option[SourceRecord]] = Answer.Unknown
    }
    val stale = new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, stale = true)
    (unanswered.fresh("title|lalka"), stale.fresh("title|lalka"), new RecordingAnswers(stale, _ => ()).fresh("title|lalka")) shouldBe ((true, false, true))
  }

  "a film's poster paths" should "read as filed, as one string or as the array filed before" in {
    val paths = Seq("/abc.jpg", "/def.jpg")
    PosterAnswers.pathsOf(new BsonDocument(PosterAnswers.Paths, PosterAnswers.pathsValue(paths))) shouldBe paths
    PosterAnswers.pathsOf(new BsonDocument(PosterAnswers.Paths, new BsonArray(java.util.Arrays.asList(new BsonString("/abc.jpg"))))) shouldBe Seq("/abc.jpg")
    PosterAnswers.pathsOf(new BsonDocument()) shouldBe empty
  }

  "a rules version" should "name the code and the inputs it is kept under" in {
    val inputs = ResolveInputs.Unpinned
    inputs.rulesVersion("abc") shouldBe IncrementalResolver.rulesVersion("abc", inputs.calibration, inputs.decorations, inputs.pins)
    inputs.rulesVersion("abc") should startWith("abc:")
  }
}
