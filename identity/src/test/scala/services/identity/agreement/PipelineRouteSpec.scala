package services.identity.agreement

import models.KinoMuza
import services.identity.FilmTable
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.AgreementPipeline.{routeOf, Route}
import services.identity.measures.ResolverDecision

/** [[AgreementPipeline.routeOf]]: how the pipeline reads a model decision, and that it reads the event only where the route needs it. */
class PipelineRouteSpec extends AnyFlatSpec with Matchers {
  private val member  = FilmTable.listing(KinoMuza, "Klondike").key
  private val noMatch = ResolverDecision(Seq(member), None, 0.5, ResolverDecision.Basis.OwnMatch, Nil)()
  private def unread: Option[String] = fail("the event was read")

  "A correctable take" should "be corrected unless its cluster is an event, which it keeps" in {
    routeOf(noMatch.copy(film = Some(1))(noMatch.trace), correctable = true, None) shouldBe Route.Correct
    routeOf(noMatch.copy(film = Some(1))(noMatch.trace), correctable = true, Some("marathon")) shouldBe Route.Keep
  }

  "A decision that is no correctable take but has a film, unanswered questions, a fallback or no members" should "stand without reading its event" in {
    routeOf(noMatch.copy(film = Some(1), basis = ResolverDecision.Basis.Agreed)(noMatch.trace), correctable = false, unread) shouldBe Route.Keep
    routeOf(noMatch.copy(unanswered = 1)(noMatch.trace), correctable = false, unread) shouldBe Route.Keep
    routeOf(noMatch.copy(members = Nil)(noMatch.trace), correctable = false, unread) shouldBe Route.Keep
  }

  "A plain no-match" should "be an event where its cluster is one, else unmatched" in {
    routeOf(noMatch, correctable = false, Some("marathon")) shouldBe Route.Event("marathon")
    routeOf(noMatch, correctable = false, None) shouldBe Route.Unmatched
  }
}
