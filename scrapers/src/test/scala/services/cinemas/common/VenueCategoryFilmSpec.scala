package services.cinemas.common

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** What a box office's own category, tag or attribute value says about an event: a screening, or something else the arts centre sells
 *  (a course, a stage show, a gig). Values are the real ones of the Spektrix and Ticketsolve clients' answers (2026-12-07). */
class VenueCategoryFilmSpec extends AnyFlatSpec with Matchers {

  "namesFilm" should "file the screenings and relays a cinema reports beside its films" in {
    Seq("Film", "Films", "Cinema", "Cinema: Indie", "Event Cinema", "Screen", "Screenings", "Movies",
      "Alternative Content", "Alternative content",   // Newbury Corn Exchange's and Dundee Contemporary Arts' relays (NT Live, RBO, Paris Opera Ballet)
      "Talk + Screening"                              // a screening with its talk is a screening
    ).foreach(v => withClue(v)(VenueCategory.namesFilm(v) shouldBe true))
  }

  it should "leave out a course, a talk or a stage show that only mentions film, and every other kind of event" in {
    Seq("Film Course", "Weekly Film Courses", "One-Day Courses & Workshops", "Film talks/workshops - Learning", "Musical Theatre/Film",
      "BFI Film Academy", "Filmmaker Talks",
      "Live Event", "Workshop", "Other", "Comedy", "Theatre", "Music", "Live Music"
    ).foreach(v => withClue(v)(VenueCategory.namesFilm(v) shouldBe false))
  }

  it should "not read a relay's word in prose: a show's own 'broadcast' is no relay" in {
    VenueCategory.namesFilm("explores the broadcast's remarkable history") shouldBe false
  }

  "namesFilmOrRelay" should "also file the relays a short Ticketsolve category names" in {
    Seq("Film", "Cinema 2D / Sinema 2D", "Access - Cinema Subtitled", "Live Broadcast Events", "Recorded Live", "Satellite Live")
      .foreach(v => withClue(v)(VenueCategory.namesFilmOrRelay(v) shouldBe true))
    Seq("Live TM / TM Byw", "Live", "BFI Film Academy", "Movie musicals", "Comedy").foreach(v => withClue(v)(VenueCategory.namesFilmOrRelay(v) shouldBe false))
  }
}
