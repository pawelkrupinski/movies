package services.identity

import services.identity.measures.{Film, Listing, PosterEvidence}
import models.{KinoMuza, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.awt.image.BufferedImage
import services.identity.vocabulary.{CatalogueId, PosterHash}
import tools.ThePoint.thePoint

/** A poster's hash tells two prints of one poster from two posters, and the cluster's venue posters vote for the one
 *  candidate they match and veto a film when they match another. */
class PosterEvidenceSpec extends AnyFlatSpec with Matchers {

  /** A synthetic poster: blocks of grey whose layout `seed` picks, at `w` × `h`. */
  private def poster(seed: Int, w: Int = 300, h: Int = 450): BufferedImage = {
    val rnd   = new scala.util.Random(seed)
    val cells = Array.fill(6, 4)(rnd.nextInt(256))
    val image = new BufferedImage(w, h, BufferedImage.TYPE_INT_RGB)
    for (y <- 0 until h; x <- 0 until w) {
      val g = cells(y * 6 / h)(x * 4 / w)
      image.setRGB(x, y, (g << 16) | (g << 8) | g)
    }
    image
  }

  /** `image` resampled to `w` × `h`, as a CDN serves a smaller print. */
  private def resized(image: BufferedImage, w: Int, h: Int): BufferedImage = {
    val out = new BufferedImage(w, h, BufferedImage.TYPE_INT_RGB)
    val g   = out.createGraphics()
    try {
      g.setRenderingHint(java.awt.RenderingHints.KEY_INTERPOLATION, java.awt.RenderingHints.VALUE_INTERPOLATION_BILINEAR)
      g.drawImage(image, 0, 0, w, h, null)
    } finally g.dispose()
    out
  }

  "a poster's hash" should "barely move between two prints of one poster" in {
    val original = poster(TmdbId(1).value, 600, 900)
    thePoint {
      PosterHash.of(original).distance(PosterHash.of(resized(original, 185, 278))) should be <= 2
    }
  }

  it should "stand far apart for two different posters" in {
    thePoint {
      PosterHash.of(poster(TmdbId(1).value)).distance(PosterHash.of(poster(TmdbId(2).value))) should be > 16
    }
  }

  it should "read a landscape banner by its centred 2:3 portrait" in {
    val portrait = poster(TmdbId(3).value)
    val banner   = new BufferedImage(900, 450, BufferedImage.TYPE_INT_RGB)
    val g = banner.createGraphics()
    try g.drawImage(portrait, 300, 0, null) finally g.dispose()
    thePoint {
      PosterHash.of(banner).distance(PosterHash.of(portrait)) should be <= 2
    }
  }

  "the posters' vote" should "take the one candidate within the vote's bits" in {
    thePoint {
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(2), TmdbId(2) -> Some(30), TmdbId(3) -> None))) shouldBe Some(1 -> 2)
    }
  }

  it should "take none when two candidates are as near, or none is" in {
    thePoint {
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(2), TmdbId(2) -> Some(4)))) shouldBe None
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(6), TmdbId(2) -> Some(30)))) shouldBe None
    }
  }

  it should "take none another venue's poster vetoes, nor when two venues' posters match two films" in {
    thePoint {
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(2), TmdbId(2) -> Some(30)), Map(TmdbId(1) -> Some(30), TmdbId(2) -> Some(6)))) shouldBe None
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(2), TmdbId(2) -> Some(30)), Map(TmdbId(1) -> Some(30), TmdbId(2) -> Some(4)))) shouldBe None
      PosterEvidence.vote(Seq(Map(TmdbId(1) -> Some(2), TmdbId(2) -> Some(30)), Map(TmdbId(1) -> Some(4), TmdbId(2) -> Some(30)))) shouldBe Some(1 -> 2)
    }
  }

  "the posters' veto" should "refuse a film far from a venue's poster when it matches another candidate" in {
    thePoint {
      PosterEvidence.veto(Some(TmdbId(1)), Seq(Map(TmdbId(1) -> Some(28), TmdbId(2) -> Some(3)))) shouldBe Some(2 -> 3)
      PosterEvidence.veto(Some(TmdbId(1)), Seq(Map(TmdbId(1) -> Some(30), TmdbId(2) -> Some(PosterEvidence.VetoMatchBits)))) shouldBe Some(2 -> PosterEvidence.VetoMatchBits)
      PosterEvidence.veto(None, Seq(Map(TmdbId(2) -> Some(3)))) shouldBe Some(2 -> 3)
      PosterEvidence.veto(Some(TmdbId(1)), Seq(Map(TmdbId(1) -> None, TmdbId(2) -> Some(0)))) shouldBe Some(2 -> 0)
    }
  }

  it should "refuse a film one venue's poster names another candidate against, however near another venue's poster is" in {
    // PL "Dyrygent": Kino Marzenie's poster is Wajda's (8 bits), Patria's Provaznik's (6 bits, Wajda's 30)
    thePoint {
      PosterEvidence.veto(Some(TmdbId(95269)), Seq(Map(TmdbId(95269) -> Some(8), TmdbId(1483477) -> Some(30)), Map(TmdbId(95269) -> Some(30), TmdbId(1483477) -> Some(6)))) shouldBe
        Some(1483477 -> 6)
    }
  }

  it should "refuse nothing by distance alone, nor a film near the venue's poster" in {
    thePoint {
      PosterEvidence.veto(Some(TmdbId(1)), Seq(Map(TmdbId(1) -> Some(32), TmdbId(2) -> Some(PosterEvidence.VetoMatchBits + 2)))) shouldBe None
      PosterEvidence.veto(Some(TmdbId(1)), Seq(Map(TmdbId(1) -> Some(PosterEvidence.VetoBits), TmdbId(2) -> Some(2)))) shouldBe None
    }
  }

  "a candidate" should "number another edition than the listing only when both carry a number, none in common" in {
    def film(title: String) = Film(title)
    val worlds = FilmTable.listing(Multikino, "League of Legends Worlds 26 | Finals in Cinema w Helios Sport")
    thePoint {
      PosterEvidence.editionsApart(worlds, film("League of Legends Worlds25 - Finals in Cinema")) shouldBe true
      PosterEvidence.editionsApart(worlds, film("League of Legends Worlds 2026")) shouldBe false
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Mroki - Kino Konesera - 24. FFOL"), film("Mroki")) shouldBe false
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Pettersson und Findus Mitmachkino 2"), film("Lustiges Pettersson und Findus Mitmachkino 2")) shouldBe false
    }
  }

  it should "date another edition than a year the listing bills, where the film's own title numbers none" in {
    // UK "Toddler Club: Disney Junior Cinema Club 2026" is not TMDB's 2024 "Disney Junior Cinema Club"
    val club = FilmTable.listing(Multikino, "Toddler Club: Disney Junior Cinema Club 2026")
    thePoint {
      PosterEvidence.editionsApart(club, Film("Disney Junior Cinema Club", year = Some(2024))) shouldBe true
      PosterEvidence.editionsApart(club, Film("Disney Junior Cinema Club", year = Some(2025))) shouldBe false
      PosterEvidence.editionsApart(club, Film("Disney Junior Cinema Club")) shouldBe false
      // a re-release billed by its original year is that film
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Siostry (1972)"), Film("Siostry", year = Some(1972))) shouldBe false
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Siostry (1972)"), Film("Siostry", year = Some(2005))) shouldBe true
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Siostry"), Film("Siostry", year = Some(2005))) shouldBe false
    }
  }

  /** Does a year the listing's title bills date it away from the film ([[PosterEvidence.datingApart]])? */
  private def datedApart(listing: Listing, film: Film): Boolean = PosterEvidence.datingApart(listing, film).isDefined

  it should "date a listing away from a film only by a year its title bills, never by an anniversary's number" in {
    // DE "Weihnachten mit den Drei Herren 2026", a band's Christmas show, agreed as Epstein's 1927 "The Three-Sided Mirror"
    val show = FilmTable.listing(Multikino, "Weihnachten mit den Drei Herren 2026")
    thePoint {
      datedApart(show, Film("The Three-Sided Mirror", year = Some(1927))) shouldBe true
      datedApart(show, Film("Weihnachten mit den Drei Herren", year = Some(2026))) shouldBe false
      // UK "Manhunter - 40th Anniversary": a family's record titled with its own year numbers what editionsApart reads apart
      // from the 40th — no year dates the listing away
      datedApart(FilmTable.listing(Multikino, "Manhunter - 40th Anniversary"), Film("Manhunter (1986)", year = Some(1986))) shouldBe false
      // a festival's year beside the work dates the festival: only the pieces naming the film date it
      datedApart(FilmTable.listing(Multikino, "O vecech nadprirozených - Von übernatürlichen Dingen | Tschechischer Filmmittwoch | TDKT 2026"),
        Film("O vecech nadprirozených", year = Some(1958))) shouldBe false
      datedApart(FilmTable.listing(Multikino, "Toddler Club: Disney Junior Cinema Club 2026"),
        Film("Disney Junior Cinema Club", year = Some(2024))) shouldBe true
      // a year the film's own title carries is its own, however its record dates it
      datedApart(FilmTable.listing(Multikino, "1984"), Film("1984", year = Some(1956))) shouldBe false
      datedApart(FilmTable.listing(Multikino, "Weihnachten"), Film("Weihnachten", year = Some(1927))) shouldBe false
    }
  }

  it should "read a whole title as its pieces are read, a bracketed year out, and keep an anniversary's year with its film" in {
    val casablanca = Film("Casablanca", year = Some(1942))
    // the year a screening is billed in, bracketed, alone as within a title in pieces
    thePoint {
      datedApart(FilmTable.listing(Multikino, "Casablanca (2026)"), casablanca) shouldBe false
      datedApart(FilmTable.listing(Multikino, "Casablanca (2026) | Klassiker"), casablanca) shouldBe false
      // the year the film's fiftieth anniversary falls in
      datedApart(FilmTable.listing(Multikino, "Jaws 50th Anniversary 2025"), Film("Jaws", year = Some(1975))) shouldBe false
      // …but no other year an anniversary bills
      datedApart(FilmTable.listing(Multikino, "Jaws 50th Anniversary 2025"), Film("Jaws", year = Some(1995))) shouldBe true
      PosterEvidence.datingApart(FilmTable.listing(Multikino, "Weihnachten mit den Drei Herren 2026"),
        Film("The Three-Sided Mirror", year = Some(1927))) shouldBe Some(2026)
    }
  }

  it should "number another instalment where the listing numbers the very title the film's own titles number none of" in {
    // DE recapture 2026-10-13: "Begegnungen der Seele 2" ×5 was filled with the 2025 "Begegnungen der Seele", its first part
    val sequel = Film("Begegnungen der Seele", year = Some(2025))
    thePoint {
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Begegnungen der Seele 2"), sequel) shouldBe true
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "SONDERVORSTELLUNG: BEGEGNUNGEN DER SEELE 2"), sequel) shouldBe true
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Begegnungen der Seele"), sequel) shouldBe false
      // a sequel TMDB titles otherwise is no number of the first's: "Avatar 2" is not apart from "Avatar: The Way of Water"
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Avatar 2"), Film("Avatar: The Way of Water", year = Some(2022))) shouldBe false
    }
  }

  it should "hold a listing billing an episode apart from a film whose titles bill none" in {
    // DE recapture 2026-10-13: Acud Kino's and IL KINO's "LOVE ISLAND - EPISODE NATURE" was filled with the 1952 "Love Island"
    val episode = FilmTable.listing(Multikino, "LOVE ISLAND - EPISODE NATURE")
    thePoint {
      PosterEvidence.editionsApart(episode, Film("Love Island", year = Some(1952))) shouldBe true
      PosterEvidence.editionsApart(episode, Film("Love Island: Episode Nature", year = Some(2026))) shouldBe false
      // a film numbering its episode is no series' episode
      PosterEvidence.editionsApart(FilmTable.listing(Multikino, "Star Wars: Episode IV - A New Hope"),
        Film("Star Wars", year = Some(1977))) shouldBe false
    }
  }

  it should "read a number too long for an edition as none, never fail on it" in {
    // PL Kino Amok's "Requiem dla snu": a TMDB candidate titled with π's digits failed the whole agreement pass
    val requiem = FilmTable.listing(Multikino, "Requiem dla snu 2")
    thePoint {
      PosterEvidence.editionsApart(requiem, Film("Pi 3.14159265358")) shouldBe true
      PosterEvidence.editionsApart(requiem, Film("14159265358")) shouldBe false
    }
  }

  "a listing's poster" should "speak for its film, but not a stage relay's nor a double bill's" in {
    def billed(title: String) = FilmTable.listing(Multikino, title).copy(poster = Some(s"https://posters/$title.jpg"))
    thePoint {
      PosterEvidence.urls(Seq(billed("Lalka"), billed("The Royal Ballet: The Nutcracker"), billed("Psychoza + Ptaki"))) shouldBe
        Seq("https://posters/Lalka.jpg")
      PosterEvidence.urls(Seq(FilmTable.listing(KinoMuza, "Lalka"))) shouldBe empty
      // nor a feed catalogue's: the poster of the entry Filmstarts linked the screening to, right or wrong (DE "To The Bone")
      PosterEvidence.urls(Seq(billed("To The Bone").copy(catalogueIds = Seq(CatalogueId("webedia", "227420"))))) shouldBe empty
    }
  }
}
