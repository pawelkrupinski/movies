package services.titles



import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ThePoint.thePoint

/** `SearchTitles.candidates` is pure candidate-string generation — no normaliser,
 *  no lookups — so these assert directly against the returned strings. */
class SearchTitlesSpec extends AnyFlatSpec with Matchers {

  "candidates" should "split a colon-banner-prefixed programme title, keeping the film's own title" in {
    val found = SearchTitles.candidates("Akademia Kina Polskiego: Człowiek z żelaza (1981) 4K", None)
    thePoint {
      found should contain("Człowiek z żelaza (1981) 4K")
      // undivided form stays a candidate too
      found should contain("Akademia Kina Polskiego: Człowiek z żelaza (1981) 4K")
    }
  }

  /** Regression for the 2026-09-15 `PolandConvergenceSpec` settle-determinism
   *  failure: a period-split was tried alongside the colon-split, and
   *  "Vincent. Legenda oceanu- seans" (Kino Stary Młyn's own listing, not a
   *  programme banner) split into a spurious "Legenda oceanu- seans"
   *  candidate. That raced the ALREADY-AMBIGUOUS bare title "Vincent. Legenda
   *  oceanu" (TMDB itself returns different films for it depending on which
   *  year happens to be attached at resolution time) and made a
   *  settled-corpus re-settle fold a row that hadn't folded on the previous
   *  pass. A period is common, legitimate mid-title punctuation in this
   *  corpus (unlike a colon), so it's not split on. */
  it should "NOT split on a period — only a colon marks a programme banner" in {
    val found = SearchTitles.candidates("Vincent. Legenda oceanu- seans", None)
    thePoint {
      found should not contain "Legenda oceanu- seans"
      found should contain("Vincent. Legenda oceanu- seans")
    }
  }

  it should "not split on a colon with nothing meaningful after it" in {
    val found = SearchTitles.candidates("Trailing banner:", None)
    thePoint {
      found should not contain ""
      found should contain only "Trailing banner:"
    }
  }

  it should "not split on a colon with nothing meaningful before it" in {
    val found = SearchTitles.candidates(": Film", None)
    thePoint {
      found should not contain ""
      // the banner-split would have produced an empty banner, so no extra
      // "Film"-only candidate is added — only the undivided form survives.
      found should contain only ": Film"
    }
  }

  it should "keep the undivided title as a candidate when a colon appears mid-title legitimately" in {
    val found = SearchTitles.candidates("Kill Bill: Vol. 2: Redux", None)
    thePoint {
      found should contain("Kill Bill: Vol. 2: Redux")
    }
  }

  "wholeCandidates" should "keep only the reported titles, dropping every de-decorated split" in {
    // UK convergence, 2026-09-15→17: `candidates`' banner-split off "The Hunger
    // Games: Catching Fire" ("Catching Fire" alone) is a fragment, not one of the
    // row's own reported titles, and `TmdbCandidateSearch.searchUnique`'s
    // director-less branch needs to tell the two apart.
    val found = SearchTitles.wholeCandidates("The Hunger Games: Catching Fire", None)
    found should contain only "The Hunger Games: Catching Fire"

    val dashed = SearchTitles.wholeCandidates("The Hunger Games: Mockingjay - Part 2", None)
    thePoint {
      dashed should contain only "The Hunger Games: Mockingjay - Part 2"
    }
  }

  it should "still include the original title and extra titles as reported, unsplit" in {
    val found = SearchTitles.wholeCandidates(
      "Akademia Kina Polskiego: Człowiek z żelaza", Some("Man of Iron"), Seq("Ktoś inny: Wariant"))
    thePoint {
      found should contain theSameElementsAs Seq(
        "Akademia Kina Polskiego: Człowiek z żelaza", "Man of Iron", "Ktoś inny: Wariant")
    }
  }

  // A festival/preview "decorated" title ("Opętanie | ŻUŁAWSKI. KINO EKSTAZY", "Ojczyzna (pokaz
  // przedpremierowy)") matches TMDB by none of its decoration, so the search tries the cinema's
  // original title, each side of the "X | Y" pipe and the de-parenthesised title.
  it should "offer the original title, each pipe side, and the de-parenthesised title" in {
    thePoint {
      SearchTitles.candidates("Opętanie | ŻUŁAWSKI. KINO EKSTAZY", Some("Possession")) should
        contain allOf ("Opętanie | ŻUŁAWSKI. KINO EKSTAZY", "Possession", "Opętanie", "ŻUŁAWSKI. KINO EKSTAZY")
      SearchTitles.candidates("Ojczyzna (pokaz przedpremierowy)", None) should contain ("Ojczyzna")
      SearchTitles.candidates("Plain Title", None) shouldBe Seq("Plain Title")
    }
  }

  // UK recording 38351832400: Lanternhouse's "Obsession (18)" searched whole found only "80 Day Obsession: Day 18 AAA",
  // a 2018 fitness video, which sole-result took. A box office's certificate is no part of any title it searches.
  it should "never search a title with the box-office certificate it ends in" in {
    thePoint {
      SearchTitles.candidates("Obsession (18)", None) shouldBe Seq("Obsession")
      SearchTitles.candidates("RB&O: Romeo & Juliet (12 TBC)", None) should contain noneOf ("RB&O: Romeo & Juliet (12 TBC)", "Romeo & Juliet (12 TBC)")
      SearchTitles.candidates("On Screen: The Royal Opera TOSCA (12A)", None) should contain ("The Royal Opera TOSCA")
      // a bracket that is no certificate stays a candidate's
      SearchTitles.candidates("(500) Days of Summer", None) should contain ("(500) Days of Summer")
      SearchTitles.candidates("Apollo 13 (U2)", None) should contain ("Apollo 13 (U2)")
      // every spelling the ingest peels (FormatTags.uncertified): "Cert 15" searched as a film's title
      SearchTitles.candidates("Digger - Cert 15", None) shouldBe Seq("Digger")
      SearchTitles.candidates("EOS - Monet (Cert. TBC)", None) should not contain ("Cert. TBC")
      SearchTitles.candidates("Hay Fever (12A) 160 mins", None) shouldBe Seq("Hay Fever")
    }
  }

  // A banner is joined with a dash as often as a pipe. "500 mil" is the worked example: TMDB's Polish
  // title is exactly "500 mil", but the whole decorated string was the only candidate. Both dash forms occur.
  it should "split a dash-joined programme banner, without touching hyphenated words" in {
    thePoint {
      SearchTitles.candidates("Filmoczule Dla Edukacji z Odn i WZiSS Ump – 500 mil", None) should contain ("500 mil")
      SearchTitles.candidates("Ladies Night - Narodziny gwiazdy", None) should contain ("Narodziny gwiazdy")
      SearchTitles.candidates("Spider-Man", None) shouldBe Seq("Spider-Man")
    }
  }

  // DE Mal seh'n Kino's "B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989": the dash between the years is the range's,
  // not a banner's. Split there, the title had a piece "1989", which joined Bambi's bare "(1989)" (kinoheld's entry for
  // Teito Taisen, its German title blank) to B-Movie's cluster by title-segment (Verify scrape recording #2406).
  it should "not split a year range at its spaced dash" in {
    val ranged = SearchTitles.candidates("B-MOVIE – LUST & SOUND IN WESTBERLIN 1979 – 1989", None)
    thePoint {
      ranged should contain ("LUST & SOUND IN WESTBERLIN 1979 – 1989")
      ranged should contain noneOf ("1989", "LUST & SOUND IN WESTBERLIN 1979")
    }
  }

  it should "also draw on the row's other reported titles (cinemaTitles + slot originals), de-decorated" in {
    thePoint {
      SearchTitles.candidates(
        title = "KINO SENIORA | Opętanie", originalTitle = None,
        extraTitles = Seq("Opętanie (pokaz)", "Possession")
      ) should contain allOf ("Opętanie", "Possession")
    }
  }
}
